unit Vittix.DBGrid.Summary.Expressions;

interface

uses System.SysUtils, System.Generics.Collections, Data.DB,
  Vittix.DBGrid.Exact.Aggregation;

type
  TVittixSummaryDecimal = record
    Digits: string;
    Scale: Integer;
    Negative, IsNull: Boolean;
  end;
  TVittixSummaryNodeKind = (snLiteral, snField, snUnary, snBinary, snAggregate);
  TVittixSummaryNode = class
    Kind: TVittixSummaryNodeKind;
    Text: string;
    Op: Char;
    Left, Right: TVittixSummaryNode;
    Field: TField;
    Count: Int64;
    Total: TVittixSummaryDecimal;
    destructor Destroy; override;
  end;

  // Compiled per calculation, never an arbitrary-code evaluator. Observe only
  // reads the current record. Caller owns iteration, filtering and restoration.
  TVittixSummaryProgram = class
  private
    FData: TDataSet;
    FText: string;
    FRoot: TVittixSummaryNode;
    FAggregates: TList<TVittixSummaryNode>;
    FPosition, FDepth, FNodes, FScale: Integer;
    FInsideAggregate, FPublished: Boolean;
    FStatus: TVittixExactAggregateStatus;
    FError: string;
    FResult: TVittixExactAggregateResult;
    procedure Space;
    function Take(C: Char): Boolean;
    function NewNode(Kind: TVittixSummaryNodeKind): TVittixSummaryNode;
    function Expression: TVittixSummaryNode;
    function Term: TVittixSummaryNode;
    function Primary: TVittixSummaryNode;
    procedure Bind(Node: TVittixSummaryNode; CountOnly: Boolean = False);
    function ReadField(Node: TVittixSummaryNode; CountOnly: Boolean = False): TVittixSummaryDecimal;
    function Evaluate(Node: TVittixSummaryNode): TVittixSummaryDecimal;
  public
    constructor Create(const Text: string; Data: TDataSet; OutputScale: Integer);
    destructor Destroy; override;
    procedure Observe;
    procedure Publish;
    function ResultValue: TVittixExactAggregateResult;
    property Text: string read FText;
    property ErrorText: string read FError;
    property Status: TVittixExactAggregateStatus read FStatus;
  end;

implementation

uses System.Math, System.Variants, Data.FmtBcd;

type
  ESummaryFault = class(Exception)
    Status: TVittixExactAggregateStatus;
    constructor Create(AStatus: TVittixExactAggregateStatus; const Message: string);
  end;

constructor ESummaryFault.Create(AStatus: TVittixExactAggregateStatus; const Message: string);
begin inherited Create(Message); Status := AStatus end;

procedure Fault(Status: TVittixExactAggregateStatus; const Message: string);
begin raise ESummaryFault.Create(Status, Message) end;

function NullDecimal: TVittixSummaryDecimal;
begin Result := Default(TVittixSummaryDecimal); Result.IsNull := True end;

function Strip(const Value: string): string;
var I: Integer;
begin
  I := 1;
  while (I < Length(Value)) and (Value[I] = '0') do Inc(I);
  Result := Copy(Value, I, MaxInt);
  if Result = '' then Result := '0';
end;

procedure Normalize(var V: TVittixSummaryDecimal);
begin
  V.Digits := Strip(V.Digits);
  while (V.Scale > 0) and (V.Digits <> '') and (V.Digits[Length(V.Digits)] = '0') do
  begin Delete(V.Digits, Length(V.Digits), 1); Dec(V.Scale) end;
  if (V.Digits = '') or (V.Digits = '0') then
  begin V.Digits := '0'; V.Scale := 0; V.Negative := False end;
  if (Length(V.Digits) > 63) or (V.Scale > 28) then
    Fault(veasOverflow, 'Summary decimal exceeds 63 digits or 28 fractional places');
end;

function DecimalText(const V: TVittixSummaryDecimal): string;
begin
  Result := V.Digits;
  if V.Scale > 0 then
  begin
    if Length(Result) <= V.Scale then Result := StringOfChar('0', V.Scale + 1 - Length(Result)) + Result;
    Insert('.', Result, Length(Result) - V.Scale + 1);
  end;
  if V.Negative then Result := '-' + Result;
end;

function Decimal(const Text: string): TVittixSummaryDecimal;
var S: string; P: Integer;
begin
  Result := Default(TVittixSummaryDecimal); S := Text;
  if S = '' then Fault(veasInvalid, 'Empty decimal');
  Result.Negative := S[1] = '-';
  if CharInSet(S[1], ['+', '-']) then Delete(S, 1, 1);
  P := Pos('.', S);
  if P > 0 then begin Result.Scale := Length(S) - P; Delete(S, P, 1) end;
  Result.Digits := S; Normalize(Result);
end;

function CompareUnsigned(const A, B: string): Integer;
begin
  if Length(A) < Length(B) then Exit(-1);
  if Length(A) > Length(B) then Exit(1);
  if A < B then Exit(-1);
  if A > B then Exit(1);
  Result := 0;
end;

function AddUnsigned(const A, B: string): string;
var I, J, Carry, Digit: Integer;
begin
  I := Length(A); J := Length(B); Carry := 0; Result := '';
  while (I > 0) or (J > 0) or (Carry <> 0) do
  begin
    Digit := Carry;
    if I > 0 then begin Inc(Digit, Ord(A[I]) - Ord('0')); Dec(I) end;
    if J > 0 then begin Inc(Digit, Ord(B[J]) - Ord('0')); Dec(J) end;
    Result := Char(Ord('0') + Digit mod 10) + Result; Carry := Digit div 10;
  end;
end;

function SubtractUnsigned(const A, B: string): string;
var I, J, Borrow, Digit: Integer;
begin
  I := Length(A); J := Length(B); Borrow := 0; Result := '';
  while I > 0 do
  begin
    Digit := Ord(A[I]) - Ord('0') - Borrow; Dec(I);
    if J > 0 then begin Dec(Digit, Ord(B[J]) - Ord('0')); Dec(J) end;
    Borrow := 0;
    if Digit < 0 then begin Inc(Digit, 10); Borrow := 1 end;
    Result := Char(Ord('0') + Digit) + Result;
  end;
  Result := Strip(Result);
end;

function Arithmetic(const A, B: TVittixSummaryDecimal; Op: Char;
  OutputScale: Integer): TVittixSummaryDecimal;
var X, Y, Remain: string; AN, BN: Boolean; I, J, K, Digit, Carry, Exponent: Integer;
  Product: TArray<Integer>;
begin
  if A.IsNull or B.IsNull then Exit(NullDecimal);
  Result := Default(TVittixSummaryDecimal);
  X := A.Digits; Y := B.Digits; AN := A.Negative; BN := B.Negative;
  if Op in ['+', '-'] then
  begin
    if Op = '-' then BN := not BN;
    Result.Scale := Max(A.Scale, B.Scale);
    X := X + StringOfChar('0', Result.Scale - A.Scale);
    Y := Y + StringOfChar('0', Result.Scale - B.Scale);
    X := Strip(X); Y := Strip(Y);
    if AN = BN then begin Result.Digits := AddUnsigned(X, Y); Result.Negative := AN end
    else if CompareUnsigned(X, Y) >= 0 then
    begin Result.Digits := SubtractUnsigned(X, Y); Result.Negative := AN end
    else begin Result.Digits := SubtractUnsigned(Y, X); Result.Negative := BN end;
  end
  else if Op = '*' then
  begin
    SetLength(Product, Length(X) + Length(Y));
    for I := Length(X) downto 1 do
      for J := Length(Y) downto 1 do
        Inc(Product[I + J - 1], (Ord(X[I]) - 48) * (Ord(Y[J]) - 48));
    for K := High(Product) downto 1 do
    begin Inc(Product[K - 1], Product[K] div 10); Product[K] := Product[K] mod 10 end;
    Result.Digits := '';
    for Digit in Product do Result.Digits := Result.Digits + Char(48 + Digit);
    Result.Scale := A.Scale + B.Scale; Result.Negative := AN xor BN;
  end
  else
  begin
    if Y = '0' then Fault(veasInvalid, 'Division by zero');
    Exponent := B.Scale - A.Scale + OutputScale;
    if Exponent >= 0 then X := X + StringOfChar('0', Exponent)
    else Y := Y + StringOfChar('0', -Exponent);
    Remain := '0'; Result.Digits := '';
    for I := 1 to Length(X) do
    begin
      Remain := Strip(Remain + X[I]); Carry := 0;
      while CompareUnsigned(Remain, Y) >= 0 do
      begin Remain := SubtractUnsigned(Remain, Y); Inc(Carry) end;
      Result.Digits := Result.Digits + Char(48 + Carry);
    end;
    if CompareUnsigned(AddUnsigned(Remain, Remain), Y) >= 0 then
      Result.Digits := AddUnsigned(Result.Digits, '1');
    Result.Scale := OutputScale; Result.Negative := AN xor BN;
  end;
  Normalize(Result);
end;

destructor TVittixSummaryNode.Destroy;
begin Left.Free; Right.Free; inherited end;

procedure TVittixSummaryProgram.Space;
begin while (FPosition <= Length(FText)) and CharInSet(FText[FPosition], [#9, #10, #13, ' ']) do Inc(FPosition) end;

function TVittixSummaryProgram.Take(C: Char): Boolean;
begin
  Space; Result := (FPosition <= Length(FText)) and (FText[FPosition] = C);
  if Result then Inc(FPosition);
end;

function TVittixSummaryProgram.NewNode(Kind: TVittixSummaryNodeKind): TVittixSummaryNode;
begin
  Inc(FNodes);
  if FNodes > 512 then Fault(veasInvalid, 'Summary expression has too many nodes');
  Result := TVittixSummaryNode.Create; Result.Kind := Kind; Result.Total := NullDecimal;
end;

function TVittixSummaryProgram.Expression: TVittixSummaryNode;
var Node: TVittixSummaryNode; Op: Char;
begin
  Result := Term;
  try
    while True do
    begin
      Space;
      if (FPosition > Length(FText)) or not CharInSet(FText[FPosition], ['+', '-']) then Exit;
      Op := FText[FPosition]; Inc(FPosition); Node := NewNode(snBinary);
      Node.Op := Op; Node.Left := Result; Result := Node; Node.Right := Term;
    end;
  except Result.Free; raise end;
end;

function TVittixSummaryProgram.Term: TVittixSummaryNode;
var Node: TVittixSummaryNode; Op: Char;
begin
  Result := Primary;
  try
    while True do
    begin
      Space;
      if (FPosition > Length(FText)) or not CharInSet(FText[FPosition], ['*', '/']) then Exit;
      Op := FText[FPosition]; Inc(FPosition); Node := NewNode(snBinary);
      Node.Op := Op; Node.Left := Result; Result := Node; Node.Right := Primary;
    end;
  except Result.Free; raise end;
end;

function TVittixSummaryProgram.Primary: TVittixSummaryNode;
var Start, P, S: Integer; Name: string; B: TBcd; CountOnly: Boolean;
begin
  Result := nil; Inc(FDepth);
  try
    if FDepth > 32 then Fault(veasInvalid, 'Summary nesting exceeds 32');
    Space;
    if FPosition > Length(FText) then Fault(veasInvalid, 'Summary operand expected');
    if Take('(') then
    begin
      Result := Expression;
      if not Take(')') then Fault(veasInvalid, 'Missing closing parenthesis');
    end
    else if CharInSet(FText[FPosition], ['+', '-']) then
    begin
      Result := NewNode(snUnary); Result.Op := FText[FPosition]; Inc(FPosition);
      Result.Left := Primary;
    end
    else if CharInSet(FText[FPosition], ['0'..'9', '.']) then
    begin
      Start := FPosition;
      while (FPosition <= Length(FText)) and CharInSet(FText[FPosition], ['0'..'9', '.']) do Inc(FPosition);
      Name := Copy(FText, Start, FPosition - Start);
      if not TryParseExactDecimalText(Name, TFormatSettings.Invariant, B, P, S) then
        Fault(veasInvalid, 'Invalid summary decimal literal');
      Result := NewNode(snLiteral); Result.Text := BcdToStr(B, TFormatSettings.Invariant);
    end
    else
    begin
      if Take('[') then
      begin
        Start := FPosition;
        while (FPosition <= Length(FText)) and (FText[FPosition] <> ']') do Inc(FPosition);
        Name := Copy(FText, Start, FPosition - Start);
        if not Take(']') then Fault(veasInvalid, 'Missing closing field bracket');
        if not FInsideAggregate then Fault(veasInvalid, 'Fields require an aggregate');
        Result := NewNode(snField); Result.Text := Name;
      end
      else
      begin
        Start := FPosition;
        while (FPosition <= Length(FText)) and
          CharInSet(FText[FPosition], ['A'..'Z', 'a'..'z', '_', '0'..'9']) do Inc(FPosition);
        Name := Copy(FText, Start, FPosition - Start);
        if Name = '' then Fault(veasInvalid, 'Invalid summary token');
        if Take('(') then
        begin
          if FInsideAggregate then Fault(veasInvalid, 'Nested aggregates are unsupported');
          Name := UpperCase(Name); CountOnly := Name = 'COUNT';
          if not (CountOnly or (Name = 'SUM') or (Name = 'AVG') or (Name = 'MIN') or (Name = 'MAX')) then
            Fault(veasInvalid, 'Unknown summary function');
          if FAggregates.Count >= 32 then Fault(veasInvalid, 'Too many summary aggregates');
          Result := NewNode(snAggregate); Result.Text := Name;
          FInsideAggregate := True;
          try
            if not (CountOnly and Take('*')) then Result.Left := Expression;
            if not Take(')') then Fault(veasInvalid, 'Missing aggregate parenthesis');
          finally FInsideAggregate := False end;
          FAggregates.Add(Result);
        end
        else
        begin
          if not FInsideAggregate then Fault(veasInvalid, 'Fields require an aggregate');
          Result := NewNode(snField); Result.Text := Name;
        end;
      end;
    end;
  except Result.Free; Result := nil; raise end;
  Dec(FDepth);
end;

procedure TVittixSummaryProgram.Bind(Node: TVittixSummaryNode; CountOnly: Boolean);
var F: TField;
begin
  if Node = nil then Exit;
  if Node.Kind = snField then
  begin
    F := FData.FindField(Node.Text);
    if F = nil then Fault(veasInvalid, 'Unknown summary field: ' + Node.Text);
    if F.FieldKind <> fkData then Fault(veasUnsupported, 'Summary requires stored fields');
    if CountOnly then
    begin
      if (F.ClassType.UnitName <> 'Data.DB') and not IsTrustedStoredNumericField(F) then
        Fault(veasUnsupported, 'Custom count fields require an adapter');
    end
    else if not ((IsTrustedStoredNumericField(F) and not
      (F.DataType in [ftFloat, ftSingle, ftExtended])) or (F.ClassType = TCurrencyField)) then
      Fault(veasUnsupported, 'Summary arithmetic requires native exact numeric fields');
    Node.Field := F;
  end;
  Bind(Node.Left, (Node.Kind = snAggregate) and (Node.Text = 'COUNT') and
    (Node.Left <> nil) and (Node.Left.Kind = snField));
  Bind(Node.Right);
end;

constructor TVittixSummaryProgram.Create(const Text: string; Data: TDataSet; OutputScale: Integer);
begin
  inherited Create; FText := Text; FData := Data; FPosition := 1;
  FAggregates := TList<TVittixSummaryNode>.Create; FStatus := veasValid;
  FScale := OutputScale; if FScale = -1 then FScale := 8;
  try
    if (Length(Text) > 4096) or (FScale < 0) or (FScale > 28) then
      Fault(veasInvalid, 'Invalid summary length/output scale');
    FRoot := Expression; Space;
    if FPosition <= Length(FText) then Fault(veasInvalid, 'Unexpected summary text');
    if FData = nil then Fault(veasInvalid, 'Summary source is missing');
    Bind(FRoot);
  except
    on E: ESummaryFault do begin FStatus := E.Status; FError := E.Message end;
  end;
end;

destructor TVittixSummaryProgram.Destroy;
begin FRoot.Free; FAggregates.Free; inherited end;

function TVittixSummaryProgram.ReadField(Node: TVittixSummaryNode; CountOnly: Boolean): TVittixSummaryDecimal;
var B: TBcd;
begin
  if (FData = nil) or not FData.Active or (FData.FindField(Node.Text) <> Node.Field) then
    Fault(veasInvalid, 'Summary source binding changed');
  if Node.Field.IsNull then Exit(NullDecimal);
  if CountOnly then Exit(Decimal('1'));
  case Node.Field.DataType of
    ftSmallint, ftInteger, ftWord, ftLongWord, ftAutoInc, ftShortint, ftByte, ftLargeint:
      Result := Decimal(IntToStr(Node.Field.AsLargeInt));
    ftCurrency: Result := Decimal(CurrToStr(Node.Field.AsCurrency, TFormatSettings.Invariant));
    ftBCD, ftFMTBcd:
      begin
        if not TryGetFieldBcd(Node.Field, B) then Fault(veasInvalid, 'Invalid native summary decimal');
        Result := Decimal(BcdToStr(B, TFormatSettings.Invariant));
      end;
  else Fault(veasUnsupported, 'Unsupported summary numeric source') end;
end;

function TVittixSummaryProgram.Evaluate(Node: TVittixSummaryNode): TVittixSummaryDecimal;
var A, B: TVittixSummaryDecimal;
begin
  case Node.Kind of
    snLiteral: Result := Decimal(Node.Text);
    snField: Result := ReadField(Node);
    snUnary:
      begin Result := Evaluate(Node.Left); if Node.Op = '-' then Result.Negative := not Result.Negative end;
    snBinary:
      begin A := Evaluate(Node.Left); B := Evaluate(Node.Right); Result := Arithmetic(A, B, Node.Op, FScale) end;
    snAggregate:
      if Node.Text = 'COUNT' then Result := Decimal(IntToStr(Node.Count))
      else if Node.Count = 0 then Result := NullDecimal
      else if Node.Text = 'AVG' then Result := Arithmetic(Node.Total, Decimal(IntToStr(Node.Count)), '/', FScale)
      else Result := Node.Total;
  else Result := NullDecimal end;
end;

procedure TVittixSummaryProgram.Observe;
var Node: TVittixSummaryNode; Value: TVittixSummaryDecimal; Comparison: Integer;
begin
  if FStatus <> veasValid then Exit;
  try
    for Node in FAggregates do
    begin
      if Node.Left = nil then Value := Decimal('1')
      else if (Node.Text = 'COUNT') and (Node.Left.Kind = snField) then Value := ReadField(Node.Left, True)
      else Value := Evaluate(Node.Left);
      if Value.IsNull then Continue;
      if Node.Count = High(Int64) then Fault(veasOverflow, 'Summary count overflow');
      Inc(Node.Count);
      if Node.Text = 'COUNT' then Continue;
      if Node.Count = 1 then Node.Total := Value
      else if (Node.Text = 'SUM') or (Node.Text = 'AVG') then
        Node.Total := Arithmetic(Node.Total, Value, '+', FScale)
      else
      begin
        Comparison := CompareVittixDecimalText(DecimalText(Value), DecimalText(Node.Total));
        if ((Node.Text = 'MIN') and (Comparison < 0)) or ((Node.Text = 'MAX') and (Comparison > 0)) then
          Node.Total := Value;
      end;
    end;
  except
    on E: ESummaryFault do begin FStatus := E.Status; FError := E.Message end;
    on E: Exception do begin FStatus := veasInvalid; FError := E.Message end;
  end;
end;

procedure TVittixSummaryProgram.Publish;
var Value: TVittixSummaryDecimal; B: TBcd; P, S: Integer;
begin
  FResult := Default(TVittixExactAggregateResult); FResult.Value := Null;
  FPublished := True; FResult.Status := FStatus;
  if FStatus <> veasValid then Exit;
  try
    Value := Evaluate(FRoot);
    if Value.IsNull then begin FResult.Status := veasEmpty; Exit end;
    Normalize(Value);
    if not TryParseExactDecimalText(DecimalText(Value), TFormatSettings.Invariant, B, P, S) then
      Fault(veasOverflow, 'Summary output exceeds decimal domain');
    FResult.Value := VarFMTBcdCreate(B); FResult.Kind := veakDecimal;
    FResult.Precision := P; FResult.Scale := S; FResult.Status := veasValid;
  except
    on E: ESummaryFault do begin FResult.Status := E.Status; FError := E.Message end;
    on E: Exception do begin FResult.Status := veasInvalid; FError := E.Message end;
  end;
end;

function TVittixSummaryProgram.ResultValue: TVittixExactAggregateResult;
begin
  Result := FResult;
  if not FPublished then
  begin Result := Default(TVittixExactAggregateResult); Result.Status := veasInvalid; Result.Value := Null end;
end;

end.
