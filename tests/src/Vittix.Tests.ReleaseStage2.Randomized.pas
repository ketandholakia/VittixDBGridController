unit Vittix.Tests.ReleaseStage2.Randomized;

interface

uses DUnitX.TestFramework;

type
  [TestFixture]
  TVittixStage2RandomizedTests = class
  public
    [TestCase('op1 fdFalse exactFalse', 'False,False,1')]
    [TestCase('op1 fdFalse exactTrue', 'False,True,1')]
    [TestCase('op1 fdTrue exactFalse', 'True,False,1')]
    [TestCase('op1 fdTrue exactTrue', 'True,True,1')]
    [TestCase('op2 fdFalse exactFalse', 'False,False,2')]
    [TestCase('op2 fdFalse exactTrue', 'False,True,2')]
    [TestCase('op2 fdTrue exactFalse', 'True,False,2')]
    [TestCase('op2 fdTrue exactTrue', 'True,True,2')]
    [TestCase('op3 fdFalse exactFalse', 'False,False,3')]
    [TestCase('op3 fdFalse exactTrue', 'False,True,3')]
    [TestCase('op3 fdTrue exactFalse', 'True,False,3')]
    [TestCase('op3 fdTrue exactTrue', 'True,True,3')]
    [TestCase('op4 fdFalse exactFalse', 'False,False,4')]
    [TestCase('op4 fdFalse exactTrue', 'False,True,4')]
    [TestCase('op4 fdTrue exactFalse', 'True,False,4')]
    [TestCase('op4 fdTrue exactTrue', 'True,True,4')]
    [TestCase('op5 fdFalse exactFalse', 'False,False,5')]
    [TestCase('op5 fdFalse exactTrue', 'False,True,5')]
    [TestCase('op5 fdTrue exactFalse', 'True,False,5')]
    [TestCase('op5 fdTrue exactTrue', 'True,True,5')]
    procedure FixedSeedCommittedSequence(FireDAC, Exact: Boolean; Operation: Integer);
  end;

implementation

uses System.SysUtils, System.Variants, Data.DB, Data.FmtBcd,
  Datasnap.DBClient, FireDAC.Comp.Client, Vcl.Forms,
  Vittix.DBGrid, Vittix.DBGrid.Controller, Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Aggregation.Engine, Vittix.DBGrid.Exact.Aggregation,
  Vittix.Tests.TestData;

procedure TVittixStage2RandomizedTests.FixedSeedCommittedSequence(FireDAC, Exact: Boolean; Operation: Integer);
var
  Data: TDataSet; Form: TForm; Grid: TVittixDBGrid;
  Infos: array[1..5] of TVittixDBGridColumnInfo;
  State: UInt64; Step, I, Choice, Position: Integer;
  Sum, Count, Nulls, Minimum, Maximum, V, Wanted, Scaled, Remainder: Int64;
  Bookmark: TBookmark; A: Variant; ResultValue: TVittixExactAggregateResult;
  Text, Digits: string; Negative: Boolean;
  function Next: Cardinal;
  begin
    // Explicit modulo gives the same sequence with overflow checking enabled.
    State := (State * 1664525 + 1013904223) mod 4294967296;
    Result := Cardinal(State);
  end;
begin
  Form := nil;
  if FireDAC then Data := TFDMemTable.Create(nil)
  else Data := TClientDataSet.Create(nil);
  try
    Data.FieldDefs.Add('N', ftLargeint);
    if FireDAC then TFDMemTable(Data).CreateDataSet
    else TClientDataSet(Data).CreateDataSet;
    Data.AppendRecord([10]); Data.AppendRecord([-3]); Data.AppendRecord([Null]);
    Grid := CreateHeadlessGrid(Data, Form);
    Infos[Operation] := Grid.ColumnInfo.FindByFieldName('N');
    Infos[Operation].AggregationType := TVittixAggregationType(Operation);
    if Exact then Grid.Controller.AggregationNumericMode := vanExact;
    Grid.Controller.ExactAvgOutputScale := 8;
    Grid.IncrementalAggregation := True;
    Grid.Controller.AggregationEngine.Recalculate;
    if Operation in [1,2,3] then Assert.IsTrue(Grid.Controller.AggregationEngine.HasIncrementalCache);
    State := $5EED2045;
    for Step := 1 to 240 do
    begin
      Choice := Next mod 7;
      Position := Next mod Cardinal(Data.RecordCount);
      Data.First; Data.MoveBy(Position);
      V := Int64(Next mod 2001) - 1000;
      case Choice of
        0, 1: begin Data.Append; Data.Fields[0].AsLargeInt := V; Data.Post end;
        2: begin Data.Edit; Data.Fields[0].AsLargeInt := V; Data.Post end;
        3: begin Data.Edit; Data.Fields[0].Clear; Data.Post end;
        4: if Data.RecordCount > 1 then Data.Delete;
        5: begin Data.Edit; Data.Fields[0].AsLargeInt := V; Data.Cancel end;
        6: begin Data.Append; Data.Fields[0].AsLargeInt := V; Data.Cancel end;
      end;
      Grid.Controller.Refresh;
      // Independent bounded integer full scan: no aggregation engine/helper.
      Sum := 0; Count := 0; Nulls := 0; Minimum := High(Int64); Maximum := Low(Int64);
      Bookmark := Data.GetBookmark;
      Data.DisableControls;
      try
        Data.First;
        while not Data.Eof do
        begin
          if Data.Fields[0].IsNull then Inc(Nulls)
          else begin
            V := Data.Fields[0].AsLargeInt; Inc(Sum, V); Inc(Count);
            if V < Minimum then Minimum := V;
            if V > Maximum then Maximum := V;
          end;
          Data.Next;
        end;
        if Data.BookmarkValid(Bookmark) then Data.GotoBookmark(Bookmark);
      finally Data.FreeBookmark(Bookmark); Data.EnableControls end;
      for I := Operation to Operation do
      begin
        if Exact then begin
          ResultValue := Grid.Controller.GetExactAggregation(Infos[I]);
          Assert.AreEqual(Count, ResultValue.NonNullCount);
          Assert.AreEqual(Nulls, ResultValue.NullCount);
          A := ResultValue.Value;
        end else A := Grid.Controller.AggregationEngine.GetAggregation(Infos[I]);
        if Count = 0 then begin Assert.IsTrue(VarIsNull(A)); Continue end;
        case I of
          1: Wanted := Count;
          2: Wanted := Sum;
          3: Wanted := 0;
          4: Wanted := Minimum;
          5: Wanted := Maximum;
        end;
        if I <> 3 then Assert.AreEqual(Wanted, Int64(A), 'step ' + IntToStr(Step))
        else if not Exact then Assert.AreEqual(Sum / Count, Double(A), 1E-10)
        else begin
          // Independent rational half-even rounding to eight places.
          Wanted := (Abs(Sum) * 100000000) div Count;
          Remainder := (Abs(Sum) * 100000000) mod Count;
          if (Remainder * 2 > Count) or
            ((Remainder * 2 = Count) and Odd(Wanted)) then Inc(Wanted);
          if Sum < 0 then Wanted := -Wanted;
          Text := BcdToStr(VarToBcd(A), TFormatSettings.Invariant);
          Negative := Text.StartsWith('-'); Text := Text.TrimLeft(['-', '+']);
          Position := Pos('.', Text);
          if Position = 0 then Text := Text + '.';
          Position := Pos('.', Text);
          Digits := Copy(Text, Position + 1, MaxInt);
          Assert.IsTrue(Length(Digits) <= 8);
          while Length(Digits) < 8 do Digits := Digits + '0';
          Scaled := StrToInt64(Copy(Text, 1, Position - 1) + Digits);
          if Negative then Scaled := -Scaled;
          Assert.AreEqual(Wanted, Scaled, 'exact rational average at step ' + IntToStr(Step));
        end;
      end;
    end;
  finally Form.Free; Data.Free end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixStage2RandomizedTests);
end.
