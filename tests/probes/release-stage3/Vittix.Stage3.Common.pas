unit Vittix.Stage3.Common;

interface

uses System.SysUtils, System.Classes, System.JSON, System.Diagnostics, Data.DB,
  Vcl.Forms, Vittix.DBGrid;

type
  TResources = record
    PrivateBytes, WorkingSet, PeakWorkingSet, PeakPagefileUsage, HeapAllocated: UInt64;
    Handles, Gdi, User: Cardinal;
    function JSON: TJSONObject;
    class function Capture(IncludeHeap: Boolean=True): TResources; static;
  end;

function BuildNative(FireDAC: Boolean; Rows: Integer): TDataSet;
function MakeGrid(Data: TDataSet; out Form: TForm): TVittixDBGrid;
procedure Require(Condition: Boolean; const MessageText: string);
function AmountAt(ID: Integer): Int64;
function ExpectedAmount(Rows: Integer): Int64;
function ExpectedCount(Rows: Integer): Int64;
procedure WriteJSONLine(Writer: TStreamWriter; Value: TJSONObject);
function PlatformName: string;

implementation

uses Winapi.Windows, Winapi.PsAPI, System.Variants, Data.FmtBcd,
  Datasnap.DBClient, FireDAC.Comp.Client, FireDAC.Comp.DataSet,
  Vittix.DBGrid.Provider.FireDAC;

function PlatformName: string;
begin {$IFDEF WIN64} Result := 'Win64' {$ELSE} Result := 'Win32' {$ENDIF} end;

procedure Require(Condition: Boolean; const MessageText: string);
begin if not Condition then raise EInvalidOp.Create(MessageText) end;

class function TResources.Capture(IncludeHeap: Boolean): TResources;
var Info: PROCESS_MEMORY_COUNTERS_EX; HandleCount: DWORD;
begin
  Result := Default(TResources); FillChar(Info,SizeOf(Info),0); Info.cb := SizeOf(Info);
  if GetProcessMemoryInfo(GetCurrentProcess,@Info,SizeOf(Info)) then begin
    Result.PrivateBytes := Info.PrivateUsage; Result.WorkingSet := Info.WorkingSetSize;
    Result.PeakWorkingSet := Info.PeakWorkingSetSize; Result.PeakPagefileUsage := Info.PeakPagefileUsage;
  end;
  HandleCount := 0; GetProcessHandleCount(GetCurrentProcess,HandleCount); Result.Handles := HandleCount;
  Result.Gdi := GetGuiResources(GetCurrentProcess,0); Result.User := GetGuiResources(GetCurrentProcess,1);
  if IncludeHeap then Result.HeapAllocated := GetHeapStatus.TotalAllocated;
end;

function TResources.JSON: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('privateBytes',TJSONNumber.Create(PrivateBytes));
  Result.AddPair('workingSet',TJSONNumber.Create(WorkingSet));
  Result.AddPair('peakWorkingSet',TJSONNumber.Create(PeakWorkingSet));
  Result.AddPair('peakPagefileUsage',TJSONNumber.Create(PeakPagefileUsage));
  Result.AddPair('heapAllocated',TJSONNumber.Create(HeapAllocated));
  Result.AddPair('handles',TJSONNumber.Create(Handles));
  Result.AddPair('gdi',TJSONNumber.Create(Gdi)); Result.AddPair('user',TJSONNumber.Create(User));
end;

function AmountAt(ID: Integer): Int64;
begin Result := Int64(ID)-500000 end;

function ExpectedAmount(Rows: Integer): Int64;
var M: Int64;
begin
  M := Rows div 11;
  Result := Int64(Rows)*(Rows+1) div 2-Int64(500000)*Rows-
    (11*M*(M+1) div 2-500000*M);
end;

function ExpectedCount(Rows: Integer): Int64;
begin Result := Rows-Rows div 11 end;

function BuildNative(FireDAC: Boolean; Rows: Integer): TDataSet;
var I: Integer; B: TBcd; Money: Currency; Units: Int64;
begin
  if FireDAC then Result := TFDMemTable.Create(nil) else Result := TClientDataSet.Create(nil);
  try
    Result.FieldDefs.Add('ID',ftInteger); Result.FieldDefs.Add('Amount',ftLargeint);
    Result.FieldDefs.Add('Category',ftString,12); Result.FieldDefs.Add('Rate',ftCurrency);
    with Result.FieldDefs.AddFieldDef do begin Name := 'Qty'; DataType := ftFMTBcd; Precision := 24; Size := 8 end;
    Result.FieldDefs.Add('Notes',ftWideString,60);
    if FireDAC then TFDMemTable(Result).CreateDataSet else TClientDataSet(Result).CreateDataSet;
    // Fixture rows are initial data, not user edits. Logging them would leave a log with one
    // entry per row, which makes every later Edit/Post on a large source cost O(rows) and
    // takes minutes to merge at 1M rows. Logging is restored below for the measured edits.
    if not FireDAC then TClientDataSet(Result).LogChanges := False;
    Result.DisableControls;
    try
      for I := 1 to Rows do begin
        Result.Append; Result.Fields[0].AsInteger := I;
        if I mod 11 <> 0 then Result.Fields[1].AsLargeInt := AmountAt(I);
        Result.Fields[2].AsString := 'Group'+IntToStr(I mod 10);
        Units := Int64(I)*10000+125; Move(Units,Money,SizeOf(Money)); Result.Fields[3].AsCurrency := Money;
        if I mod 7 <> 0 then begin
          if Odd(I) then B := StrToBcd('1234567890.12345678',TFormatSettings.Invariant)
          else B := StrToBcd('-1234567890.12345678',TFormatSettings.Invariant);
          TFMTBCDField(Result.Fields[4]).AsBCD := B;
        end;
        Result.Fields[5].AsWideString := 'Unicode '+WideChar($0928)+WideChar($092E)+' <&> '+IntToStr(I);
        Result.Post;
      end;
      Result.First;
    finally Result.EnableControls end;
    if not FireDAC then TClientDataSet(Result).LogChanges := True;
  except Result.Free; raise end;
end;

function MakeGrid(Data: TDataSet; out Form: TForm): TVittixDBGrid;
var Source: TDataSource;
begin
  Form := TForm.CreateNew(nil); Form.Width := 1000; Form.Height := 650;
  Source := TDataSource.Create(Form); Source.DataSet := Data;
  Result := TVittixDBGrid.Create(Form); Result.Parent := Form; Result.SetBounds(0,0,960,580);
  Result.DataSource := Source; Result.FooterVisible := False;
  Form.HandleNeeded; Result.HandleNeeded;
end;

procedure WriteJSONLine(Writer: TStreamWriter; Value: TJSONObject);
begin try Writer.WriteLine(Value.ToJSON); Writer.Flush finally Value.Free end end;

end.
