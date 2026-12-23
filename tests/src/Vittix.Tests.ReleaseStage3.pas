unit Vittix.Tests.ReleaseStage3;

interface
uses DUnitX.TestFramework;
type
  [TestFixture]
  TVittixReleaseStage3FormattingTests = class
  public
    [TestCase('CDS invariant','False,False')]
    [TestCase('CDS comma decimal','False,True')]
    [TestCase('FD invariant','True,False')]
    [TestCase('FD comma decimal','True,True')]
    procedure DisplayExportsPreserveApprovedNativeMasks(FireDAC,CommaDecimal: Boolean);
    [TestCase('CDS Currency','False,False')]
    [TestCase('CDS decimal','False,True')]
    [TestCase('FD Currency','True,False')]
    [TestCase('FD decimal','True,True')]
    procedure NullNativeDisplayKeepsNullSemantics(FireDAC,DecimalField: Boolean);
    [TestCase('CDS Currency','False,False')]
    [TestCase('CDS decimal','False,True')]
    [TestCase('FD Currency','True,False')]
    [TestCase('FD decimal','True,True')]
    procedure ScientificZeroUsesExactZeroWithoutAccessViolation(FireDAC,DecimalField: Boolean);
    [TestCase('CDS getter','False')]
    [TestCase('FD getter','True')]
    procedure TypedCurrencyDisplayCoversFullScaledInt64Domain(FireDAC: Boolean);
  end;

implementation
uses System.SysUtils, System.Classes, System.Variants, Data.DB, Data.FmtBcd,
  Datasnap.DBClient, FireDAC.Comp.Client, Vcl.Forms,
  Vittix.DBGrid, Vittix.DBGrid.Export.Engine, Vittix.DBGrid.Exact.Aggregation,
  Vittix.Tests.TestData;

type
  // A display-only test adapter supplies typed Currency units without upstream
  // floating storage. It does not assert exact arithmetic admission for custom fields.
  TTypedCurrencyDisplayField = class(TCurrencyField)
  protected function GetAsCurrency: Currency; override;
  public NativeValue: Currency;
  end;

function TTypedCurrencyDisplayField.GetAsCurrency: Currency;
begin Result := NativeValue end;

procedure TVittixReleaseStage3FormattingTests.TypedCurrencyDisplayCoversFullScaledInt64Domain(FireDAC: Boolean);
const Masks: array[0..5] of string = ('#,##0.00','0.0000','0.00;[neg]0.00;zero',
  '0.00000000','0.##','0.00E+00');
var Data: TDataSet; Form: TForm; Grid: TVittixDBGrid; Exporter: TVittixDBGridExporter;
  Field: TTypedCurrencyDisplayField; State: UInt64; Units: Int64; I: Integer;
  Mask,Expected: string;
begin
  Data := nil; Form := nil; Exporter := nil;
  try
    if FireDAC then Data := TFDMemTable.Create(nil) else Data := TClientDataSet.Create(nil);
    Data.FieldDefs.Add('N',ftCurrency); Field := TTypedCurrencyDisplayField.Create(Data);
    Field.FieldName := 'N'; Field.DataSet := Data;
    if FireDAC then TFDMemTable(Data).CreateDataSet else TClientDataSet(Data).CreateDataSet;
    Data.Append; Field.AsCurrency := 1; Data.Post;
    Grid := CreateHeadlessGrid(Data,Form); Exporter := TVittixDBGridExporter.Create(Grid);
    Exporter.Options.IncludeHeaders := False; State := $5EED2045;
    for I := 0 to 1000 do begin
      if I=0 then Units := Low(Int64)
      else if I=1 then Units := High(Int64)
      else if I=2 then Units := 0
      else begin
        State := (State*1664525+1013904223) mod 4294967296;
        Units := Int64(State)*2147483647;
        State := (State*1664525+1013904223) mod 4294967296;
        Inc(Units,Int64(State)); if Odd(State) then Units := -Units;
      end;
      Move(Units,Field.NativeValue,SizeOf(Units));
      for Mask in Masks do begin
        Expected := FormatVittixNumericValue(Mask,Field.NativeValue);
        Exporter.Options.CurrencyFormat := Mask;
        Assert.IsTrue(Exporter.ExportToString(vefHTML).Contains('<td>'+Expected+'</td>'),
          'Native scaled units '+IntToStr(Units)+' mask '+Mask);
      end;
    end;
  finally Exporter.Free; Form.Free; Data.Free end;
end;

procedure TVittixReleaseStage3FormattingTests.DisplayExportsPreserveApprovedNativeMasks(FireDAC,CommaDecimal: Boolean);
const Masks: array[0..6] of string = ('#,##0.00','0.0000','0.00;[neg]0.00;zero',
  '0.00000000','0.##','"literal" 0.00','0');
  Money: array[0..10] of string = ('0','0.0050','0.0150','1.0050','-1.0050',
    '2.6750','-2.6750','1234567890.1234','-1234567890.1234','0.0001','-0.0001');
var Data: TDataSet; Form: TForm; Grid: TVittixDBGrid; Exporter: TVittixDBGridExporter;
  Saved: TFormatSettings; I,J: Integer; Literal,Mask,Expected,Actual: string; Value: Currency;
  Lines: TStringList; B: TBcd;
begin
  Saved := FormatSettings; Data := nil; Form := nil; Exporter := nil;
  try
    if CommaDecimal then begin FormatSettings.DecimalSeparator := ','; FormatSettings.ThousandSeparator := '.' end
    else begin FormatSettings.DecimalSeparator := '.'; FormatSettings.ThousandSeparator := ',' end;
    if FireDAC then Data := TFDMemTable.Create(nil) else Data := TClientDataSet.Create(nil);
    Data.FieldDefs.Add('N',ftCurrency);
    if FireDAC then TFDMemTable(Data).CreateDataSet else TClientDataSet(Data).CreateDataSet;
    Data.Append; Data.Fields[0].AsCurrency := 0; Data.Post;
    Grid := CreateHeadlessGrid(Data,Form); Exporter := TVittixDBGridExporter.Create(Grid);
    Exporter.Options.IncludeHeaders := False; Exporter.Options.ExportLocaleFormat := True;
    Lines := TStringList.Create;
    try
      for Literal in Money do begin
        Value := StrToCurr(Literal,TFormatSettings.Invariant); Data.Edit; Data.Fields[0].AsCurrency := Value; Data.Post;
        Assert.AreEqual(Value,Data.Fields[0].AsCurrency,'Stored four-place source value');
        for Mask in Masks do begin
          // Approved formatter is independent of the new exporter conversion.
          Expected := FormatVittixNumericValue(Mask,Value);
          Exporter.Options.CurrencyFormat := Mask;
          Actual := Exporter.ExportToString(vefHTML);
          Assert.IsTrue(Actual.Contains('<td>'+Expected+'</td>'),Literal+' mask '+Mask+': '+Actual);
        end;
      end;
    finally Lines.Free end;
    Exporter.Free; Exporter := nil; Form.Free; Form := nil; Data.Free; Data := nil;
    if FireDAC then Data := TFDMemTable.Create(nil) else Data := TClientDataSet.Create(nil);
    with Data.FieldDefs.AddFieldDef do begin Name := 'N'; DataType := ftFMTBcd; Precision := 32; Size := 8 end;
    if FireDAC then TFDMemTable(Data).CreateDataSet else TClientDataSet(Data).CreateDataSet;
    Data.Append; Data.Post;
    Grid := CreateHeadlessGrid(Data,Form); Exporter := TVittixDBGridExporter.Create(Grid);
    Exporter.Options.IncludeHeaders := False;
    for Literal in ['1234567890.12345678','-1234567890.12345678','0.00000001','-0.00000001','0'] do begin
      B := StrToBcd(Literal,TFormatSettings.Invariant); Data.Edit; TFMTBCDField(Data.Fields[0]).AsBCD := B; Data.Post;
      Assert.AreEqual(0,Integer(BcdCompare(B,TFMTBCDField(Data.Fields[0]).AsBCD)),'Stored exact decimal');
      for Mask in Masks do begin
        Expected := FormatVittixNumericValue(Mask,VarFMTBcdCreate(TFMTBCDField(Data.Fields[0]).AsBCD));
        Exporter.Options.FloatFormat := Mask; Actual := Exporter.ExportToString(vefHTML);
        Assert.IsTrue(Actual.Contains('<td>'+Expected+'</td>'),Literal+' mask '+Mask+': '+Actual);
      end;
    end;
  finally Exporter.Free; Form.Free; Data.Free; FormatSettings := Saved end;
end;

procedure TVittixReleaseStage3FormattingTests.ScientificZeroUsesExactZeroWithoutAccessViolation(FireDAC,DecimalField: Boolean);
var Data: TDataSet; Form: TForm; Grid: TVittixDBGrid; Exporter: TVittixDBGridExporter;
  Saved: TFormatSettings; Actual: string;
begin
  Data := nil; Form := nil; Exporter := nil; Saved := FormatSettings;
  try
    FormatSettings.DecimalSeparator := '.'; FormatSettings.ThousandSeparator := ',';
    if FireDAC then Data := TFDMemTable.Create(nil) else Data := TClientDataSet.Create(nil);
    with Data.FieldDefs.AddFieldDef do begin Name := 'N';
      if DecimalField then begin DataType := ftFMTBcd; Precision := 24; Size := 8 end else DataType := ftCurrency;
    end;
    if FireDAC then TFDMemTable(Data).CreateDataSet else TClientDataSet(Data).CreateDataSet;
    Data.Append;
    if DecimalField then TFMTBCDField(Data.Fields[0]).AsBCD := StrToBcd('0',TFormatSettings.Invariant)
    else Data.Fields[0].AsCurrency := 0;
    Data.Post; Grid := CreateHeadlessGrid(Data,Form); Exporter := TVittixDBGridExporter.Create(Grid);
    Exporter.Options.FloatFormat := '0.00E+00'; Exporter.Options.CurrencyFormat := '0.00E+00';
    Actual := Exporter.ExportToString(vefHTML);
    // Actual v2.2.0 source was independently rebuilt on both targets. The
    // installed Win64 RTL renders literal zero with exponent -01, Win32 +00.
    {$IFDEF WIN64}
    Assert.IsTrue(Actual.Contains('<td>0.00E-01</td>'),'Actual v2.2.0 Win64 zero mask contract');
    {$ELSE}
    Assert.IsTrue(Actual.Contains('<td>0.00E+00</td>'),'Actual v2.2.0 Win32 zero mask contract');
    {$ENDIF}
    Exporter.Options.FloatFormat := '0.00E+00;[neg]0.00E+00;"ZERO"';
    Exporter.Options.CurrencyFormat := Exporter.Options.FloatFormat;
    Assert.IsTrue(Exporter.ExportToString(vefHTML).Contains('<td>ZERO</td>'),'Literal zero section retained');
    Assert.IsFalse(Data.ControlsDisabled); Assert.AreEqual(dsBrowse,Data.State);
  finally Exporter.Free; Form.Free; Data.Free; FormatSettings := Saved end;
end;

procedure TVittixReleaseStage3FormattingTests.NullNativeDisplayKeepsNullSemantics(FireDAC,DecimalField: Boolean);
var Data: TDataSet; Form: TForm; Grid: TVittixDBGrid; Exporter: TVittixDBGridExporter;
begin
  Data := nil; Form := nil; Exporter := nil;
  try
    if FireDAC then Data := TFDMemTable.Create(nil) else Data := TClientDataSet.Create(nil);
    with Data.FieldDefs.AddFieldDef do begin Name := 'N';
      if DecimalField then begin DataType := ftFMTBcd; Precision := 24; Size := 8 end
      else DataType := ftCurrency;
    end;
    if FireDAC then TFDMemTable(Data).CreateDataSet else TClientDataSet(Data).CreateDataSet;
    Data.Append;
    Data.Fields[0].Clear;
    Data.Post; Grid := CreateHeadlessGrid(Data,Form); Exporter := TVittixDBGridExporter.Create(Grid);
    Exporter.Options.CurrencyFormat := ''; Exporter.Options.FloatFormat := '';
    Assert.IsTrue(Exporter.ExportToString(vefHTML).Contains('<td></td>'));
    Assert.IsFalse(Data.ControlsDisabled); Assert.AreEqual(dsBrowse,Data.State);
    Exporter.ExportToString(vefCSV); Assert.IsTrue(Data.Fields[0].IsNull,'Raw export preserves null');
  finally Exporter.Free; Form.Free; Data.Free end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixReleaseStage3FormattingTests);
end.
