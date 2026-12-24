unit Vittix.Tests.Paste;

interface

uses
  System.SysUtils,
  Data.DB,
  Datasnap.DBClient,
  Vcl.Forms,
  Vcl.DBGrids,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Paste;

type
  [TestFixture]
  TVittixPasteTests = class
  private
    FData: TClientDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FFormats: TFormatSettings;
    FFailPostAt: Integer;
    procedure SelectCell(ARow: Integer; const AField: string);
    function CellText(ARow: Integer; const AField: string): string;
    function Snapshot: string;
    function Refused(const AText: string): string;
    procedure RejectNegative(Sender: TObject; Column: TColumn; Field: TField;
      var NewValue: Variant; var Accept: Boolean; var ErrorMessage: string);
    procedure FailPost(DataSet: TDataSet);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure ParsesSpreadsheetText;
    [Test]
    [TestCase('Plain', '1234.5|1234.5', '|')]
    [TestCase('Thousands', '1,234.50|1234.5', '|')]
    [TestCase('Indian groups', '12,34,567.25|1234567.25', '|')]
    [TestCase('Symbol', '$1,000|1000', '|')]
    [TestCase('Accounting', '($12.30)|-12.3', '|')]
    [TestCase('Minus before symbol', '-$5|-5', '|')]
    [TestCase('Comma as decimal', '1,5|', '|')]
    [TestCase('Short last group', '1,23|', '|')]
    [TestCase('Percent', '12%|', '|')]
    [TestCase('Rounded scientific', '1.2E+05|', '|')]
    [TestCase('Too precise', '0.12345|', '|')]
    procedure ReadsMoneyStrictly(const AText, AExpected: string);
    [Test] procedure CommaDecimalLocale;
    [Test] procedure PastesABlockFromTheCurrentCell;
    [Test] procedure BlankCellsClearTheField;
    [Test] procedure SkipsHiddenColumns;
    [Test] procedure OneBadCellLeavesEveryRowUnchanged;
    [Test] procedure ValidationEventSeesEveryCell;
    [Test] procedure BlockThatDoesNotFitIsRefused;
    [Test] procedure ReadOnlyColumnIsRefused;
    [Test] procedure PickListStoresTheValue;
    [Test] procedure LastRowTakesAPaste;
    [Test] procedure PastingASortedColumnHitsTheRightRows;
    [Test] procedure SaveErrorReportsHowFarItGot;
    [Test] procedure PendingEditIsRefused;
    [Test] procedure ExactDecimalsSurvive;
    [Test] procedure FooterTotalFollowsThePaste;
    [Test] procedure ShortcutNeedsAllowPaste;
    [Test] procedure ShortcutPastesTheClipboard;
  end;

implementation

uses
  Winapi.Windows,
  System.Variants,
  System.Classes,
  Data.FmtBcd,
  Vittix.DBGrid.Clipboard,
  Vittix.Tests.TestData;

procedure TVittixPasteTests.Setup;
begin
  FFormats := FormatSettings;
  FormatSettings := TFormatSettings.Create('en-US');
  FFailPostAt := 0;
  FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('Name', ftString, 12);
  FData.FieldDefs.Add('Qty', ftInteger);
  FData.FieldDefs.Add('Price', ftCurrency);
  FData.FieldDefs.Add('Due', ftDate);
  FData.FieldDefs.Add('Paid', ftBoolean);
  with FData.FieldDefs.AddFieldDef do
  begin
    Name := 'Rate';
    DataType := ftFMTBcd;
    Precision := 30;
    Size := 10;
  end;
  FData.CreateDataSet;
  FData.AppendRecord(['Ann', 1, 10]);
  FData.AppendRecord(['Bob', 2, 20]);
  FData.AppendRecord(['Cid', 3, 30]);
  FGrid := CreateHeadlessGrid(FData, FForm);
  FData.First;
end;

procedure TVittixPasteTests.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FData);
  FormatSettings := FFormats;
end;

procedure TVittixPasteTests.SelectCell(ARow: Integer; const AField: string);
begin
  FData.RecNo := ARow;
  FGrid.SelectedField := FData.FieldByName(AField);
end;

function TVittixPasteTests.CellText(ARow: Integer; const AField: string): string;
begin
  FData.RecNo := ARow;
  Result := FData.FieldByName(AField).AsString;
end;

function TVittixPasteTests.Snapshot: string;
var
  I, J: Integer;
begin
  Result := '';
  for I := 1 to FData.RecordCount do
  begin
    FData.RecNo := I;
    for J := 0 to FData.FieldCount - 1 do
      Result := Result + FData.Fields[J].AsString + '|';
  end;
end;

// Pastes, expects a refusal with nothing changed, and returns the message.
function TVittixPasteTests.Refused(const AText: string): string;
var
  Row: Integer;
  Before: string;
begin
  Result := '';
  Row := FData.RecNo;
  Before := Snapshot;
  FData.RecNo := Row;
  try
    FGrid.PasteText(AText);
  except
    on E: EVittixPasteError do
      Result := E.Message;
  end;
  Assert.AreNotEqual('', Result, 'the paste was accepted');
  Assert.AreEqual(Row, FData.RecNo, 'current row');
  Assert.IsTrue(FData.State = dsBrowse, 'no edit left open');
  Assert.IsFalse(FData.ControlsDisabled, 'controls enabled again');
  Assert.AreEqual(Before, Snapshot, 'nothing was written');
end;

procedure TVittixPasteTests.ParsesSpreadsheetText;
var
  Cells: TArray<TArray<string>>;
begin
  Cells := TVittixGridPaste.Parse(
    'a'#9'"x'#13#10'y ""z"""'#9#13#10'5" pipe'#9'"odd" one'#13#10#13#10'last');
  Assert.AreEqual(4, Integer(Length(Cells)));
  Assert.AreEqual(3, Integer(Length(Cells[0])));
  Assert.AreEqual('x'#13#10'y "z"', Cells[0][1]);
  Assert.AreEqual('', Cells[0][2]);
  Assert.AreEqual('5" pipe', Cells[1][0]);
  Assert.AreEqual('"odd" one', Cells[1][1], 'not a quoted cell');
  Assert.AreEqual('', Cells[2][0]);
  Assert.AreEqual('last', Cells[3][0]);
  Assert.AreEqual(2, Integer(Length(TVittixGridPaste.Parse('a'#9)[0])));
  Assert.AreEqual(1, Integer(Length(TVittixGridPaste.Parse('a'#13#10))));
  Assert.AreEqual(0, Integer(Length(TVittixGridPaste.Parse(''))));
end;

procedure TVittixPasteTests.ReadsMoneyStrictly(const AText, AExpected: string);
var
  Value: Variant;
  Message: string;
begin
  Assert.AreEqual(AExpected <> '', TVittixGridPaste.Convert(
    FData.FieldByName('Price'), -1, AText, Value, Message), Message);
  if AExpected <> '' then
    Assert.AreEqual(StrToCurr(AExpected, TFormatSettings.Invariant),
      Currency(Value))
  else
    Assert.AreNotEqual('', Message);
end;

procedure TVittixPasteTests.CommaDecimalLocale;
var
  Value: Variant;
  Message: string;
begin
  FormatSettings.DecimalSeparator := ',';
  FormatSettings.ThousandSeparator := '.';
  Assert.IsTrue(TVittixGridPaste.Convert(FData.FieldByName('Price'), -1,
    '1.234,50', Value, Message));
  Assert.AreEqual(Currency(1234.5), Currency(Value));
  Assert.IsFalse(TVittixGridPaste.Convert(FData.FieldByName('Price'), -1,
    '1234.50', Value, Message));
end;

procedure TVittixPasteTests.PastesABlockFromTheCurrentCell;
begin
  SelectCell(2, 'Qty');
  Assert.AreEqual(2, FGrid.PasteText(
    '1,500'#9'$2,000.75'#9'2026-03-04'#9'Yes'#13#10'7'#9'1'#9'3/5/2026'#9'no'#13#10));
  Assert.AreEqual(2, FData.RecNo, 'the current row stays');
  Assert.AreEqual('1500', CellText(2, 'Qty'));
  Assert.AreEqual('2000.75', CellText(2, 'Price'));
  Assert.AreEqual(EncodeDate(2026, 3, 4), FData.FieldByName('Due').AsDateTime, 0.0);
  Assert.IsTrue(FData.FieldByName('Paid').AsBoolean);
  Assert.AreEqual('7', CellText(3, 'Qty'));
  Assert.AreEqual(EncodeDate(2026, 3, 5), FData.FieldByName('Due').AsDateTime, 0.0);
  Assert.IsFalse(FData.FieldByName('Paid').AsBoolean);
  Assert.AreEqual('1', CellText(1, 'Qty'));
  Assert.AreEqual('Bob', CellText(2, 'Name'));
end;

procedure TVittixPasteTests.BlankCellsClearTheField;
begin
  SelectCell(1, 'Name');
  FGrid.PasteText('Zed'#9);
  Assert.AreEqual('Zed', CellText(1, 'Name'));
  Assert.IsTrue(FData.FieldByName('Qty').IsNull);

  FGrid.ColumnInfo.FindByFieldName('Name').Required := True;
  SelectCell(1, 'Name');
  Assert.Contains(Refused(#9'4'), 'required');
end;

procedure TVittixPasteTests.SkipsHiddenColumns;
begin
  FGrid.Columns[1].Visible := False;
  SelectCell(1, 'Name');
  FGrid.PasteText('Zed'#9'99');
  Assert.AreEqual('1', CellText(1, 'Qty'));
  Assert.AreEqual('99', CellText(1, 'Price'));
end;

procedure TVittixPasteTests.OneBadCellLeavesEveryRowUnchanged;
var
  Message: string;
begin
  SelectCell(1, 'Name');
  Message := Refused('New'#9'5'#13#10'Newer'#9'five'#13#10'A name too long'#9'2.5');
  Assert.Contains(Message, 'Row 2, Qty');
  Assert.Contains(Message, 'Row 3, Name');
  Assert.Contains(Message, 'Row 3, Qty');
  Assert.Contains(Refused('ok'#9'99999999999'), 'range');
end;

procedure TVittixPasteTests.RejectNegative(Sender: TObject; Column: TColumn;
  Field: TField; var NewValue: Variant; var Accept: Boolean;
  var ErrorMessage: string);
begin
  if (Field.FieldName = 'Qty') and (NewValue < 0) then
  begin
    Accept := False;
    ErrorMessage := 'no returns';
  end
  else if Field.FieldName = 'Name' then
    NewValue := UpperCase(NewValue);
end;

procedure TVittixPasteTests.ValidationEventSeesEveryCell;
begin
  FGrid.OnValidateCell := RejectNegative;
  SelectCell(1, 'Name');
  Assert.Contains(Refused('x'#9'1'#13#10'y'#9'-1'), 'no returns');
  SelectCell(1, 'Name');
  FGrid.PasteText('x'#9'1');
  Assert.AreEqual('X', CellText(1, 'Name'), 'the event can change the value');

  FGrid.ColumnInfo.FindByFieldName('Rate').HasMax := True;
  FGrid.ColumnInfo.FindByFieldName('Rate').MaxValue := 5;
  SelectCell(1, 'Rate');
  Refused('5.1');
end;

procedure TVittixPasteTests.BlockThatDoesNotFitIsRefused;
begin
  SelectCell(2, 'Name');
  Assert.Contains(Refused('a'#13#10'b'#13#10'c'), '3 rows, but only 2');
  SelectCell(1, 'Paid');
  Assert.Contains(Refused('Yes'#9'1'#9'2'), '3 columns, but only 2');
end;

procedure TVittixPasteTests.ReadOnlyColumnIsRefused;
begin
  FGrid.Columns[1].ReadOnly := True;
  SelectCell(1, 'Name');
  Assert.Contains(Refused('x'#9'1'), 'Qty');
  FGrid.ReadOnly := True;
  SelectCell(1, 'Name');
  Assert.Contains(Refused('x'), 'read-only');
end;

procedure TVittixPasteTests.PickListStoresTheValue;
var
  Info: TVittixDBGridColumnInfo;
begin
  Info := FGrid.ColumnInfo.FindByFieldName('Qty');
  Info.EditorKind := vePickList;
  Info.PickItems := '10=Open'#13#10'20=Closed';
  SelectCell(1, 'Qty');
  FGrid.PasteText('closed'#13#10'10');
  Assert.AreEqual('20', CellText(1, 'Qty'));
  Assert.AreEqual('10', CellText(2, 'Qty'));
  SelectCell(1, 'Qty');
  Refused('30');
end;

procedure TVittixPasteTests.LastRowTakesAPaste;
begin
  SelectCell(1, 'Name');
  FData.Last;
  FData.Next;
  Assert.IsTrue(FData.Eof);
  Assert.AreEqual(1, FGrid.PasteText('End'));
  Assert.AreEqual('End', CellText(3, 'Name'));
end;

procedure TVittixPasteTests.PastingASortedColumnHitsTheRightRows;
begin
  FData.IndexFieldNames := 'Name';
  FData.First;
  FGrid.SelectedField := FData.FieldByName('Name');
  FGrid.PasteText('Zed'#13#10'Yan'#13#10'Xia');
  FData.First;
  Assert.AreEqual('Xia', FData.FieldByName('Name').AsString);
  Assert.AreEqual(3, FData.FieldByName('Qty').AsInteger, 'was Cid');
  FData.Last;
  Assert.AreEqual(1, FData.FieldByName('Qty').AsInteger, 'was Ann');
end;

procedure TVittixPasteTests.FailPost(DataSet: TDataSet);
begin
  if DataSet.RecNo = FFailPostAt then
    raise Exception.Create('locked');
end;

procedure TVittixPasteTests.SaveErrorReportsHowFarItGot;
var
  Message: string;
begin
  FData.BeforePost := FailPost;
  FFailPostAt := 2;
  SelectCell(1, 'Name');
  Message := '';
  try
    FGrid.PasteText('a'#13#10'b'#13#10'c');
  except
    on E: EVittixPasteError do
      Message := E.Message;
  end;
  Assert.Contains(Message, 'Row 2 could not be saved: locked');
  Assert.Contains(Message, 'before it: 1');
  Assert.IsTrue(FData.State = dsBrowse);
  Assert.AreEqual('a', CellText(1, 'Name'));
  Assert.AreEqual('Bob', CellText(2, 'Name'));
  Assert.AreEqual('Cid', CellText(3, 'Name'));
end;

procedure TVittixPasteTests.PendingEditIsRefused;
begin
  SelectCell(1, 'Name');
  FData.Edit;
  Assert.WillRaise(
    procedure
    begin
      FGrid.PasteText('x');
    end, EVittixPasteError);
  Assert.IsTrue(FData.State = dsEdit, 'the edit is left alone');
  FData.Cancel;
end;

procedure TVittixPasteTests.ExactDecimalsSurvive;
begin
  SelectCell(1, 'Rate');
  FGrid.PasteText('12,345,678,901,234,567.0123456789');
  FData.RecNo := 1;
  Assert.AreEqual('12345678901234567.0123456789',
    BcdToStr(FData.FieldByName('Rate').AsBCD, TFormatSettings.Invariant));
  SelectCell(1, 'Rate');
  Assert.Contains(Refused('0.12345678901'), '10 decimal');
end;

procedure TVittixPasteTests.FooterTotalFollowsThePaste;
var
  Info: TVittixDBGridColumnInfo;
  Scans: Int64;
begin
  Info := FGrid.ColumnInfo.FindByFieldName('Qty');
  Info.AggregationType := vatSum;
  FGrid.Controller.AggregationEngine.Recalculate;
  Assert.AreEqual(6.0,
    Double(FGrid.Controller.AggregationEngine.GetAggregation(Info)), 0.001);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  SelectCell(1, 'Qty');
  FGrid.PasteText('100'#13#10'200'#13#10'300');
  FGrid.Controller.Refresh;
  Assert.AreEqual(600.0,
    Double(FGrid.Controller.AggregationEngine.GetAggregation(Info)), 0.001);
  Assert.IsTrue(FGrid.Controller.AggregationEngine.FullScanCount - Scans <= 2,
    'the total is not recalculated for every row');
end;

procedure TVittixPasteTests.ShortcutNeedsAllowPaste;
var
  Key: Word;
begin
  Assert.IsFalse(FGrid.AllowPaste);
  Key := Ord('V');
  Assert.IsFalse(FGrid.Controller.DoKeyDown(Key, [ssCtrl]));
  Assert.AreEqual(Ord('V'), Integer(Key));

  FGrid.AllowPaste := True;
  Assert.IsFalse(FGrid.Controller.DoKeyDown(Key, [ssCtrl, ssAlt]), 'AltGr+V');
  Assert.IsFalse(FGrid.Controller.DoKeyDown(Key, []));
  FData.Edit;
  Assert.IsFalse(FGrid.Controller.DoKeyDown(Key, [ssCtrl]), 'editing');
  FData.Cancel;
end;

procedure TVittixPasteTests.ShortcutPastesTheClipboard;
var
  Key: Word;
  Saved: string;
begin
  FGrid.AllowPaste := True;
  Saved := VittixGetClipboardText;
  try
    VittixSetClipboardText('Key'#9'41'#13#10);
    SelectCell(1, 'Name');
    Key := Ord('V');
    Assert.IsTrue(FGrid.Controller.DoKeyDown(Key, [ssCtrl]));
    Assert.AreEqual(0, Integer(Key));
    Assert.AreEqual('Key', CellText(1, 'Name'));
    Assert.AreEqual('41', CellText(1, 'Qty'));

    SelectCell(2, 'Name');
    Key := VK_INSERT;
    Assert.IsTrue(FGrid.Controller.DoKeyDown(Key, [ssShift]));
    Assert.AreEqual('Key', CellText(2, 'Name'));
  finally
    if Saved <> '' then
      VittixSetClipboardText(Saved);
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixPasteTests);

end.
