unit Vittix.Tests.ChecklistFilter;

interface

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Data.DB,
  Datasnap.DBClient,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Filter.Popup,
  Vittix.DBGrid.Filter.Row;

type
  [TestFixture]
  TVittixChecklistFilterTests = class
  private
    FData: TClientDataSet;
    FColumns: TVittixDBGridColumns;
    FEngine: TVittixDBGridFilterEngine;
    procedure Apply(const FieldName, Text: string);
    function VisibleIds: string;
    procedure AddRow(Id: Integer; const Region: Variant; Amount: Double);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure ListTextRoundTripsAwkwardValues;
    [Test] procedure MalformedListTextStaysContains;
    [Test] procedure InListKeepsValuesAndBlank;
    [Test] procedure NotInListShowsValuesAddedLater;
    [Test] procedure ListMatchesDisplayTextAndCombinesWithOtherColumns;
    [Test] procedure IgnoringAFieldLiftsOnlyItsOwnCondition;
  end;

  [TestFixture]
  TVittixChecklistPopupTests = class
  private
    FData: TClientDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FPopup: TVittixDBGridFilterPopup;
    procedure Open(const FieldName: string);
    procedure Commit;
    function Listed: string;
    function RegionFilter: string;
    function VisibleRows: Integer;
    procedure SupplyValues(Sender: TObject; const FieldName: string;
      Values: TStrings; var Handled: Boolean);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure DefaultStyleKeepsOperatorView;
    [Test] procedure ListsValuesAndWritesUntickedOnes;
    [Test] procedure ClearThenTickWritesKeptValues;
    [Test] procedure SearchKeepsOnlyShownTickedValues;
    [Test] procedure EverythingTickedClearsTheFilter;
    [Test] procedure NothingTickedDisablesAccept;
    [Test] procedure FilteredColumnStillListsEveryValue;
    [Test] procedure CapMarksListIncomplete;
    [Test] procedure ApplicationCanSupplyValues;
    [Test] procedure SavedFilterSetBlocksTheList;
    [Test] procedure FilterRowSummarisesAndClearsLists;
    [Test] procedure ConditionViewShowsTheCurrentFilterAndFitsItsButtons;
  end;

implementation

uses
  System.Variants,
  System.Types,
  Winapi.Windows,
  Vittix.Tests.TestData;

procedure TVittixChecklistPopupTests.Setup;

  procedure Add(const Region: Variant; Amount: Integer);
  begin
    FData.Append;
    FData.FieldByName('Region').Value := Region;
    FData.FieldByName('Amount').AsInteger := Amount;
    FData.Post;
  end;

begin
  FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('Region', ftString, 30);
  FData.FieldDefs.Add('Amount', ftInteger);
  FData.CreateDataSet;
  Add('South', 1);
  Add('East', 2);
  Add('North', 3);
  Add(Null, 4);
  Add('East', 5);
  FGrid := CreateHeadlessGrid(FData, FForm);
  FGrid.FilterPopupStyle := vfpChecklist;
  FData.First;
end;

procedure TVittixChecklistPopupTests.TearDown;
begin
  FreeAndNil(FPopup);
  FreeAndNil(FForm);
  FreeAndNil(FData);
end;

procedure TVittixChecklistPopupTests.Open(const FieldName: string);
begin
  FreeAndNil(FPopup);
  FPopup := TVittixDBGridFilterPopup.CreatePopup(FGrid,
    FGrid.ColumnInfo.FindByFieldName(FieldName));
end;

// What the grid does when the popup is accepted.
procedure TVittixChecklistPopupTests.Commit;
var
  Info: TVittixDBGridColumnInfo;
begin
  FPopup.CommitCurrentValue;
  Info := FGrid.ColumnInfo.FindByFieldName('Region');
  FGrid.Controller.ApplyColumnFilterText('Region', Info.FilterText);
end;

function TVittixChecklistPopupTests.Listed: string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to FPopup.ListValueCount - 1 do
  begin
    Result := Result + FPopup.ListValueCaption(I);
    if not FPopup.ListValueChecked(I) then
      Result := Result + '-';
    Result := Result + ';';
  end;
end;

function TVittixChecklistPopupTests.RegionFilter: string;
begin
  Result := FGrid.ColumnInfo.FindByFieldName('Region').FilterText;
end;

function TVittixChecklistPopupTests.VisibleRows: Integer;
begin
  Result := CountVisibleRecords(FData);
end;

procedure TVittixChecklistPopupTests.SupplyValues(Sender: TObject;
  const FieldName: string; Values: TStrings; var Handled: Boolean);
begin
  Values.Add('West');
  Values.Add('');
  Handled := True;
end;

procedure TVittixChecklistPopupTests.DefaultStyleKeepsOperatorView;
begin
  FGrid.FilterPopupStyle := vfpOperator;
  Open('Region');
  Assert.IsFalse(FPopup.ListMode);
end;

procedure TVittixChecklistPopupTests.ListsValuesAndWritesUntickedOnes;
begin
  FData.Last;
  Open('Region');
  Assert.IsTrue(FPopup.ListMode);
  Assert.AreEqual('(Blank);East;North;South;', Listed);
  Assert.AreEqual(5, FData.RecNo, 'the scan keeps the current record');
  FPopup.SetListValueChecked(2, False);
  Commit;
  Assert.AreEqual('@notin:["North"]', RegionFilter);
  Assert.AreEqual(4, VisibleRows);
end;

procedure TVittixChecklistPopupTests.ClearThenTickWritesKeptValues;
begin
  Open('Region');
  FPopup.ToggleSelectAll;
  FPopup.SetListValueChecked(1, True);
  FPopup.SetListValueChecked(0, True);
  Commit;
  Assert.AreEqual('@in:["East",null]', RegionFilter);
  Assert.AreEqual(3, VisibleRows);
end;

procedure TVittixChecklistPopupTests.SearchKeepsOnlyShownTickedValues;
begin
  Open('Region');
  FPopup.SetListSearch('th');
  Assert.AreEqual('North;South;', Listed);
  FPopup.SetListValueChecked(1, False);
  FPopup.SetListSearch('');
  Assert.AreEqual('(Blank);East;North;South-;', Listed, 'ticks survive search');
  FPopup.SetListSearch('th');
  Commit;
  Assert.AreEqual('@in:["North"]', RegionFilter);
end;

procedure TVittixChecklistPopupTests.EverythingTickedClearsTheFilter;
begin
  FGrid.Controller.ApplyColumnFilterText('Region', '@in:["East"]');
  Open('Region');
  FPopup.ToggleSelectAll;
  Commit;
  Assert.AreEqual('', RegionFilter);
  Assert.AreEqual(5, VisibleRows);
end;

procedure TVittixChecklistPopupTests.NothingTickedDisablesAccept;
begin
  Open('Region');
  FPopup.ToggleSelectAll;
  Assert.IsFalse(FPopup.ValidateCurrentInput);
  Commit;
  Assert.AreEqual('', RegionFilter);
end;

procedure TVittixChecklistPopupTests.FilteredColumnStillListsEveryValue;
begin
  FGrid.Controller.ApplyColumnFilterText('Amount', '<5');
  FGrid.Controller.ApplyColumnFilterText('Region', '@in:["East"]');
  Assert.AreEqual(1, VisibleRows);
  Open('Region');
  Assert.AreEqual('(Blank)-;East;North-;South-;', Listed);
  Assert.AreEqual(1, VisibleRows, 'the column filter is back after the scan');
  Assert.IsTrue(FData.Filtered);
end;

procedure TVittixChecklistPopupTests.CapMarksListIncomplete;
begin
  FGrid.FilterListMaxValues := 2;
  Open('Region');
  Assert.IsTrue(FPopup.ListIncomplete);
  Assert.AreEqual(3, FPopup.ListValueCount, 'two values and blank');
end;

procedure TVittixChecklistPopupTests.ApplicationCanSupplyValues;
begin
  FGrid.OnGetFilterValues := SupplyValues;
  Open('Region');
  Assert.AreEqual('(Blank);West;', Listed);
  Assert.IsFalse(FPopup.ListIncomplete);
end;

procedure TVittixChecklistPopupTests.SavedFilterSetBlocksTheList;
begin
  FGrid.FilterSetsFileName := TPath.Combine(TPath.GetTempPath,
    TPath.GetRandomFileName);
  FGrid.Controller.ApplyColumnFilterText('Region', '@in:["East"]');
  FGrid.Controller.SaveCurrentFilterAs('Only east');
  try
    Assert.IsTrue(FGrid.Controller.ApplyFilterSet('Only east'));
    Open('Region');
    Assert.IsFalse(FPopup.ValidateCurrentInput);
  finally
    System.SysUtils.DeleteFile(FGrid.FilterSetsFileName);
  end;
end;

procedure TVittixChecklistFilterTests.AddRow(Id: Integer; const Region: Variant;
  Amount: Double);
begin
  FData.Append;
  FData.FieldByName('ID').AsInteger := Id;
  FData.FieldByName('Region').Value := Region;
  FData.FieldByName('Amount').AsFloat := Amount;
  FData.Post;
end;

procedure TVittixChecklistFilterTests.Setup;
var
  Field: TField;
begin
  FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('ID', ftInteger);
  FData.FieldDefs.Add('Region', ftString, 30);
  FData.FieldDefs.Add('Amount', ftFloat);
  FData.CreateDataSet;
  AddRow(1, 'East', 10);
  AddRow(2, 'north', 1000);
  AddRow(3, 'South', 10);
  AddRow(4, Null, 1000);
  AddRow(5, '', 10);
  FColumns := TVittixDBGridColumns.Create(nil);
  for Field in FData.Fields do
    FColumns.Add.FieldName := Field.FieldName;
  FEngine := TVittixDBGridFilterEngine.Create(FData, FColumns);
end;

procedure TVittixChecklistFilterTests.TearDown;
begin
  FEngine.Free;
  FColumns.Free;
  FData.Free;
end;

procedure TVittixChecklistFilterTests.Apply(const FieldName, Text: string);
begin
  FColumns.FindByFieldName(FieldName).FilterText := Text;
  FColumns.FindByFieldName(FieldName).HasFilter := Text <> '';
  FEngine.Active := True;
  FEngine.ApplyFilter;
end;

function TVittixChecklistFilterTests.VisibleIds: string;
begin
  Result := '';
  FData.First;
  while not FData.Eof do
  begin
    Result := Result + FData.FieldByName('ID').AsString;
    FData.Next;
  end;
end;

procedure TVittixChecklistFilterTests.ListTextRoundTripsAwkwardValues;
var
  Source, Values: TArray<string>;
  Blank: Boolean;
  Text, Payload: string;
  I, OperatorIndex: Integer;
begin
  Source := TArray<string>.Create('a|b', 'say "x"', 'back\slash', '>=5',
    'Z'#$00FC'rich', '[1,2]');
  Text := VittixFilterBuildListText(Source, True, False);
  Assert.IsTrue(VittixFilterIsListText(Text));
  Assert.IsTrue(VittixFilterTryParseOperatorText(Text, OperatorIndex, Payload));
  Assert.IsTrue(VittixFilterTryParseList(Payload, Values, Blank));
  Assert.IsTrue(Blank);
  Assert.AreEqual(Integer(Length(Source)), Integer(Length(Values)));
  for I := 0 to High(Source) do
    Assert.AreEqual(Source[I], Values[I]);
end;

procedure TVittixChecklistFilterTests.MalformedListTextStaysContains;
const
  Plain: array[0..4] of string =
    ('@in:abc', '@in:', '@in:[1]', '@notin:{"a":1}', '@in:["a"');
var
  Text, Value: string;
  OperatorIndex: Integer;
begin
  for Text in Plain do
  begin
    Assert.IsFalse(VittixFilterTryParseOperatorText(Text, OperatorIndex, Value), Text);
    Assert.AreEqual(Text, Value);
    Assert.IsFalse(VittixFilterIsListText(Text), Text);
  end;
end;

procedure TVittixChecklistFilterTests.InListKeepsValuesAndBlank;
begin
  Apply('Region', '@in:["EAST","North",null]');
  Assert.AreEqual('1245', VisibleIds);
  Apply('Region', '@in:["East"]');
  Assert.AreEqual('1', VisibleIds);
  Apply('Region', '@in:[]');
  Assert.AreEqual('', VisibleIds);
end;

procedure TVittixChecklistFilterTests.NotInListShowsValuesAddedLater;
begin
  Apply('Region', '@notin:["North",null]');
  Assert.AreEqual('13', VisibleIds);
  AddRow(6, 'West', 10);
  Assert.AreEqual('136', VisibleIds);
end;

procedure TVittixChecklistFilterTests.ListMatchesDisplayTextAndCombinesWithOtherColumns;
begin
  (FData.FieldByName('Amount') as TNumericField).DisplayFormat := '#,##0.00';
  Apply('Amount', VittixFilterBuildListText(
    TArray<string>.Create(FormatFloat('#,##0.00', 1000)), False, False));
  Assert.AreEqual('24', VisibleIds);
  Apply('Region', '@in:["north","East"]');
  Assert.AreEqual('2', VisibleIds);
end;

procedure TVittixChecklistFilterTests.IgnoringAFieldLiftsOnlyItsOwnCondition;
begin
  Apply('Region', '@in:["East","North"]');
  Apply('Amount', '>100');
  Assert.AreEqual('2', VisibleIds);
  Assert.IsTrue(FEngine.BeginIgnoreField('Region'));
  Assert.AreEqual('24', VisibleIds);
  FEngine.EndIgnoreField;
  Assert.AreEqual('2', VisibleIds);
  Assert.IsFalse(FEngine.BeginIgnoreField('ID'), 'no condition to lift');
end;

procedure TVittixChecklistPopupTests.FilterRowSummarisesAndClearsLists;
var
  Editor: TVittixColumnFilterEdit;
begin
  FGrid.FilterRowVisible := True;
  FGrid.Controller.ApplyColumnFilterText('Region', '@in:["East",null]');
  FGrid.RefreshFilterRow;
  Editor := FGrid.FilterRow.EditorForField('Region');
  Assert.AreEqual('2 selected', Editor.Text);
  Assert.IsTrue(Editor.ReadOnly);
  FGrid.FilterRow.ApplyField('Region');
  Assert.AreEqual('@in:["East",null]', RegionFilter, 'a summary is not applied');

  FGrid.Controller.ApplyColumnFilterText('Region', '@notin:["East"]');
  FGrid.RefreshFilterRow;
  Assert.AreEqual('1 excluded', Editor.Text);

  Editor.Text := '';
  FGrid.FilterRow.ApplyField('Region');
  Assert.AreEqual('', RegionFilter);
  Assert.IsFalse(Editor.ReadOnly);
end;

procedure TVittixChecklistPopupTests.ConditionViewShowsTheCurrentFilterAndFitsItsButtons;
var
  I, J, K: Integer;
  Panel: TWinControl;
  A, B: TControl;
  Overlap: TRect;
begin
  FGrid.Controller.ApplyColumnFilterText('Region', '^N');
  Open('Region');
  Assert.IsFalse(FPopup.ListMode);
  Panel := nil;
  for I := 0 to FPopup.ControlCount - 1 do
    if (FPopup.Controls[I] is TComboBox) and
       (TComboBox(FPopup.Controls[I]).Style = csDropDown) then
      Assert.AreEqual('N', TComboBox(FPopup.Controls[I]).Text)
    else if (FPopup.Controls[I] is TPanel) and
       (TPanel(FPopup.Controls[I]).Align = alBottom) then
      Panel := TPanel(FPopup.Controls[I]);
  Assert.IsNotNull(Panel);
  FPopup.HandleNeeded;
  Panel.HandleNeeded;
  Panel.Realign;
  for J := 0 to Panel.ControlCount - 1 do
    for K := J + 1 to Panel.ControlCount - 1 do
    begin
      A := Panel.Controls[J];
      B := Panel.Controls[K];
      if A.Visible and B.Visible then
        Assert.IsFalse(IntersectRect(Overlap, A.BoundsRect, B.BoundsRect),
          TButton(A).Caption + ' overlaps ' + TButton(B).Caption);
    end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixChecklistFilterTests);
  TDUnitX.RegisterTestFixture(TVittixChecklistPopupTests);

end.
