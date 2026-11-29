unit Vittix.Tests.Header;

interface

uses
  System.SysUtils,
  System.Types,
  Winapi.Messages,
  Winapi.Windows,
  Datasnap.DBClient,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.DBGrids,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo;

type
  /// <summary>Phase 5: header decoration options and the auto-fit actions.
  /// The actual overlay painting needs a visible window and is verified in
  /// the IDE (see the phase notes).</summary>
  [TestFixture]
  TVittixHeaderTests = class
  private
    FDataSet: TClientDataSet;
    FOwnerForm: TForm;
    FGrid: TVittixDBGrid;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure HeaderOptionsDefaultTrue;
    [Test]
    procedure AutoFitColumnExpandsNarrowColumn;
    [Test]
    procedure AutoFitAllColumnsResizesVisibleColumns;
    [Test]
    procedure TogglingHeaderOptionsDoesNotRaise;
    [Test]
    procedure ColumnInfoSetterCopiesEntries;
    [Test]
    procedure ColumnAtGridColMapsAbsoluteColumns;
    [Test]
    procedure HoverClearsOnMouseLeave;
    [Test]
    procedure AutoFitColumnMeasuresInCellFonts;
  end;

implementation

uses
  Vittix.Tests.TestData;

type
  // Reaches the protected TCustomGrid.LeftCol to simulate a scrolled grid
  TGridLeftColAccess = class(TDBGrid);

procedure TVittixHeaderTests.Setup;
begin
  FDataSet := CreateSampleDataSet;
  FGrid := CreateHeadlessGrid(FDataSet, FOwnerForm);
end;

procedure TVittixHeaderTests.TearDown;
begin
  FOwnerForm.Free;
  FDataSet.Free;
end;

procedure TVittixHeaderTests.HeaderOptionsDefaultTrue;
begin
  Assert.IsTrue(FGrid.ShowSortArrows);
  Assert.IsTrue(FGrid.ShowFilterIndicators);
  Assert.IsTrue(FGrid.HeaderMenu);
end;

procedure TVittixHeaderTests.AutoFitColumnExpandsNarrowColumn;
var
  Column: TColumn;
begin
  Column := FGrid.Columns[1]; // Name
  Column.Width := 20;
  FGrid.AutoFitColumn(Column);
  Assert.IsTrue(Column.Width > 20,
    'auto-fit grows a column narrower than its content');
  Assert.IsTrue(Column.Width >= 24, 'a minimum width is enforced');
end;

procedure TVittixHeaderTests.AutoFitAllColumnsResizesVisibleColumns;
var
  I, Before, After: Integer;
begin
  Before := 0;
  for I := 0 to FGrid.Columns.Count - 1 do
  begin
    FGrid.Columns[I].Width := 20;
    Inc(Before, FGrid.Columns[I].Width);
  end;

  FGrid.AutoFitAllColumns;

  After := 0;
  for I := 0 to FGrid.Columns.Count - 1 do
    if FGrid.Columns[I].Visible then
      Inc(After, FGrid.Columns[I].Width);
  Assert.IsTrue(After > Before, 'auto-fit all widens the visible columns');
end;

procedure TVittixHeaderTests.TogglingHeaderOptionsDoesNotRaise;
begin
  Assert.WillNotRaise(
    procedure
    begin
      FGrid.ShowSortArrows := False;
      FGrid.ShowFilterIndicators := False;
      FGrid.HeaderMenu := False;
      FGrid.Invalidate;
      FGrid.ShowSortArrows := True;
      FGrid.ShowFilterIndicators := True;
      FGrid.HeaderMenu := True;
      FGrid.Invalidate;
    end);
end;

procedure TVittixHeaderTests.ColumnInfoSetterCopiesEntries;
var
  Source: TVittixDBGridColumns;
  Item: TVittixDBGridColumnInfo;
begin
  Source := TVittixDBGridColumns.Create(nil);
  try
    Item := Source.Add;
    Item.FieldName := 'Name';
    Item.DisplayFormat := '0.0';
    Item.Pinned := True;
    Item := Source.Add;
    Item.FieldName := 'Amount';

    FGrid.ColumnInfo := Source;
    Assert.AreEqual<Integer>(2, FGrid.ColumnInfo.Count,
      'entries were copied into the grid-owned collection');
    Assert.AreEqual('Name', FGrid.ColumnInfo[0].FieldName);
    Assert.AreEqual('0.0', FGrid.ColumnInfo[0].DisplayFormat);
    Assert.IsTrue(FGrid.ColumnInfo[0].Pinned);
  finally
    Source.Free;
  end;

  // The grid still owns a valid collection after the source is freed.
  Assert.AreEqual<Integer>(2, FGrid.ColumnInfo.Count);
end;

procedure TVittixHeaderTests.ColumnAtGridColMapsAbsoluteColumns;
begin
  // Default fixture options show the indicator column: absolute grid
  // column 0 is the indicator, column 1 is the first data column.
  Assert.IsTrue(dgIndicator in FGrid.Options, 'fixture has an indicator');
  Assert.IsNull(FGrid.ColumnAtGridCol(0), 'the indicator column is no column');
  Assert.AreSame(TObject(FGrid.Columns[0]), FGrid.ColumnAtGridCol(1),
    'first data column');
  Assert.AreSame(TObject(FGrid.Columns[1]), FGrid.ColumnAtGridCol(2),
    'second data column');
  Assert.AreSame(TObject(FGrid.Columns[FGrid.Columns.Count - 1]),
    FGrid.ColumnAtGridCol(FGrid.Columns.Count), 'last data column');
  Assert.IsNull(FGrid.ColumnAtGridCol(FGrid.Columns.Count + 1),
    'beyond the last column');

  // Without the indicator the data columns start at absolute index 0.
  FGrid.Options := FGrid.Options - [dgIndicator];
  try
    Assert.AreSame(TObject(FGrid.Columns[0]), FGrid.ColumnAtGridCol(0),
      'no indicator: the first data column is grid column 0');
  finally
    FGrid.Options := FGrid.Options + [dgIndicator];
  end;

  // Scrolled: DrawCell and MouseCoord keep supplying absolute indices
  // (LeftCol >= FixedCols), so the mapping must not add LeftCol again.
  TGridLeftColAccess(FGrid).LeftCol := FGrid.GetIndicatorOffset + 1;
  Assert.AreEqual(FGrid.GetIndicatorOffset + 1, FGrid.GetLeftCol,
    'the fixture scrolled by one column');
  Assert.AreSame(TObject(FGrid.Columns[1]), FGrid.ColumnAtGridCol(FGrid.GetLeftCol),
    'the first visible column after one scroll step');
end;

procedure TVittixHeaderTests.HoverClearsOnMouseLeave;
var
  HeaderRect: TRect;
begin
  Assert.IsTrue(dgTitles in FGrid.Options, 'fixture shows titles');
  HeaderRect := FGrid.GetCellRect(1, 0);

  // Move over the first data column's title (WM_MOUSEMOVE routes through
  // the VCL to the protected MouseMove), then leave the grid: the hover
  // state must reset instead of sticking to the last column.
  FGrid.Perform(WM_MOUSEMOVE, 0,
    MakeLParam(HeaderRect.Left + 2, HeaderRect.Top + 2));
  Assert.AreEqual(0, FGrid.HoverColumn, 'hovering the first data column');

  FGrid.Perform(CM_MOUSELEAVE, 0, 0);
  Assert.AreEqual(-1, FGrid.HoverColumn,
    'the hover clears when the cursor leaves the grid');

  // Hovering the data area below the title row also reports no column.
  FGrid.Perform(WM_MOUSEMOVE, 0,
    MakeLParam(HeaderRect.Left + 2, HeaderRect.Bottom + 20));
  Assert.AreEqual(-1, FGrid.HoverColumn, 'no hover outside the title row');
end;

procedure TVittixHeaderTests.AutoFitColumnMeasuresInCellFonts;
var
  Column: TColumn;
  NarrowWidth, WideWidth: Integer;
begin
  // The caption is measured in the title font and the data in the column
  // font - not in whatever font the grid canvas happens to carry.
  Column := FGrid.Columns[1]; // Name
  Column.Width := 20;

  Column.Title.Font.Size := 8;
  Column.Font.Size := 8;
  FGrid.AutoFitColumn(Column);
  NarrowWidth := Column.Width;

  Column.Width := 20;
  Column.Title.Font.Size := 20;
  Column.Font.Size := 20;
  FGrid.AutoFitColumn(Column);
  WideWidth := Column.Width;

  Assert.IsTrue(WideWidth > NarrowWidth,
    'bigger cell fonts produce a wider auto-fit: ' +
    IntToStr(NarrowWidth) + ' vs ' + IntToStr(WideWidth));
end;

end.
