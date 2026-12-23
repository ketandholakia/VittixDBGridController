unit Vittix.Tests.CellTooltips;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Types,
  Data.DB,
  Datasnap.DBClient,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.Grids,
  Vcl.DBGrids,
  Winapi.Messages,
  Winapi.Windows,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo;

type
  [TestFixture]
  TVittixCellTooltipTests = class
  private
    FData: TClientDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    function Column(const FieldName: string): Integer;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure OffByDefaultAndTurnsHintsOn;
    [Test] procedure OnlyTextThatDoesNotFitHasATooltip;
    [Test] procedure MemoPlaceholderShowsTheMemoText;
    [Test] procedure WrappedCellNeedsATooltipOnlyWhenItDoesNotFit;
    [Test] procedure HintMessageCarriesTheCellText;
    [Test] procedure ReadingATooltipKeepsTheCurrentRecord;
  end;

implementation

uses
  Vittix.Tests.TestData;

const
  LongName = 'A name far too long to fit inside a narrow column of this grid';

procedure TVittixCellTooltipTests.Setup;
begin
  FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('Name', ftString, 100);
  FData.FieldDefs.Add('Notes', ftWideMemo);
  FData.CreateDataSet;
  FData.AppendRecord(['Ann', 'short note']);
  FData.AppendRecord([LongName, '']);
  FData.First;
  FGrid := CreateHeadlessGrid(FData, FForm);
  FGrid.HandleNeeded;
  FGrid.Columns[0].Width := 90;
  FGrid.Columns[1].Width := 90;
end;

procedure TVittixCellTooltipTests.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FData);
end;

// Grid column as MouseCoord numbers it, after the indicator column.
function TVittixCellTooltipTests.Column(const FieldName: string): Integer;
var
  I: Integer;
begin
  for I := 0 to FGrid.Columns.Count - 1 do
    if SameText(FGrid.Columns[I].FieldName, FieldName) then
      Exit(I + Ord(dgIndicator in FGrid.Options));
  raise Exception.Create('No column ' + FieldName);
end;

procedure TVittixCellTooltipTests.OffByDefaultAndTurnsHintsOn;
begin
  Assert.IsFalse(FGrid.CellTooltips);
  FGrid.ShowHint := False;
  FGrid.CellTooltips := True;
  Assert.IsTrue(FGrid.ShowHint);
end;

procedure TVittixCellTooltipTests.OnlyTextThatDoesNotFitHasATooltip;
begin
  Assert.AreEqual('', FGrid.CellTooltipText(Column('Name'), 1));
  Assert.AreEqual(LongName, FGrid.CellTooltipText(Column('Name'), 2));
  Assert.AreEqual('', FGrid.CellTooltipText(Column('Name'), 0), 'title row');
  Assert.AreEqual('', FGrid.CellTooltipText(Column('Name'), 9), 'no record');
end;

procedure TVittixCellTooltipTests.MemoPlaceholderShowsTheMemoText;
begin
  Assert.AreEqual('short note', FGrid.CellTooltipText(Column('Notes'), 1));
  Assert.AreEqual('', FGrid.CellTooltipText(Column('Notes'), 2), 'empty memo');
end;

procedure TVittixCellTooltipTests.WrappedCellNeedsATooltipOnlyWhenItDoesNotFit;
begin
  FGrid.ColumnInfo.FindByFieldName('Name').WordWrap := True;
  Assert.AreEqual(LongName, FGrid.CellTooltipText(Column('Name'), 2));
  FGrid.Width := 800;
  FGrid.Columns[0].Width := 600; // now one visible line
  Assert.AreEqual('', FGrid.CellTooltipText(Column('Name'), 2));
end;

procedure TVittixCellTooltipTests.HintMessageCarriesTheCellText;
var
  Info: THintInfo;
  Cell: TRect;
begin
  FGrid.CellTooltips := True;
  Cell := FGrid.GetCellRect(Column('Name'), 2);
  Info := Default(THintInfo);
  Info.HintControl := FGrid;
  Info.CursorPos := Cell.CenterPoint;
  Assert.AreEqual(0, Integer(FGrid.Perform(CM_HINTSHOW, 0, LPARAM(@Info))));
  Assert.AreEqual(LongName, Info.HintStr);
  Assert.IsTrue(Info.CursorRect = Cell, 'the hint ends with the cell');
end;

procedure TVittixCellTooltipTests.ReadingATooltipKeepsTheCurrentRecord;
begin
  FGrid.CellTooltipText(Column('Name'), 2);
  Assert.AreEqual(1, FData.RecNo);
  Assert.AreEqual(0, FGrid.DataSource.DataSet.FieldByName('Name').Index);
  Assert.AreEqual('Ann', FData.Fields[0].AsString);
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixCellTooltipTests);

end.
