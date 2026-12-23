unit Vittix.Benchmarks.Fixtures;

{

  Grid/dataset wiring shared by the scenarios.

  Two fixture flavours, never mixed in a result row:
  - headless: grid + datasource + columns, no window (logic-only timings);
  - visible: the same graph on a real, shown TForm (rendering timings).
  Every result row records which flavour produced it.

}

interface

uses
  System.SysUtils,
  System.Classes,
  Data.DB,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.DBGrids,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo;

type
  TBenchGridFixture = class
  private
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FDataSource: TDataSource;
  public
    constructor Create(ADataSet: TDataSet; AVisible: Boolean;
      const ATitle: string; AWidth: Integer = 1200; AHeight: Integer = 760);
    destructor Destroy; override;
    /// <summary>Creates one ColumnInfo entry per dataset field (visibility
    /// matching the dataset) and the matching grid columns.</summary>
    procedure BuildColumns;
    /// <summary>Autofits every column once (measurement helper).</summary>
    procedure AutofitAll;
    procedure Show;
    procedure Pump(AMilliseconds: Integer = 0);

    property Grid: TVittixDBGrid read FGrid;
    property Form: TForm read FForm;
    property DataSource: TDataSource read FDataSource;
  end;

implementation

uses
  Winapi.Windows,
  Vittix.Benchmarks.Runner;

constructor TBenchGridFixture.Create(ADataSet: TDataSet; AVisible: Boolean;
  const ATitle: string; AWidth, AHeight: Integer);
begin
  inherited Create;

  FForm := TForm.CreateNew(nil);
  FForm.Caption := ATitle;
  FForm.Position := poDesigned;
  FForm.Left := 10;
  FForm.Top := 10;
  FForm.Width := AWidth;
  FForm.Height := AHeight;
  FForm.BorderStyle := bsSizeable;

  FDataSource := TDataSource.Create(FForm);
  FDataSource.DataSet := ADataSet;

  FGrid := TVittixDBGrid.Create(FForm);
  FGrid.Parent := FForm;
  FGrid.Align := alClient;
  FGrid.DataSource := FDataSource;
  FGrid.Options := FGrid.Options + [dgTitles, dgIndicator, dgColumnResize,
    dgColLines, dgRowLines, dgTabs, dgRowSelect, dgAlwaysShowSelection,
    dgMultiSelect];
  FGrid.FooterVisible := True;
  FGrid.AlternatingRowColors := True;

  if AVisible then
  begin
    FForm.Show;
    FForm.BringToFront;
  end;
end;

destructor TBenchGridFixture.Destroy;
begin
  // Unhook the grid before the dataset disappears (normal teardown order).
  if Assigned(FGrid) and Assigned(FGrid.Controller) then
    FGrid.Controller.Active := False;
  FForm.Free;
  inherited;
end;

procedure TBenchGridFixture.BuildColumns;
var
  I: Integer;
  Info: TVittixDBGridColumnInfo;
  Col: TColumn;
begin
  FGrid.Columns.BeginUpdate;
  try
    FGrid.Columns.Clear;
    for I := 0 to FDataSource.DataSet.FieldCount - 1 do
    begin
      Info := FGrid.ColumnInfo.Add;
      Info.FieldName := FDataSource.DataSet.Fields[I].FieldName;

      Col := FGrid.Columns.Add;
      Col.FieldName := Info.FieldName;
      Col.Title.Caption := Info.FieldName;
      Col.Width := 90;
    end;
    // Hide the widest text columns so a 40-column dataset still paints a
    // realistic ~12-column viewport.
    for I := 8 to FGrid.Columns.Count - 1 do
      FGrid.Columns[I].Visible := (I mod 4) = 0;
  finally
    FGrid.Columns.EndUpdate;
  end;
end;

procedure TBenchGridFixture.AutofitAll;
begin
  FGrid.AutoFitAllColumns;
end;

procedure TBenchGridFixture.Show;
begin
  FForm.Show;
  Application.ProcessMessages;
end;

procedure TBenchGridFixture.Pump(AMilliseconds: Integer);
begin
  TBenchRunner.PumpMessages(AMilliseconds);
end;

end.
