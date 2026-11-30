unit Vittix.Benchmarks.Scenarios.Render;

{

  Grid rendering and scrolling benchmarks (section 2I).

  These run against a REAL visible VCL window on the main thread; every
  result row records "mode": visible-window in its notes, and headless
  logic timings are never mixed into these numbers.

  What is measured: the wall time of a scripted interaction batch (scroll,
  resize, autofit, repaint) plus the diagnostics that attribute it - grid
  paint executions, data-cell draws, footer layout syncs and invalidation
  requests. PaintElapsed accumulates the time spent inside the grid's Paint
  override for the whole batch.

  DPI: the session DPI is recorded; other DPI scales need a separate
  session and are marked NOT MEASURED (see the baseline document).

}

interface

uses
  System.SysUtils,
  System.Classes,
  Vittix.Benchmarks.Options,
  Vittix.Benchmarks.Report,
  Vittix.Benchmarks.Env;

procedure RunRendering(AOptions: TBenchOptions; AReport: TBenchReport;
  var AEnv: TBenchEnvInfo);

implementation
uses
  Winapi.Windows,
  Winapi.Messages,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.DBGrids,
  Vcl.Themes,
  System.Math,
  Data.DB,
  Vittix.DBGrid,
  Vittix.DBGrid.Styles,
  Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Dataset,
  Vittix.Benchmarks.Fixtures,
  Vittix.Benchmarks.Stats,
  Vittix.Benchmarks.Runner;

type
  TRenderFixture = class
  public
    GridFixture: TBenchGridFixture;
    DataSet: TDataSet;
    GenerationMicros: Int64;
    constructor Create(AOptions: TBenchOptions);
    destructor Destroy; override;
  end;

constructor TRenderFixture.Create(AOptions: TBenchOptions);
var
  Spec: TBenchDatasetSpec;
begin
  inherited Create;
  Spec.Rows := AOptions.Rows;
  Spec.Cols := AOptions.Cols;
  Spec.Seed := AOptions.Seed;
  DataSet := TBenchDataset.BuildClientDataSet(Spec, GenerationMicros);
  GridFixture := TBenchGridFixture.Create(DataSet, True, 'Vittix benchmark grid');
  GridFixture.BuildColumns;
  GridFixture.Grid.FooterVisible := True;
  GridFixture.Show;
  GridFixture.Pump(50);
end;

destructor TRenderFixture.Destroy;
begin
  GridFixture.Free;
  DataSet.Free;
  inherited;
end;


procedure RunRendering(AOptions: TBenchOptions; AReport: TBenchReport;
  var AEnv: TBenchEnvInfo);
var
  Fixture: TRenderFixture;
  R: TBenchResult;

  procedure AddCase(const ACaseId, AParams, ANotes: string;
    const AAction: TProc; AIterations: Integer);
  var
    Stats: TBenchStats;
  begin
    Application.ProcessMessages;
    TVittixDBGridDiagnostics.Reset;
    Stats := TBenchRunner.Measure(AOptions.Warmup,
      Max(AIterations, 1), AAction);
    R := Default(TBenchResult);
    R.Scenario := 'render';
    R.CaseId := ACaseId;
    R.Params := AParams;
    R.DatasetKind := AOptions.DatasetKindName;
    R.DatasetSize := AOptions.DatasetSizeName;
    R.Rows := AOptions.Rows;
    R.Cols := AOptions.Cols;
    R.Iterations := Max(AIterations, 1);
    R.Warmup := AOptions.Warmup;
    R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
    R.Stats := Stats;
    R.Counters := TBenchRunner.Counters([vdcGridPaintCalls,
      vdcCellDrawCalls, vdcFooterLayoutSyncCalls,
      vdcGridInvalidationRequests]) +
      ';PaintElapsedUs=' + IntToStr(
        TVittixDBGridDiagnostics.TimerMicros(vdtPaintElapsed));
    R.Correctness := 'OK';
    R.Notes := 'visible-window mode; ' + ANotes;
    AReport.Add(R);
  end;

  procedure ForcePaint;
  begin
    Fixture.GridFixture.Grid.Invalidate;
    Fixture.GridFixture.Grid.Update;
    Application.ProcessMessages;
  end;

begin
  Fixture := TRenderFixture.Create(AOptions);
  try
    // Record the session DPI/style for the environment block.
    AEnv.Dpi := Vittix.DBGrid.Styles.CurrentPPI(Fixture.GridFixture.Grid);
    AEnv.MonitorCount := Screen.MonitorCount;
    if TStyleManager.IsCustomStyleActive then
      AEnv.VclStyle := TStyleManager.ActiveStyle.Name
    else
      AEnv.VclStyle := '';

    // Initial display: one forced full repaint of the first page.
    begin
      Fixture.DataSet.First;
      Application.ProcessMessages;
      TVittixDBGridDiagnostics.Reset;
      R := Default(TBenchResult);
      R.Scenario := 'render';
      R.CaseId := 'render_initial_display';
      R.Params := 'first page, forced WM_PAINT';
      R.DatasetKind := AOptions.DatasetKindName;
      R.DatasetSize := AOptions.DatasetSizeName;
      R.Rows := AOptions.Rows;
      R.Cols := AOptions.Cols;
      R.Iterations := 1;
      R.Warmup := 0;
      R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
      R.Stats := TBenchRunner.Measure(0, 1,
        procedure
        begin
          Fixture.GridFixture.Grid.Invalidate;
          UpdateWindow(Fixture.GridFixture.Grid.Handle);
        end);
      R.Counters := TBenchRunner.Counters([vdcGridPaintCalls,
        vdcCellDrawCalls, vdcFooterLayoutSyncCalls]) +
        ';PaintElapsedUs=' + IntToStr(
          TVittixDBGridDiagnostics.TimerMicros(vdtPaintElapsed));
      R.Correctness := 'OK';
      R.Notes := 'visible-window mode; single first paint, not a sample';
      AReport.Add(R);
    end;

    AddCase('render_vertical_scroll', '50 x LineDown with pumps',
      'each step scrolls one row and repaints', 
      procedure
      var
        I: Integer;
      begin
        for I := 1 to 50 do
        begin
          Fixture.GridFixture.Grid.Perform(WM_VSCROLL, SB_LINEDOWN, 0);
          Application.ProcessMessages;
        end;
      end, 9);

    AddCase('render_horizontal_scroll', '20 x LeftCol + 1 with pumps',
      'horizontal scrolling across the visible columns',
      procedure
      var
        I: Integer;
      begin
        // Arrow-right: the grid moves the focused column and scrolls
        // horizontally to keep it visible.
        Fixture.DataSet.First;
        for I := 1 to 20 do
        begin
          Fixture.GridFixture.Grid.Perform(WM_KEYDOWN, VK_RIGHT, 0);
          Application.ProcessMessages;
        end;
      end, 9);

    AddCase('render_keyboard_nav', '50 x VK_DOWN with pumps',
      'keyboard row navigation' + ' (each move repaints the row set)',
      procedure
      var
        I: Integer;
      begin
        Fixture.DataSet.First;
        for I := 1 to 50 do
        begin
          Fixture.GridFixture.Grid.Perform(WM_KEYDOWN, VK_DOWN, 0);
          Application.ProcessMessages;
        end;
      end, 7);

    AddCase('render_mouse_wheel', '20 x WM_MOUSEWHEEL with pumps',
      'wheel scrolling (3 rows per notch)',
      procedure
      var
        I: Integer;
        P: TPoint;
      begin
        GetCursorPos(P);
        for I := 1 to 20 do
        begin
          Fixture.GridFixture.Grid.Perform(WM_MOUSEWHEEL,
            MakeWParam(0, Cardinal(Word(-120))),
            MakeLParam(P.X, P.Y));
          Application.ProcessMessages;
        end;
      end, 7);

    AddCase('render_column_resize', '10 x width +10/-10',
      'column resize invalidates the layout',
      procedure
      var
        I: Integer;
        Col: TColumn;
      begin
        Col := Fixture.GridFixture.Grid.Columns[0];
        for I := 1 to 10 do
        begin
          Col.Width := Col.Width + 10;
          Application.ProcessMessages;
          Col.Width := Col.Width - 10;
          Application.ProcessMessages;
        end;
      end, 7);

    AddCase('render_autofit_all', 'AutoFitAllColumns once per sample',
      'scan capped at 500 rows per column',
      procedure
      begin
        Fixture.GridFixture.AutofitAll;
        Application.ProcessMessages;
      end, 5);

    AddCase('render_visibility_toggle', 'hide/show column 3',
      'visibility change relayouts the grid',
      procedure
      begin
        Fixture.GridFixture.Grid.Columns[3].Visible := False;
        Application.ProcessMessages;
        Fixture.GridFixture.Grid.Columns[3].Visible := True;
        Application.ProcessMessages;
      end, 7);

    AddCase('render_column_reorder', 'move column 4 to index 1 and back',
      'column reorder relayouts and repaints',
      procedure
      begin
        Fixture.GridFixture.Grid.Columns[4].Index := 1;
        Application.ProcessMessages;
        Fixture.GridFixture.Grid.Columns[1].Index := 4;
        Application.ProcessMessages;
      end, 7);

    AddCase('render_repaint_after_data_change', 'Edit/Post then repaint',
      'dataset change + full invalidate + Update',
      procedure
      begin
        Fixture.DataSet.First;
        Fixture.DataSet.Edit;
        Fixture.DataSet.FindField(TBenchDataset.COL_NET)
          .AsCurrency := 999.99;
        Fixture.DataSet.Post;
        Fixture.GridFixture.Grid.Invalidate;
        Application.ProcessMessages;
      end, 7);

    AddCase('render_frozen_columns', 'FrozenColumns := 2 then 0',
      'frozen region relayout + repaint',
      procedure
      begin
        Fixture.GridFixture.Grid.FrozenColumns := 2;
        Application.ProcessMessages;
        Fixture.GridFixture.Grid.FrozenColumns := 0;
        Application.ProcessMessages;
      end, 5);

    // DPI variations cannot be produced by the process itself.
    R := Default(TBenchResult);
    R.Scenario := 'render';
    R.CaseId := 'render_dpi_scaling';
    R.Params := Format('session DPI %d%%', [MulDiv(AEnv.Dpi, 100, 96)]);
    R.DatasetKind := AOptions.DatasetKindName;
    R.DatasetSize := AOptions.DatasetSizeName;
    R.Rows := AOptions.Rows;
    R.Cols := AOptions.Cols;
    R.Iterations := 0;
    R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
    R.Correctness := 'NOT MEASURED';
    R.Notes := 'DPI 100/125/150/200 needs separate Windows sessions; ' +
      'only the current session DPI is recorded';
    AReport.Add(R);
  finally
    Fixture.Free;
  end;
end;

end.
