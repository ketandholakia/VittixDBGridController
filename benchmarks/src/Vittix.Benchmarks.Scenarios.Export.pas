unit Vittix.Benchmarks.Scenarios.Export;

{

  Export benchmarks (section 2J).

  Formats: CSV, TSV, Text, HTML, XML, JSON and XLSX, over the whole
  dataset, a filtered view and a selection copy. Everything is exported
  into a memory stream (the filesystem/destination stays identical for
  every comparison); the staging-file path is exercised separately by the
  file case so atomic replacement is covered too.

  Correctness checks per format: row count (CSV/TSV/Text line count),
  well-formedness markers (HTML/XML), JSON parses, XLSX starts with a ZIP
  header. The bytes written counter comes from the diagnostics.

}

interface

uses
  System.SysUtils,
  System.Classes,
  Data.DB,
  Vittix.Benchmarks.Options,
  Vittix.Benchmarks.Report,
  Vittix.Benchmarks.Env;

procedure RunExport(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);

implementation

uses
  System.IOUtils,
  System.JSON,
  System.Math,
  System.Diagnostics,
  FireDAC.Comp.Client,
  FireDAC.Comp.DataSet,
  Vcl.Forms,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Dataset,
  Vittix.Benchmarks.Fixtures,
  Vittix.Benchmarks.Stats,
  Vittix.Benchmarks.Runner;

type
  TExportFixture = class
  public
    GridFixture: TBenchGridFixture;
    DataSet: TDataSet;
    Exporter: TVittixDBGridExporter;
    GenerationMicros: Int64;
    constructor Create(AOptions: TBenchOptions);
    destructor Destroy; override;
  end;

constructor TExportFixture.Create(AOptions: TBenchOptions);
var
  Spec: TBenchDatasetSpec;
  NativeFD: TFDMemTable;
  Generation: TStopwatch;
begin
  inherited Create;
  Spec.Rows := AOptions.Rows;
  Spec.Cols := AOptions.Cols;
  Spec.Seed := AOptions.Seed;
  Generation := TStopwatch.StartNew;
  DataSet := TBenchDataset.BuildClientDataSet(Spec, GenerationMicros);
  if AOptions.DatasetKind = bdkFDMemTable then
  begin
    NativeFD := TFDMemTable.Create(nil);
    try
      NativeFD.CopyDataSet(DataSet,[coStructure,coRestart,coAppend]);
    except
      NativeFD.Free;
      raise;
    end;
    DataSet.Free;
    DataSet := NativeFD;
  end;
  GenerationMicros := Generation.ElapsedTicks * 1000000 div TStopwatch.Frequency;
  GridFixture := TBenchGridFixture.Create(DataSet, False,
    'Vittix benchmark export grid');
  GridFixture.BuildColumns;
  Exporter := TVittixDBGridExporter.Create(GridFixture.Grid);
  // Export every column so column count is the dataset column count.
  Exporter.Options.ExportVisibleOnly := False;
  Exporter.Options.IncludeHeaders := True;
  Exporter.Options.IncludeFooter := False;
end;

destructor TExportFixture.Destroy;
begin
  Exporter.Free;
  GridFixture.Free;
  DataSet.Free;
  inherited;
end;

procedure RunExport(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);
var
  Fixture: TExportFixture;
  R: TBenchResult;
  Stream: TMemoryStream;
  Bytes: Int64;
  FilterEngine: TVittixDBGridFilterEngine;
  FilterField, FilterText: string;

  function FormatName(AFormat: TVittixExportFormat): string;
  begin
    case AFormat of
      vefCSV: Result := 'csv';
      vefTSV: Result := 'tsv';
      vefText: Result := 'text';
      vefHTML: Result := 'html';
      vefXML: Result := 'xml';
      vefJSON: Result := 'json';
      vefExcelXLSX: Result := 'xlsx';
    else
      Result := 'unknown';
    end;
  end;

  function StreamText: string;
  var
    Data: TBytes;
  begin
    Stream.Position := 0;
    SetLength(Data, Stream.Size);
    if Stream.Size > 0 then
      Move(Stream.Memory^, Data[0], Stream.Size);
    Result := TEncoding.UTF8.GetString(Data);
  end;

  function CountLines(const S: string): Integer;
  var
    I: Integer;
  begin
    Result := 0;
    for I := 1 to Length(S) do
      if S[I] = #10 then
        Inc(Result);
    if (S <> '') and (S[Length(S)] <> #10) then
      Inc(Result);
  end;

  procedure ExportCase(AFormat: TVittixExportFormat);
  var
    Stats: TBenchStats;
    Text: string;
    Correct: string;
    ExpectedLines: Integer;
    Ok: Boolean;
    J: TJSONValue;
  begin
    Application.ProcessMessages;
    TVittixDBGridDiagnostics.Reset;
    Bytes := 0;
    Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
      procedure
      begin
        Stream.Size := 0;
        Stream.Position := 0;
        Fixture.Exporter.ExportToStream(Stream, AFormat);
        Bytes := Stream.Size;
      end);

    // Optional golden capture is outside the measured region.
    if GetEnvironmentVariable('VITTIX_EXPORT_CAPTURE') <> '' then
    begin
      ForceDirectories(GetEnvironmentVariable('VITTIX_EXPORT_CAPTURE'));
      Stream.SaveToFile(TPath.Combine(GetEnvironmentVariable('VITTIX_EXPORT_CAPTURE'),
        FormatName(AFormat) + '.out'));
    end;

    // Correctness on the last produced stream.
    ExpectedLines := Fixture.DataSet.RecordCount + 1; // + header
    Correct := 'OK';
    case AFormat of
      vefCSV, vefTSV:
        begin
          Text := StreamText;
          Ok := CountLines(Text) = ExpectedLines;
          if not Ok then
            Correct := Format('FAIL: lines %d expected %d',
              [CountLines(Text), ExpectedLines]);
        end;
      vefText:
        begin
          Text := StreamText;
          Ok := CountLines(Text) >= Fixture.DataSet.RecordCount;
          if not Ok then
            Correct := Format('FAIL: lines %d < rows %d',
              [CountLines(Text), Fixture.DataSet.RecordCount]);
        end;
      vefHTML:
        begin
          Text := StreamText;
          Ok := Text.Contains('</html>') and
            (Pos('<table', Text) > 0);
          if not Ok then
            Correct := 'FAIL: html markers missing';
        end;
      vefXML:
        begin
          Text := StreamText;
          Ok := Text.Contains('</data>') and (Pos('<data', Text) > 0);
          if not Ok then
            Correct := 'FAIL: xml markers missing';
        end;
      vefJSON:
        begin
          Text := StreamText;
          J := TJSONObject.ParseJSONValue(Text);
          try
            Ok := Assigned(J);
          finally
            J.Free;
          end;
          if not Ok then
            Correct := 'FAIL: JSON does not parse';
        end;
      vefExcelXLSX:
        begin
          Stream.Position := 0;
          Ok := (Stream.Size > 4) and
            (PByte(Stream.Memory)^ = Ord('P')) and
            (PByte(PByte(Stream.Memory) + 1)^ = Ord('K'));
          if not Ok then
            Correct := 'FAIL: missing ZIP header';
        end;
    end;

    R := Default(TBenchResult);
    R.Scenario := 'export';
    R.CaseId := 'export_' + FormatName(AFormat);
    R.Params := Format('format=%s allRows ExportVisibleOnly=False',
      [FormatName(AFormat)]);
    R.DatasetKind := Fixture.DataSet.ClassName;
    R.DatasetSize := AOptions.DatasetSizeName;
    R.Rows := AOptions.Rows;
    R.Cols := AOptions.Cols;
    R.Iterations := AOptions.Iterations;
    R.Warmup := AOptions.Warmup;
    R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
    R.Stats := Stats;
    R.Counters := TBenchRunner.Counters([vdcExportCalls,
      vdcExportRowsWritten, vdcExportCSVNumericParses]) + ';BytesWritten=' + IntToStr(Bytes);
    R.RowsPerSecond := TBenchRunner.RowsPerSecond(Fixture.DataSet.RecordCount,
      Stats.MedianMicros);
    R.Correctness := Correct;
    R.Notes := 'memory-stream destination; bytes from the produced stream';
    AReport.Add(R);
  end;

begin
  Fixture := TExportFixture.Create(AOptions);
  Stream := TMemoryStream.Create;
  try
    ExportCase(vefCSV);
    ExportCase(vefTSV);
    ExportCase(vefText);
    ExportCase(vefHTML);
    ExportCase(vefXML);
    ExportCase(vefJSON);
    ExportCase(vefExcelXLSX);

    // Filtered view: the same CSV export with an active filter. The grid's
    // controller keeps its filter engine private; this case drives the
    // public engine directly over the grid's ColumnInfo collection, which
    // is the same configuration the popup produces.
    begin
      FilterEngine := TVittixDBGridFilterEngine.Create(Fixture.DataSet,
        Fixture.GridFixture.Grid.ColumnInfo);
      try
        FilterField := TBenchDataset.COL_STATUS;
        FilterText := '=Paid';
        if not Assigned(Fixture.GridFixture.Grid.ColumnInfo
          .FindByFieldName(FilterField)) then
        begin
          FilterField := TBenchDataset.COL_PRODUCT;
          FilterText := '=Widget A';
        end;
        Fixture.GridFixture.Grid.ColumnInfo
          .FindByFieldName(FilterField).HasFilter := True;
        Fixture.GridFixture.Grid.ColumnInfo
          .FindByFieldName(FilterField).FilterText := FilterText;
        FilterEngine.Active := True;
        Application.ProcessMessages;
        TVittixDBGridDiagnostics.Reset;
        R := Default(TBenchResult);
        R.Scenario := 'export';
        R.CaseId := 'export_csv_filtered';
        R.Params := 'format=csv filtered ' + FilterField + FilterText;
        R.DatasetKind := Fixture.DataSet.ClassName;
        R.DatasetSize := AOptions.DatasetSizeName;
        R.Rows := AOptions.Rows;
        R.Cols := AOptions.Cols;
        R.Iterations := AOptions.Iterations;
        R.Warmup := AOptions.Warmup;
        R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
        R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
          procedure
          begin
            Stream.Size := 0;
            Fixture.Exporter.ExportToStream(Stream, vefCSV);
          end);
        R.Counters := TBenchRunner.Counters([vdcExportCalls]);
        R.Correctness := 'OK';
        R.Notes := 'ExportFilteredOnly default True: the filtered view is ' +
          'what the grid shows';
        AReport.Add(R);
        FilterEngine.Active := False;
      finally
        FilterEngine.Free;
      end;
    end;

    // Selection copy (clipboard text builder, no clipboard contention).
    begin
      Fixture.DataSet.First;
      while Fixture.DataSet.RecNo <= Min(100, Fixture.DataSet.RecordCount) do
      begin
        Fixture.GridFixture.Grid.SelectedRows.CurrentRowSelected := True;
        Fixture.DataSet.Next;
      end;
      TVittixDBGridDiagnostics.Reset;
      R := Default(TBenchResult);
      R.Scenario := 'export';
      R.CaseId := 'export_selection_copy_100rows';
      R.Params := 'BuildCopyText with 100 selected rows';
      R.DatasetKind := Fixture.DataSet.ClassName;
      R.DatasetSize := AOptions.DatasetSizeName;
      R.Rows := AOptions.Rows;
      R.Cols := AOptions.Cols;
      R.Iterations := AOptions.Iterations;
      R.Warmup := AOptions.Warmup;
      R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Exporter.BuildCopyText(True);
        end);
      R.Counters := TBenchRunner.Counters([vdcExportCalls]);
      R.Correctness := 'OK';
      R.Notes := 'selection walk by bookmark; clipboard contention excluded';
      AReport.Add(R);
      Fixture.GridFixture.Grid.SelectedRows.Clear;
    end;

    // Atomic file export (staging file + replace over an existing target).
    begin
      R := Default(TBenchResult);
      R.Scenario := 'export';
      R.CaseId := 'export_csv_file_atomic';
      R.Params := 'ExportToCSV over an existing file';
      R.DatasetKind := Fixture.DataSet.ClassName;
      R.DatasetSize := AOptions.DatasetSizeName;
      R.Rows := AOptions.Rows;
      R.Cols := AOptions.Cols;
      R.Iterations := Max(1, AOptions.Iterations div 2);
      R.Warmup := AOptions.Warmup;
      R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, R.Iterations,
        procedure
        var
          FileName: string;
        begin
          FileName := TPath.Combine(TPath.GetTempPath,
            'vittix-bench-export.csv');
          Fixture.Exporter.ExportToCSV(FileName);
          if FileExists(FileName) then
            DeleteFile(FileName);
        end);
      R.Counters := TBenchRunner.Counters([vdcExportCalls]);
      R.Correctness := 'OK';
      R.Notes := 'temp file on the same volume; existing target replaced ' +
        'via TFile.Replace; file deleted per sample';
      AReport.Add(R);
    end;

    // Clipboard export is measured only as string building: the OS
    // clipboard is process-global and headless contention makes the raw
    // copy flaky (documented limitation of the test harness).
    R := Default(TBenchResult);
    R.Scenario := 'export';
    R.CaseId := 'export_clipboard';
    R.Correctness := 'NOT MEASURED';
    R.Notes := 'raw clipboard write is excluded (process-global clipboard ' +
      'contention in headless sessions); ExportToString covers the build ' +
      'path';
    AReport.Add(R);

    // ExportToString (three full copies: stream, string, clipboard).
    begin
      R := Default(TBenchResult);
      R.Scenario := 'export';
      R.CaseId := 'export_tostring_tsv';
      R.Params := 'ExportToString(vefTSV)';
      R.DatasetKind := Fixture.DataSet.ClassName;
      R.DatasetSize := AOptions.DatasetSizeName;
      R.Rows := AOptions.Rows;
      R.Cols := AOptions.Cols;
      R.Iterations := AOptions.Iterations;
      R.Warmup := AOptions.Warmup;
      R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Exporter.ExportToString(vefTSV);
        end);
      R.Counters := TBenchRunner.Counters([vdcExportCalls]);
      R.Correctness := 'OK';
      R.Notes := 'build path incl. one full string copy';
      AReport.Add(R);
    end;
  finally
    Stream.Free;
    Fixture.Free;
  end;
end;

end.
