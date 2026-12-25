program VittixDBGridTests;

{$APPTYPE CONSOLE}
{$STRONGLINKTYPES ON}

uses
  Vittix.Tests.HeaderBands in 'src\Vittix.Tests.HeaderBands.pas',
  Vittix.Tests.PDFPrint in 'src\Vittix.Tests.PDFPrint.pas',
  Vittix.Tests.ReleaseStage2 in 'src\Vittix.Tests.ReleaseStage2.pas',
  Vittix.Tests.ReleaseStage3 in 'src\Vittix.Tests.ReleaseStage3.pas',
  Vittix.Tests.ReleaseStage2.DeferredFilter in 'src\Vittix.Tests.ReleaseStage2.DeferredFilter.pas',
  Vittix.Tests.ReleaseStage2.Randomized in 'src\Vittix.Tests.ReleaseStage2.Randomized.pas',
  Vittix.Tests.MasterDetail in 'src\Vittix.Tests.MasterDetail.pas',
  Vittix.Tests.Multiline in 'src\Vittix.Tests.Multiline.pas',
  Vittix.Tests.FilterRow in 'src\Vittix.Tests.FilterRow.pas',
  Vittix.Tests.CellTooltips in 'src\Vittix.Tests.CellTooltips.pas',
  Vittix.Tests.Localization in 'src\Vittix.Tests.Localization.pas',
  Vittix.Tests.Paste in 'src\Vittix.Tests.Paste.pas',
  Vittix.Tests.RightFreeze in 'src\Vittix.Tests.RightFreeze.pas',
  Vittix.Tests.ColumnSettings in 'src\Vittix.Tests.ColumnSettings.pas',
  Vittix.Tests.ChecklistFilter in 'src\Vittix.Tests.ChecklistFilter.pas',
  Vittix.Tests.SummaryExpressions in 'src\Vittix.Tests.SummaryExpressions.pas',
  Vittix.Tests.CheckboxSelection in 'src\Vittix.Tests.CheckboxSelection.pas',
  Vittix.Tests.Grouping in 'src\Vittix.Tests.Grouping.pas',
  Vittix.Tests.CellConditions.Compatibility in 'src\Vittix.Tests.CellConditions.Compatibility.pas',
  Vittix.Tests.CellConditions in 'src\Vittix.Tests.CellConditions.pas',
  Vittix.Tests.ControllerContracts in 'src\Vittix.Tests.ControllerContracts.pas',
  Vittix.Tests.IncrementalAggregation in 'src\Vittix.Tests.IncrementalAggregation.pas',
  Vittix.Tests.DataScopes in 'src\Vittix.Tests.DataScopes.pas',
  Vittix.Tests.FinancialSafety in 'src\Vittix.Tests.FinancialSafety.pas',
  Vittix.Tests.ExactFilter in 'src\Vittix.Tests.ExactFilter.pas',
  System.SysUtils,
  Vcl.Forms,
  FireDAC.Stan.Def,
  FireDAC.Stan.Async,
  FireDAC.DApt,
  FireDAC.VCLUI.Wait,
  DUnitX.TestFramework,
  DUnitX.Loggers.Console,
  DUnitX.Loggers.XML.NUnit,
  DUnitX.TestRunner,
  Vittix.Tests.TestData in 'src\Vittix.Tests.TestData.pas',
  Vittix.Tests.ColumnInfo in 'src\Vittix.Tests.ColumnInfo.pas',
  Vittix.Tests.SortEngine in 'src\Vittix.Tests.SortEngine.pas',
  Vittix.Tests.FilterFastPaths in 'src\Vittix.Tests.FilterFastPaths.pas',
  Vittix.Tests.FilterEngine in 'src\Vittix.Tests.FilterEngine.pas',
  Vittix.Tests.FilterOperators in 'src\Vittix.Tests.FilterOperators.pas',
  Vittix.Tests.FilterSets in 'src\Vittix.Tests.FilterSets.pas',
  Vittix.Tests.Editors in 'src\Vittix.Tests.Editors.pas',
  Vittix.Tests.SQLBuilder in 'src\Vittix.Tests.SQLBuilder.pas',
  Vittix.Tests.ProviderFireDAC in 'src\Vittix.Tests.ProviderFireDAC.pas',
  Vittix.Tests.PagedDataSet in 'src\Vittix.Tests.PagedDataSet.pas',
  Vittix.Tests.AggregationEngine in 'src\Vittix.Tests.AggregationEngine.pas',
  Vittix.Tests.ExportEngine in 'src\Vittix.Tests.ExportEngine.pas',
  Vittix.Tests.Styles in 'src\Vittix.Tests.Styles.pas',
  Vittix.Tests.IncrementalSearch in 'src\Vittix.Tests.IncrementalSearch.pas',
  Vittix.Tests.ClipboardCopy in 'src\Vittix.Tests.ClipboardCopy.pas',
  Vittix.Tests.LayoutSchema in 'src\Vittix.Tests.LayoutSchema.pas',
  Vittix.Tests.FreezeColumns in 'src\Vittix.Tests.FreezeColumns.pas',
  Vittix.Tests.Header in 'src\Vittix.Tests.Header.pas',
  Vittix.Tests.FooterGeometry in 'src\Vittix.Tests.FooterGeometry.pas',
  Vittix.Tests.Layout in 'src\Vittix.Tests.Layout.pas',
  Vittix.Tests.Controller.Regression in 'src\Vittix.Tests.Controller.Regression.pas',
  Vittix.Tests.Diagnostics in 'src\Vittix.Tests.Diagnostics.pas',
  Vittix.Tests.BugFixes in 'src\Vittix.Tests.BugFixes.pas';

var
  Runner: ITestRunner;
  Results: IRunResults;
begin
  Application.Initialize;
  TTestDataCrashReporter.Install;
  Application.ShowMainForm := False;

  try
    TDUnitX.CheckCommandLine;

    Runner := TDUnitX.CreateRunner;
    Runner.UseRTTI := True;
    Runner.FailsOnNoAsserts := True;

    if TDUnitX.Options.ConsoleMode <> TDUnitXConsoleMode.Off then
      Runner.AddLogger(
        TDUnitXConsoleLogger.Create(
          TDUnitX.Options.ConsoleMode = TDUnitXConsoleMode.Quiet
        )
      );

    Runner.AddLogger(TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile));

    Results := Runner.Execute;
    if not Results.AllPassed then
      ExitCode := 1;
  except
    on E: Exception do
    begin
      Writeln(E.ClassName + ': ' + E.Message);
      ExitCode := 1;
    end;
  end;
end.
