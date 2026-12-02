program VittixDBGridTests;

{$APPTYPE CONSOLE}
{$STRONGLINKTYPES ON}

uses System.SysUtils, Vcl.Forms, DUnitX.TestFramework, DUnitX.Loggers.Console,
 DUnitX.Loggers.XML.NUnit, DUnitX.TestRunner,
 Vittix.Tests.TestData in 'src\Vittix.Tests.TestData.pas',
 Vittix.Tests.CellConditions.Compatibility in 'src\Vittix.Tests.CellConditions.Compatibility.pas';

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
