program VittixStage3Probe;
{$APPTYPE CONSOLE}
uses MidasLib, // static Midas: measure the library, not whichever midas.dll is on PATH (the Win64 DLL scales poorly)
  System.SysUtils, Vcl.Forms, Vittix.Stage3.Common, Vittix.Stage3.Profile,
  Vittix.Stage3.Lifecycle, Vittix.Stage3.Scale, Vittix.Stage3.ProviderScale, Vittix.Stage3.Bounds;
var IntentionalLeak: Pointer;
begin
  ReportMemoryLeaksOnShutdown := True;
  try
    Application.Initialize; Application.ShowMainForm := False;
    if (ParamCount=2) and (ParamStr(1)='profile') then RunProfile(ParamStr(2))
    else if (ParamCount=2) and (ParamStr(1)='scientific-probe') then RunScientificProbe(ParamStr(2))
    else if (ParamCount=5) and (ParamStr(1)='stress') then
      RunLifecycle(ParamStr(2)='fd',StrToInt(ParamStr(3)),ParamStr(4),ParamStr(5))
    else if (ParamCount=1) and (ParamStr(1)='leak-control') then GetMem(IntentionalLeak,137)
    else if (ParamCount=5) and (ParamStr(1)='scale') then
      RunScale(ParamStr(2)='fd',StrToInt(ParamStr(3)),StrToInt(ParamStr(4)),ExpandFileName(ParamStr(5)))
    else if (ParamCount=4) and (ParamStr(1)='provider-scale') then
      RunProviderScale(StrToInt(ParamStr(2)),StrToInt(ParamStr(3)),ParamStr(4))
    else if (ParamCount=3) and (ParamStr(1)='bounds') then
      RunBounds(ParamStr(2)='fd',ParamStr(3))
    else raise EArgumentException.Create('Usage: VittixStage3Probe profile OUTPUT_JSONL');
    Writeln('PASS ',ParamStr(1),' ',PlatformName);
  except on E:Exception do begin Writeln(E.ClassName,': ',E.Message); ExitCode := 1 end end;
end.
