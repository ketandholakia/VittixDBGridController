program B9FinancialProbe;
{$APPTYPE CONSOLE}
uses System.SysUtils,System.Classes,System.IOUtils,System.JSON,Vcl.Forms,
  B9.Evidence,B9.LedgerProbe,B9.ServerProbe,B9.PerformanceProbe,B9.SourceProbe,B9.ProfileProbe;
var Root:TJSONObject; Mode:string; MaximumRows:Integer;
begin
  Application.Initialize; Application.ShowMainForm:=False;
  FormatSettings:=TFormatSettings.Create('en-US');
  if ParamCount<1 then raise Exception.Create('Usage: B9FinancialProbe output-directory [evidence|server|all]');
  OutputDirectory:=TPath.GetFullPath(ParamStr(1)); ForceDirectories(OutputDirectory);
  Mode:='all'; if ParamCount>1 then Mode:=ParamStr(2);
  MaximumRows:=100000; if ParamCount>2 then MaximumRows:=StrToInt(ParamStr(3));
  Events:=TJSONArray.Create; Root:=TJSONObject.Create;
  try
    if (Mode='all') or (Mode='evidence') then
      try RunLedgerProbes; except on E:Exception do begin Observe('fatal','ledger','completed',E.ClassName+': '+E.Message,'FAIL'); Inc(Failures); end; end;
    if (Mode='all') or (Mode='server') then
      try RunServerProbes; except on E:Exception do begin Observe('fatal','server','completed',E.ClassName+': '+E.Message,'FAIL'); Inc(Failures); end; end;
    if (Mode='all') or (Mode='fastmath') then
      try RunFastMathChecks; except on E:Exception do begin Observe('fatal','fastmath','completed',E.ClassName+': '+E.Message,'FAIL'); Inc(Failures); end; end;
    if (Mode='all') or (Mode='sources') then
      try RunSourceProbes; except on E:Exception do begin Observe('fatal','sources','completed',E.ClassName+': '+E.Message,'FAIL'); Inc(Failures); end; end;
    if Mode='profile' then
      try RunProfileProbes; except on E:Exception do begin Observe('fatal','profile','completed',E.ClassName+': '+E.Message,'FAIL'); Inc(Failures); end; end;
    if Mode='performance' then
      try RunPerformanceProbes(MaximumRows); except on E:Exception do begin Observe('fatal','performance','completed',E.ClassName+': '+E.Message,'FAIL'); Inc(Failures); end; end;
    Root.AddPair('schema','vittix-b9-investigation/1');
    Root.AddPair('productionBaseline','cf5ede9018d2eddeea597538021a491f4c63d173');
    Root.AddPair('probeSourceCommit',GetEnvironmentVariable('VITTIX_B9_RUN_COMMIT'));
    {$IFDEF WIN64} Root.AddPair('platform','Win64'); {$ELSE} Root.AddPair('platform','Win32'); {$ENDIF}
    {$IFDEF DEBUG} Root.AddPair('configuration','Debug'); {$ELSE} Root.AddPair('configuration','Release'); {$ENDIF}
    Root.AddPair('compiler',TJSONNumber.Create(CompilerVersion));
    Root.AddPair('unexpectedFailures',TJSONNumber.Create(Failures)); Root.AddPair('events',Events);
    TFile.WriteAllText(TPath.Combine(OutputDirectory,Mode+'.json'),Root.Format(2),TEncoding.UTF8);
    Writeln('B9 ',Mode,': ',Events.Count,' events; unexpected failures=',Failures);
    if Failures<>0 then ExitCode:=1;
  finally Root.Free; end;
end.
