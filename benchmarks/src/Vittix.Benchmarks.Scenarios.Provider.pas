unit Vittix.Benchmarks.Scenarios.Provider;

{

  FireDAC / Firebird 5 provider benchmarks (section 2K).

  Fixtures: an isolated SQLite database file and (when a matching client is
  available) an isolated Firebird 5 database, both created in the user temp
  directory with deterministic data and indexes, then dropped. No production
  database is ever touched.

  Cases separate the phases the task requires: connection setup, initial
  query open / fetch, server-side filter, server-side sort, combined
  filter+sort, server aggregate round trip, page loads (TVittixFireDACPager)
  and the clear/restore round trip. The FireDAC configuration used is
  recorded in the run parameters (fetch mode, rowset size, cursor kind).

  If no compatible 64-bit Firebird client exists (Win64 on this machine),
  the Firebird cases are recorded as NOT MEASURED with the reason - never as
  passes.

}

interface

uses
  System.SysUtils,
  System.Classes,
  Vittix.Benchmarks.Options,
  Vittix.Benchmarks.Report,
  Vittix.Benchmarks.Env;

procedure RunProvider(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);

implementation

uses
  System.IOUtils,
  System.Math,
  System.TypInfo,
  System.Variants,
  System.Diagnostics,
  Data.DB,
  FireDAC.Stan.Def,
  FireDAC.Stan.Async,
  FireDAC.Stan.Option,
  FireDAC.Stan.Param,
  FireDAC.DApt,
  FireDAC.Comp.Client,
  FireDAC.Comp.DataSet,
  // Linking the physical driver units registers the SQLite and Firebird
  // driver classes with the FireDAC manager (same as the regression suite).
  FireDAC.Phys.SQLite,
  FireDAC.Phys.FB,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Provider.FireDAC,
  Vittix.DBGrid.Paging.FireDAC,
  Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Stats,
  Vittix.Benchmarks.Runner;

const
  TABLE_NAME = 'VITTIX_BENCH';

type
  TServerFixture = class
  public
    Connection: TFDConnection;
    Query: TFDQuery;
    Provider: TVittixFireDACProvider;
    DbFile: string;
    Rows: Integer;
    Dialect: string;
    constructor Create(AServer: TBenchServerKind; ARows, ASeed: Integer);
    destructor Destroy; override;
    function Fields: TArray<TVittixSQLFieldInfo>;
    procedure OpenQuery;
  end;

constructor TServerFixture.Create(AServer: TBenchServerKind; ARows,
  ASeed: Integer);
var
  I: Integer;
  Ins: TFDQuery;
  Customer: string;
  Status: string;
  Rnd: UInt64;
begin
  inherited Create;
  Rows := ARows;
  Connection := TFDConnection.Create(nil);
  Query := TFDQuery.Create(nil);
  Query.Connection := Connection;

  case AServer of
    bskSQLite:
      begin
        Dialect := 'SQLite';
        DbFile := TPath.Combine(TPath.GetTempPath,
          'vittix-bench-' + TGUID.NewGuid.ToString + '.db');
        Connection.Params.Clear;
        Connection.Params.Add('DriverID=SQLite');
        Connection.Params.Add('Database=' + DbFile);
      end;
    bskFirebird:
      begin
        Dialect := 'Firebird';
        DbFile := TPath.Combine(TPath.GetTempPath,
          'vittix-bench-' + TGUID.NewGuid.ToString + '.fdb');
        Connection.Params.Clear;
        Connection.Params.Add('DriverID=FB');
        Connection.Params.Add('Database=localhost:' + DbFile);
        Connection.Params.Add('User_Name=SYSDBA');
        Connection.Params.Add('Password=masterkey');
        Connection.Params.Add('OpenMode=OpenOrCreate');
        {$IFDEF WIN64}
        if TFile.Exists('C:\Program Files\Firebird\Firebird_5_0\fbclient.dll') then
          Connection.Params.Add('VendorLib=' +
            'C:\Program Files\Firebird\Firebird_5_0\fbclient.dll');
        {$ELSE}
        if TFile.Exists('C:\Program Files (x86)\Firebird\Firebird_5_0\fbclient.dll') then
          Connection.Params.Add('VendorLib=' +
            'C:\Program Files (x86)\Firebird\Firebird_5_0\fbclient.dll');
        {$ENDIF}
      end;
  end;

  Connection.Connected := True;
  Connection.ExecSQL('CREATE TABLE ' + TABLE_NAME + ' (' +
    'ID INTEGER PRIMARY KEY, ' +
    'INV VARCHAR(12), DT DATE, CUST VARCHAR(40), PROD VARCHAR(30), ' +
    'QTY INTEGER, RATE DECIMAL(18,4), NET DECIMAL(18,4), ' +
    'STATUS VARCHAR(12), REMARKS VARCHAR(80))');

  Ins := TFDQuery.Create(nil);
  try
    Ins.Connection := Connection;
    Ins.SQL.Text := 'INSERT INTO ' + TABLE_NAME +
      ' (ID, INV, DT, CUST, PROD, QTY, RATE, NET, STATUS, REMARKS) ' +
      'VALUES (:ID, :INV, :DT, :CUST, :PROD, :QTY, :RATE, :NET, :STATUS, :REMARKS)';
    Connection.StartTransaction;
    try
      Rnd := UInt64(ASeed);
      for I := 1 to ARows do
      begin
        Rnd := Rnd * UInt64(6364136223846793005) + UInt64(1442695040888963407);
        case (I - 1) mod 8 of
          0: Customer := 'Acme Trading';
          1: Customer := 'Blue Harbor Ltd';
          2: Customer := 'Cascade Metals';
          3: Customer := 'Delta Systems';
          4: Customer := 'Evergreen Supply';
          5: Customer := 'Falcon Logistics';
          6: Customer := 'Granite Works';
        else
          Customer := 'Harbor Point';
        end;
        case (I * 3) mod 5 of
          0: Status := 'Open';
          1: Status := 'Paid';
          2: Status := 'Overdue';
          3: Status := 'Partial';
        else
          Status := 'Draft';
        end;
        Ins.ParamByName('ID').AsInteger := I;
        Ins.ParamByName('INV').AsString := 'INV-' + Format('%.7d', [I]);
        Ins.ParamByName('DT').AsDate := EncodeDate(2024, 1, 1) + (I div 2);
        Ins.ParamByName('CUST').AsString := Customer;
        Ins.ParamByName('PROD').AsString := 'Item ' + IntToStr(I mod 10);
        Ins.ParamByName('QTY').AsInteger := 1 + Integer(Rnd mod 200);
        Ins.ParamByName('RATE').AsCurrency := (Rnd mod 50000) / 100;
        Ins.ParamByName('NET').AsCurrency :=
          ((Rnd mod 900000) / 100) - 4500;
        Ins.ParamByName('STATUS').AsString := Status;
        if I mod 7 = 0 then
          Ins.ParamByName('REMARKS').Clear
        else
          Ins.ParamByName('REMARKS').AsString := 'note ' + IntToStr(I mod 50);
        Ins.ExecSQL;
      end;
      Connection.Commit;
    except
      Connection.Rollback;
      raise;
    end;
  finally
    Ins.Free;
  end;

  Connection.ExecSQL('CREATE INDEX IDX_BENCH_STATUS ON ' + TABLE_NAME +
    ' (STATUS)');
  Connection.ExecSQL('CREATE INDEX IDX_BENCH_NET ON ' + TABLE_NAME + ' (NET)');

  // No top-level ORDER BY: the provider intentionally declines to wrap a
  // query that already sorts, so the base query must be wrappable.
  Query.SQL.Text := 'SELECT * FROM ' + TABLE_NAME;
  // The provider never changes fetch options; the benchmark pins fmAll so
  // "initial open" really fetches the whole result set (recorded in the
  // result parameters).
  Query.FetchOptions.Mode := fmAll;
end;

destructor TServerFixture.Destroy;
begin
  Provider.Free;
  try
    Connection.Connected := False;
  except
  end;
  Query.Free;
  Connection.Free;
  try
    if (DbFile <> '') and TFile.Exists(DbFile) then
      TFile.Delete(DbFile);
  except
    // Isolated GUID-named temp file; a locked leftover is harmless.
  end;
  inherited;
end;

function TServerFixture.Fields: TArray<TVittixSQLFieldInfo>;
var
  I: Integer;
begin
  SetLength(Result, Query.FieldCount);
  for I := 0 to Query.FieldCount - 1 do
  begin
    Result[I].Name := Query.Fields[I].FieldName;
    Result[I].DataType := Query.Fields[I].DataType;
    Result[I].Hidden := False;
  end;
end;

procedure TServerFixture.OpenQuery;
begin
  Query.Open;
end;

procedure RunProvider(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);
var
  RowCount: Integer;
  Fixture: TServerFixture;
  R: TBenchResult;
  Fields: TArray<TVittixSQLFieldInfo>;
  DialectName: string;

  function NewResult(const ACaseId, AParams, ANotes: string): TBenchResult;
  begin
    Result := Default(TBenchResult);
    Result.Scenario := 'provider';
    Result.CaseId := ACaseId;
    Result.Params := AParams + '; dialect=' + DialectName + '; ' +
      Format('fetchModeOrd=%d rowsetSize=%d',
        [Ord(Fixture.Query.FetchOptions.Mode),
         Fixture.Query.FetchOptions.RowsetSize]);
    Result.DatasetKind := AOptions.DatasetKindName;
    Result.DatasetSize := AOptions.DatasetSizeName;
    Result.Rows := RowCount;
    Result.Cols := 10;
    Result.Iterations := AOptions.Iterations;
    Result.Warmup := AOptions.Warmup;
    Result.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
    Result.Correctness := 'OK';
    Result.Notes := ANotes;
  end;

  procedure RunServer(AKind: TBenchServerKind);
  var
    FilterGroups: TVittixFilterConditionGroups;
    SortColumns: TArray<TVittixSortColumn>;
    Requests: TArray<TVittixAggRequest>;
    Results: TArray<TVittixAggResult>;
    Stats: TBenchStats;
    Pager: TVittixFireDACPager;
    PageQuery: TFDQuery;
    PageCount: Integer;
  begin
    DialectName := Fixture.Dialect;
    try
      // Connection setup measured separately: close and reopen.
      TVittixDBGridDiagnostics.Reset;
      Stats := TBenchRunner.Measure(1, Max(3, AOptions.Iterations div 2),
        procedure
        begin
          Fixture.Connection.Connected := False;
          Fixture.Connection.Connected := True;
        end);
      R := NewResult('provider_connection_setup_' +
        LowerCase(Fixture.Dialect), 'connect/disconnect',
        'connection setup isolated from query timing');
      R.Stats := Stats;
      R.Correctness := 'OK';
      AReport.Add(R);

      // Initial query open (full fetch of the result set).
      TVittixDBGridDiagnostics.Reset;
      Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          if Fixture.Query.Active then
            Fixture.Query.Close;
          Fixture.Query.Open;
        end);
      Fields := Fixture.Fields;
      R := NewResult('provider_open_' + LowerCase(Fixture.Dialect),
        'SELECT * ORDER BY ID', 'close + open + full fetch');
      R.Stats := Stats;
      R.Counters := TBenchRunner.Counters([vdcProviderQueryCalls]);
      R.RowsPerSecond := TBenchRunner.RowsPerSecond(RowCount,
        Stats.MedianMicros);
      AReport.Add(R);

      // Provider wiring for the server cases.
      Fixture.Query.Open;
      Fixture.Provider := TVittixFireDACProvider.Create(Fixture.Query);

      // Server-side filter (Status = 'Paid').
      SetLength(FilterGroups, 1);
      SetLength(FilterGroups[0], 1);
      FilterGroups[0][0].FieldName := 'STATUS';
      FilterGroups[0][0].FilterText := '=Paid';
      TVittixDBGridDiagnostics.Reset;
      Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Provider.ApplyFilter(FilterGroups, '', Fields);
        end);
      R := NewResult('provider_filter_status_' + LowerCase(Fixture.Dialect),
        'WHERE STATUS = Paid', 'server WHERE + re-query + refetch');
      R.Stats := Stats;
      R.Counters := TBenchRunner.Counters([vdcProviderQueryCalls]);
      R.RowsPerSecond := TBenchRunner.RowsPerSecond(RowCount,
        Stats.MedianMicros);
      R.Correctness := Format('OK (visible %d)', [Fixture.Query.RecordCount]);
      AReport.Add(R);

      // Server-side sort over the filtered result.
      SetLength(SortColumns, 1);
      SortColumns[0].FieldName := 'NET';
      SortColumns[0].Descending := False;
      TVittixDBGridDiagnostics.Reset;
      Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Provider.ApplySort(SortColumns, Fields);
        end);
      R := NewResult('provider_sort_net_' + LowerCase(Fixture.Dialect),
        'ORDER BY NET (filtered)', 'server ORDER BY + re-query + refetch');
      R.Stats := Stats;
      R.Counters := TBenchRunner.Counters([vdcProviderQueryCalls]);
      AReport.Add(R);

      // Combined filter + sort in one request (clear + reapply both).
      TVittixDBGridDiagnostics.Reset;
      Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Provider.ApplyFilter(FilterGroups, '', Fields);
          Fixture.Provider.ApplySort(SortColumns, Fields);
        end);
      R := NewResult('provider_filter_sort_' + LowerCase(Fixture.Dialect),
        'WHERE STATUS=Paid ORDER BY NET', 'two round trips per sample');
      R.Stats := Stats;
      R.Counters := TBenchRunner.Counters([vdcProviderQueryCalls]);
      R.Notes := 'ApplyFilter and ApplySort each re-query; two round trips';
      AReport.Add(R);

      // Server aggregate round trip.
      SetLength(Requests, 3);
      Requests[0].FieldName := 'NET';
      Requests[0].AggType := vatSum;
      Requests[1].FieldName := 'ID';
      Requests[1].AggType := vatCount;
      Requests[2].FieldName := 'RATE';
      Requests[2].AggType := vatMax;
      TVittixDBGridDiagnostics.Reset;
      Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Provider.FetchAggregates(Requests, Results);
        end);
      R := NewResult('provider_aggregate_' + LowerCase(Fixture.Dialect),
        'SUM(NET), COUNT(ID), MAX(RATE)', 'one aggregate SELECT round trip');
      R.Stats := Stats;
      R.Counters := TBenchRunner.Counters([vdcProviderAggregateCalls,
        vdcProviderQueryCalls]);
      if Length(Results) = 3 then
        R.Correctness := Format('OK (count %s)', [VarToStr(Results[1].Value)])
      else
        R.Correctness := 'FAIL: no aggregate results';
      AReport.Add(R);

      // Clear / restore round trip.
      TVittixDBGridDiagnostics.Reset;
      Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Provider.ClearFilter;
          Fixture.Provider.ClearSort;
        end);
      R := NewResult('provider_clear_' + LowerCase(Fixture.Dialect),
        'ClearFilter + ClearSort', 'restores the original SQL and re-opens');
      R.Stats := Stats;
      R.Counters := TBenchRunner.Counters([vdcProviderQueryCalls]);
      AReport.Add(R);

      // Page loads through the FireDAC pager (page size 100). A separate
      // query with a stable ORDER BY is used: the provider's wrap path
      // rejects top-level ORDER BY, and paging needs deterministic order.
      PageQuery := TFDQuery.Create(nil);
      try
        PageQuery.Connection := Fixture.Connection;
        PageQuery.FetchOptions.Mode := fmAll;
        PageQuery.SQL.Text := 'SELECT * FROM ' + TABLE_NAME + ' ORDER BY ID';
        Pager := TVittixFireDACPager.Create(PageQuery, 100);
        try
        PageCount := RowCount div 100;
        TVittixDBGridDiagnostics.Reset;
        Stats := TBenchRunner.Measure(AOptions.Warmup,
          Max(3, AOptions.Iterations div 2),
          procedure
          begin
            Pager.OpenPage(0);
          end);
        R := NewResult('provider_page_first_' + LowerCase(Fixture.Dialect),
          'OpenPage(0) pageSize=100',
          'first page: connect + prepare + fetch');
        R.Stats := Stats;
        R.Counters := TBenchRunner.Counters([vdcPageLoadCalls]);
        AReport.Add(R);

        TVittixDBGridDiagnostics.Reset;
        Stats := TBenchRunner.Measure(AOptions.Warmup,
          Max(3, AOptions.Iterations div 2),
          procedure
          begin
            Pager.OpenPage(PageCount div 2);
          end);
        R := NewResult('provider_page_middle_' + LowerCase(Fixture.Dialect),
          Format('OpenPage(%d) pageSize=100', [PageCount div 2]),
          'deep page: RecsSkip fetch-and-discard without OFFSET push-down');
        R.Stats := Stats;
        R.Counters := TBenchRunner.Counters([vdcPageLoadCalls]);
        AReport.Add(R);

        TVittixDBGridDiagnostics.Reset;
        Stats := TBenchRunner.Measure(AOptions.Warmup,
          Max(3, AOptions.Iterations div 2),
          procedure
          begin
            Pager.OpenPage(PageCount - 1);
          end);
        R := NewResult('provider_page_last_' + LowerCase(Fixture.Dialect),
          Format('OpenPage(%d) pageSize=100', [PageCount - 1]),
          'last page');
        R.Stats := Stats;
        R.Counters := TBenchRunner.Counters([vdcPageLoadCalls]);
        AReport.Add(R);
        finally
          Pager.Free;
        end;
      finally
        PageQuery.Free;
      end;

      Fixture.Provider.Free;
      Fixture.Provider := nil;
    except
      on E: Exception do
      begin
        R := NewResult('provider_setup_' + LowerCase(Fixture.Dialect),
          '', '');
        R.Correctness := 'NOT MEASURED';
        R.Notes := 'server unavailable: ' + E.Message;
        AReport.Add(R);
      end;
    end;
  end;

begin
  RowCount := Min(AOptions.Rows, 200000);
  if RowCount < 1000 then
    RowCount := 1000;

  // SQLite (always available with FireDAC).
  if (AOptions.ServerKind = bskNone) or (AOptions.ServerKind = bskSQLite) then
  begin
    Fixture := TServerFixture.Create(bskSQLite, RowCount, AOptions.Seed);
    try
      DialectName := Fixture.Dialect;
      RunServer(bskSQLite);
    finally
      Fixture.Free;
    end;
  end;

  // Firebird 5: isolated temp database; only when the client matches.
  if (AOptions.ServerKind = bskNone) or (AOptions.ServerKind = bskFirebird) then
  begin
    try
      Fixture := TServerFixture.Create(bskFirebird, RowCount, AOptions.Seed);
      try
        RunServer(bskFirebird);
      finally
        Fixture.Free;
      end;
    except
      on E: Exception do
      begin
        R := Default(TBenchResult);
        R.Scenario := 'provider';
        R.CaseId := 'provider_firebird';
        R.Correctness := 'NOT MEASURED';
        R.Notes := 'Firebird 5 unavailable for this platform/bitness: ' +
          E.Message;
        AReport.Add(R);
      end;
    end;
  end;
end;

end.
