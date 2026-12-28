unit Vittix.DBGrid.Provider.FireDAC;

{$REGION 'Documentation'}
/// <summary>
/// FireDAC implementation of IVittixDataProvider: pushes the grid's filter
/// groups and sort columns into a TFDQuery as parameterized WHERE / ORDER
/// BY clauses wrapped around the application's original SQL:
///
///   SELECT * FROM ( original SQL ) VITTIX_SUB WHERE ... ORDER BY ...
///
/// The original SQL text and the application's own parameter values are
/// remembered and restored by RestoreOriginal (controller teardown,
/// dataset change, mode switch) and after a failed re-query. Queries that
/// cannot be wrapped safely are rejected by CanHandle: commands
/// (EXEC/CALL), UNION queries, and SQL with a top-level ORDER BY or
/// semicolon - the wrapper would change their meaning, so those fall back
/// to client-side filtering instead.
///
/// The current record is preserved across a re-query by locating the
/// previously-current row through its first fields (best effort; the grid
/// goes to the first record when the row is filtered out).
///
/// This unit lives outside the core runtime package so the core does not
/// hard-depend on FireDAC; it is delivered in the
/// VittixDBGridControllerFD package.
/// </summary>
{$ENDREGION}

interface

uses
  System.Classes,
  System.SysUtils,
  System.Variants,
  Data.DB,
  Data.FmtBcd,
  FireDAC.Comp.Client,
  FireDAC.Comp.DataSet,
  FireDAC.Stan.Intf,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Exact.Aggregation;

type
  { Forward declaration: the query-lifetime watcher (see TVittixQueryWatch). }
  TVittixFireDACProvider = class;

  /// <summary>Internal TComponent shim so the provider can observe the
  /// lifetime of the application's query. TInterfacedObject cannot receive
  /// FreeNotification directly (that API is TComponent-only); the watcher
  /// is registered on the query and nils the provider's FQuery reference
  /// when the query is destroyed first. The watcher has no owner - it is
  /// created by the provider and freed by its destructor, so it always
  /// outlives the notification registration.</summary>
  TVittixQueryWatch = class(TComponent)
  protected
    FProvider: TVittixFireDACProvider;
  public
    procedure Notification(AComponent: TComponent;
      Operation: TOperation); override;
  end;

  /// <summary>IVittixDataProvider for TFDQuery (and simple TFDTable
  /// usage). Construct with the query the grid is bound to; the provider
  /// never takes ownership of the query and observes its destruction
  /// through TVittixQueryWatch, so destroying the query first leaves the
  /// provider inert (no dangling reference) instead of crashing later.</summary>
  TVittixFireDACProvider = class(TInterfacedObject,
    IVittixDataProvider, IVittixExactAggregateProvider, IVittixExactFilterProvider,
    IVittixDataScopeProvider, IVittixScopedAggregateProvider,
    IVittixBoundDataProvider)
  private type
    TWideAggregateResult = record
      FieldName: string;
      AggType: TVittixAggregationType;
      Value: Variant;
      Count, NullCount: Int64;
    end;
  private
    FQuery: TFDQuery;
    FQueryWatch: TVittixQueryWatch;
    FOriginalSQL: string;
    // SQL text as last written by this provider; anything else on the query
    // was put there by the application.
    FWrittenSQL: string;
    FOriginalParams: TArray<TVittixSQLParam>;
    FOriginalMacros: TArray<TVittixSQLParam>;
    FAppParamsSaved: Boolean;
    FLastWhere: string;
    FLastOrderBy: string;
    FLastFallbackReason: string;
    FFilterActive: Boolean;
    FSortActive: Boolean;
    FLastFilterParams: TVittixSQLParams;
    FAggQuery: TFDQuery;
    // Record preservation across a re-query: values of the first fields
    FKeyFields: string;
    FKeyValues: Variant;

    function FetchAggregateValues(const ARequests: TArray<TVittixAggRequest>;
      out AResults: TArray<TWideAggregateResult>): Boolean;
    procedure AdoptApplicationSQL;
    function TryReopen(const ASQL: string; const AParams: TVittixSQLParams): Boolean;
    function CreateAggregateScope(AScope: TVittixDataScope): TVittixFireDACProvider;
    procedure QueryDestroyed;
    procedure RequireBrowseState;
    function Dialect: TVittixSQLDialect;
    function DialectName: string;
    function CheckWrappable(const ASQL: string; out AReason: string): Boolean;
    function FieldsInfo: TArray<TVittixSQLFieldInfo>;
    function NumericDomains: TArray<TVittixSQLNumericDomain>;
    procedure SaveAppParams;
    procedure RefreshAppContext;
    procedure CopyCurrentScopeParams(AQuery: TFDQuery);
    function ScopeSourceMatches(out AReason: string): Boolean;
    function FilterParamsCollide(const AParams: TVittixSQLParams; out AReason: string): Boolean;
    procedure RestoreAppParams(AQuery: TFDQuery);
    function WrappedSQL(const AWhere, AOrderBy: string): string;
    procedure ApplyWrappedSQL(const AWhere, AOrderBy: string;
      const AParams: TVittixSQLParams);
    procedure BindParams(AQuery: TFDQuery; const AParams: TVittixSQLParams);
    procedure ApplySQL(const ANewSQL: string; const AParams: TVittixSQLParams;
      AOwnParams: Boolean);
    procedure SaveCurrentRecordKey;
    procedure RestoreCurrentRecordKey;
    procedure ReopenOriginal;
    procedure ApplyCleared(const ASQL: string; const AParams: TVittixSQLParams;
      AOwnParams: Boolean);
  public
    constructor Create(AQuery: TFDQuery);
    destructor Destroy; override;

    { IVittixDataProvider }
    function IsBoundTo(ADataSet: TDataSet): Boolean;
    function CanHandle(ADataSet: TDataSet): Boolean;
    function ApplyFilter(const AGroups: TVittixFilterConditionGroups;
      const AGlobalSearch: string;
      const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
    function CanApplyExactFilter(const AGroups: TVittixFilterConditionGroups;
      const AGlobalSearch: string; const AFields: TArray<TVittixSQLFieldInfo>;
      out AReason: string): Boolean;
    function ApplyExactFilter(const AGroups: TVittixFilterConditionGroups;
      const AGlobalSearch: string;
      const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
    function ApplySort(const ASortColumns: TArray<TVittixSortColumn>;
      const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
    procedure ClearFilter;
    procedure ClearSort;
    procedure RestoreOriginal;
    function FetchAggregates(const ARequests: TArray<TVittixAggRequest>;
      out AResults: TArray<TVittixAggResult>): Boolean;
    function FetchExactAggregates(
      const ARequests: TArray<TVittixAggRequest>;
      out AResults: TArray<TVittixExactAggResult>): Boolean;
    function OpenDataScope(ADataSet: TDataSet; AScope: TVittixDataScope;
      const AContinue: TFunc<Boolean>; out AResult: TDataSet; out AReason: string): Boolean;
    function CanAggregateScope(ADataSet: TDataSet; AScope: TVittixDataScope;
      out AReason: string): Boolean;
    function FetchScopedAggregates(AScope: TVittixDataScope;
      const ARequests: TArray<TVittixAggRequest>; out AResults: TArray<TVittixAggResult>): Boolean;
    function FetchScopedExactAggregates(AScope: TVittixDataScope;
      const ARequests: TArray<TVittixAggRequest>; out AResults: TArray<TVittixExactAggResult>): Boolean;
    function GetLastSQLWhere: string;
    function GetLastSQLOrderBy: string;
    function GetLastFallbackReason: string;
    function GetDialectName: string;
  end;

implementation

uses
  Vittix.DBGrid.Mutations,
  System.StrUtils,
  FireDAC.Stan.Param,
  Vittix.DBGrid.Diagnostics;

{ TVittixQueryWatch }

procedure TVittixQueryWatch.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and Assigned(FProvider) and
     (AComponent = FProvider.FQuery) then
    FProvider.QueryDestroyed;
end;

{ TVittixFireDACProvider }

procedure TVittixFireDACProvider.QueryDestroyed;
begin
  // The application freed its query while this provider was still
  // referenced. Drop every reference into the freed object so neither the
  // interface methods nor this destructor can touch it, and drop the
  // aggregate query too (it borrowed FQuery.Connection).
  FQuery := nil;
  FOriginalSQL := '';
  FAppParamsSaved := False;
  FLastWhere := '';
  FLastOrderBy := '';
  FLastFallbackReason := '';
  FFilterActive := False;
  FSortActive := False;
  FreeAndNil(FAggQuery);
end;

constructor TVittixFireDACProvider.Create(AQuery: TFDQuery);
begin
  inherited Create;
  FQuery := AQuery;
  if Assigned(FQuery) then
  begin
    FQueryWatch := TVittixQueryWatch.Create(nil);
    FQueryWatch.FProvider := Self;
    FQuery.FreeNotification(FQueryWatch);
  end;
end;

destructor TVittixFireDACProvider.Destroy;
begin
  // Stop observing before touching anything else: when the query is gone
  // already the watcher has nilled FQuery and this destructor must not
  // try to restore SQL into a freed object.
  if Assigned(FQueryWatch) then
  begin
    if Assigned(FQuery) then
      FQuery.RemoveFreeNotification(FQueryWatch);
    FQueryWatch.FProvider := nil;
    FreeAndNil(FQueryWatch);
  end;
  // The provider can outlive a controller swap; never leave the app's
  // query carrying the wrapper SQL. During teardown this destructor runs
  // while the grid is being destroyed, so the restore must not re-open
  // the query (DisableControls/Open walk data links that may already be
  // freed) - closing first and restoring the SQL text is the guarantee
  // that matters here. A pending application edit takes precedence: leave
  // the active SQL/view intact rather than closing and cancelling its buffer.
  if Assigned(FQuery) and (FOriginalSQL <> '') and
    not (FQuery.State in dsEditModes) then
  begin
    // NOTE: FQuery.DataSource is deliberately left alone. On TFDQuery it
    // is the MASTER-DETAIL parameter source (TFDCustomQuery.DataSource
    // maps to MasterSource), not the grid's data source - nil-ing it here
    // severed the application's master-detail link permanently. Closing
    // the query is already guarded below.
    try
      FQuery.Close;
    except
    end;
    try
      FQuery.SQL.Text := FOriginalSQL;
      RestoreAppParams(FQuery);
    except
    end;
  end;
  FreeAndNil(FAggQuery);
  inherited;
end;

procedure TVittixFireDACProvider.RequireBrowseState;
begin
  if Assigned(FQuery) and (FQuery.State in dsEditModes) then
    raise EInvalidOp.Create('Post or cancel the query edit before changing provider SQL');
end;

function TVittixFireDACProvider.Dialect: TVittixSQLDialect;
begin
  Result := sdANSI;
  if not Assigned(FQuery) or not Assigned(FQuery.Connection) then
    Exit;
  case FQuery.Connection.RDBMSKind of
    TFDRDBMSKinds.Firebird: Result := sdFirebird;
    TFDRDBMSKinds.SQLite: Result := sdSQLite;
    TFDRDBMSKinds.MySQL: Result := sdMySQL;
    TFDRDBMSKinds.PostgreSQL: Result := sdPostgreSQL;
    TFDRDBMSKinds.MSSQL: Result := sdSQLServer;
  else
    Result := sdANSI;
  end;
end;

function TVittixFireDACProvider.DialectName: string;
begin
  case Dialect of
    sdFirebird: Result := 'Firebird';
    sdSQLite: Result := 'SQLite';
    sdMySQL: Result := 'MySQL';
    sdPostgreSQL: Result := 'PostgreSQL';
    sdSQLServer: Result := 'SQL Server';
  else
    Result := 'ANSI';
  end;
end;

function SanitizeSQLForKeywordScan(const ASQL: string): string;
var
  I, Len: Integer;
  InString, InLineComment, InBlockComment: Boolean;
begin
  // Strip string literals and comments and normalize all whitespace so the
  // keyword scan below sees only real SQL tokens. Without this, a keyword
  // inside '...' or a comment caused a false rejection, and a keyword
  // separated by CR/LF/TAB was missed entirely. Sanitizing also prevents a
  // semicolon inside a literal from looking like a multi-statement command.
  Result := '';
  Len := Length(ASQL);
  InString := False;
  InLineComment := False;
  InBlockComment := False;
  I := 1;
  while I <= Len do
  begin
    if InLineComment then
    begin
      if (ASQL[I] = #13) or (ASQL[I] = #10) then
      begin
        InLineComment := False;
        Result := Result + ' ';
      end;
      Inc(I);
      Continue;
    end;

    if InBlockComment then
    begin
      if (ASQL[I] = '*') and (I < Len) and (ASQL[I + 1] = '/') then
      begin
        InBlockComment := False;
        Result := Result + ' ';
        Inc(I, 2);
      end
      else
        Inc(I);
      Continue;
    end;

    if InString then
    begin
      if ASQL[I] = '''' then
      begin
        if (I < Len) and (ASQL[I + 1] = '''') then
          Inc(I, 2) // escaped quote inside the literal
        else
        begin
          InString := False;
          Result := Result + ' ';
          Inc(I);
        end;
      end
      else
        Inc(I);
      Continue;
    end;

    case ASQL[I] of
      '''':
        begin
          InString := True;
          Inc(I);
        end;
      '-':
        if (I < Len) and (ASQL[I + 1] = '-') then
        begin
          InLineComment := True;
          Inc(I, 2);
        end
        else
        begin
          Result := Result + ASQL[I];
          Inc(I);
        end;
      '/':
        if (I < Len) and (ASQL[I + 1] = '*') then
        begin
          InBlockComment := True;
          Inc(I, 2);
        end
        else
        begin
          Result := Result + ASQL[I];
          Inc(I);
        end;
      #9, #10, #13, ' ':
        begin
          Result := Result + ' ';
          Inc(I);
        end;
    else
      Result := Result + ASQL[I];
      Inc(I);
    end;
  end;
end;

function StripOverGroups(const ASQL: string): string;
var
  I, J, K, Depth: Integer;
begin
  // Copies the sanitized SQL, dropping every "OVER ( ... )" group with its
  // balanced parentheses, so an ORDER BY INSIDE a window function does not
  // look like a top-level ORDER BY to the keyword scan. OVER without
  // parentheses (a named window reference) is left alone and may still
  // trip the ORDER BY scan - over-rejective by design, like the subquery
  // handling.
  Result := '';
  I := 1;
  while I <= Length(ASQL) do
  begin
    if (Copy(ASQL, I, 6) = ' OVER ') then
    begin
      J := I + 6;
      while (J <= Length(ASQL)) and (ASQL[J] = ' ') do
        Inc(J);
      if (J <= Length(ASQL)) and (ASQL[J] = '(') then
      begin
        Depth := 0;
        K := J;
        while K <= Length(ASQL) do
        begin
          if ASQL[K] = '(' then
            Inc(Depth)
          else if ASQL[K] = ')' then
          begin
            Dec(Depth);
            if Depth = 0 then
              Break;
          end;
          Inc(K);
        end;
        if (Depth = 0) and (K <= Length(ASQL)) then
        begin
          // Replace the whole group with one space (kept single by also
          // skipping the whitespace after the closing parenthesis).
          Result := Result + ' ';
          I := K + 1;
          while (I <= Length(ASQL)) and (ASQL[I] = ' ') do
            Inc(I);
          Continue;
        end;
      end;
    end;
    Result := Result + ASQL[I];
    Inc(I);
  end;
end;

function PortableScopeFields(Query: TFDQuery; out Reason: string): Boolean;
var I: Integer; Field: TField; K: TClass;
begin
  Result := False;
  for I := 0 to Query.FieldCount - 1 do
  begin
    Field := Query.Fields[I]; K := Field.ClassType;
    if (Field.FieldKind <> fkData) or
      ((K.QualifiedClassName <> 'Data.DB.' + K.ClassName) and
       not IsTrustedStoredNumericField(Field)) then
    begin
      Reason := 'Independent SQL scopes require stored native field accessors';
      Exit;
    end;
  end;
  Reason := ''; Result := True;
end;

function IsReadScopeSQL(const SQL: string; out Reason: string): Boolean;
var UpperSQL: string;
begin
  UpperSQL := ' ' + UpperCase(Trim(SanitizeSQLForKeywordScan(SQL))) + ' ';
  while UpperSQL.Contains('  ') do UpperSQL := UpperSQL.Replace('  ', ' ');
  Result := UpperSQL.StartsWith(' SELECT ') and not UpperSQL.Contains(';') and
    not UpperSQL.Contains(' INTO ') and not UpperSQL.Contains(' INSERT ') and
    not UpperSQL.Contains(' UPDATE ') and not UpperSQL.Contains(' DELETE ') and
    not UpperSQL.Contains(' MERGE ');
  if Result then Reason := ''
  else Reason := 'Full SQL scopes require a single read-only SELECT';
end;

function TVittixFireDACProvider.CheckWrappable(const ASQL: string;
  out AReason: string): Boolean;
var
  UpperSQL: string;
begin
  Result := False;

  if Trim(ASQL) = '' then
  begin
    AReason := 'the query has no SQL text';
    Exit;
  end;

  // Safety over cleverness: any of these shapes would change meaning
  // inside "SELECT * FROM ( ... )", so they fall back to the client.
  // Whitespace is normalized and literals/comments are stripped first, so
  // "FROM t<CRLF>ORDER BY x" and "ORDER<TAB>BY" are still detected, while a
  // keyword inside a string or comment no longer causes a false reject.
  // Collapse runs after the scan so leading/trailing/multiple spaces match
  // the " KEYWORD " shape exactly.
  UpperSQL := ' ' + UpperCase(Trim(SanitizeSQLForKeywordScan(ASQL))) + ' ';
  while UpperSQL.Contains('  ') do
    UpperSQL := UpperSQL.Replace('  ', ' ');

  // Window-function ORDER BYs are legal inside the wrapper; a real
  // top-level ORDER BY is not. Strip the OVER ( ... ) groups first so
  // ROW_NUMBER() OVER (ORDER BY id) no longer trips the ORDER BY scan.
  UpperSQL := StripOverGroups(UpperSQL);

  if UpperSQL.Contains(' UNION ') then
  begin
    AReason := 'the query contains UNION';
    Exit;
  end;

  // A SQL Server CTE must stay the first statement of the batch; the
  // derived-table wrapper would turn "WITH x AS (...) SELECT ..." into
  // invalid SQL, so those queries fall back to the client engine. (Other
  // dialects accept a WITH inside a subquery, and a WITH on a table hint
  // like WITH (NOLOCK) is legal inside the wrapper, so the check is
  // dialect- and position-specific on purpose.)
  if (Dialect = sdSQLServer) and UpperSQL.StartsWith(' WITH ', True) then
  begin
    AReason := 'the query is a CTE (WITH), which SQL Server cannot wrap in a ' +
      'derived table';
    Exit;
  end;

  if UpperSQL.Contains(' ORDER BY ') then
  begin
    // Over-rejective by design: an ORDER BY inside a subquery also trips
    // this, but guessing top-level structure is riskier than declining.
    AReason := 'the query contains ORDER BY';
    Exit;
  end;

  if UpperSQL.Contains(';') then
  begin
    AReason := 'the query contains a semicolon (multi-statement)';
    Exit;
  end;

  if UpperSQL.Contains(' EXEC ') or UpperSQL.Contains(' EXECUTE ') or
     UpperSQL.Contains(' CALL ') or
     UpperSQL.StartsWith(' EXEC ', True) or
     UpperSQL.StartsWith(' EXECUTE ', True) or
     UpperSQL.StartsWith(' CALL ', True) then
  begin
    AReason := 'the query is a stored procedure command';
    Exit;
  end;

  Result := True;
end;

function TVittixFireDACProvider.IsBoundTo(ADataSet: TDataSet): Boolean;
begin
  Result := Assigned(FQuery) and (ADataSet = FQuery);
end;

function TVittixFireDACProvider.CanHandle(ADataSet: TDataSet): Boolean;
var
  Reason, SQL: string;
begin
  Result := False;
  FLastFallbackReason := '';
  if not Assigned(FQuery) or (ADataSet <> FQuery) then
  begin
    FLastFallbackReason := 'the provider is not bound to this dataset';
    Exit;
  end;
  AdoptApplicationSQL;
  // While a server sort or filter is live, FQuery holds this provider's own
  // wrapper (ORDER BY included); what gets wrapped again is the original.
  SQL := FOriginalSQL;
  if SQL = '' then SQL := FQuery.SQL.Text;
  Result := CheckWrappable(SQL, Reason);
  if not Result then
    FLastFallbackReason := Reason;
end;

function TVittixFireDACProvider.FieldsInfo: TArray<TVittixSQLFieldInfo>;
var
  I: Integer;
begin
  SetLength(Result, 0);
  if not Assigned(FQuery) then
    Exit;
  for I := 0 to FQuery.Fields.Count - 1 do
  begin
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)].Name := FQuery.Fields[I].FieldName;
    Result[High(Result)].DataType := FQuery.Fields[I].DataType;
  end;
end;

function TVittixFireDACProvider.NumericDomains: TArray<TVittixSQLNumericDomain>;
var
  I, Index: Integer;
  Field: TField;
begin
  SetLength(Result, 0);
  if not Assigned(FQuery) then Exit;
  for I := 0 to FQuery.Fields.Count - 1 do
  begin
    Field := FQuery.Fields[I];
    if not (Field.DataType in [ftBCD, ftFMTBcd]) or
       not IsTrustedStoredNumericField(Field) then Continue;
    Index := Length(Result);
    SetLength(Result, Index + 1);
    Result[Index].FieldName := Field.FieldName;
    Result[Index].Scale := Field.Size;
    if Field is TFMTBCDField then
      Result[Index].Precision := TFMTBCDField(Field).Precision
    else if Field is TBCDField then
      Result[Index].Precision := TBCDField(Field).Precision;
  end;
end;

procedure TVittixFireDACProvider.SaveAppParams;
var
  I: Integer;
begin
  // FireDAC re-derives the Params collection from the SQL text; the
  // application's own parameter values must survive the wrap. The same
  // holds for the Macros collection (!macro references are re-parsed from
  // the new SQL text and the application's macro VALUES are lost), so both
  // are snapshotted here and restored by name after every SQL rewrite.
  SetLength(FOriginalParams, 0);
  SetLength(FOriginalMacros, 0);
  if not Assigned(FQuery) then
    Exit;
  for I := 0 to FQuery.Params.Count - 1 do
  begin
    SetLength(FOriginalParams, Length(FOriginalParams) + 1);
    FOriginalParams[High(FOriginalParams)].Name := FQuery.Params[I].Name;
    FOriginalParams[High(FOriginalParams)].Value := FQuery.Params[I].Value;
    FOriginalParams[High(FOriginalParams)].DataType := FQuery.Params[I].DataType;
  end;
  for I := 0 to FQuery.Macros.Count - 1 do
  begin
    SetLength(FOriginalMacros, Length(FOriginalMacros) + 1);
    FOriginalMacros[High(FOriginalMacros)].Name := FQuery.Macros[I].Name;
    FOriginalMacros[High(FOriginalMacros)].Value := FQuery.Macros[I].Value;
    // The macro DataType re-derives from the SQL text; only the value
    // needs to survive.
    FOriginalMacros[High(FOriginalMacros)].DataType := ftUnknown;
  end;
  FAppParamsSaved := True;
end;

procedure TVittixFireDACProvider.RefreshAppContext;
var I: Integer; P: TFDParam; M: TFDMacro;
begin
  if (FQuery = nil) or not FAppParamsSaved then Exit;
  for I := 0 to High(FOriginalParams) do
  begin
    P := FQuery.Params.FindParam(FOriginalParams[I].Name);
    if P = nil then Continue;
    FOriginalParams[I].Value := P.Value;
    FOriginalParams[I].DataType := P.DataType;
  end;
  for I := 0 to High(FOriginalMacros) do
  begin
    M := FQuery.Macros.FindMacro(FOriginalMacros[I].Name);
    if M <> nil then FOriginalMacros[I].Value := M.Value;
  end;
end;

procedure TVittixFireDACProvider.CopyCurrentScopeParams(AQuery: TFDQuery);
var I: Integer; P: TFDParam; M: TFDMacro;
begin
  for I := 0 to AQuery.Params.Count - 1 do
  begin
    P := FQuery.Params.FindParam(AQuery.Params[I].Name);
    if P = nil then raise EVittixDataScopeError.Create('An application scope parameter is missing');
    AQuery.Params[I].Assign(P);
  end;
  for I := 0 to AQuery.Macros.Count - 1 do
  begin
    M := FQuery.Macros.FindMacro(AQuery.Macros[I].Name);
    if M = nil then raise EVittixDataScopeError.Create('An application scope macro is missing');
    AQuery.Macros[I].Assign(M);
  end;
end;

function TVittixFireDACProvider.ScopeSourceMatches(out AReason: string): Boolean;
var Expected: string;
begin
  Result := False; AReason := '';
  if FQuery = nil then begin AReason := 'The scope query was destroyed'; Exit end;
  if FOriginalSQL = '' then Exit(True);
  Expected := FOriginalSQL;
  if FFilterActive or FSortActive then Expected := WrappedSQL(FLastWhere, FLastOrderBy);
  Result := Trim(FQuery.SQL.Text) = Trim(Expected);
  if not Result then AReason := 'Application SQL changed; reset the provider before replacing its base query';
end;

function TVittixFireDACProvider.FilterParamsCollide(const AParams: TVittixSQLParams;
  out AReason: string): Boolean;
var I, J: Integer;
begin
  AReason := ''; Result := False;
  for I := 0 to High(AParams) do
    if FAppParamsSaved then
    begin
      for J := 0 to High(FOriginalParams) do
        if SameText(AParams[I].Name, FOriginalParams[J].Name) then
        begin
          AReason := 'A generated filter parameter collides with an application parameter';
          Exit(True);
        end;
    end
    else if FQuery.Params.FindParam(AParams[I].Name) <> nil then
    begin
      AReason := 'A generated filter parameter collides with an application parameter';
      Exit(True);
    end;
end;

procedure TVittixFireDACProvider.RestoreAppParams(AQuery: TFDQuery);
var
  I: Integer;
  Macro: TFDMacro;
begin
  BindParams(AQuery, FOriginalParams);
  // ... and the saved macro values to the re-parsed !macro references.
  for I := 0 to High(FOriginalMacros) do
  begin
    Macro := AQuery.Macros.FindMacro(FOriginalMacros[I].Name);
    if Macro <> nil then
      Macro.Value := FOriginalMacros[I].Value;
  end;
end;

function TVittixFireDACProvider.WrappedSQL(const AWhere,
  AOrderBy: string): string;
begin
  Result := 'SELECT * FROM (' + sLineBreak + FOriginalSQL + sLineBreak +
    ') VITTIX_SUB';
  if AWhere <> '' then
    Result := Result + sLineBreak + 'WHERE ' + AWhere;
  if AOrderBy <> '' then
    Result := Result + sLineBreak + 'ORDER BY ' + AOrderBy;
end;

function UnstableLocateFieldType(AType: TFieldType): Boolean;
begin
  // Field types whose variant Locate comparison is unreliable: BLOB/memo
  // values do not match through Locate, and float/datetime values can
  // drift through variant conversions between save and restore.
  Result := AType in [ftBlob, ftOraBlob, ftOraClob, ftMemo, ftWideMemo,
    ftFmtMemo, ftGraphic, ftFloat, ftSingle, ftExtended, ftDate, ftTime,
    ftDateTime, ftTimeStamp];
end;

procedure TVittixFireDACProvider.SaveCurrentRecordKey;
var
  I, MaxFields: Integer;
  Values: TArray<Variant>;
  Names: string;

  procedure Collect(AField: TField);
  begin
    // A NULL inside a Locate key does not match reliably.
    if AField.IsNull then
      Exit;
    SetLength(Values, Length(Values) + 1);
    Values[High(Values)] := AField.Value;
    if Names <> '' then
      Names := Names + ';';
    Names := Names + AField.FieldName;
  end;

begin
  // Best-effort record preservation: remember a few NON-NULL field values
  // of the current row and Locate them after the re-query. Primary-key
  // fields (pfInKey) are preferred because locating on them is exact even
  // when non-key columns repeat; otherwise the first few fields are used,
  // skipping the types listed in UnstableLocateFieldType.
  FKeyFields := '';
  FKeyValues := Null;
  if not Assigned(FQuery) or not FQuery.Active or FQuery.IsEmpty then
    Exit;

  for I := 0 to FQuery.Fields.Count - 1 do
    if pfInKey in FQuery.Fields[I].ProviderFlags then
      Collect(FQuery.Fields[I]);

  if Names = '' then
  begin
    MaxFields := FQuery.Fields.Count;
    if MaxFields > 6 then
      MaxFields := 6;
    for I := 0 to MaxFields - 1 do
      if not UnstableLocateFieldType(FQuery.Fields[I].DataType) then
        Collect(FQuery.Fields[I]);
  end;

  if Names = '' then
    Exit;
  FKeyFields := Names;
  FKeyValues := VarArrayOf(Values);
end;

procedure TVittixFireDACProvider.RestoreCurrentRecordKey;
begin
  if (FKeyFields = '') or VarIsNull(FKeyValues) then
    Exit;
  try
    if not FQuery.Locate(FKeyFields, FKeyValues, []) then
      FQuery.First;
  except
    // Locate is a convenience; never break the re-query over it.
    try FQuery.First; except end;
  end;
  FKeyFields := '';
  FKeyValues := Null;
end;

procedure TVittixFireDACProvider.BindParams(AQuery: TFDQuery;
  const AParams: TVittixSQLParams);
var
  I: Integer;
  P: TFDParam;
  Native: TBcd;
  Precision, Scale: Integer;
begin
  // The single binding path for every provider query (main fetch and
  // aggregates alike): re-parsed :Name placeholders get the filter
  // parameter's DataType then Value. Values never enter the SQL text.
  for I := 0 to High(AParams) do
  begin
    P := AQuery.Params.FindParam(AParams[I].Name);
    if P <> nil then
    begin
      // SQL rewrites can reuse a parameter name with a different numeric
      // type. Do not retain decimal scale when the next request is integral.
      P.Clear;
      P.DataType := ftUnknown;
      P.Precision := 0;
      P.NumericScale := 0;
      if AParams[I].DataType = ftFMTBcd then
      begin
        Native := VarToBcd(AParams[I].Value);
        if not TryValidateExactBcd(Native, Precision, Scale) then
          raise EVittixProviderError.Create('Invalid native numeric SQL parameter');
        P.DataType := ftFMTBcd;
        P.Precision := Precision;
        P.NumericScale := Scale;
        P.AsFMTBCD := Native;
      end
      else
      begin
        P.DataType := AParams[I].DataType;
        P.Value := AParams[I].Value;
      end;
    end;
  end;
end;

procedure TVittixFireDACProvider.ApplySQL(const ANewSQL: string;
  const AParams: TVittixSQLParams; AOwnParams: Boolean);
var
  DiagScope: TVittixDiagScope;
begin
  RequireBrowseState;
  // Opening the (replaced) SQL is the point of the operation whether or
  // not the application had the query open before it.
  TVittixDBGridDiagnostics.Inc(vdcProviderQueryCalls);
  DiagScope := TVittixDiagScope.Start(vdtProviderElapsed);
  FQuery.DisableControls;
  try
    FQuery.Close;
    if not FAppParamsSaved then SaveAppParams else RefreshAppContext;
    FQuery.SQL.Text := ANewSQL;
    FWrittenSQL := FQuery.SQL.Text;
    RestoreAppParams(FQuery);
    if AOwnParams then
      BindParams(FQuery, AParams);
    FQuery.Open;
  finally
    FQuery.EnableControls;
    DiagScope.Stop;
  end;
end;

procedure TVittixFireDACProvider.ApplyWrappedSQL(const AWhere,
  AOrderBy: string; const AParams: TVittixSQLParams);
var
  SavedKeyFields: string;
  SavedKeyValues: Variant;
begin
  SaveCurrentRecordKey;
  SavedKeyFields := FKeyFields;
  SavedKeyValues := FKeyValues;
  FKeyFields := ''; // ApplySQL must not capture mid-wrap
  try
    try
      ApplySQL(WrappedSQL(AWhere, AOrderBy), AParams, True);
    except
      on E: Exception do
      begin
        // A failing query (syntax, connection) must leave the grid in its
        // previous state: the last filter and sort that worked, or the
        // original SQL when there were none or they fail too. Then the
        // error surfaces for OnProviderError handling.
        FLastFallbackReason := E.Message;
        if ((FLastWhere = '') and (FLastOrderBy = '')) or
           not TryReopen(WrappedSQL(FLastWhere, FLastOrderBy), FLastFilterParams) then
          ReopenOriginal;
        raise;
      end;
    end;
  finally
    FKeyFields := SavedKeyFields;
    FKeyValues := SavedKeyValues;
  end;
  RestoreCurrentRecordKey;
end;

procedure TVittixFireDACProvider.AdoptApplicationSQL;
begin
  // The application replaced the query's SQL while a server filter or sort
  // was in place. The new text is the base from now on: wrapping the old one
  // again would silently bring the previous query back.
  if not Assigned(FQuery) or (FOriginalSQL = '') or (FWrittenSQL = '') or
     (Trim(FQuery.SQL.Text) = Trim(FWrittenSQL)) then
    Exit;
  FOriginalSQL := '';
  FWrittenSQL := '';
  FAppParamsSaved := False;
  FOriginalParams := nil;
  FOriginalMacros := nil;
  FLastFilterParams := nil;
  FFilterActive := False;
  FSortActive := False;
  FLastWhere := '';
  FLastOrderBy := '';
end;

function TVittixFireDACProvider.TryReopen(const ASQL: string;
  const AParams: TVittixSQLParams): Boolean;
var
  DiagScope: TVittixDiagScope;
begin
  Result := False;
  if not Assigned(FQuery) or (FQuery.State in dsEditModes) then Exit;
  TVittixDBGridDiagnostics.Inc(vdcProviderQueryCalls);
  DiagScope := TVittixDiagScope.Start(vdtProviderElapsed);
  try
    try
      FQuery.DisableControls;
      try
        FQuery.Close;
        RefreshAppContext;
        FQuery.SQL.Text := ASQL;
        FWrittenSQL := FQuery.SQL.Text;
        RestoreAppParams(FQuery);
        BindParams(FQuery, AParams);
        FQuery.Open;
        Result := True;
      finally
        FQuery.EnableControls;
      end;
    except
      // Best effort only; the original error matters more.
      Result := False;
    end;
  finally
    DiagScope.Stop;
  end;
end;

procedure TVittixFireDACProvider.ReopenOriginal;
begin
  TryReopen(FOriginalSQL, nil);
end;

procedure TVittixFireDACProvider.ApplyCleared(const ASQL: string;
  const AParams: TVittixSQLParams; AOwnParams: Boolean);
begin
  // Called before the state is changed, so FLastWhere and FLastOrderBy still
  // describe the query that worked and can be put back if this one fails.
  try
    ApplySQL(ASQL, AParams, AOwnParams);
  except
    if not TryReopen(WrappedSQL(FLastWhere, FLastOrderBy), FLastFilterParams) then
      ReopenOriginal;
    RestoreCurrentRecordKey;
    raise;
  end;
end;

procedure TVittixFireDACProvider.RestoreOriginal;
begin
  RequireBrowseState;
  AdoptApplicationSQL;
  if not Assigned(FQuery) or (FOriginalSQL = '') then
  begin
    FFilterActive := False;
    FSortActive := False;
    FLastWhere := '';
    FLastOrderBy := '';
    Exit;
  end;
  SaveCurrentRecordKey;
  ReopenOriginal;
  RestoreCurrentRecordKey;
  FOriginalSQL := '';
  FAppParamsSaved := False;
  FFilterActive := False;
  FSortActive := False;
  FLastWhere := '';
  FLastOrderBy := '';
end;

function TVittixFireDACProvider.CanApplyExactFilter(
  const AGroups: TVittixFilterConditionGroups; const AGlobalSearch: string;
  const AFields: TArray<TVittixSQLFieldInfo>; out AReason: string): Boolean;
var
  G, C, I, OperatorIndex: Integer;
  Field: TField;
  Mode: TVittixFilterMatchMode;
  Needle, Where: string;
  Params: TVittixSQLParams;
  Truncated, Found: Boolean;
begin
  Result := False;
  AReason := '';
  if not CanHandle(FQuery) then
  begin
    AReason := FLastFallbackReason;
    Exit;
  end;
  if not FQuery.Active then
  begin
    AReason := 'exact server filtering requires active source fields';
    Exit;
  end;
  // Admission is deliberately bounded to native numeric relations and NULL.
  // Display text/global search require a separate backend collation contract.
  if AGlobalSearch <> '' then
  begin
    AReason := 'exact server global search has no verified display/collation contract';
    Exit;
  end;
  for G := 0 to High(AGroups) do
    for C := 0 to High(AGroups[G]) do
    begin
      if Trim(AGroups[G][C].FilterText) = '' then Continue;
      Field := FQuery.FindField(AGroups[G][C].FieldName);
      if (Field = nil) or (Field.FieldKind <> fkData) then
      begin
        AReason := 'exact server filtering requires a stored source field';
        Exit;
      end;
      Found := False;
      for I := 0 to High(AFields) do
        if SameText(AFields[I].Name, Field.FieldName) then
        begin
          // BuildWhere resolves the first matching metadata entry too.
          Found := AFields[I].DataType = Field.DataType;
          Break;
        end;
      if not Found then
      begin
        AReason := 'exact server field metadata differs from the source';
        Exit;
      end;
      Mode := vfmContains;
      if VittixFilterTryParseOperatorText(AGroups[G][C].FilterText,
        OperatorIndex, Needle) then
        Mode := VittixFilterOperatorDefinition(OperatorIndex).Mode;
      if not (Mode in [vfmIsNull, vfmIsNotNull]) then
      begin
        if not (Mode in [vfmGreaterThan, vfmGreaterOrEqual, vfmLessThan,
          vfmLessOrEqual, vfmBetween, vfmNotBetween]) or
          not IsTrustedStoredNumericField(Field) or
          not (Field.DataType in [ftShortint, ftByte, ftSmallint, ftWord,
            ftInteger, ftLongWord, ftLargeint, ftAutoInc, ftBCD, ftFMTBcd]) then
        begin
          AReason := 'exact server admission supports native integer/BCD relations and stored NULL tests';
          Exit;
        end;
      end
      else if not IsTrustedStoredNumericField(Field) then
      begin
        AReason := 'exact server NULL tests require a trusted stored native source';
        Exit;
      end;
    end;
  Result := TVittixSQLBuilder.BuildWhere(Dialect, AFields, NumericDomains,
    AGroups, '', Where, Params, AReason, Truncated);
  if Result then Result := not FilterParamsCollide(Params, AReason);
end;

function TVittixFireDACProvider.ApplyExactFilter(
  const AGroups: TVittixFilterConditionGroups; const AGlobalSearch: string;
  const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
var
  Reason: string;
begin
  Result := False;
  if not CanApplyExactFilter(AGroups, AGlobalSearch, AFields, Reason) then
  begin
    FLastFallbackReason := Reason;
    Exit;
  end;
  if FQuery.Filtered and ((Trim(FQuery.Filter) <> '') or
    Assigned(FQuery.OnFilterRecord)) then
  begin
    FLastFallbackReason := 'an application dataset filter requires client evaluation';
    Exit;
  end;
  Result := ApplyFilter(AGroups, AGlobalSearch, AFields);
end;

function TVittixFireDACProvider.ApplyFilter(
  const AGroups: TVittixFilterConditionGroups; const AGlobalSearch: string;
  const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
var
  Where, Reason: string;
  Params: TVittixSQLParams;
  EffectiveWhere: string;
  SearchTruncated: Boolean;
begin
  RequireBrowseState;
  Result := False;
  FLastFallbackReason := '';
  if not Assigned(FQuery) then
  begin
    FLastFallbackReason := 'no query bound';
    Exit;
  end;

  AdoptApplicationSQL;
  // The original SQL is snapshotted on the first server operation.
  if FOriginalSQL = '' then
  begin
    if not CheckWrappable(FQuery.SQL.Text, Reason) then
    begin
      FLastFallbackReason := Reason;
      Exit(False);
    end;
    FOriginalSQL := FQuery.SQL.Text;
  end;

  if (Length(AGroups) = 0) and (AGlobalSearch = '') then
  begin
    // Nothing to filter server-side: drop the WHERE (the sort stays).
    ClearFilter;
    Exit(True);
  end;

  if not TVittixSQLBuilder.BuildWhere(Dialect, AFields, NumericDomains, AGroups,
    AGlobalSearch, Where, Params, Reason, SearchTruncated) then
  begin
    FLastFallbackReason := Reason;
    Exit(False);
  end;

  if FilterParamsCollide(Params, Reason) then
  begin FLastFallbackReason := Reason; Exit(False) end;
  EffectiveWhere := Where;
  ApplyWrappedSQL(EffectiveWhere, FLastOrderBy, Params);
  // Assigned only after the re-query succeeded: a failing ApplyWrappedSQL
  // rolls the SQL back, and keeping the failing clause here would re-wrap
  // the next sort/clear/apply with it.
  FLastWhere := Where;
  FFilterActive := True;
  FLastFilterParams := Params;
  // The apply itself succeeded, but a global search capped at
  // GLOBAL_SEARCH_MAX_COLUMNS silently dropped columns; surface that
  // through the fallback reason instead of hiding it.
  if SearchTruncated then
    FLastFallbackReason := Format('global search covered only the first %d ' +
      'searchable text columns', [TVittixSQLBuilder.GLOBAL_SEARCH_MAX_COLUMNS]);
  Result := True;
end;

function TVittixFireDACProvider.ApplySort(
  const ASortColumns: TArray<TVittixSortColumn>;
  const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
var
  OrderBy, Reason: string;
begin
  RequireBrowseState;
  Result := False;
  FLastFallbackReason := '';
  if not Assigned(FQuery) then
  begin
    FLastFallbackReason := 'no query bound';
    Exit;
  end;

  AdoptApplicationSQL;
  if FOriginalSQL = '' then
  begin
    if not CheckWrappable(FQuery.SQL.Text, Reason) then
    begin
      FLastFallbackReason := Reason;
      Exit(False);
    end;
    FOriginalSQL := FQuery.SQL.Text;
  end;

  if Length(ASortColumns) = 0 then
  begin
    ClearSort;
    Exit(True);
  end;

  if not TVittixSQLBuilder.BuildOrderBy(Dialect, AFields, ASortColumns,
    OrderBy, Reason) then
  begin
    FLastFallbackReason := Reason;
    Exit(False);
  end;

  // A WHERE captured earlier stays part of the wrap; re-apply it with the
  // parameter values the filter application last used.
  ApplyWrappedSQL(FLastWhere, OrderBy, FLastFilterParams);
  // Assigned only after the re-query succeeded (see ApplyFilter).
  FLastOrderBy := OrderBy;
  FSortActive := True;
  Result := True;
end;

procedure TVittixFireDACProvider.ClearFilter;
begin
  RequireBrowseState;
  if not Assigned(FQuery) then
    Exit;
  FLastFallbackReason := '';
  AdoptApplicationSQL;
  if (FOriginalSQL = '') and (FLastWhere = '') then
    Exit;

  // Re-wrap without the WHERE (the ORDER BY survives).
  if FOriginalSQL = '' then
  begin
    FLastWhere := '';
    Exit;
  end;
  SaveCurrentRecordKey;
  if FLastOrderBy <> '' then
  begin
    // Re-wrap keeping the sort. The filter parameters no longer apply.
    ApplyCleared(WrappedSQL('', FLastOrderBy), nil, False);
  end
  else
  begin
    // No sort either: back to the plain original SQL.
    ApplyCleared(FOriginalSQL, nil, False);
    FOriginalSQL := '';
    FAppParamsSaved := False;
  end;
  FLastWhere := '';
  FFilterActive := False;
  RestoreCurrentRecordKey;
end;

procedure TVittixFireDACProvider.ClearSort;
begin
  RequireBrowseState;
  if not Assigned(FQuery) then
    Exit;
  FLastFallbackReason := '';
  AdoptApplicationSQL;
  if FOriginalSQL = '' then
  begin
    FLastOrderBy := '';
    FSortActive := False;
    Exit;
  end;
  SaveCurrentRecordKey;
  if FLastWhere <> '' then
    ApplyCleared(WrappedSQL(FLastWhere, ''), FLastFilterParams, True)
  else
  begin
    ApplyCleared(FOriginalSQL, nil, False);
    FOriginalSQL := '';
    FAppParamsSaved := False;
  end;
  FLastOrderBy := '';
  FSortActive := False;
  RestoreCurrentRecordKey;
end;

function TVittixFireDACProvider.FetchAggregateValues(
  const ARequests: TArray<TVittixAggRequest>;
  out AResults: TArray<TWideAggregateResult>): Boolean;
var
  I: Integer;
  Selects: TStringList;
  SQL: TStringBuilder;
  FieldName, Col: string;
  RowsField, NullCol, SourceField: TField;
  Rows, NonNull: Int64;
  Completed: TArray<TWideAggregateResult>;
  Dialect: TVittixSQLDialect;
  DiagScope: TVittixDiagScope;
begin
  Result := False;
  SetLength(AResults, 0);
  AdoptApplicationSQL;
  if (not Assigned(FQuery)) or (FOriginalSQL = '') then
    Exit;

  RefreshAppContext;
  TVittixDBGridDiagnostics.Inc(vdcProviderAggregateCalls);
  DiagScope := TVittixDiagScope.Start(vdtProviderElapsed);
  Dialect := Self.Dialect;
  Selects := TStringList.Create;
  SQL := TStringBuilder.Create('SELECT COUNT(*) AS AGG_ROWS');
  try
    for I := 0 to High(ARequests) do
    begin
      FieldName := ARequests[I].FieldName;
      Col := TVittixSQLBuilder.QuoteIdentifier(Dialect, FieldName);
      SourceField := FQuery.FindField(FieldName);
      if Assigned(SourceField) and
         (((ARequests[I].AggType in [vatSum, vatAvg]) and
           not (SourceField.DataType in [ftShortint, ftByte, ftSmallint, ftWord,
             ftInteger, ftLongWord, ftLargeint, ftAutoInc, ftCurrency, ftBCD,
             ftFMTBcd, ftFloat, ftSingle, ftExtended])) or
          ((ARequests[I].AggType in [vatMin, vatMax]) and
           not (SourceField.DataType in [ftShortint, ftByte, ftSmallint, ftWord,
             ftInteger, ftLongWord, ftLargeint, ftAutoInc, ftCurrency, ftBCD,
             ftFMTBcd, ftFloat, ftSingle, ftExtended, ftDate, ftTime, ftDateTime,
             ftTimeStamp, ftString, ftWideString, ftMemo, ftWideMemo,
             ftFixedChar, ftFixedWideChar]))) then
        Selects.Add(Format('NULL AS AGG_%d', [I]))
      else case ARequests[I].AggType of
        vatCount: Selects.Add('0'); // value handled by AGG_ROWS
        vatSum:   Selects.Add(Format('SUM(%s) AS AGG_%d', [Col, I]));
        vatAvg:
          // SQL Server truncates AVG of an integer column to an integer;
          // the client engine averages in floating point, so cast the
          // argument to keep the server AVG on the same scale.
          if Dialect = sdSQLServer then
            Selects.Add(Format('AVG(CAST(%s AS FLOAT)) AS AGG_%d', [Col, I]))
          else
            Selects.Add(Format('AVG(%s) AS AGG_%d', [Col, I]));
        vatMin:   Selects.Add(Format('MIN(%s) AS AGG_%d', [Col, I]));
        vatMax:   Selects.Add(Format('MAX(%s) AS AGG_%d', [Col, I]));
      else
        Selects.Add(Format('NULL AS AGG_%d', [I]));
      end;
      // NullCount mirrors the client aggregation engine: the number of
      // NULL values of the field inside the group, i.e.
      //   NullCount = COUNT(*) - COUNT(col)
      // COUNT skips NULLs, so this is exact for every aggregate type.
      Selects.Add(Format('COUNT(%s) AS AGG_%d_C', [Col, I]));
    end;

    for I := 0 to Selects.Count - 1 do
      if Selects[I] <> '0' then
        SQL.Append(', ' + Selects[I]);
    SQL.Append(' FROM (' + sLineBreak + FOriginalSQL + sLineBreak +
      ') VITTIX_SUB');
    if FLastWhere <> '' then
      SQL.Append(sLineBreak + 'WHERE ' + FLastWhere);

    if FAggQuery = nil then
      FAggQuery := TFDQuery.Create(nil);
    FAggQuery.Connection := FQuery.Connection;
    FAggQuery.Transaction := FQuery.Transaction;
    FAggQuery.SQL.Text := SQL.ToString;
    // The application's own :params survive the wrap by name ...
    RestoreAppParams(FAggQuery);
    // ... and the filter's :vxN parameters MUST be bound with the exact
    // values the main query carries, or the WHERE compares against NULL
    // and the aggregate reports the wrong group. Same binding path as the
    // main fetch (BindParams), so data types and NULL semantics match.
    BindParams(FAggQuery, FLastFilterParams);
    FAggQuery.Open;

    RowsField := FAggQuery.FindField('AGG_ROWS');
    if RowsField = nil then
      raise EVittixProviderError.Create('Missing aggregate row count');
    Rows := VittixVariantToNativeInt64(RowsField.Value);
    if Rows < 0 then raise EVittixProviderError.Create('Negative aggregate row count');
    SetLength(Completed, Length(ARequests));
    for I := 0 to High(ARequests) do
    begin
      Completed[I].FieldName := ARequests[I].FieldName;
      Completed[I].AggType := ARequests[I].AggType;
      if FAggQuery.FindField('AGG_' + IntToStr(I)) <> nil then
        Completed[I].Value := FAggQuery.FieldByName('AGG_' + IntToStr(I)).Value
      else
        Completed[I].Value := Null;
      Completed[I].Count := Rows;
      NullCol := FAggQuery.FindField('AGG_' + IntToStr(I) + '_C');
      if NullCol = nil then raise EVittixProviderError.Create('Missing aggregate non-null count');
      NonNull := VittixVariantToNativeInt64(NullCol.Value);
      if (NonNull < 0) or (NonNull > Rows) then
        raise EVittixProviderError.Create('Invalid aggregate non-null count');
      Completed[I].NullCount := Rows - NonNull;
    end;
  finally
    try
      if FAggQuery <> nil then
      begin
        try
          FAggQuery.Close;
        finally
          FAggQuery.SQL.Text := '';
        end;
      end;
    finally
      SQL.Free;
      Selects.Free;
      DiagScope.Stop;
    end;
  end;
  AResults := Completed;
  Result := True;
end;

function TVittixFireDACProvider.FetchAggregates(
  const ARequests: TArray<TVittixAggRequest>;
  out AResults: TArray<TVittixAggResult>): Boolean;
var
  Raw: TArray<TWideAggregateResult>;
  Completed: TArray<TVittixAggResult>;
  I: Integer;
begin
  AResults := nil;
  Result := False;
  if not FetchAggregateValues(ARequests, Raw) then Exit;
  SetLength(Completed, Length(Raw));
  for I := 0 to High(Raw) do
  begin
    if (Raw[I].Count > High(Integer)) or (Raw[I].NullCount > High(Integer)) then
      raise EIntOverflow.Create('Provider count exceeds legacy Integer capacity');
    Completed[I].FieldName := Raw[I].FieldName;
    Completed[I].AggType := Raw[I].AggType;
    Completed[I].Value := Raw[I].Value;
    Completed[I].Count := Integer(Raw[I].Count);
    Completed[I].NullCount := Integer(Raw[I].NullCount);
  end;
  AResults := Completed;
  Result := True;
end;

function TVittixFireDACProvider.FetchExactAggregates(
  const ARequests: TArray<TVittixAggRequest>;
  out AResults: TArray<TVittixExactAggResult>): Boolean;
var
  I: Integer;
  ExactRequests: TArray<TVittixAggRequest>;
  LegacyResults: TArray<TWideAggregateResult>;
  Completed: TArray<TVittixExactAggResult>;
  Acc: TVittixExactAccumulator;
  SourceField: TField;
  BcdValue: TBcd;
  Count: Int64;
  Operation: Integer;
begin
  Result := False;
  SetLength(AResults, 0);
  if (not Assigned(FQuery)) or (FOriginalSQL = '') then Exit;

  SetLength(ExactRequests, Length(ARequests));
  for I := 0 to High(ARequests) do
  begin
    ExactRequests[I] := ARequests[I];
    if ExactRequests[I].AggType = vatAvg then
      ExactRequests[I].AggType := vatSum;
  end;

  if not FetchAggregateValues(ExactRequests, LegacyResults) then Exit;

  SetLength(Completed, Length(ARequests));
  for I := 0 to High(ARequests) do
  begin
    Completed[I].FieldName := ARequests[I].FieldName;
    Completed[I].AggType := ARequests[I].AggType;
    Acc.Clear;

    if I > High(LegacyResults) then
    begin
      Completed[I].Result.Status := veasUnsupported;
      Completed[I].Result.Kind := veakNone;
      Completed[I].Result.Value := Null;
      Continue;
    end;

    Count := LegacyResults[I].Count - LegacyResults[I].NullCount;
    if (Count <= 0) and (ARequests[I].AggType = vatCount) then
    begin
      Completed[I].Result.Status := veasEmpty;
      Completed[I].Result.Kind := veakNone;
      Completed[I].Result.Value := Null;
      Completed[I].Result.NonNullCount := 0;
      Completed[I].Result.NullCount := LegacyResults[I].NullCount;
      Continue;
    end;
    if ARequests[I].AggType = vatCount then
    begin
      Completed[I].Result.Status := veasValid;
      Completed[I].Result.Kind := veakInt64;
      Completed[I].Result.Value := Count;
      Completed[I].Result.NonNullCount := Count;
      Completed[I].Result.NullCount := LegacyResults[I].NullCount;
      Completed[I].Result.Precision := 20;
      Completed[I].Result.Scale := 0;
      Continue;
    end;
    SourceField := FQuery.FindField(ARequests[I].FieldName);
    if not IsTrustedStoredNumericField(SourceField) then
    begin
      Acc.MarkUnsupported;
      Acc.SetCounts(Count, LegacyResults[I].NullCount);
      Completed[I].Result := Acc.Finish(2, -1);
      Continue;
    end;
    if Count <= 0 then
    begin
      Completed[I].Result.Status := veasEmpty;
      Completed[I].Result.Kind := veakNone;
      Completed[I].Result.Value := Null;
      Completed[I].Result.NonNullCount := 0;
      Completed[I].Result.NullCount := LegacyResults[I].NullCount;
      Continue;
    end;

    if VarIsNull(LegacyResults[I].Value) then
    begin
      Completed[I].Result.Status := veasEmpty;
      Completed[I].Result.Kind := veakNone;
      Completed[I].Result.Value := Null;
      Continue;
    end;

    if Assigned(SourceField) then
    begin
      case SourceField.DataType of
        ftShortint, ftByte, ftSmallint, ftWord,
        ftInteger, ftLongWord, ftLargeint, ftAutoInc:
          begin
            if VarType(LegacyResults[I].Value) in
              [varSmallint, varInteger, varInt64] then
              Acc.AddInt(Int64(LegacyResults[I].Value))
            else if VarIsFMTBcd(LegacyResults[I].Value) then
            begin
              // Firebird widens BIGINT SUM to a native decimal/INT128.
              // Preserve its exact representation instead of coercing Int64.
              BcdValue := VarToBcd(LegacyResults[I].Value);
              Acc.AddBcd(BcdValue);
            end
            else
              Acc.MarkUnsupported;
          end;
        ftBCD, ftFMTBcd:
          begin
            if VarIsFMTBcd(LegacyResults[I].Value) then
            begin
              BcdValue := VarToBcd(LegacyResults[I].Value);
              Acc.AddBcd(BcdValue);
            end
            else if (VarType(LegacyResults[I].Value) = varCurrency) and
              (SourceField.DataType = ftBCD) and (SourceField.Size <= 4) then
              // Firebird MIN/MAX of a native four-place decimal can map to
              // TBCDField.Value (varCurrency). Preserve scaled units without
              // admitting a floating projection or narrowing a high-scale field.
              Acc.AddBcd(StrToBcd(CurrToStr(Currency(LegacyResults[I].Value),
                TFormatSettings.Invariant), TFormatSettings.Invariant))
            else
              Acc.MarkUnsupported;
          end;
        ftFloat, ftSingle, ftExtended:
          Acc.AddApprox(Double(LegacyResults[I].Value));
      else
        Acc.MarkUnsupported;
      end;
    end
    else
      Acc.MarkUnsupported;

    // AddBcd/AddApprox describe the one mapped aggregate, not its row scope.
    // AVG divides SUM by the actual non-null count in every supported branch.
    Acc.SetCounts(Count, LegacyResults[I].NullCount);
    case ARequests[I].AggType of
      vatCount: Operation := 1;
      vatSum: Operation := 2;
      vatAvg: Operation := 3;
      vatMin: Operation := 4;
      vatMax: Operation := 5;
    else
      Operation := 0;
    end;
    Completed[I].Result := Acc.Finish(Operation, -1);
  end;
  AResults := Completed;
  Result := True;
end;

function TVittixFireDACProvider.OpenDataScope(ADataSet: TDataSet;
  AScope: TVittixDataScope; const AContinue: TFunc<Boolean>;
  out AResult: TDataSet; out AReason: string): Boolean;
var
  Q: TFDQuery;
  SQL: string;
begin
  Result := False; AResult := nil; AReason := '';
  if (FQuery = nil) or (ADataSet <> FQuery) or not FQuery.Active then
  begin AReason := 'Scope provider is not bound to this active query'; Exit end;
  if not (AScope in [vdsFilteredDataset, vdsEntireDataset]) then
  begin AReason := 'Provider scope requires FilteredDataset or EntireDataset'; Exit end;
  SQL := FQuery.SQL.Text;
  if (AScope = vdsEntireDataset) and (FOriginalSQL <> '') then SQL := FOriginalSQL;
  if not ScopeSourceMatches(AReason) or not IsReadScopeSQL(SQL, AReason) or
    not PortableScopeFields(FQuery, AReason) then Exit;
  if FQuery.State in dsEditModes then
    raise EVittixDataScopeError.Create('Post or cancel the edit before a scoped operation');
  if Assigned(AContinue) and not AContinue() then raise EAbort.Create('Scope acquisition cancelled');
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FQuery.Connection;
    Q.Transaction := FQuery.Transaction;
    Q.FormatOptions.Assign(FQuery.FormatOptions);
    Q.FetchOptions.Assign(FQuery.FetchOptions);
    Q.FetchOptions.RecsSkip := 0;
    Q.FetchOptions.RecsMax := -1;
    Q.FetchOptions.Unidirectional := False;
    if (AScope = vdsEntireDataset) and (FOriginalSQL <> '') then
    begin
      Q.SQL.Text := FOriginalSQL;
      CopyCurrentScopeParams(Q);
    end
    else
    begin
      Q.SQL.Text := FQuery.SQL.Text;
      Q.Params.Assign(FQuery.Params);
      Q.Macros.Assign(FQuery.Macros);
    end;
    Q.Open;
    AResult := Q;
    Result := True;
  except Q.Free; raise end;
end;

function TVittixFireDACProvider.CanAggregateScope(ADataSet: TDataSet;
  AScope: TVittixDataScope; out AReason: string): Boolean;
var Base: string;
begin
  Result := False; AReason := '';
  if (FQuery = nil) or (ADataSet <> FQuery) or not FQuery.Active or
    not (AScope in [vdsFilteredDataset, vdsEntireDataset]) then
  begin AReason := 'An active bound query and a full-dataset scope are required'; Exit end;
  Base := FOriginalSQL;
  if Base = '' then Base := FQuery.SQL.Text;
  Result := ScopeSourceMatches(AReason) and IsReadScopeSQL(Base, AReason) and PortableScopeFields(FQuery, AReason) and
    CheckWrappable(Base, AReason);
end;

function TVittixFireDACProvider.CreateAggregateScope(
  AScope: TVittixDataScope): TVittixFireDACProvider;
var
  Reason, Base: string;
  I: Integer;
  Param: TFDParam;
begin
  Result := nil;
  if (FQuery = nil) or not FQuery.Active or
    not (AScope in [vdsFilteredDataset, vdsEntireDataset]) then Exit;
  Base := FOriginalSQL;
  if Base = '' then Base := FQuery.SQL.Text;
  if not CanAggregateScope(FQuery, AScope, Reason) then
  begin FLastFallbackReason := Reason; Exit end;
  Result := TVittixFireDACProvider.Create(FQuery);
  Result.FOriginalSQL := Base;
  Result.SaveAppParams;
  if AScope = vdsFilteredDataset then
  begin
    Result.FLastWhere := FLastWhere;
    Result.FLastFilterParams := Copy(FLastFilterParams);
    for I := 0 to High(Result.FLastFilterParams) do
    begin
      Param := FQuery.Params.FindParam(Result.FLastFilterParams[I].Name);
      if Param = nil then Continue;
      Result.FLastFilterParams[I].Value := Param.Value;
      Result.FLastFilterParams[I].DataType := Param.DataType;
    end;
  end;
end;

function TVittixFireDACProvider.FetchScopedAggregates(AScope: TVittixDataScope;
  const ARequests: TArray<TVittixAggRequest>; out AResults: TArray<TVittixAggResult>): Boolean;
var P: TVittixFireDACProvider; Hold: IVittixDataProvider;
begin
  AResults := nil;
  P := CreateAggregateScope(AScope);
  if P = nil then Exit(False);
  Hold := P;
  try Result := P.FetchAggregates(ARequests, AResults)
  finally
    // Scope instances never own or rewrite the live query on destruction.
    P.FOriginalSQL := '';
    Hold := nil;
  end;
end;

function TVittixFireDACProvider.FetchScopedExactAggregates(AScope: TVittixDataScope;
  const ARequests: TArray<TVittixAggRequest>; out AResults: TArray<TVittixExactAggResult>): Boolean;
var P: TVittixFireDACProvider; Hold: IVittixDataProvider;
begin
  AResults := nil;
  P := CreateAggregateScope(AScope);
  if P = nil then Exit(False);
  Hold := P;
  try Result := P.FetchExactAggregates(ARequests, AResults)
  finally
    P.FOriginalSQL := '';
    Hold := nil;
  end;
end;

function TVittixFireDACProvider.GetLastSQLWhere: string;
begin
  Result := FLastWhere;
end;

function TVittixFireDACProvider.GetLastSQLOrderBy: string;
begin
  Result := FLastOrderBy;
end;

function TVittixFireDACProvider.GetLastFallbackReason: string;
begin
  Result := FLastFallbackReason;
end;

function TVittixFireDACProvider.GetDialectName: string;
begin
  Result := DialectName;
end;

function NativeMemTableMutationView(Data: TDataSet; out Key: string): Boolean;
var Mem: TFDMemTable; Index: TFDIndex; I: Integer;
begin
  Result := False;
  Key := '';
  if Data.ClassType <> TFDMemTable then Exit;
  Mem := TFDMemTable(Data);
  Result := (Mem.CloneSource = nil) and (Mem.MasterSource = nil) and
    (Mem.DataSetField = nil) and not Mem.IsRanged and
    (Mem.FilterChanges = [rtUnmodified, rtModified, rtInserted]);
  Key := Mem.IndexName + #0 + Mem.IndexFieldNames;
  for I := 0 to Mem.Indexes.Count - 1 do
  begin
    Index := Mem.Indexes[I];
    if not Index.Selected then Continue;
    if Index.Distinct or (Index.Filter <> '') or
      ((soUnique in Index.Options) and not Mem.ConstraintsEnabled) then Exit(False);
    Key := Key + #0 + Index.Expression + #0 + Index.Fields + #0 +
      Index.DescFields + #0 + Index.CaseInsFields;
  end;
end;

initialization
  TVittixMutationJournal.RegisterSource(TFDMemTable, NativeMemTableMutationView);
finalization
  TVittixMutationJournal.UnregisterSource(TFDMemTable);
end.
