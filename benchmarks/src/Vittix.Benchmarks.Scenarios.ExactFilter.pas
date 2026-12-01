unit Vittix.Benchmarks.Scenarios.ExactFilter;

interface
uses Vittix.Benchmarks.Options, Vittix.Benchmarks.Report;
procedure RunExactFiltering(Options: TBenchOptions; Report: TBenchReport);

implementation
uses
  System.SysUtils, System.Classes, Data.DB, Data.FmtBcd, Datasnap.DBClient,
  FireDAC.Comp.Client, FireDAC.Comp.DataSet, Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Diagnostics, Vittix.Benchmarks.Runner;

procedure RunExactFiltering(Options: TBenchOptions; Report: TBenchReport);
var
  Data: TDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridFilterEngine;
  Def: TFieldDef;
  Info: TVittixDBGridColumnInfo;
  Groups: TVittixFilterConditionGroups;
  R: TBenchResult;
  Mode: TVittixFilterNumericMode;
  SavedLocale: TFormatSettings;
  B: TBcd;
  Precision, Scale, I, CaseIndex, Passes: Integer;
  Expected, Actual: TStringBuilder;
  ExpectedCount, ActualCount: Integer;
  HeapBefore: NativeUInt;
  function Selected(ID: Integer): Boolean;
  begin
    case CaseIndex of
      0: Result := ID > Options.Rows div 2;
      1: Result := ID mod 4 > 0;
      2: Result := ID > Options.Rows div 2;
      3: Result := (ID > Options.Rows div 4) and (ID <= Options.Rows div 2);
      4: Result := (ID <= Options.Rows div 4) or (ID > Options.Rows div 2);
      5: Result := (ID >= Options.Rows div 4) and (ID <= Options.Rows div 2);
    else
      Result := ID > Options.Rows div 2;
    end;
  end;
  procedure Condition(Group, Index: Integer; const Field, Text: string);
  begin
    Groups[Group][Index].FieldName := Field;
    Groups[Group][Index].FilterText := Text;
  end;
  function DecimalText(ID: Integer): string;
  begin
    Result := '1.' + Format('%.8d', [ID]);
  end;
const
  Names: array[0..6] of string = ('integer', 'largeint_boundary', 'decimal',
    'compound_and', 'compound_or', 'range', 'repeat_5x');
  ModeNames: array[TVittixFilterNumericMode] of string = ('legacy', 'exact');
begin
  SavedLocale := FormatSettings;
  FormatSettings := TFormatSettings.Create('en-US');
  Data := nil; Cols := nil; Engine := nil;
  Expected := TStringBuilder.Create;
  Actual := TStringBuilder.Create;
  try
    if Options.DatasetKind = bdkFDMemTable then Data := TFDMemTable.Create(nil)
    else Data := TClientDataSet.Create(nil);
    Data.FieldDefs.Add('ID', ftInteger);
    Data.FieldDefs.Add('L', ftLargeint);
    Def := Data.FieldDefs.AddFieldDef;
    Def.Name := 'D'; Def.DataType := ftFMTBcd; Def.Precision := 32; Def.Size := 8;
    if Data is TFDMemTable then TFDMemTable(Data).CreateDataSet
    else TClientDataSet(Data).CreateDataSet;
    Data.DisableControls;
    for I := 1 to Options.Rows do
    begin
      Data.Append;
      Data.FieldByName('ID').AsInteger := I;
      Data.FieldByName('L').AsLargeInt := Int64(9007199254740992) + I mod 4;
      if not TryParseExactDecimalText(DecimalText(I), FormatSettings, B, Precision, Scale) then
        raise Exception.Create('Invalid benchmark decimal fixture');
      Data.FieldByName('D').AsBCD := B;
      Data.Post;
    end;
    Cols := TVittixDBGridColumns.Create(nil);
    for I := 0 to Data.FieldCount - 1 do
    begin
      Info := Cols.Add; Info.FieldName := Data.Fields[I].FieldName;
    end;
    Engine := TVittixDBGridFilterEngine.Create(Data, Cols);
    for CaseIndex := 0 to High(Names) do
    begin
      Expected.Clear;
      ExpectedCount := 0;
      for I := 1 to Options.Rows do
        if Selected(I) then
        begin
          Expected.Append(I).Append(','); Inc(ExpectedCount);
        end;
      for Mode := Low(Mode) to High(Mode) do
      begin
        Engine.Active := False;
        Engine.NumericMode := Mode;
        Groups := nil;
        SetLength(Groups, 1); SetLength(Groups[0], 1);
        case CaseIndex of
          0, 6: Condition(0, 0, 'ID', '>' + IntToStr(Options.Rows div 2));
          1: Condition(0, 0, 'L', '>9007199254740992');
          2: Condition(0, 0, 'D', '>' + DecimalText(Options.Rows div 2));
          3: begin
            SetLength(Groups[0], 2);
            Condition(0, 0, 'ID', '>' + IntToStr(Options.Rows div 4));
            Condition(0, 1, 'D', '<=' + DecimalText(Options.Rows div 2));
          end;
          4: begin
            SetLength(Groups, 2); SetLength(Groups[1], 1);
            Condition(0, 0, 'ID', '<=' + IntToStr(Options.Rows div 4));
            Condition(1, 0, 'D', '>' + DecimalText(Options.Rows div 2));
          end;
          5: Condition(0, 0, 'D', '..' + DecimalText(Options.Rows div 4) +
            '|' + DecimalText(Options.Rows div 2));
        end;
        Engine.SetFilterGroups(Groups);
        Engine.Active := True;
        R := Default(TBenchResult);
        R.Scenario := 'exactfilter';
        R.CaseId := Names[CaseIndex] + '_' + ModeNames[Mode];
        R.Params := 'full apply and selected-view traversal; deterministic exact string/scaled-integer oracle';
        R.DatasetKind := Data.ClassName; R.DatasetSize := Options.DatasetSizeName;
        R.Rows := Options.Rows; R.Cols := 3;
        R.Iterations := Options.Iterations; R.Warmup := Options.Warmup;
        R.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
        Passes := 1;
        if CaseIndex = 6 then Passes := 5;
        HeapBefore := GetHeapStatus.TotalAllocated;
        TVittixDBGridDiagnostics.Reset;
        R.Stats := TBenchRunner.Measure(Options.Warmup, Options.Iterations,
          procedure
          var K: Integer;
          begin
            for K := 1 to Passes do
            begin
              Engine.ApplyFilter;
              Data.First;
              while not Data.Eof do Data.Next;
            end;
          end);
        R.Counters := TBenchRunner.Counters([vdcFilterApplyCalls,
          vdcFilterRowsEvaluated, vdcFilterRowsAccepted, vdcFilterConditionCompiles,
          vdcFilterExactComparisons, vdcFilterApproximateComparisons,
          vdcFilterFallbackEvaluations]);
        R.Notes := Format('passesPerSample=%d; expectedAccepted=%d; retainedHeapDelta=%d bytes; counters include warmups; p95 only at >=20 samples',
          [Passes, ExpectedCount, Int64(GetHeapStatus.TotalAllocated) - Int64(HeapBefore)]);
        Actual.Clear; ActualCount := 0;
        Data.First;
        while not Data.Eof do
        begin
          Actual.Append(Data.FieldByName('ID').AsInteger).Append(',');
          Inc(ActualCount); Data.Next;
        end;
        R.Notes := R.Notes + '; actualAccepted=' + IntToStr(ActualCount);
        if Actual.ToString = Expected.ToString then R.Correctness := 'OK (independent accepted identities)'
        else if Mode = vfnLegacy then
          R.Correctness := 'LEGACY DEFECT (independent exact accepted identities differ)'
        else R.Correctness := 'FAIL: accepted identities differ';
        R.RowsPerSecond := TBenchRunner.RowsPerSecond(Options.Rows * Passes, R.Stats.MedianMicros);
        Report.Add(R);
      end;
    end;
  finally
    Engine.Free; Cols.Free; Data.Free;
    Expected.Free; Actual.Free;
    FormatSettings := SavedLocale;
  end;
end;
end.
