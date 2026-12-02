program NativeMapProbe;
{$APPTYPE CONSOLE}
uses System.SysUtils, System.Variants, Data.DB, Data.FmtBcd,
  Vittix.DBGrid.Exact.Aggregation, Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Provider;
var Checks: Integer; Field: TLargeintField; M: TVittixAggregation;
    Acc: TVittixExactAccumulator; R: TVittixExactAggregateResult;

procedure Check(Value: Boolean; const LabelText: string);
begin
  if not Value then raise Exception.Create('FAIL: ' + LabelText);
  Inc(Checks);
  Writeln('PASS ', LabelText);
end;

procedure Reject(const LabelText: string; Expected: ExceptClass; Action: TProc);
var Raised: Boolean;
begin
  Raised := False;
  try Action(); except on E: Exception do
    begin
      if E.ClassType <> Expected then raise;
      Raised := True;
    end;
  end;
  Check(Raised, LabelText);
end;

begin
  try
    {$IFDEF WIN64} Writeln('Win64'); {$ELSE} Writeln('Win32'); {$ENDIF}
    Check(VittixVariantToNativeInt64(VarFMTBcdCreate('9223372036854775807.0')) = High(Int64), 'Int64 maximum');
    Check(VittixVariantToNativeInt64(VarFMTBcdCreate('-9223372036854775808.0')) = Low(Int64), 'Int64 minimum');
    Check(VittixVariantToNativeInt64(Int64(2147483648)) = Int64(2147483648), 'Count beyond Integer');
    Check(VittixVariantToNativeInt64(UInt64(2147483648)) = Int64(2147483648), 'Unsigned native count');
    Reject('Unsigned count overflow', EIntOverflow,
      procedure begin VittixVariantToNativeInt64(UInt64(9223372036854775808)) end);
    Check(FormatVittixNumericValue('0', UInt64(High(UInt64))) = '18446744073709551615',
      'Unsigned native formatting');
    Reject('Integral overflow', EIntOverflow,
      procedure begin VittixVariantToNativeInt64(VarFMTBcdCreate('9223372036854775808')) end);
    Reject('Fractional integral', EInvalidOp,
      procedure begin VittixVariantToNativeInt64(VarFMTBcdCreate('1.00000001')) end);
    Reject('Approximate integral', EInvalidOp,
      procedure begin VittixVariantToNativeInt64(Double(9007199254740992)) end);
    Check(CurrToStr(VittixVariantToNativeCurrency(VarFMTBcdCreate('922337203685477.5807')),
      TFormatSettings.Invariant) = '922337203685477.5807', 'Currency maximum');
    Check(CurrToStr(VittixVariantToNativeCurrency(VarFMTBcdCreate('-922337203685477.5808')),
      TFormatSettings.Invariant) = '-922337203685477.5808', 'Currency minimum');
    Reject('Currency positive overflow', EIntOverflow,
      procedure begin VittixVariantToNativeCurrency(VarFMTBcdCreate('922337203685477.5808')) end);
    Reject('Currency negative overflow', EIntOverflow,
      procedure begin VittixVariantToNativeCurrency(VarFMTBcdCreate('-922337203685477.5809')) end);
    Reject('Currency quantization', EInvalidOp,
      procedure begin VittixVariantToNativeCurrency(VarFMTBcdCreate('1.00001')) end);
    Reject('Approximate decimal', EInvalidOp,
      procedure begin VittixVariantToNativeCurrency(Double(1.25)) end);
    Field := TLargeintField.Create(nil);
    try
      M := TVittixDBGridAggregationEngine.MapLegacyProviderValue(Field, vatCount, Null, High(Integer), 2);
      Check(M.Count = High(Integer), 'Legacy maximum count');
      Check(M.NullCount = 2, 'Legacy null count');
      Reject('Legacy count overflow', EIntOverflow, procedure begin
        TVittixDBGridAggregationEngine.MapLegacyProviderValue(Field, vatCount, Null,
          Int64(High(Integer)) + 1, 0)
      end);
      Reject('Legacy null-count overflow', EIntOverflow, procedure begin
        TVittixDBGridAggregationEngine.MapLegacyProviderValue(Field, vatCount, Null,
          0, Int64(High(Integer)) + 1)
      end);
      Reject('Negative count', EVittixProviderError, procedure begin
        TVittixDBGridAggregationEngine.MapLegacyProviderValue(Field, vatCount, Null, -1, 0)
      end);
    finally Field.Free; end;
    Acc.Clear; Acc.AddInt(1); Acc.SetCounts(Int64(2147483648), 2);
    R := Acc.Finish(1, -1);
    Check(Int64(R.Value) = Int64(2147483648), 'Exact result wide count');
    Check(R.NonNullCount = Int64(2147483648), 'Exact wide metadata');
    Writeln('ALL ', Checks, ' CHECKS PASS');
  except on E: Exception do
    begin Writeln(E.ClassName, ': ', E.Message); Halt(1); end;
  end;
end.
