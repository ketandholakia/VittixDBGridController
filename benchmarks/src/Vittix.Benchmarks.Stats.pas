unit Vittix.Benchmarks.Stats;

{

  Sample statistics for benchmark iterations.

  Methodology (docs/audits/PHASE_2_PERFORMANCE_BASELINE.md, section 2M):
  per measured iteration the benchmark records one wall-clock duration in
  microseconds; this unit keeps min / median / max / p95 of the sample.
  Averages are deliberately NOT the primary figure (a mean hides the tail
  the UI thread actually feels); p95 is reported only when the sample is
  large enough to be meaningful (>= 20 iterations).

}

interface

uses
  System.SysUtils,
  System.Math;

type
  TBenchStats = record
    Count: Integer;
    MinMicros: Int64;
    MedianMicros: Int64;
    MaxMicros: Int64;
    P95Micros: Int64;
    HasP95: Boolean;
    SumMicros: Int64;
  end;

  TBenchSample = class
  private
    FValues: TArray<Int64>;
    FCount: Integer;
  public
    constructor Create(ACapacity: Integer);
    procedure Add(AMicros: Int64);
    /// <summary>Sorts a copy and computes min/median/max/p95.</summary>
    function Compute: TBenchStats;
    /// <summary>P95 needs this many samples to be reported.</summary>
    const P95_MIN_SAMPLES = 20;
    property Values: TArray<Int64> read FValues;
    property Count: Integer read FCount;
  end;

implementation

constructor TBenchSample.Create(ACapacity: Integer);
begin
  inherited Create;
  SetLength(FValues, Max(ACapacity, 4));
  FCount := 0;
end;

procedure TBenchSample.Add(AMicros: Int64);
begin
  if FCount >= Length(FValues) then
    SetLength(FValues, Max(Length(FValues) * 2, 4));
  FValues[FCount] := AMicros;
  Inc(FCount);
end;

function TBenchSample.Compute: TBenchStats;
var
  Sorted: TArray<Int64>;
  I, J: Integer;
  Tmp: Int64;
  P95Index: Integer;
begin
  Result.Count := FCount;
  Result.MinMicros := 0;
  Result.MedianMicros := 0;
  Result.MaxMicros := 0;
  Result.P95Micros := 0;
  Result.HasP95 := False;
  Result.SumMicros := 0;
  if FCount = 0 then
    Exit;

  SetLength(Sorted, FCount);
  for I := 0 to FCount - 1 do
  begin
    Sorted[I] := FValues[I];
    Result.SumMicros := Result.SumMicros + FValues[I];
  end;

  // Insertion sort: samples are a handful of iterations.
  for I := 1 to High(Sorted) do
  begin
    Tmp := Sorted[I];
    J := I - 1;
    while (J >= 0) and (Sorted[J] > Tmp) do
    begin
      Sorted[J + 1] := Sorted[J];
      Dec(J);
    end;
    Sorted[J + 1] := Tmp;
  end;

  Result.MinMicros := Sorted[0];
  Result.MaxMicros := Sorted[High(Sorted)];
  Result.MedianMicros := Sorted[FCount div 2];
  if FCount >= TBenchSample.P95_MIN_SAMPLES then
  begin
    // Nearest-rank p95: ceil(0.95 * N) - 1 in zero-based terms.
    P95Index := Ceil(0.95 * FCount) - 1;
    if P95Index > High(Sorted) then
      P95Index := High(Sorted);
    if P95Index < 0 then
      P95Index := 0;
    Result.P95Micros := Sorted[P95Index];
    Result.HasP95 := True;
  end;
end;

end.
