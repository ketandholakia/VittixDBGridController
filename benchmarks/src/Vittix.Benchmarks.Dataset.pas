unit Vittix.Benchmarks.Dataset;

{

  Deterministic synthetic datasets (Phase 2E).

  Contract:
  - Same seed + same row/column counts => byte-identical data, every run
    and every platform (a 32-bit LCG, no floating-point accumulation and no
    locale-dependent formatting in the generation path).
  - Representative accounting/ERP field mix: integers, LargeInt, strings,
    wide strings, Currency, BCD, date/time, booleans and NULLable columns.
  - Repeated categorical values for distinct-value tests, negative amounts,
    NULLs and varying string lengths. No real customer or invoice data.
  - Generation time is reported separately from the measured operations.

  Column layout (fixed business columns, then generated extras up to the
  requested column count):
    1  RecordID          Integer
    2  InvoiceNo         String(12)
    3  InvoiceDate       Date
    4  CustomerName      String(40)
    5  ProductName       String(30)
    6  Quantity          Integer        (1..200, with negatives)
    7  Rate              Currency
    8  TaxableAmount     Currency
    9  TaxAmount         Currency
    10 NetAmount         Currency       (negative for credit notes)
    11 OutstandingAmount Currency
    12 Status            String(12)     (repeated categorical)
    13 Remarks           String(80)     (varying lengths, NULLs)
   14+ Col14..           rotating: LargeInt, BCD(18,4), WideString(50),
                                    DateTime, Boolean, Float, WideString(24)

  Rows with RecordID mod 7 = 0 carry a NULL Remarks; every 11th row is a
  credit note with negative Quantities/NetAmount. Every third row repeats
  one of eight CustomerName values so DISTINCT scans see realistic
  cardinality.

}

interface

uses
  System.SysUtils,
  System.Classes,
  System.DateUtils,
  System.Variants,
  Data.DB,
  Datasnap.DBClient;

type
  TBenchDatasetSpec = record
    Rows: Integer;
    Cols: Integer;
    Seed: Integer;
  end;

  TBenchDataset = class
  public
    /// <summary>Builds a TClientDataSet with the deterministic data.
    /// AGenerationMicros receives the generation wall time (excluded from
    /// every measured operation).</summary>
    class function BuildClientDataSet(const ASpec: TBenchDatasetSpec;
      out AGenerationMicros: Int64): TClientDataSet;
    /// <summary>Field names in creation order.</summary>
    class function FieldNames(const ASpec: TBenchDatasetSpec): TArray<string>;
    /// <summary>Name of the representative text column used by filter
    /// benchmarks (CustomerName) and the numeric column (Amount).</summary>
    const COL_RECORD_ID = 'RecordID';
    const COL_INVOICE_NO = 'InvoiceNo';
    const COL_INVOICE_DATE = 'InvoiceDate';
    const COL_CUSTOMER = 'CustomerName';
    const COL_PRODUCT = 'ProductName';
    const COL_QUANTITY = 'Quantity';
    const COL_RATE = 'Rate';
    const COL_TAXABLE = 'TaxableAmount';
    const COL_TAX = 'TaxAmount';
    const COL_NET = 'NetAmount';
    const COL_OUTSTANDING = 'OutstandingAmount';
    const COL_STATUS = 'Status';
    const COL_REMARKS = 'Remarks';
  end;

implementation

uses
  System.Diagnostics;

type
  { Deterministic 32-bit LCG (Numerical Recipes constants). }
  TBenchLcg = record
    State: Cardinal;
    procedure Seed(AValue: Integer);
    function Next: Cardinal;          // 0..High(Cardinal)
    function NextRange(ALow, AHigh: Integer): Integer; // inclusive
    function NextMoney(AMaxCents: Integer): Currency;
  end;

procedure TBenchLcg.Seed(AValue: Integer);
begin
  State := Cardinal(AValue);
  if State = 0 then
    State := 1;
end;

function TBenchLcg.Next: Cardinal;
begin
  State := State * 1664525 + 1013904223;
  Result := State;
end;

function TBenchLcg.NextRange(ALow, AHigh: Integer): Integer;
begin
  if AHigh <= ALow then
    Exit(ALow);
  Result := ALow + Integer(Next mod Cardinal(AHigh - ALow + 1));
end;

function TBenchLcg.NextMoney(AMaxCents: Integer): Currency;
begin
  // Cents in and out: no floating-point accumulation, exact Currency.
  Result := Integer(Next mod Cardinal(AMaxCents + 1)) / 100;
end;

const
  CUSTOMERS: array[0..7] of string = (
    'Acme Trading', 'Blue Harbor Ltd', 'Cascade Metals', 'Delta Systems',
    'Evergreen Supply', 'Falcon Logistics', 'Granite Works', 'Harbor Point'
  );
  PRODUCTS: array[0..9] of string = (
    'Widget A', 'Widget B', 'Gadget Pro', 'Bolt Pack', 'Cable 2m',
    'Sensor Kit', 'Relay Board', 'Valve 3in', 'Filter Mesh', 'Pump Small'
  );
  STATUSES: array[0..4] of string = (
    'Open', 'Paid', 'Overdue', 'Partial', 'Draft'
  );

function ExtraFieldType(AIndex: Integer): TFieldType;
begin
  case AIndex mod 6 of
    0: Result := ftLargeint;
    1: Result := ftBCD;
    2: Result := ftWideString;
    3: Result := ftDateTime;
    4: Result := ftBoolean;
  else
    Result := ftFloat;
  end;
end;

function ExtraFieldSize(AIndex: Integer): Integer;
begin
  case AIndex mod 6 of
    1: Result := 4;    // BCD scale (decimal places)
    2: Result := 50;   // WideString
    3: Result := 0;    // DateTime
  else
    Result := 0;
  end;
end;

function ExtraFieldName(AIndex: Integer): string;
begin
  // AIndex is zero-based; the first extra column is the 14th column, so
  // the public name is Col14 (1-based).
  Result := 'Col' + IntToStr(AIndex + 1);
end;

class function TBenchDataset.FieldNames(
  const ASpec: TBenchDatasetSpec): TArray<string>;
var
  I, N: Integer;
begin
  N := ASpec.Cols;
  SetLength(Result, N);
  if N >= 1 then Result[0] := COL_RECORD_ID;
  if N >= 2 then Result[1] := COL_INVOICE_NO;
  if N >= 3 then Result[2] := COL_INVOICE_DATE;
  if N >= 4 then Result[3] := COL_CUSTOMER;
  if N >= 5 then Result[4] := COL_PRODUCT;
  if N >= 6 then Result[5] := COL_QUANTITY;
  if N >= 7 then Result[6] := COL_RATE;
  if N >= 8 then Result[7] := COL_TAXABLE;
  if N >= 9 then Result[8] := COL_TAX;
  if N >= 10 then Result[9] := COL_NET;
  if N >= 11 then Result[10] := COL_OUTSTANDING;
  if N >= 12 then Result[11] := COL_STATUS;
  if N >= 13 then Result[12] := COL_REMARKS;
  for I := 13 to N - 1 do
    Result[I] := ExtraFieldName(I);
end;

class function TBenchDataset.BuildClientDataSet(const ASpec: TBenchDatasetSpec;
  out AGenerationMicros: Int64): TClientDataSet;
var
  Watch: TStopwatch;
  DS: TClientDataSet;
  I, R, Row, ExtraIndex: Integer;
  Lcg: TBenchLcg;
  Values: array of Variant;
  Quantity, NetCents: Integer;
  IsCredit: Boolean;
  CustomerIdx, ProductIdx, StatusIdx: Integer;
  Dt: TDateTime;
begin
  Watch := TStopwatch.StartNew;

  DS := TClientDataSet.Create(nil);
  try
    DS.DisableControls;
    try
      // Fixed business columns.
      if ASpec.Cols >= 1 then DS.FieldDefs.Add(COL_RECORD_ID, ftInteger);
      if ASpec.Cols >= 2 then DS.FieldDefs.Add(COL_INVOICE_NO, ftString, 12);
      if ASpec.Cols >= 3 then DS.FieldDefs.Add(COL_INVOICE_DATE, ftDate);
      if ASpec.Cols >= 4 then DS.FieldDefs.Add(COL_CUSTOMER, ftString, 40);
      if ASpec.Cols >= 5 then DS.FieldDefs.Add(COL_PRODUCT, ftString, 30);
      if ASpec.Cols >= 6 then DS.FieldDefs.Add(COL_QUANTITY, ftInteger);
      if ASpec.Cols >= 7 then DS.FieldDefs.Add(COL_RATE, ftCurrency);
      if ASpec.Cols >= 8 then DS.FieldDefs.Add(COL_TAXABLE, ftCurrency);
      if ASpec.Cols >= 9 then DS.FieldDefs.Add(COL_TAX, ftCurrency);
      if ASpec.Cols >= 10 then DS.FieldDefs.Add(COL_NET, ftCurrency);
      if ASpec.Cols >= 11 then DS.FieldDefs.Add(COL_OUTSTANDING, ftCurrency);
      if ASpec.Cols >= 12 then DS.FieldDefs.Add(COL_STATUS, ftString, 12);
      if ASpec.Cols >= 13 then DS.FieldDefs.Add(COL_REMARKS, ftString, 80);
      for I := 13 to ASpec.Cols - 1 do
      begin
        DS.FieldDefs.Add(ExtraFieldName(I), ExtraFieldType(I),
          ExtraFieldSize(I));
        if ExtraFieldType(I) = ftBCD then
          DS.FieldDefs[DS.FieldDefs.Count - 1].Precision := 18;
      end;
      DS.CreateDataSet;

      SetLength(Values, ASpec.Cols);
      Lcg.Seed(ASpec.Seed);

      for R := 0 to ASpec.Rows - 1 do
      begin
        Row := R + 1;
        IsCredit := (Row mod 11 = 0);
        CustomerIdx := (Row - 1) mod Length(CUSTOMERS);
        ProductIdx := Lcg.NextRange(0, High(PRODUCTS));
        StatusIdx := (Row * 3) mod Length(STATUSES);
        Quantity := Lcg.NextRange(1, 200);
        if IsCredit then
          Quantity := -Quantity;

        // Invoice date walks forward half a day per row from 2024-01-01.
        Dt := EncodeDate(2024, 1, 1) + (R div 2);

        NetCents := Quantity * Lcg.NextRange(150, 4500); // cents
        if IsCredit then
          NetCents := -Abs(NetCents);

        if ASpec.Cols >= 1 then Values[0] := Row;
        if ASpec.Cols >= 2 then
          Values[1] := 'INV-' + Format('%.7d', [Row]);
        if ASpec.Cols >= 3 then Values[2] := Dt;
        if ASpec.Cols >= 4 then Values[3] := CUSTOMERS[CustomerIdx];
        if ASpec.Cols >= 5 then Values[4] := PRODUCTS[ProductIdx];
        if ASpec.Cols >= 6 then Values[5] := Quantity;
        if ASpec.Cols >= 7 then Values[6] := Lcg.NextMoney(50000); // 0..500.00
        if ASpec.Cols >= 8 then Values[7] := Currency(NetCents) / 100;
        if ASpec.Cols >= 9 then
          Values[8] := Currency(Round(NetCents * 0.18)) / 100;
        if ASpec.Cols >= 10 then Values[9] := Currency(NetCents) / 100;
        if ASpec.Cols >= 11 then Values[10] := Lcg.NextMoney(200000);
        if ASpec.Cols >= 12 then Values[11] := STATUSES[StatusIdx];
        if ASpec.Cols >= 13 then
        begin
          case Row mod 7 of
            0: Values[12] := Null;  // NULLable column
            1: Values[12] := 'Rush order';
            2: Values[12] := 'Paid in full; no remarks';
          else
            Values[12] := StringOfChar('x', 10 + (Row mod 60));
          end;
        end;

        for ExtraIndex := 13 to ASpec.Cols - 1 do
          case ExtraFieldType(ExtraIndex) of
            ftLargeint:
              Values[ExtraIndex] := Int64(Row) * 1000003 + Lcg.NextRange(0, 1000);
            ftBCD:
              Values[ExtraIndex] := Lcg.NextMoney(10000000); // up to 100,000
            ftWideString:
              Values[ExtraIndex] := WideString('W' + IntToStr(Row mod 1000) +
                StringOfChar('y', Row mod 40));
            ftDateTime:
              Values[ExtraIndex] := Dt + (Row mod 24) / 24;
            ftBoolean:
              Values[ExtraIndex] := (Row mod 2) = 0;
          else
            Values[ExtraIndex] := Lcg.NextRange(-100000, 100000) / 100;
          end;

        DS.Append;
        for I := 0 to ASpec.Cols - 1 do
          DS.Fields[I].Value := Values[I];
        DS.Post;
      end;
      DS.First;
    finally
      DS.EnableControls;
    end;
  except
    DS.Free;
    raise;
  end;

  Watch.Stop;
  AGenerationMicros := Watch.ElapsedTicks * 1000000 div TStopwatch.Frequency;
  Result := DS;
end;

end.
