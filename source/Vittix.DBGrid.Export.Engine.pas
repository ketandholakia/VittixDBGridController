unit Vittix.DBGrid.Export.Engine;

{$REGION 'Documentation'}
/// <summary>
/// Export Engine for Vittix.DBGrid Component Suite
///
/// SUPPORTED FORMATS:
/// 1. Excel (XLSX) - Built-in SpreadsheetML writer (no external dependencies)
/// 2. CSV - Comma-Separated Values
/// 3. TSV - Tab-Separated Values
/// 4. HTML - Formatted HTML table
/// 5. XML - Structured XML document
/// 6. JSON - JSON array format
/// 7. Clipboard - Copy to Windows clipboard
/// 8. Text - Fixed-width text format
/// 9. PDF - Native raster pages with repeated grid headers (no driver)
///
/// FEATURES:
/// - Export visible columns only or all columns
/// - Export filtered data or all data
/// - Optional header and footer (aggregation) rows
/// - Custom formatting per column
/// - Progress callback with cancellation
/// - Unicode support
/// - Configurable delimiters and encoding
///
/// Machine-readable formats (CSV, TSV, XML, JSON, XLSX) write numbers with
/// full precision and an invariant decimal separator; HTML and Text keep the
/// configurable display formatting (FloatFormat, CurrencyFormat).
///
/// USAGE:
///   var Exporter: TVittixDBGridExporter;
///   Exporter := TVittixDBGridExporter.Create(VittixGrid);
///   try
///     Exporter.ExportToExcel('output.xlsx');
///   finally
///     Exporter.Free;
///   end;
/// </summary>
{$ENDREGION}

interface

uses
  System.Classes,
  System.Diagnostics,
  System.SysUtils,
  System.Variants,
  System.Generics.Collections,
  System.Zip,
  Vcl.DBGrids,
  Vcl.Clipbrd,
  Data.DB,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Paging.DataSet,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Print.PDF;

type
  // Raised for unsupported/unimplemented export formats and engine misuse
  EVittixExportError = class(Exception);

  // Export format enumeration
  TVittixExportFormat = (
    vefCSV,           // Comma-Separated Values
    vefTSV,           // Tab-Separated Values
    vefExcelXLSX,     // Excel 2007+ (XML-based)
    vefHTML,          // HTML table
    vefXML,           // XML document
    vefJSON,          // JSON array
    // Native raster PDF printing; ordinal retained for persisted settings.
    vefPDF,
    vefClipboard,     // Copy to clipboard
    vefText           // Fixed-width text
  );

  /// <summary>What an XLSX export does when the worksheet would exceed
  /// Excel's row limit. xraRaise aborts with EVittixExportError; xraTruncate
  /// writes the first rows up to the limit (header/footer included).</summary>
  TVittixXlsxRowLimitAction = (xraTruncate, xraRaise);

  // Export options
  TVittixExportOptions = class(TPersistent)
  private
    FExportVisibleOnly: Boolean;
    FExportFilteredOnly: Boolean;
    FScope: TVittixDataScope;
    FIncludeHeaders: Boolean;
    FIncludeFooter: Boolean;
    FMaxRows: Integer;
    FDateFormat: string;
    FTimeFormat: string;
    FDateTimeFormat: string;
    FCurrencyFormat: string;
    FFloatFormat: string;
    FBooleanAsText: Boolean;
    FExportLocaleFormat: Boolean;
    FXlsxRowLimit: Integer;
    FXlsxRowLimitAction: TVittixXlsxRowLimitAction;
    FTrueText: string;
    FFalseText: string;
    FNullText: string;
    FDelimiter: Char;
    FQuoteChar: Char;
    // FEncoding is private as it's set to UTF8 by default and not exposed for simplicity.
    FEncoding: TEncoding;
  public
    constructor Create;
    procedure Assign(Source: TPersistent); override;
    procedure SetDefaults;
  published
    /// <summary>Explicit scope takes precedence over ExportFilteredOnly.
    /// Default preserves the existing loaded-view export behavior.</summary>
    property Scope: TVittixDataScope read FScope write FScope default vdsDefault;
    property ExportVisibleOnly: Boolean read FExportVisibleOnly write FExportVisibleOnly default True;
    property ExportFilteredOnly: Boolean read FExportFilteredOnly write FExportFilteredOnly default True;
    property IncludeHeaders: Boolean read FIncludeHeaders write FIncludeHeaders default True;
    property IncludeFooter: Boolean read FIncludeFooter write FIncludeFooter default False;
    /// <summary>Maximum data rows to format; zero or less exports every row.
    /// Intended for bounded previews while leaving normal exports unlimited.</summary>
    property MaxRows: Integer read FMaxRows write FMaxRows default 0;
    property DateFormat: string read FDateFormat write FDateFormat;
    property TimeFormat: string read FTimeFormat write FTimeFormat;
    property DateTimeFormat: string read FDateTimeFormat write FDateTimeFormat;
    property CurrencyFormat: string read FCurrencyFormat write FCurrencyFormat;
    property FloatFormat: string read FFloatFormat write FFloatFormat;
    property BooleanAsText: Boolean read FBooleanAsText write FBooleanAsText default True;
    /// <summary>When True, CSV/TSV/XML/JSON/XLSX numbers fall back to the
    /// locale-aware display formatting (FloatFormat/CurrencyFormat) instead
    /// of the default full-precision invariant separator. Restores the
    /// pre-1.1.0 machine-format output.</summary>
    property ExportLocaleFormat: Boolean
      read FExportLocaleFormat write FExportLocaleFormat default False;
    /// <summary>Maximum worksheet rows an XLSX export may write, including
    /// the header and footer rows. Defaults to Excel's hard limit
    /// (1,048,576). Exposed so callers/tests can lower it.</summary>
    property XlsxRowLimit: Integer
      read FXlsxRowLimit write FXlsxRowLimit default 1048576;
    /// <summary>When the worksheet reaches XlsxRowLimit: raise
    /// EVittixExportError (default) or stop and write a truncated sheet.</summary>
    property XlsxRowLimitAction: TVittixXlsxRowLimitAction
      read FXlsxRowLimitAction write FXlsxRowLimitAction default xraRaise;
    property TrueText: string read FTrueText write FTrueText;
    property FalseText: string read FFalseText write FFalseText;
    property NullText: string read FNullText write FNullText;
    property Delimiter: Char read FDelimiter write FDelimiter default ',';
    property QuoteChar: Char read FQuoteChar write FQuoteChar default '"';
    property Encoding: TEncoding read FEncoding write FEncoding; // Added public property for encoding
  end;

  // Progress callback
  TVittixExportProgressEvent = procedure(Sender: TObject; Current, Total: Integer; 
    var Cancel: Boolean) of object;

  // Main exporter class
  TVittixDBGridExporter = class(TComponent)
  private
    FGrid: TVittixDBGrid;
    FDataset: TDataSet;
    FSourceDataSet: TDataSet;
    FScopeColumns: TVittixDBGridColumns;
    FScopeAggregation: TVittixDBGridAggregationEngine;
    FScopeFields: TDictionary<TColumn, TField>;
    FOperationScope: TVittixDataScope;
    FOptions: TVittixExportOptions;
    FPDFOptions: TVittixPDFOptions;
    FOnProgress: TVittixExportProgressEvent;
    FCancelled: Boolean;
    FExporting: Boolean;
    FProgressTotal: Integer;
    FPumpWatch: TStopwatch;
    procedure ExecuteExport(const Action: TProc; PDF: Boolean = False);
    procedure WritePDFStream(Stream: TStream);
    procedure WriteCSVStream(Stream: TStream);
    procedure WriteTSVStream(Stream: TStream);
    procedure WriteHTMLStream(Stream: TStream);
    procedure WriteXMLStream(Stream: TStream);
    procedure WriteJSONStream(Stream: TStream);

    // function GetVisibleColumns: TList<TColumn>; // Removed, logic integrated into GetExportColumns
    function GetExportColumns: TList<TColumn>;
    function ColumnInfoFor(AColumn: TColumn): TVittixDBGridColumnInfo;
    function ResolveField(AColumn: TColumn): TField;
    function HeaderCaptionFor(AColumn: TColumn): string;
    function ExportColumnIncluded(AColumn: TColumn): Boolean;
    function FormatFieldValue(Field: TField): string; overload;
    function FormatFieldValue(Field: TField;
      AMachineReadable: Boolean): string; overload;
    function NativeNumericText(Field: TField): string;
    function XlsxNeedsText(Field: TField; const Text: string): Boolean;
    function FormatNumberInvariant(Value: Double): string;
    function IsNumericValueText(const Value: string): Boolean;
    function IsNumericFieldType(AField: TField): Boolean;
    function JSONValueForField(AField: TField): string;
    function EscapeCSV(const Value: string): string;
    function NeutralizeFormulaInjection(const Value: string): string;
    function EscapeHTML(const Value: string): string;
    function EscapeXML(const Value: string): string;
    function EscapeJSON(const Value: string): string;
    procedure CheckProgress(Current, Total: Integer);
    function CaptureProgressTotal: Integer;
    function SanitizeXMLTagName(const TagName: string): string;
    procedure ExportToTextStream(Stream: TStream);
    procedure ExportToFileAtomic(const FileName: string; const ExportProc: TProc<TStream>);

    function BeginExportIteration(out AFilteredToggledOff: Boolean): TBookmark;
    procedure EndExportIteration(ABookmark: TBookmark; const AFilteredToggledOff: Boolean);
    function BuildFooterRow(const AColumns: TList<TColumn>): TArray<string>;

  public
    constructor Create(AGrid: TVittixDBGrid); reintroduce;
    destructor Destroy; override;
    procedure Notification(AComponent: TComponent;
      Operation: TOperation); override;

    // Main export methods
    procedure ExportToFile(const FileName: string; Format: TVittixExportFormat);
    procedure ExportToStream(Stream: TStream; Format: TVittixExportFormat);
    function ExportToString(Format: TVittixExportFormat): string;
    
    // Format-specific exports
    procedure ExportToCSV(const FileName: string);
    procedure ExportToTSV(const FileName: string);
    procedure ExportToExcel(const FileName: string);
    procedure ExportToHTML(const FileName: string);
    procedure ExportToPDF(const FileName: string);
    /// <summary>Exports print-ready HTML to FileName and opens it in the
    /// system browser. The file remains at the caller-chosen path so the
    /// browser can reload or print it later.</summary>
    procedure OpenHTMLPrintPreview(const FileName: string);
    procedure ExportToXML(const FileName: string);
    procedure ExportToJSON(const FileName: string);
    procedure ExportToClipboard(Format: TVittixExportFormat = vefTSV);
    
    // Stream versions
    procedure ExportToCSVStream(Stream: TStream);
    procedure ExportToTSVStream(Stream: TStream);
    procedure ExportToHTMLStream(Stream: TStream);
    procedure ExportToXMLStream(Stream: TStream);
    procedure ExportToJSONStream(Stream: TStream);
    
    procedure Cancel;

    /// <summary>Builds the TSV text for a selection copy: the selected rows
    /// when the grid has dgMultiSelect with more than one selected row,
    /// otherwise the current cell's value. Values use the same formatting as
    /// the machine-readable exports (full-precision invariant, or the locale
    /// display text when ExportLocaleFormat is on); values containing tabs,
    /// quotes or line breaks are quoted. Visible columns and grid order are
    /// respected; the dataset cursor is preserved.</summary>
    function BuildCopyText(AIncludeHeaders: Boolean): string;

    /// <summary>Writes BuildCopyText to the clipboard through the
    /// retry-tolerant clipboard helpers.</summary>
    procedure CopySelectionToClipboard(AIncludeHeaders: Boolean);

    property PDFOptions: TVittixPDFOptions read FPDFOptions;
    property Grid: TVittixDBGrid read FGrid;
    property Dataset: TDataSet read FDataset;
    property Options: TVittixExportOptions read FOptions write FOptions;
    property OnProgress: TVittixExportProgressEvent read FOnProgress write FOnProgress;
  end;

  // Helper class for Excel export
  TVittixExcelExporter = class
  private
    FExporter: TVittixDBGridExporter;
    // Resolved per export column: -1 means "no usable grid width" and the
    // heuristic length in FHeuristicMax is used instead (in characters).
    FTextWidths: TArray<Double>;
    FHeuristicMax: TArray<Integer>;
    procedure WriteSheetXML(AStream: TStream);
    function BuildStylesXML: string;
    function BuildColsXML(ColumnCount: Integer): string;
    function ColumnLetter(Index: Integer): string;
    function CellStyleForField(AField: TField): Integer;
    procedure ResolveColumnWidths(Columns: TList<TColumn>);
    procedure AddInlineTextCell(Rows: TStrings; AColumnIndex, ARow: Integer;
      const Text: string);
    procedure EmitDataCell(Rows: TStrings; AColumnIndex, ARow: Integer;
      AField: TField);
    procedure WriteXLSX(Stream: TStream);
  public
    constructor Create(AExporter: TVittixDBGridExporter);
    procedure ExportToXLSX(Stream: TStream);
  end;

implementation

uses
  System.Math,
  System.IOUtils,
  System.DateUtils,
  System.StrUtils,
  Winapi.Windows,
  Winapi.ShellAPI,
  Vcl.Forms,
  Vcl.Dialogs,
  Vittix.DBGrid.Clipboard,
  Vittix.DBGrid.Controller,
  Vittix.DBGrid.Diagnostics,
  Vittix.DBGrid.Exact.Aggregation,
  Data.FmtBcd;

{ TVittixExportOptions }

constructor TVittixExportOptions.Create;
begin
  inherited;
  SetDefaults;
end;

procedure TVittixExportOptions.SetDefaults;
begin
  FExportVisibleOnly := True;
  FExportFilteredOnly := True;
  FScope := vdsDefault;
  FIncludeHeaders := True;
  FIncludeFooter := False;
  FMaxRows := 0;
  FXlsxRowLimit := 1048576;
  FXlsxRowLimitAction := xraRaise;
  FDateFormat := 'yyyy-mm-dd';
  FTimeFormat := 'hh:nn:ss';
  FDateTimeFormat := 'yyyy-mm-dd hh:nn:ss';
  FCurrencyFormat := '#,##0.00';
  FFloatFormat := '0.00';
  FBooleanAsText := True;
  FExportLocaleFormat := False;
  FTrueText := 'Yes';
  FFalseText := 'No';
  FNullText := '';
  FDelimiter := ',';
  FQuoteChar := '"';
  FEncoding := TEncoding.UTF8;
end;

procedure TVittixExportOptions.Assign(Source: TPersistent);
var
  Src: TVittixExportOptions;
begin
  if Source is TVittixExportOptions then
  begin
    Src := TVittixExportOptions(Source);
    FExportVisibleOnly := Src.ExportVisibleOnly;
    FExportFilteredOnly := Src.ExportFilteredOnly;
    FScope := Src.Scope;
    FIncludeHeaders := Src.IncludeHeaders;
    FIncludeFooter := Src.IncludeFooter;
    FMaxRows := Src.MaxRows;
    FXlsxRowLimit := Src.XlsxRowLimit;
    FXlsxRowLimitAction := Src.XlsxRowLimitAction;
    FDateFormat := Src.DateFormat;
    FTimeFormat := Src.TimeFormat;
    FDateTimeFormat := Src.DateTimeFormat;
    FCurrencyFormat := Src.CurrencyFormat;
    FFloatFormat := Src.FloatFormat;
    FBooleanAsText := Src.BooleanAsText;
    FExportLocaleFormat := Src.ExportLocaleFormat;
    FTrueText := Src.TrueText;
    FFalseText := Src.FalseText;
    FNullText := Src.NullText;
    FDelimiter := Src.Delimiter;
    FEncoding := Src.FEncoding;   // Added FEncoding
    FQuoteChar := Src.QuoteChar;
  end
  else
    inherited;
end;

{ TVittixDBGridExporter }

constructor TVittixDBGridExporter.Create(AGrid: TVittixDBGrid);
begin
  inherited Create(nil);
  FGrid := AGrid;
  FDataset := nil;
  
  if Assigned(FGrid) and Assigned(FGrid.DataSource) then
    FDataset := FGrid.DataSource.DataSet;
    
  FSourceDataSet := FDataset;
  FOptions := TVittixExportOptions.Create;
  FPDFOptions := TVittixPDFOptions.Create;
  FCancelled := False;

  // The exporter only holds raw references; ask both components to signal
  // their destruction so the pointers are cleared instead of dangling
  // (a dataset on a data module outlives no one's assumptions).
  if Assigned(FGrid) then
    FGrid.FreeNotification(Self);
  if Assigned(FDataset) then
    FDataset.FreeNotification(Self);
end;

destructor TVittixDBGridExporter.Destroy;
begin
  // Symmetric deregistration: the grid and dataset usually outlive this
  // exporter, and their later destruction must not broadcast opRemove into
  // freed memory.
  if Assigned(FGrid) then
    FGrid.RemoveFreeNotification(Self);
  if Assigned(FSourceDataSet) then
    FSourceDataSet.RemoveFreeNotification(Self);
  FPDFOptions.Free;
  FOptions.Free;
  inherited;
end;

procedure TVittixDBGridExporter.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited;
  if Operation = opRemove then
  begin
    if AComponent = FSourceDataSet then FSourceDataSet := nil;
    if AComponent = FDataset then
      FDataset := nil
    else if AComponent = FGrid then
    begin
      FGrid := nil;
      FDataset := nil;
      FSourceDataSet := nil;
    end;
  end;
end;

function TVittixDBGridExporter.ResolveField(AColumn: TColumn): TField;
begin
  Result := nil;
  if AColumn = nil then Exit;
  if FOperationScope = vdsDefault then Exit(AColumn.Field);
  if FScopeFields <> nil then FScopeFields.TryGetValue(AColumn, Result);
  if Result = nil then
    raise EVittixExportError.Create('Export field is missing from the selected scope');
end;

function TVittixDBGridExporter.ColumnInfoFor(AColumn: TColumn): TVittixDBGridColumnInfo;
begin
  Result := nil;
  if not Assigned(FGrid) or not Assigned(AColumn) or (AColumn.FieldName = '') then
    Exit;
  Result := FGrid.ColumnInfo.FindByFieldName(AColumn.FieldName);
end;

function TVittixDBGridExporter.HeaderCaptionFor(AColumn: TColumn): string;
var
  Info: TVittixDBGridColumnInfo;
begin
  // A per-column ExportCaption overrides the grid title in every
  // caption-based header row.
  Info := ColumnInfoFor(AColumn);
  if Assigned(Info) and (Info.ExportCaption <> '') then
    Result := Info.ExportCaption
  else
    Result := AColumn.Title.Caption;
end;

function TVittixDBGridExporter.GetExportColumns: TList<TColumn>;
var
  I: Integer;
begin
  Result := TList<TColumn>.Create;

  if not Assigned(FGrid) then
    Exit;

  for I := 0 to FGrid.Columns.Count - 1 do
  begin
    // ExportInclude=False opts a column out of every export format,
    // independent of the visible-only switch.
    if not ExportColumnIncluded(FGrid.Columns[I]) then
      Continue;
    if FOptions.ExportVisibleOnly and not FGrid.Columns[I].Visible then
      Continue;
    Result.Add(FGrid.Columns[I]);
  end;
end;

function TVittixDBGridExporter.ExportColumnIncluded(AColumn: TColumn): Boolean;
var
  Info: TVittixDBGridColumnInfo;
begin
  Info := ColumnInfoFor(AColumn);
  Result := not Assigned(Info) or Info.ExportInclude;
end;

function NativeCurrencyDisplayBcd(Value: Currency): TBcd;
var
  Units: Int64;
  Magnitude: UInt64;
  Scale, I, Digit: Integer;
  Digits: string;
begin
  // Currency is a signed, scaled Int64. Build the same canonical BCD payload
  // as CurrToStr + StrToBcd without formatting and parsing a decimal string.
  Result := Default(TBcd);
  Move(Value, Units, SizeOf(Units));
  Scale := 4;
  if Units < 0 then Magnitude := UInt64(-(Units + 1)) + 1
  else Magnitude := UInt64(Units);
  if Magnitude = 0 then Exit(StrToBcd('0', TFormatSettings.Invariant));
  while (Scale > 0) and (Magnitude mod 10 = 0) do
  begin Magnitude := Magnitude div 10; Dec(Scale) end;
  Digits := UIntToStr(Magnitude);
  while Length(Digits) <= Scale do Digits := '0' + Digits;
  // The RTL parser appends a zero nibble to make precision even.
  if Odd(Length(Digits)) then begin Digits := Digits + '0'; Inc(Scale) end;
  Result.Precision := Length(Digits);
  Result.SignSpecialPlaces := Scale;
  if Units < 0 then Result.SignSpecialPlaces := Result.SignSpecialPlaces or $80;
  for I := 0 to Length(Digits) - 1 do
  begin
    Digit := Ord(Digits[I + 1]) - Ord('0');
    if I mod 2 = 0 then Result.Fraction[I div 2] := Digit shl 4
    else Result.Fraction[I div 2] := Result.Fraction[I div 2] or Digit;
  end;
end;

function FormatNativeExportDecimal(const Mask: string; const Value: TBcd): string;
begin
  // Preserve the shared scientific-zero workaround and existing scientific
  // mask behavior. Ordinary masks avoid allocating a temporary BCD Variant.
  if (Pos('E', Mask) > 0) or (Pos('e', Mask) > 0) then
    Result := FormatVittixNumericValue(Mask, VarFMTBcdCreate(Value))
  else
    Result := FormatBcd(Mask, Value);
end;

function TVittixDBGridExporter.FormatFieldValue(Field: TField): string;
begin
  Result := FormatFieldValue(Field, False);
end;

function TVittixDBGridExporter.FormatFieldValue(Field: TField;
  AMachineReadable: Boolean): string;
var Native: TBcd;
begin
  if Field.IsNull then
  begin
    Result := FOptions.NullText;
    Exit;
  end;

  case Field.DataType of
    ftString, ftWideString, ftMemo, ftWideMemo, ftFmtMemo:
      Result := Field.AsString;

    ftSmallint, ftInteger, ftWord, ftLargeint, ftAutoInc:
      Result := Field.AsString;

    ftBoolean:
      if FOptions.BooleanAsText then
        Result := IfThen(Field.AsBoolean, FOptions.TrueText, FOptions.FalseText)
      else
        Result := Field.AsString;

    ftCurrency:
      if AMachineReadable and not FOptions.ExportLocaleFormat then
        Result := NativeNumericText(Field)
      else Result := FormatNativeExportDecimal(FOptions.CurrencyFormat,
        NativeCurrencyDisplayBcd(Field.AsCurrency));
    ftBCD, ftFMTBcd:
      begin
        if AMachineReadable and not FOptions.ExportLocaleFormat then
          Result := NativeNumericText(Field)
        else
        begin
          if Field is TBCDField then Native := TBCDField(Field).AsBCD
          else if Field is TFMTBCDField then Native := TFMTBCDField(Field).AsBCD
          else raise EVittixExportError.Create('Native decimal field access is required');
          Result := FormatNativeExportDecimal(FOptions.FloatFormat, Native);
        end;
      end;
    ftFloat, ftSingle, ftExtended:
      if AMachineReadable and not FOptions.ExportLocaleFormat then
        Result := FormatNumberInvariant(Field.AsFloat)
      else Result := FormatFloat(FOptions.FloatFormat, Field.AsFloat);

    ftDate:
      Result := FormatDateTime(FOptions.DateFormat, Field.AsDateTime);

    ftTime:
      Result := FormatDateTime(FOptions.TimeFormat, Field.AsDateTime);

    ftDateTime, ftTimeStamp:
      Result := FormatDateTime(FOptions.DateTimeFormat, Field.AsDateTime);

  else
    Result := Field.AsString;
  end;
end;

function TVittixDBGridExporter.NativeNumericText(Field: TField): string;
begin
  case Field.DataType of
    ftSmallint, ftInteger, ftWord, ftLongWord, ftAutoInc, ftLargeint, ftShortint, ftByte:
      Result := Field.AsString;
    ftCurrency: Result := CurrToStr(Field.AsCurrency,TFormatSettings.Invariant);
    ftBCD: if Field is TBCDField then
      Result := BcdToStr(TBCDField(Field).AsBCD,TFormatSettings.Invariant)
      else raise EVittixExportError.Create('Native BCD field access is required');
    ftFMTBcd: if Field is TFMTBCDField then
      Result := BcdToStr(TFMTBCDField(Field).AsBCD,TFormatSettings.Invariant)
      else raise EVittixExportError.Create('Native FMTBCD field access is required');
  else Result := FormatNumberInvariant(Field.AsFloat);
  end;
end;

function TVittixDBGridExporter.XlsxNeedsText(Field: TField; const Text: string): Boolean;
var Digits: string; C: Char; First, Last: Integer;
begin
  Result := False;
  if not (Field.DataType in [ftSmallint,ftInteger,ftWord,ftLongWord,ftAutoInc,
    ftLargeint,ftShortint,ftByte,ftCurrency,ftBCD,ftFMTBcd]) then Exit;
  // Exact native serialization has no exponent. Count significant decimal digits
  // without a floating conversion; insignificant leading/trailing zeroes do not
  // force an otherwise ordinary number into a text cell.
  Digits := '';
  for C in Text do if CharInSet(C,['0'..'9']) then Digits := Digits+C;
  First := 1; Last := Length(Digits);
  while (First<=Last) and (Digits[First]='0') do Inc(First);
  while (Last>=First) and (Digits[Last]='0') do Dec(Last);
  Result := Last-First+1>15;
end;

function TVittixDBGridExporter.FormatNumberInvariant(Value: Double): string;
begin
  // Existing approximate floating-point contract: 15 significant digits.
  // Native integral, Currency and BCD serialization bypasses this helper.
  Result := FloatToStrF(Value, ffGeneral, 15, 0, TFormatSettings.Invariant);
end;

function TVittixDBGridExporter.IsNumericValueText(const Value: string): Boolean;
var
  V: Extended;
begin
  // Locale parse first, then invariant, so "1234.5" counts as numeric even
  // on machines whose decimal separator is ','.
  Result := TryStrToFloat(Trim(Value), V);
  if not Result then
    Result := TryStrToFloat(Trim(Value), V, TFormatSettings.Invariant);
end;

function TVittixDBGridExporter.IsNumericFieldType(AField: TField): Boolean;
begin
  Result := AField.DataType in [ftSmallint, ftInteger, ftWord, ftLongWord,
    ftAutoInc, ftLargeint, ftShortint, ftByte, ftSingle, ftFloat,
    ftCurrency, ftBCD, ftFMTBcd, ftExtended];
end;

function TVittixDBGridExporter.EscapeCSV(const Value: string): string;
var
  NeedsQuotes: Boolean;
begin
  // Formula-injection neutralization is only for text Excel could evaluate.
  // Values that parse as numbers (-5, -12.50, +441234567890) are genuine
  // numeric data and must survive export unchanged so they paste back into
  // Excel as numbers instead of text.
  // Only leading signs need numeric parsing: other values either cannot
  // trigger neutralization, or (= and @) cannot be numeric in the first place.
  Result := Value;
  if Value <> '' then
    case Value[1] of
      '+', '-':
        begin
          TVittixDBGridDiagnostics.Inc(vdcExportCSVNumericParses);
          if not IsNumericValueText(Value) then
            Result := NeutralizeFormulaInjection(Value);
        end;
      '=', '@': Result := NeutralizeFormulaInjection(Value);
    end;

  NeedsQuotes := (Pos(FOptions.Delimiter, Value) > 0) or
                 (Pos(FOptions.QuoteChar, Value) > 0) or
                 (Pos(#13, Result) > 0) or
                 (Pos(#10, Result) > 0);

  if NeedsQuotes then
  begin
    Result := StringReplace(Result, FOptions.QuoteChar,
      FOptions.QuoteChar + FOptions.QuoteChar, [rfReplaceAll]);
    Result := FOptions.QuoteChar + Result + FOptions.QuoteChar;
  end
end;

function TVittixDBGridExporter.NeutralizeFormulaInjection(const Value: string): string;
begin
  Result := Value;
  if Result = '' then
    Exit;

  case Result[1] of
    '=', '+', '-', '@':
      Result := '''' + Result;
  end;
end;

function TVittixDBGridExporter.EscapeHTML(const Value: string): string;
var
  SB: TStringBuilder;
  Ch: Char;
  NeedsEscape: Boolean;
begin
  // Single pass; identical output to replacing & first and then < > " '.
  NeedsEscape := False;
  for Ch in Value do
    if CharInSet(Ch, ['&', '<', '>', '"', '''']) then
    begin
      NeedsEscape := True;
      Break;
    end;
  if not NeedsEscape then Exit(Value);
  SB := TStringBuilder.Create(Length(Value) + 16);
  try
    for Ch in Value do
      case Ch of
        '&': SB.Append('&amp;');
        '<': SB.Append('&lt;');
        '>': SB.Append('&gt;');
        '"': SB.Append('&quot;');
        '''': SB.Append('&#39;');
      else
        SB.Append(Ch);
      end;
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

function TVittixDBGridExporter.EscapeXML(const Value: string): string;
var
  SB: TStringBuilder;
  Ch: Char;
  NeedsEscape: Boolean;
begin
  NeedsEscape := False;
  for Ch in Value do
    if (Ord(Ch) < $20) or CharInSet(Ch, ['&', '<', '>', '"', '''']) then
    begin
      NeedsEscape := True;
      Break;
    end;
  if not NeedsEscape then Exit(Value);
  SB := TStringBuilder.Create(Length(Value) + 8);
  try
    for Ch in Value do
    begin
      // Characters illegal in XML 1.0 (0x00-0x08, 0x0B, 0x0C, 0x0E-0x1F)
      // make Excel reject the file; drop them. Tab, CR and LF are legal.
      if (Ord(Ch) < $20) and not (Ord(Ch) in [9, 10, 13]) then
        Continue;

      case Ch of
        '&': SB.Append('&amp;');
        '<': SB.Append('&lt;');
        '>': SB.Append('&gt;');
        '"': SB.Append('&quot;');
        '''': SB.Append('&apos;');
      else
        SB.Append(Ch);
      end;
    end;
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

function TVittixDBGridExporter.EscapeJSON(const Value: string): string;
var
  SB: TStringBuilder;
  Ch: Char;
  NeedsEscape: Boolean;
begin
  NeedsEscape := False;
  for Ch in Value do
    if (Ord(Ch) < $20) or (Ch = '\') or (Ch = '"') then
    begin
      NeedsEscape := True;
      Break;
    end;
  if not NeedsEscape then Exit(Value);
  SB := TStringBuilder.Create(Length(Value) + 8);
  try
    for Ch in Value do
    begin
      case Ch of
        '\': SB.Append('\\');
        '"': SB.Append('\"');
        #8:  SB.Append('\b');
        #9:  SB.Append('\t');
        #10: SB.Append('\n');
        #12: SB.Append('\f');
        #13: SB.Append('\r');
      else
        // Escape the remaining control characters (0x00-0x1F): raw control
        // bytes produce invalid JSON that most parsers reject.
        if Ord(Ch) < $20 then
        begin
          SB.Append('\u');
          SB.Append(IntToHex(Ord(Ch), 4));
        end
        else
          SB.Append(Ch);
      end;
    end;
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

function TVittixDBGridExporter.SanitizeXMLTagName(const TagName: string): string;
var
  SB: TStringBuilder;
  Ch: Char;
begin
  SB := TStringBuilder.Create(Length(TagName) + 1);
  try
    for Ch in TagName do
    begin
      if CharInSet(Ch, ['A'..'Z', 'a'..'z', '0'..'9', '_', '-', '.']) then
        SB.Append(Ch)
      else
        SB.Append('_');
    end;
    Result := SB.ToString;
  finally
    SB.Free;
  end;

  // XML names must not start with a digit, '-' or '.'.
  if (Length(Result) > 0) and CharInSet(Result[1], ['0'..'9', '-', '.']) then
    Result := '_' + Result;
  if Result = '' then
    Result := '_field';
end;

procedure TVittixDBGridExporter.CheckProgress(Current, Total: Integer);
var
  Cancel: Boolean;
begin
  if Assigned(FOnProgress) then
  begin
    Cancel := False;
    FOnProgress(Self, Current, Total, Cancel);
    if Cancel then
      FCancelled := True;
  end;
  
  if FPumpWatch.ElapsedMilliseconds >= 50 then
  begin
    FPumpWatch := TStopwatch.StartNew;
    Application.ProcessMessages;
  end;
end;

function TVittixDBGridExporter.CaptureProgressTotal: Integer;
begin
  Result := 0;
  if not Assigned(FOnProgress) then
    Exit;

  // RecordCount can fetch rows on some datasets. Read once, after any
  // temporary filter change. Virtual paging exposes a global RecordCount,
  // but export iterates only the loaded page, so use its local row count.
  if (FDataset is TVittixPagedDataSet) and
     TVittixPagedDataSet(FDataset).GlobalScrollActive then
    Result := TVittixPagedDataSet(FDataset).LoadedRecordCount
  else
    Result := FDataset.RecordCount;
  if (FOptions.MaxRows > 0) and
     ((Result < 0) or (Result > FOptions.MaxRows)) then
    Result := FOptions.MaxRows;
  if Result < 0 then
    Result := 0;
end;

procedure TVittixDBGridExporter.Cancel;
begin
  FCancelled := True;
end;

{ Export to File }

procedure TVittixDBGridExporter.ExportToFile(const FileName: string; 
  Format: TVittixExportFormat);
begin
  ExportToFileAtomic(
    FileName,
    procedure(Stream: TStream)
    begin
      ExportToStream(Stream, Format);
    end);
end;

procedure TVittixDBGridExporter.ExportToFileAtomic(const FileName: string;
  const ExportProc: TProc<TStream>);
var
  TempFileName: string;
  BackupFileName: string;
  TempStream: TFileStream;
begin
  if FExporting then
    raise EVittixExportError.Create('An export is already running on this exporter');
  // Every entry point must reset the cancel flag here: the file-format
  // methods (ExportToCSV, ExportToHTML, ...) come straight through this
  // helper, so a cancelled export must not poison the next one.
  FCancelled := False;

  // Stage the temp file next to the target so the final Move stays on one
  // volume (an atomic rename rather than a slow cross-volume copy).
  TempFileName := TPath.Combine(TPath.GetDirectoryName(FileName),
    '~vittix-' + TPath.GetGUIDFileName(False) + '.tmp');
  BackupFileName := TempFileName + '.bak';
  try
    TempStream := TFileStream.Create(TempFileName, fmCreate);
    try
      ExportProc(TempStream);
      if FCancelled then
        raise EAbort.Create('Export cancelled');
    finally
      TempStream.Free;
    end;

    // TFile.Replace swaps the staged file over the existing target in one
    // operation: if the target is locked the original file survives, which
    // a delete-then-move sequence cannot guarantee. A backup name must be
    // supplied (an empty one raises before the swap), and is removed again
    // once the swap succeeded.
    if TFile.Exists(FileName) then
    begin
      TFile.Replace(TempFileName, FileName, BackupFileName);
      if TFile.Exists(BackupFileName) then
        try TFile.Delete(BackupFileName) except end;
    end
    else
      TFile.Move(TempFileName, FileName);
  except
    // Never leave the staged temp file (or a stale backup) behind,
    // cancellation included.
    on E: Exception do
    begin
      if TFile.Exists(TempFileName) then
        try TFile.Delete(TempFileName) except end;
      if TFile.Exists(BackupFileName) then
        try TFile.Delete(BackupFileName) except end;
      raise;
    end;
  end;
end;

procedure TVittixDBGridExporter.ExportToStream(Stream: TStream; 
  Format: TVittixExportFormat);
var
  ExcelExporter: TVittixExcelExporter;
begin
  ExecuteExport(procedure
  begin
  case Format of
    vefCSV:        WriteCSVStream(Stream);
    vefTSV:        WriteTSVStream(Stream);
    vefText:       ExportToTextStream(Stream);
    vefHTML:       WriteHTMLStream(Stream);
    vefXML:        WriteXMLStream(Stream);
    vefJSON:       WriteJSONStream(Stream);

    vefExcelXLSX:
    begin
      ExcelExporter := TVittixExcelExporter.Create(Self);
      try
        ExcelExporter.WriteXLSX(Stream);
      finally ExcelExporter.Free; end;
    end;
    vefPDF:        WritePDFStream(Stream);
  else
    raise EVittixExportError.Create('Unsupported export format');
  end;
  end, Format = vefPDF);
end;

procedure TVittixDBGridExporter.ExecuteExport(const Action: TProc; PDF: Boolean);
var
  WasEnabled: Boolean;
  DiagScope: TVittixDiagScope;
  OwnedScope, Source: TDataSet;
  I: Integer;
begin
  if FExporting then raise EVittixExportError.Create('An export is already running on this exporter');
  FExporting := True;
  FOperationScope := FOptions.Scope;
  if PDF and (FOperationScope = vdsDefault) then
    if FOptions.ExportFilteredOnly then FOperationScope := vdsFilteredDataset
    else FOperationScope := vdsEntireDataset;
  FCancelled := False; FProgressTotal := 0;
  WasEnabled := Assigned(FGrid) and FGrid.Enabled;
  OwnedScope := nil;
  FPumpWatch := TStopwatch.StartNew;
  TVittixDBGridDiagnostics.Inc(vdcExportCalls);
  DiagScope := TVittixDiagScope.Start(vdtExportElapsed);
  try
    if (FGrid = nil) or (FGrid.DataSource = nil) then
      raise EVittixExportError.Create('Export grid has no dataset');
    Source := FGrid.DataSource.DataSet;
    if Assigned(Source) and (Source.State in dsEditModes) then
    begin
      if FOperationScope <> vdsDefault then
        raise EVittixDataScopeError.Create('Post or cancel the edit before a scoped operation');
      raise EVittixExportError.Create('Post or cancel the dataset edit before exporting');
    end;
    FGrid.Enabled := False;
    if FSourceDataSet <> Source then
    begin
      if FSourceDataSet <> nil then FSourceDataSet.RemoveFreeNotification(Self);
      FSourceDataSet := Source;
      if Source <> nil then Source.FreeNotification(Self);
    end;
    FDataset := FSourceDataSet;
    if FOperationScope <> vdsDefault then
    begin
      if FOptions.IncludeFooter and (FOptions.MaxRows > 0) then
        raise EVittixExportError.Create('A scoped footer requires an untruncated export');
      OwnedScope := FGrid.Controller.OpenDataScope(FOperationScope,
        function: Boolean
        begin
          CheckProgress(0, 0);
          Result := not FCancelled;
        end);
      if PDF and ((FGrid = nil) or (FSourceDataSet = nil)) then
        raise EVittixExportError.Create('PDF source was removed during scope acquisition');
      FDataset := OwnedScope;
      FScopeFields := TDictionary<TColumn, TField>.Create;
      for I := 0 to FGrid.Columns.Count - 1 do
        FScopeFields.Add(FGrid.Columns[I], FDataset.FindField(FGrid.Columns[I].FieldName));
      if FOptions.IncludeFooter then
      begin
        FScopeColumns := TVittixDBGridColumns.Create(nil);
        FScopeColumns.Assign(FGrid.ColumnInfo);
        TVittixDBGridAggregationEngine.ValidateSummarySources(Source, FScopeColumns);
        for I := 0 to FScopeColumns.Count - 1 do
          if (FScopeColumns[I].SummaryExpression = '') and (FScopeColumns[I].AggregationType <> vatNone) and
             (FGrid.Controller.AggregationNumericMode = vanExact) and
             (FScopeColumns[I].AggregationType <> vatCount) and
             not IsTrustedStoredNumericField(Source.FindField(FScopeColumns[I].FieldName)) then
            raise EVittixExportError.Create('Scoped exact footer requires trusted native source fields');
        FScopeAggregation := TVittixDBGridAggregationEngine.Create(FDataset, FScopeColumns);
        FScopeAggregation.NumericMode := FGrid.Controller.AggregationNumericMode;
        FScopeAggregation.ExactAvgOutputScale := FGrid.Controller.ExactAvgOutputScale;
        FScopeAggregation.OnFormatAggregation := FGrid.Controller.OnFormatAggregation;
        FScopeAggregation.Recalculate;
      end;
    end;
    Action();
  finally
    try
      FreeAndNil(FScopeFields);
      FreeAndNil(FScopeAggregation);
      FreeAndNil(FScopeColumns);
      FDataset := FSourceDataSet;
      try OwnedScope.Free
      finally
        if Assigned(FGrid) then FGrid.Enabled := WasEnabled;
      end;
    finally
      FExporting := False;
      FOperationScope := vdsDefault;
      DiagScope.Stop;
    end;
  end;
end;

function TVittixDBGridExporter.ExportToString(Format: TVittixExportFormat): string;
var
  Stream: TStringStream;
  SavedEncoding: TEncoding;
begin
  if Format = vefPDF then raise EVittixExportError.Create('PDF is binary; use ExportToFile or ExportToStream');
  // Options.Encoding describes files. A string is Unicode already, so the
  // bytes in between always use UTF-8.
  SavedEncoding := FOptions.Encoding;
  Stream := TStringStream.Create('', TEncoding.UTF8);
  try
    FOptions.Encoding := TEncoding.UTF8;
    ExportToStream(Stream, Format);
    Result := Stream.DataString;
  finally
    FOptions.Encoding := SavedEncoding;
    Stream.Free;
  end;
end;

procedure TVittixDBGridExporter.ExportToPDF(const FileName: string);
begin ExportToFile(FileName, vefPDF) end;

procedure TVittixDBGridExporter.WritePDFStream(Stream: TStream);
var
  Doc: TVittixPDFDocument;
  Cols: TList<TColumn>;
  Fields: TArray<TField>;
  Masks: TArray<string>;
  Rows: TList<TVittixPDFRow>;
  Row: TVittixPDFRow;
  O: TVittixPDFOptions;
  I, Limit, TextUnits: Integer;
  Info: TVittixDBGridColumnInfo;
  F: TField;
  Native: TBcd;
  Mask: string;
  Data: TDataSet;
  function PrintText(Field: TField; const DisplayMask: string): string;
  begin
    if Field.IsNull then Exit(FOptions.NullText);
    if Field is TNumericField then
    begin
      Mask := DisplayMask;
      if Mask = '' then Mask := TNumericField(Field).DisplayFormat;
      case Field.DataType of
        ftSmallint, ftInteger, ftWord, ftLargeint, ftAutoInc, ftLongWord, ftShortint, ftByte:
          if Mask='' then Exit(IntToStr(Field.AsLargeInt))
          else Exit(FormatVittixNumericValue(Mask, Field.AsLargeInt));
        ftCurrency: if Mask='' then Exit(CurrToStr(Field.AsCurrency))
          else Exit(FormatVittixNumericValue(Mask, Field.AsCurrency));
        ftBCD, ftFMTBcd:
          begin
            if not TryGetFieldBcd(Field,Native) then
              raise EVittixPDFError.Create('PDF requires native BCD values');
            if Mask='' then Exit(BcdToStr(Native));
            Exit(FormatVittixNumericValue(Mask,VarFMTBcdCreate(Native)));
          end;
      end;
      Exit(Field.DisplayText);
    end;
    if Field.DataType in [ftMemo,ftWideMemo,ftFmtMemo] then Exit(Field.AsString);
    Result := Field.DisplayText;
  end;
  procedure Progress(Current, Total: Integer);
  begin
    CheckProgress(Current,Total);
    if FCancelled then raise EAbort.Create('PDF printing cancelled');
    if (FGrid=nil) or (FSourceDataSet=nil) or not Data.Active then
      raise EVittixPDFError.Create('PDF source was removed during printing');
  end;
begin
  if Stream=nil then raise EVittixPDFError.Create('PDF stream is required');
  Data:=FDataset;
  if (Data=nil) or not Data.Active then raise EVittixPDFError.Create('PDF dataset is not active');
  Doc:=Default(TVittixPDFDocument);
  O:=TVittixPDFOptions.Create; Cols:=nil; Rows:=nil;
  try
    O.Assign(FPDFOptions); Limit:=FOptions.MaxRows;
    Doc.IncludeHeaders:=FOptions.IncludeHeaders;
    Cols:=GetExportColumns;
    if Cols.Count=0 then raise EVittixPDFError.Create('PDF has no included columns');
    SetLength(Doc.Columns,Cols.Count); SetLength(Fields,Cols.Count); SetLength(Masks,Cols.Count);
    for I:=0 to Cols.Count-1 do
    begin
      F:=ResolveField(Cols[I]);
      if F=nil then raise EVittixPDFError.Create('PDF columns must be bound to fields');
      if (Cols[I].Field<>nil) and Assigned(Cols[I].Field.OnGetText) then
        raise EVittixPDFError.Create('PDF scopes require fields without display callbacks');
      Fields[I]:=F;
      Doc.Columns[I].Caption:=HeaderCaptionFor(Cols[I]);
      Doc.Columns[I].Width:=Max(1,Cols[I].Width);
      Doc.Columns[I].Alignment:=Cols[I].Alignment;
      Doc.Columns[I].Numeric:=IsNumericFieldType(F);
      Info:=ColumnInfoFor(Cols[I]);
      if Info<>nil then Masks[I]:=Info.DisplayFormat;
      if FGrid.ColumnBandsVisible and (Info<>nil) then Doc.Columns[I].BandPath:=Info.HeaderBandPath;
    end;
    if FOptions.IncludeFooter then Doc.Footer:=BuildFooterRow(Cols);
    // No borrowed column pointers survive a progress callback.
    FreeAndNil(Cols);
    Rows:=TList<TVittixPDFRow>.Create; TextUnits:=0;
    Data.First;
    while not Data.Eof do
    begin
      if (Limit>0) and (Rows.Count>=Limit) then Break;
      if Rows.Count>=100000 then raise EVittixPDFError.Create('PDF is limited to 100000 rows');
      SetLength(Row,0); SetLength(Row,Length(Fields));
      for I:=0 to High(Fields) do
      begin
        Row[I]:=PrintText(Fields[I],Masks[I]);
        if Length(Row[I])>65536 then raise EVittixPDFError.Create('PDF cell text limit exceeded');
        Inc(TextUnits,Length(Row[I]));
        if TextUnits>16*1024*1024 then raise EVittixPDFError.Create('PDF snapshot text limit exceeded');
      end;
      Rows.Add(Row); Progress(Rows.Count,0); Data.Next;
    end;
    Doc.Rows:=Rows.ToArray;
    TVittixPDFPrinter.Write(Stream,Doc,O,
      procedure(Current, Total: Integer)
      begin
        CheckProgress(Current,Total);
        if FCancelled then raise EAbort.Create('PDF printing cancelled');
        if (FGrid=nil) or (FSourceDataSet=nil) or not Data.Active then
          raise EVittixPDFError.Create('PDF source was removed during printing');
      end);
  finally Rows.Free; Cols.Free; O.Free end;
end;

{ Export iteration and footer helpers }

function TVittixDBGridExporter.BeginExportIteration(
  out AFilteredToggledOff: Boolean): TBookmark;
begin
  Result := nil;
  AFilteredToggledOff := False;
  if FGrid <> nil then FGrid.ValidateRowSelection;
  if not Assigned(FDataSet) or not FDataSet.Active then Exit;
  // Always preserve the current dataset position across the export.
  Result := FDataSet.GetBookMark;
  // When ExportFilteredOnly is False but the dataset is currently filtered
  // (controller filter active), export every record by temporarily disabling
  // filtering. The fixed DataLinkDataSetChanged no longer tears down engines
  // for same-dataset Filtered changes, so this is safe.
  AFilteredToggledOff := (FOperationScope = vdsDefault) and
    (not FOptions.ExportFilteredOnly) and FDataSet.Filtered;
  if AFilteredToggledOff then
    FDataSet.Filtered := False;
end;

procedure TVittixDBGridExporter.EndExportIteration(
  ABookmark: TBookmark; const AFilteredToggledOff: Boolean);
begin
  if not Assigned(FDataSet) then Exit;
  try
    // Re-enable filtering first: the bookmark was captured in the filtered
    // view and re-filtering resets the cursor, so the position must be
    // restored only after the dataset is back in its original state.
    // This is decoupled from the bookmark: GetBookmark returns nil on an
    // empty dataset, and the filter must still be restored in that case.
    if AFilteredToggledOff then
      FDataSet.Filtered := True;
    if Assigned(ABookmark) and FDataSet.Active then
    begin
      try
        FDataSet.GotoBookMark(ABookmark);
      except
        try
          FDataSet.First;
        except
        end;
      end;
    end;
  finally
    // Bookmark release must not be skipped by a failed position restore.
    FDataSet.FreeBookmark(ABookmark);
  end;
end;

function TVittixDBGridExporter.BuildFooterRow(
  const AColumns: TList<TColumn>): TArray<string>;
var
  I: Integer;
  Col: TColumn;
  Ctrl: TVittixDBGridController;
  ScopeInfo: TVittixDBGridColumnInfo;
begin
  SetLength(Result, AColumns.Count);
  for I := 0 to AColumns.Count - 1 do
  begin
    Col := AColumns[I];
    if not Assigned(Col) or (Col.FieldName = '') then
      Continue;
    Result[I] := '';
    if not Assigned(FGrid) then Continue;
    if FScopeAggregation <> nil then
    begin
      ScopeInfo := FScopeColumns.FindByFieldName(Col.FieldName);
      if ScopeInfo = nil then Continue;
      if ScopeInfo.FooterText <> '' then Result[I] := ScopeInfo.FooterText
      else Result[I] := FScopeAggregation.GetAggregationDisplayText(ScopeInfo);
      Continue;
    end;
    Ctrl := FGrid.Controller;
    if Assigned(Ctrl) then
      Result[I] := Ctrl.FooterDisplayText(Col.FieldName);
  end;
end;

{ CSV Export }

procedure TVittixDBGridExporter.ExportToCSV(const FileName: string);
begin
  ExportToFileAtomic(
    FileName,
    procedure(Stream: TStream)
    begin
      ExportToCSVStream(Stream);
    end);
end;

{
  TVittixDBGridExporter.ExportToCSVStream
}
procedure TVittixDBGridExporter.ExportToCSVStream(Stream: TStream);
begin
  ExecuteExport(procedure begin WriteCSVStream(Stream); end);
end;

procedure TVittixDBGridExporter.WriteCSVStream(Stream: TStream);
var
  Writer: TStreamWriter;
  Columns: TList<TColumn>;
  RowBuffer: TStringBuilder;
  I, RowCount: Integer;
  Col: TColumn;
  FooterRow: TArray<string>;
  Bookmark: TBookmark;
  FilteredToggledOff: Boolean;
  SavePos: Int64;
begin
  if not Assigned(FDataset) or not FDataset.Active then
    raise EVittixExportError.Create('Dataset is not active');

  // Direct stream calls bypass ExportToFileAtomic, so reset the flag here
  // as well: one cancelled export must not poison the next.
  FCancelled := False;

  SavePos := Stream.Position;
  RowBuffer := nil;
  Writer := TStreamWriter.Create(Stream, FOptions.Encoding);
  try
    RowBuffer := TStringBuilder.Create(4096);
    Columns := GetExportColumns;
    try
      // Write header
      if FOptions.IncludeHeaders then
      begin
        RowBuffer.Clear;
        for I := 0 to Columns.Count - 1 do
        begin
          if I > 0 then
            RowBuffer.Append(FOptions.Delimiter);
          RowBuffer.Append(EscapeCSV(HeaderCaptionFor(Columns[I])));
        end;
        Writer.WriteLine(RowBuffer.ToString);
      end;

      // Prepare iteration: preserve position; when ExportFilteredOnly is False
      // and the dataset is filtered, export all records.
      Bookmark := BeginExportIteration(FilteredToggledOff);

      // Write data
      FDataset.DisableControls;
      try
        FProgressTotal := CaptureProgressTotal;
        FDataset.First;
        RowCount := 0;

        while not FDataset.Eof do
        begin
          if (FOptions.MaxRows > 0) and (RowCount >= FOptions.MaxRows) then
            Break;
          if FCancelled then
            Break;

          RowBuffer.Clear;
          for I := 0 to Columns.Count - 1 do
          begin
            if I > 0 then
              RowBuffer.Append(FOptions.Delimiter);

            Col := Columns[I];
            if Assigned(ResolveField(Col)) then
              RowBuffer.Append(EscapeCSV(FormatFieldValue(ResolveField(Col), True)));
          end;

          Writer.WriteLine(RowBuffer.ToString);

          Inc(RowCount);
          if RowCount mod 100 = 0 then
            CheckProgress(RowCount, FProgressTotal);

          FDataset.Next;
        end;
      finally
        // Restore must not prevent the controls from being re-enabled.
        try
          EndExportIteration(Bookmark, FilteredToggledOff);
        finally
          FDataset.EnableControls;
        end;
      end;

      // Footer row
      if FOptions.IncludeFooter then
      begin
        FooterRow := BuildFooterRow(Columns);
        RowBuffer.Clear;
        for I := 0 to Columns.Count - 1 do
        begin
          if I > 0 then
            RowBuffer.Append(FOptions.Delimiter);
          RowBuffer.Append(EscapeCSV(FooterRow[I]));
        end;
        Writer.WriteLine(RowBuffer.ToString);
      end;

    finally
      Columns.Free;
    end;
  finally
    RowBuffer.Free;
    Writer.Free;
  end;

  TVittixDBGridDiagnostics.Inc(vdcExportBytesWritten, Stream.Position - SavePos);
  TVittixDBGridDiagnostics.Inc(vdcExportRowsWritten, RowCount);
end;

{ TSV Export }

procedure TVittixDBGridExporter.ExportToTSV(const FileName: string);
var
  OldDelimiter: Char;
begin
  if FExporting then
    raise EVittixExportError.Create('An export is already running on this exporter');
  OldDelimiter := FOptions.Delimiter;
  try
    FOptions.Delimiter := #9; // Tab
    ExportToCSV(FileName); // This will call ExportToCSVStream internally
  finally
    FOptions.Delimiter := OldDelimiter;
  end;
end;

procedure TVittixDBGridExporter.ExportToTextStream(Stream: TStream);
var
  Writer: TStreamWriter;
  Columns: TList<TColumn>;
  Line: string;
  I, J, RowCount: Integer;
  SavePos: Int64;
  Col: TColumn;
  MaxLengths: TArray<Integer>;
  // Single traversal: rows are formatted in the first pass so no second
  // dataset scan is needed to compute column widths (server-side datasets
  // make a second First/Next sweep expensive).
  RowCache: TArray<TArray<string>>;
  RowData: TArray<string>;
  FooterRow: TArray<string>;
  Bookmark: TBookmark;
  FilteredToggledOff: Boolean;
begin
  if not Assigned(FDataset) or not FDataset.Active then
    raise EVittixExportError.Create('Dataset is not active');

  FCancelled := False;

  SavePos := Stream.Position;
  Writer := TStreamWriter.Create(Stream, FOptions.Encoding);
  try
    Columns := GetExportColumns;
    try
      SetLength(MaxLengths, Columns.Count);
      for I := 0 to Columns.Count - 1 do
        MaxLengths[I] := Length(HeaderCaptionFor(Columns[I]));

      SetLength(RowCache, 0);

      // Prepare iteration: preserve position; when ExportFilteredOnly is False
      // and the dataset is filtered, export all records.
      Bookmark := BeginExportIteration(FilteredToggledOff);

      // Single pass: collect all data AND compute max widths simultaneously
      FDataset.DisableControls;
      try
        FProgressTotal := CaptureProgressTotal;
        FDataset.First;
        RowCount := 0;

        while not FDataset.Eof do
        begin
          if (FOptions.MaxRows > 0) and (RowCount >= FOptions.MaxRows) then
            Break;
          if FCancelled then Break;

          SetLength(RowData, Columns.Count);
          for I := 0 to Columns.Count - 1 do
          begin
            Col := Columns[I];
            if Assigned(ResolveField(Col)) then
              // A fixed-width row cannot carry line breaks: flatten any
              // embedded CR/LF so one record stays one output line.
              RowData[I] := StringReplace(
                StringReplace(FormatFieldValue(ResolveField(Col)), sLineBreak, ' ', [rfReplaceAll]),
                #10, ' ', [rfReplaceAll])
            else
              RowData[I] := '';

            if Length(RowData[I]) > MaxLengths[I] then
              MaxLengths[I] := Length(RowData[I]);
          end;

          SetLength(RowCache, Length(RowCache) + 1);
          RowCache[High(RowCache)] := RowData;

          Inc(RowCount);
          if RowCount mod 100 = 0 then
            CheckProgress(RowCount, FProgressTotal);

          FDataset.Next;
        end;
      finally
        // Restore must not prevent the controls from being re-enabled.
        try
          EndExportIteration(Bookmark, FilteredToggledOff);
        finally
          FDataset.EnableControls;
        end;
      end;

      // Write header from in-memory widths (no dataset access needed)
      if FOptions.IncludeHeaders then
      begin
        Line := '';
        for I := 0 to Columns.Count - 1 do
          Line := Line + Format('%-*s', [MaxLengths[I] + 1, HeaderCaptionFor(Columns[I])]);
        Writer.WriteLine(Line);
        // Separator line
        Line := '';
        for I := 0 to Columns.Count - 1 do
          Line := Line + StringOfChar('-', MaxLengths[I]) + ' ';
        Writer.WriteLine(Line);
      end;

      // Write data from cache — no second dataset traversal
      for J := 0 to High(RowCache) do
      begin
        if FCancelled then Break;
        Line := '';
        for I := 0 to Columns.Count - 1 do
          Line := Line + Format('%-*s', [MaxLengths[I] + 1, RowCache[J][I]]);
        Writer.WriteLine(Line);
      end;

      // Footer row (aggregation / footer text), aligned like the data rows
      if FOptions.IncludeFooter then
      begin
        FooterRow := BuildFooterRow(Columns);
        Line := '';
        for I := 0 to Columns.Count - 1 do
          Line := Line + Format('%-*s', [MaxLengths[I] + 1, FooterRow[I]]);
        Writer.WriteLine(Line);
      end;

    finally
      Columns.Free;
    end;
  finally
    Writer.Free;
  end;

  TVittixDBGridDiagnostics.Inc(vdcExportBytesWritten, Stream.Position - SavePos);
  TVittixDBGridDiagnostics.Inc(vdcExportRowsWritten, RowCount);
end;

procedure TVittixDBGridExporter.ExportToTSVStream(Stream: TStream);
begin
  ExecuteExport(procedure begin WriteTSVStream(Stream); end);
end;

procedure TVittixDBGridExporter.WriteTSVStream(Stream: TStream);
var
  OldDelimiter: Char;
begin
  OldDelimiter := FOptions.Delimiter;
  try
    FOptions.Delimiter := #9; // Tab
    WriteCSVStream(Stream);
  finally
    FOptions.Delimiter := OldDelimiter;
  end;
end;

{ HTML Export }

procedure TVittixDBGridExporter.ExportToHTML(const FileName: string);
begin
  ExportToFileAtomic(
    FileName,
    procedure(Stream: TStream)
    begin
      ExportToHTMLStream(Stream);
    end);
end;

procedure TVittixDBGridExporter.OpenHTMLPrintPreview(const FileName: string);
var
  FullPath: string;
begin
  if Trim(FileName) = '' then
    raise EVittixExportError.Create('Print preview file name is empty');

  FullPath := ExpandFileName(FileName);
  ExportToHTML(FullPath);
  if NativeInt(ShellExecute(0, 'open', PChar(FullPath), nil, nil,
    SW_SHOWNORMAL)) <= 32 then
    raise EVittixExportError.CreateFmt(
      'Could not open print preview in the system browser: %s', [FullPath]);
end;

procedure TVittixDBGridExporter.ExportToHTMLStream(Stream: TStream);
begin
  ExecuteExport(procedure begin WriteHTMLStream(Stream); end);
end;

procedure TVittixDBGridExporter.WriteHTMLStream(Stream: TStream);
var
  Writer: TStreamWriter;
  Columns: TList<TColumn>;
  RowBuffer: TStringBuilder;
  I, RowCount: Integer;
  CellField: TField;
  FooterRow: TArray<string>;
  Bookmark: TBookmark;
  FilteredToggledOff: Boolean;
  SavePos: Int64;
begin
  if not Assigned(FDataset) or not FDataset.Active then
    raise EVittixExportError.Create('Dataset is not active');

  FCancelled := False;

  SavePos := Stream.Position;
  RowBuffer := nil;
  Writer := TStreamWriter.Create(Stream, TEncoding.UTF8);
  try
    // One buffered write per row: per-token TStreamWriter.Write calls dominate
    // the cost of a large export.
    RowBuffer := TStringBuilder.Create(4096);
    Columns := GetExportColumns;
    try
      // HTML header
      Writer.WriteLine('<!DOCTYPE html>');
      Writer.WriteLine('<html>');
      Writer.WriteLine('<head>');
      Writer.WriteLine('<meta charset="UTF-8">');
      Writer.WriteLine('<title>Exported Data</title>');
      Writer.WriteLine('<style>');
      Writer.WriteLine('table { border-collapse: collapse; width: 100%; font-family: Arial, sans-serif; }');
      Writer.WriteLine('th { background-color: #4CAF50; color: white; padding: 8px; text-align: left; border: 1px solid #ddd; }');
      Writer.WriteLine('td { padding: 8px; border: 1px solid #ddd; }');
      Writer.WriteLine('tr:nth-child(even) { background-color: #f2f2f2; }');
      Writer.WriteLine('tr:hover { background-color: #ddd; }');
      Writer.WriteLine('tr.footer-row td { font-weight: bold; background-color: #d9e1f2; }');
      Writer.WriteLine('@media print {');
      Writer.WriteLine('  @page { margin: 12mm; }');
      Writer.WriteLine('  thead { display: table-header-group; }');
      Writer.WriteLine('  tr { break-inside: avoid; page-break-inside: avoid; }');
      Writer.WriteLine('  tr:hover { background-color: inherit; }');
      Writer.WriteLine('}');
      Writer.WriteLine('</style>');
      Writer.WriteLine('</head>');
      Writer.WriteLine('<body>');
      Writer.WriteLine('<table>');

      // Table header
      if FOptions.IncludeHeaders then
      begin
        Writer.Write('<thead><tr>');
        for I := 0 to Columns.Count - 1 do
        begin
          Writer.Write('<th>');
          Writer.Write(EscapeHTML(HeaderCaptionFor(Columns[I])));
          Writer.Write('</th>');
        end;
        Writer.WriteLine('</tr></thead>');
      end;

      // Table body
      Writer.WriteLine('<tbody>');

      // Prepare iteration: preserve position; when ExportFilteredOnly is False
      // and the dataset is filtered, export all records.
      Bookmark := BeginExportIteration(FilteredToggledOff);

      FDataset.DisableControls;
      try
        FProgressTotal := CaptureProgressTotal;
        FDataset.First;
        RowCount := 0;

        while not FDataset.Eof do
        begin
          if (FOptions.MaxRows > 0) and (RowCount >= FOptions.MaxRows) then
            Break;
          if FCancelled then
            Break;

          RowBuffer.Clear;
          RowBuffer.Append('<tr>');

          for I := 0 to Columns.Count - 1 do
          begin
            RowBuffer.Append('<td>');
            CellField := ResolveField(Columns[I]);
            if Assigned(CellField) then
              RowBuffer.Append(EscapeHTML(FormatFieldValue(CellField)));
            RowBuffer.Append('</td>');
          end;

          RowBuffer.Append('</tr>');
          Writer.WriteLine(RowBuffer.ToString);

          Inc(RowCount);
          if RowCount mod 100 = 0 then
            CheckProgress(RowCount, FProgressTotal);

          FDataset.Next;
        end;
      finally
        // Restore must not prevent the controls from being re-enabled.
        try
          EndExportIteration(Bookmark, FilteredToggledOff);
        finally
          FDataset.EnableControls;
        end;
      end;

      // Footer row (aggregation / footer text)
      if FOptions.IncludeFooter then
      begin
        FooterRow := BuildFooterRow(Columns);
        Writer.Write('<tr class="footer-row">');
        for I := 0 to Columns.Count - 1 do
        begin
          Writer.Write('<td>');
          Writer.Write(EscapeHTML(FooterRow[I]));
          Writer.Write('</td>');
        end;
        Writer.WriteLine('</tr>');
      end;

      Writer.WriteLine('</tbody>');
      Writer.WriteLine('</table>');
      Writer.WriteLine('</body>');
      Writer.WriteLine('</html>');

    finally
      Columns.Free;
    end;
  finally
    RowBuffer.Free;
    Writer.Free;
  end;

  TVittixDBGridDiagnostics.Inc(vdcExportBytesWritten, Stream.Position - SavePos);
  TVittixDBGridDiagnostics.Inc(vdcExportRowsWritten, RowCount);
end;

{ XML Export }

procedure TVittixDBGridExporter.ExportToXML(const FileName: string);
begin
  ExportToFileAtomic(
    FileName,
    procedure(Stream: TStream)
    begin
      ExportToXMLStream(Stream);
    end);
end;

procedure TVittixDBGridExporter.ExportToXMLStream(Stream: TStream);
begin
  ExecuteExport(procedure begin WriteXMLStream(Stream); end);
end;

procedure TVittixDBGridExporter.WriteXMLStream(Stream: TStream);
var
  Writer: TStreamWriter;
  Columns: TList<TColumn>;
  RowBuffer: TStringBuilder;
  I, RowCount: Integer;
  Col: TColumn;
  CellField: TField;
  FieldName: string;
  TagNames: TArray<string>;
  FooterRow: TArray<string>;
  Bookmark: TBookmark;
  FilteredToggledOff: Boolean;
  SavePos: Int64;
begin
  if not Assigned(FDataset) or not FDataset.Active then
    raise EVittixExportError.Create('Dataset is not active');

  FCancelled := False;

  SavePos := Stream.Position;

  RowBuffer := nil;
  Writer := TStreamWriter.Create(Stream, TEncoding.UTF8);
  try
    RowBuffer := TStringBuilder.Create(4096);
    Columns := GetExportColumns;
    try
      SetLength(TagNames, Columns.Count);
      for I := 0 to Columns.Count - 1 do
        if Assigned(Columns[I].Field) then
          TagNames[I] := SanitizeXMLTagName(Columns[I].Field.FieldName);
      Writer.WriteLine('<?xml version="1.0" encoding="UTF-8"?>');
      Writer.WriteLine('<data>');

      // Prepare iteration: preserve position; when ExportFilteredOnly is False
      // and the dataset is filtered, export all records.
      Bookmark := BeginExportIteration(FilteredToggledOff);

      FDataset.DisableControls;
      try
        FProgressTotal := CaptureProgressTotal;
        FDataset.First;
        RowCount := 0;

        while not FDataset.Eof do
        begin
          if (FOptions.MaxRows > 0) and (RowCount >= FOptions.MaxRows) then
            Break;
          if FCancelled then
            Break;

          RowBuffer.Clear;
          RowBuffer.Append('  <row>').Append(Writer.NewLine);

          for I := 0 to Columns.Count - 1 do
          begin
            CellField := ResolveField(Columns[I]);
            if Assigned(CellField) then
            begin
              FieldName := TagNames[I];
              RowBuffer.Append('    <'); // Indent for readability
              RowBuffer.Append(FieldName);
              RowBuffer.Append('>');
              RowBuffer.Append(EscapeXML(FormatFieldValue(CellField, True)));
              RowBuffer.Append('</');
              RowBuffer.Append(FieldName);
              RowBuffer.Append('>').Append(Writer.NewLine);
            end;
          end;

          RowBuffer.Append('  </row>').Append(Writer.NewLine);
          Writer.Write(RowBuffer.ToString);

          Inc(RowCount);
          if RowCount mod 100 = 0 then
            CheckProgress(RowCount, FProgressTotal);

          FDataset.Next;
        end;
      finally
        // Restore must not prevent the controls from being re-enabled.
        try
          EndExportIteration(Bookmark, FilteredToggledOff);
        finally
          FDataset.EnableControls;
        end;
      end;

      // Footer row (aggregation / footer text)
      if FOptions.IncludeFooter then
      begin
        FooterRow := BuildFooterRow(Columns);
        Writer.WriteLine('  <footer>');
        for I := 0 to Columns.Count - 1 do
        begin
          Col := Columns[I];
          if not Assigned(Col) or (Col.FieldName = '') then
            Continue;
          if Assigned(ResolveField(Col)) then
            FieldName := SanitizeXMLTagName(ResolveField(Col).FieldName)
          else
            FieldName := SanitizeXMLTagName(Col.FieldName);
          Writer.Write('    <');
          Writer.Write(FieldName);
          Writer.Write('>');
          Writer.Write(EscapeXML(FooterRow[I]));
          Writer.Write('</');
          Writer.Write(FieldName);
          Writer.WriteLine('>');
        end;
        Writer.WriteLine('  </footer>');
      end;

      Writer.WriteLine('</data>');

    finally
      Columns.Free;
    end;
  finally
    RowBuffer.Free;
    Writer.Free;
  end;

  TVittixDBGridDiagnostics.Inc(vdcExportBytesWritten, Stream.Position - SavePos);
  TVittixDBGridDiagnostics.Inc(vdcExportRowsWritten, RowCount);
end;

{ JSON Export }

procedure TVittixDBGridExporter.ExportToJSON(const FileName: string);
begin
  ExportToFileAtomic(
    FileName,
    procedure(Stream: TStream)
    begin
      ExportToJSONStream(Stream);
    end);
end;

function TVittixDBGridExporter.JSONValueForField(AField: TField): string;
begin
  if AField.IsNull then
    Exit('null');

  case AField.DataType of
    ftBoolean:
      if AField.AsBoolean then
        Result := 'true'
      else
        Result := 'false';

    ftSmallint, ftInteger, ftWord, ftLongWord, ftAutoInc, ftLargeint,
    ftShortint, ftByte:
      Result := AField.AsString;

    ftSingle, ftFloat, ftCurrency, ftBCD, ftFMTBcd, ftExtended:
      Result := NativeNumericText(AField);
  else
    Result := '"' + EscapeJSON(FormatFieldValue(AField, True)) + '"';
  end;
end;

procedure TVittixDBGridExporter.ExportToJSONStream(Stream: TStream);
begin
  ExecuteExport(procedure begin WriteJSONStream(Stream); end);
end;

procedure TVittixDBGridExporter.WriteJSONStream(Stream: TStream);
var
  Writer: TStreamWriter;
  Columns: TList<TColumn>;
  RowBuffer: TStringBuilder;
  I, RowCount: Integer;
  Col: TColumn;
  CellField: TField;
  FirstRow, FirstCol: Boolean;
  FooterRow: TArray<string>;
  Bookmark: TBookmark;
  FilteredToggledOff: Boolean;
  SavePos: Int64;
begin
  if not Assigned(FDataset) or not FDataset.Active then
    raise EVittixExportError.Create('Dataset is not active');

  FCancelled := False;

  SavePos := Stream.Position;
  RowBuffer := nil;
  Writer := TStreamWriter.Create(Stream, TEncoding.UTF8);
  try
    RowBuffer := TStringBuilder.Create(4096);
    Columns := GetExportColumns;
    try
      Writer.WriteLine('[');

      // Prepare iteration: preserve position; when ExportFilteredOnly is False
      // and the dataset is filtered, export all records.
      Bookmark := BeginExportIteration(FilteredToggledOff);

      FDataset.DisableControls;
      try
        FProgressTotal := CaptureProgressTotal;
        FDataset.First;
        RowCount := 0;
        FirstRow := True;

        while not FDataset.Eof do
        begin
          if (FOptions.MaxRows > 0) and (RowCount >= FOptions.MaxRows) then
            Break;
          if FCancelled then
            Break;

          RowBuffer.Clear;
          if not FirstRow then
            RowBuffer.Append(',').Append(Writer.NewLine);
          FirstRow := False;

          RowBuffer.Append('  {');

          FirstCol := True;
          for I := 0 to Columns.Count - 1 do
          begin
            CellField := ResolveField(Columns[I]);
            if Assigned(CellField) then
            begin
              if not FirstCol then
                RowBuffer.Append(', ');
              FirstCol := False;

              RowBuffer.Append('"');
              RowBuffer.Append(EscapeJSON(CellField.FieldName));
              RowBuffer.Append('": ');
              RowBuffer.Append(JSONValueForField(CellField));
            end;
          end;

          RowBuffer.Append('}');
          Writer.Write(RowBuffer.ToString);

          Inc(RowCount);
          if RowCount mod 100 = 0 then
            CheckProgress(RowCount, FProgressTotal);

          FDataset.Next;
        end;

        // Footer values are display text, so they stay strings. The
        // "__footer__" key marks the trailing object so consumers iterating
        // data rows never mistake it for a record.
        if FOptions.IncludeFooter then
        begin
          FooterRow := BuildFooterRow(Columns);
          if not FirstRow then
            Writer.WriteLine(',');
          Writer.Write('  {"__footer__": {');

          FirstCol := True;
          for I := 0 to Columns.Count - 1 do
          begin
            Col := Columns[I];
            if not Assigned(Col) or (Col.FieldName = '') then
              Continue;
            if not FirstCol then
              Writer.Write(', ');
            FirstCol := False;

            Writer.Write('"');
            if Assigned(ResolveField(Col)) then
              Writer.Write(EscapeJSON(ResolveField(Col).FieldName))
            else
              Writer.Write(EscapeJSON(Col.FieldName));
            Writer.Write('": "');
            Writer.Write(EscapeJSON(FooterRow[I]));
            Writer.Write('"');
          end;

          Writer.Write('}}');
        end;

        Writer.WriteLine;
      finally
        // Restore must not prevent the controls from being re-enabled.
        try
          EndExportIteration(Bookmark, FilteredToggledOff);
        finally
          FDataset.EnableControls;
        end;
      end;

      Writer.WriteLine(']');

    finally
      Columns.Free;
    end;
  finally
    RowBuffer.Free;
    Writer.Free;
  end;

  TVittixDBGridDiagnostics.Inc(vdcExportBytesWritten, Stream.Position - SavePos);
  TVittixDBGridDiagnostics.Inc(vdcExportRowsWritten, RowCount);
end;

{ Excel Export }

procedure TVittixDBGridExporter.ExportToExcel(const FileName: string);
begin
  if not SameText(TPath.GetExtension(FileName), '.xlsx') then
    raise EVittixExportError.Create('Only .xlsx export is supported');

  ExportToFileAtomic(
    FileName,
    procedure(Stream: TStream)
    begin
      ExportToStream(Stream, vefExcelXLSX);
    end);
end;

{ Clipboard Export }

procedure TVittixDBGridExporter.ExportToClipboard(Format: TVittixExportFormat);
var
  Data: string;
begin
  Data := ExportToString(Format);
  if FCancelled then
    raise EAbort.Create('Clipboard export cancelled');
  VittixSetClipboardText(Data);
end;

{ Selection copy }

function TVittixDBGridExporter.BuildCopyText(AIncludeHeaders: Boolean): string;
var
  Columns: TList<TColumn>;
  Lines: TStringList;
  Line: string;
  I, RowIndex: Integer;
  Col: TColumn;
  CellField: TField;
  MultiSelect: Boolean;
  Bookmark: TBookmark;
  SavedDelimiter: Char;
  Source: TDataSet;
begin
  Result := '';
  if FExporting then raise EVittixExportError.Create('An export is already running on this exporter');
  if (FGrid=nil) or (FGrid.DataSource=nil) then Exit;
  Source := FGrid.DataSource.DataSet;
  if FSourceDataSet<>Source then
  begin
    if FSourceDataSet<>nil then FSourceDataSet.RemoveFreeNotification(Self);
    FSourceDataSet:=Source;
    if Source<>nil then Source.FreeNotification(Self);
  end;
  FDataset:=Source;
  if Assigned(Source) and (Source.State in dsEditModes) and
     (dgMultiSelect in FGrid.Options) and (FGrid.SelectedRows.Count>1) then
    raise EVittixExportError.Create('Post or cancel the dataset edit before copying selected rows');
  FGrid.ValidateRowSelection;
  if not Assigned(FDataset) or not FDataset.Active then Exit;

  Columns := GetExportColumns;
  Lines := TStringList.Create;
  try
    // The copy is TSV: EscapeCSV quotes any value containing the delimiter,
    // quotes or line breaks, so embedded tabs/newlines survive one cell.
    SavedDelimiter := FOptions.Delimiter;
    FOptions.Delimiter := #9;
    try
      MultiSelect := Assigned(FGrid) and
        (dgMultiSelect in FGrid.Options) and
        (FGrid.SelectedRows.Count > 1);

      if not MultiSelect then
      begin
        // Single current cell: just the value, formatted like an export.
        // A grid without selection state yet falls back to the first
        // visible column of the current record.
        CellField := nil;
        if Assigned(FGrid) then
        begin
          CellField := FGrid.SelectedField;
          if not Assigned(CellField) and (Columns.Count > 0) then
            CellField := Columns[0].Field;
        end;
        if Assigned(CellField) then
          Result := EscapeCSV(FormatFieldValue(CellField, True));
        Exit;
      end;

      FDataset.DisableControls;
      Bookmark := nil;
      try
        if AIncludeHeaders then
        begin
          Line := '';
          for I := 0 to Columns.Count - 1 do
          begin
            if I > 0 then
              Line := Line + #9;
            Line := Line + EscapeCSV(HeaderCaptionFor(Columns[I]));
          end;
          Lines.Add(Line);
        end;

        // Preserve the cursor across the selection walk.
        Bookmark := FDataset.GetBookmark;
        for RowIndex := 0 to FGrid.SelectedRows.Count - 1 do
        begin
          // A selection can hold stale entries after rows were deleted or a
          // page was reloaded; a nonexistent row cannot be copied, so skip
          // it instead of failing the whole copy.
          if not FDataset.BookmarkValid(FGrid.SelectedRows.Items[RowIndex]) then
            Continue;
          FDataset.GotoBookmark(FGrid.SelectedRows.Items[RowIndex]);
          Line := '';
          for I := 0 to Columns.Count - 1 do
          begin
            if I > 0 then
              Line := Line + #9;
            Col := Columns[I];
            if Assigned(ResolveField(Col)) then
              Line := Line + EscapeCSV(FormatFieldValue(ResolveField(Col), True));
          end;
          Lines.Add(Line);
        end;
      finally
        if Bookmark <> nil then
        begin
          try
            if FDataset.BookmarkValid(Bookmark) then
              FDataset.GotoBookmark(Bookmark);
          finally
            FDataset.FreeBookmark(Bookmark);
          end;
        end;
        FDataset.EnableControls;
      end;

      Result := Lines.Text;
    finally
      FOptions.Delimiter := SavedDelimiter;
    end;
  finally
    Lines.Free;
    Columns.Free;
  end;
end;

procedure TVittixDBGridExporter.CopySelectionToClipboard(
  AIncludeHeaders: Boolean);
begin
  VittixSetClipboardText(BuildCopyText(AIncludeHeaders));
end;

{ TVittixExcelExporter }

const
  // Integer-family values are written straight from AsString: the digits are
  // locale-independent and no Double round-trip can lose precision for
  // Int64 magnitudes beyond 2^53.
  XLSX_INTEGER_FIELD_TYPES = [ftSmallint, ftInteger, ftWord, ftLongWord,
    ftAutoInc, ftLargeint, ftShortint, ftByte];
  XLSX_DATE_FIELD_TYPES = [ftDate, ftTime, ftDateTime, ftTimeStamp];

function ExcelSerialFromDateTime(const ADateTime: TDateTime): Double;
var
  DayPart: Double;
begin
  // Excel 1900 date system. Serials match Delphi's day numbers from
  // 1900-03-01 on; earlier real dates shift by one because Excel (wrongly)
  // treats 1900 as a leap year and reserves serial 60 for the non-existent
  // 29 February. Day part 0 (and below) carries time-only values (TField on
  // ftTime reports 0.xx) and must not be shifted.
  DayPart := Trunc(ADateTime);
  if (DayPart >= 1) and (DayPart < 61) then
    DayPart := DayPart - 1;
  Result := DayPart + Frac(ADateTime);
end;

constructor TVittixExcelExporter.Create(AExporter: TVittixDBGridExporter);
begin
  inherited Create;
  FExporter := AExporter;
end;

function TVittixExcelExporter.ColumnLetter(Index: Integer): string;
begin
  Result := '';
  Inc(Index);

  while Index > 0 do
  begin
    Result := Chr(Ord('A') + ((Index - 1) mod 26)) + Result;
    Index := (Index - 1) div 26;
  end;
end;

procedure TVittixExcelExporter.ResolveColumnWidths(Columns: TList<TColumn>);
var
  I: Integer;
  Pixels: Integer;
begin
  SetLength(FTextWidths, Columns.Count);
  SetLength(FHeuristicMax, Columns.Count);
  for I := 0 to Columns.Count - 1 do
  begin
    // Heuristic width: header caption plus breathing room. It is fixed
    // before any row is written so <cols> can precede <sheetData> without
    // buffering the sheet.
    FHeuristicMax[I] := Length(FExporter.HeaderCaptionFor(Columns[I])) + 2;

    Pixels := Columns[I].Width;
    if Pixels > 6 then
      // Excel's width unit counts maximum-width digits; Calibri 11 at 96 DPI
      // has a 7 px digit and cells pad 5 px in total. The value is stored
      // quantized to 1/256 like Excel itself does.
      FTextWidths[I] := Round((Pixels - 5) / 7 * 256) / 256
    else
      FTextWidths[I] := -1;
  end;
end;

function TVittixExcelExporter.BuildColsXML(ColumnCount: Integer): string;
var
  SB: TStringBuilder;
  I: Integer;
  Width: Double;
  FS: TFormatSettings;
begin
  if ColumnCount = 0 then
    Exit('');

  FS := TFormatSettings.Invariant;
  SB := TStringBuilder.Create;
  try
    SB.Append('<cols>');
    for I := 0 to ColumnCount - 1 do
    begin
      if (I <= High(FTextWidths)) and (FTextWidths[I] >= 0) then
        Width := FTextWidths[I]
      else if I <= High(FHeuristicMax) then
        Width := FHeuristicMax[I]
      else
        Continue;
      if Width < 5 then
        Width := 5;
      // The width must use an invariant decimal point; a locale comma would
      // make Excel reject the whole worksheet. Two decimals match the
      // precision Excel displays.
      SB.Append(Format('<col min="%d" max="%d" width="%s" customWidth="1"/>',
        [I + 1, I + 1, FormatFloat('0.##', Width, FS)]));
    end;
    SB.Append('</cols>');
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

function TVittixExcelExporter.CellStyleForField(AField: TField): Integer;
begin
  case AField.DataType of
    ftDate: Result := 1;
    ftTime: Result := 2;
    ftDateTime, ftTimeStamp: Result := 3;
  else
    Result := 0;
  end;
end;

function TVittixExcelExporter.BuildStylesXML: string;
begin
  // The cellXfs indexes are the ones CellStyleForField hands out (s="1..3").
  // numFmtIds 164..166 carry ISO formats because the built-in date formats
  // (14/22) render differently per viewer locale.
  Result :=
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
    '<styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">' +
    '<numFmts count="3">' +
    '<numFmt numFmtId="164" formatCode="yyyy\-mm\-dd"/>' +
    '<numFmt numFmtId="165" formatCode="hh:mm:ss"/>' +
    '<numFmt numFmtId="166" formatCode="yyyy\-mm\-dd\ hh:mm:ss"/>' +
    '</numFmts>' +
    '<fonts count="1"><font><sz val="11"/><color rgb="FF000000"/>' +
    '<name val="Calibri"/><family val="2"/></font></fonts>' +
    '<fills count="2"><fill><patternFill patternType="none"/></fill>' +
    '<fill><patternFill patternType="gray125"/></fill></fills>' +
    '<borders count="1"><border><left/><right/><top/><bottom/><diagonal/></border></borders>' +
    '<cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs>' +
    '<cellXfs count="4">' +
    '<xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/>' +
    '<xf numFmtId="164" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"/>' +
    '<xf numFmtId="165" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"/>' +
    '<xf numFmtId="166" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"/>' +
    '</cellXfs>' +
    '<cellStyles count="1"><cellStyle name="Normal" xfId="0" builtinId="0"/></cellStyles>' +
    '<dxfs count="0"/>' +
    '<tableStyles count="0" defaultTableStyle="TableStyleMedium9" defaultPivotStyle="PivotStyleLight16"/>' +
    '</styleSheet>';
end;

procedure TVittixExcelExporter.AddInlineTextCell(Rows: TStrings;
  AColumnIndex, ARow: Integer; const Text: string);
begin
  Rows.Add(Format('<c r="%s%d" t="inlineStr">', [ColumnLetter(AColumnIndex), ARow]));
  Rows.Add('<is><t xml:space="preserve">' + FExporter.EscapeXML(Text) + '</t></is>');
  Rows.Add('</c>');
end;

procedure TVittixExcelExporter.EmitDataCell(Rows: TStrings;
  AColumnIndex, ARow: Integer; AField: TField);
var
  CellRef: string;
  Value: string;
begin
  CellRef := Format('%s%d', [ColumnLetter(AColumnIndex), ARow]);

  // NULL: an empty cell (no <v> and no inline empty string) so Excel never
  // shows a phantom value and column type inference stays clean.
  if AField.IsNull then
  begin
    Rows.Add(Format('<c r="%s"/>', [CellRef]));
    Exit;
  end;

  // Locale opt-out keeps the pre-1.2 wholesale-text behavior: everything is
  // written as the configured display text so the file matches what the
  // grid showed.
  if FExporter.Options.ExportLocaleFormat then
  begin
    AddInlineTextCell(Rows, AColumnIndex, ARow,
      FExporter.FormatFieldValue(AField, True));
    Exit;
  end;

  if AField.DataType in XLSX_DATE_FIELD_TYPES then
  begin
    // Excel serial number + a date/time/datetime number format style; the
    // serial uses the invariant '.' so no locale can break the cell.
    Rows.Add(Format('<c r="%s" t="n" s="%d"><v>%s</v></c>', [
      CellRef,
      CellStyleForField(AField),
      FExporter.FormatNumberInvariant(ExcelSerialFromDateTime(AField.AsDateTime))]));
    Exit;
  end;

  if FExporter.IsNumericFieldType(AField) then
  begin
    Value := FExporter.NativeNumericText(AField);
    if FExporter.XlsxNeedsText(AField,Value) then
    begin
      // Approved REL-045 policy: preserve exact native values beyond Excel's
      // 15-significant-digit contract as inline text. These cells are not normal
      // numeric formula operands. Ordinary numeric/date/bool/null cells remain.
      AddInlineTextCell(Rows,AColumnIndex,ARow,Value);
      Exit;
    end;
    // t="n" stated explicitly: the OOXML default happens to be numeric, but
    // the tests and consumers should not have to rely on a default.
    Rows.Add(Format('<c r="%s" t="n"><v>%s</v></c>', [CellRef, Value]));
    Exit;
  end;

  if AField.DataType = ftBoolean then
  begin
    Rows.Add(Format('<c r="%s" t="b"><v>%d</v></c>',
      [CellRef, Ord(AField.AsBoolean)]));
    Exit;
  end;

  // Strings (and anything else): inline text with whitespace preserved.
  AddInlineTextCell(Rows, AColumnIndex, ARow,
    FExporter.FormatFieldValue(AField, True));
end;

procedure WriteUTF8Text(AStream: TStream; const S: string);
var
  Bytes: TBytes;
begin
  if S = '' then Exit;
  Bytes := TEncoding.UTF8.GetBytes(S);
  AStream.WriteBuffer(Bytes[0], Length(Bytes));
end;

procedure TVittixExcelExporter.WriteSheetXML(AStream: TStream);
const
  XLSX_HARD_ROW_LIMIT = 1048576;
var
  Columns: TList<TColumn>;
  Rows: TStringList;
  I, Row, RowCount, ColumnCount: Integer;
  Col: TColumn;
  FooterRow: TArray<string>;
  Bookmark: TBookmark;
  FilteredToggledOff: Boolean;
  RowLimit, DataLimit, HeaderRows, FooterRows: Integer;
begin
  if not Assigned(FExporter.Dataset) or not FExporter.Dataset.Active then
    raise EVittixExportError.Create('Dataset is not active');

  RowLimit := FExporter.Options.XlsxRowLimit;
  if (RowLimit <= 0) or (RowLimit > XLSX_HARD_ROW_LIMIT) then
    RowLimit := XLSX_HARD_ROW_LIMIT;
  HeaderRows := Ord(FExporter.Options.IncludeHeaders);
  FooterRows := Ord(FExporter.Options.IncludeFooter);
  DataLimit := RowLimit - HeaderRows - FooterRows;
  if DataLimit < 0 then
    DataLimit := 0;

  // Write the worksheet incrementally: the XML is never accumulated in a
  // string, which is what exhausted memory on Win32 for large exports.
  Rows := TStringList.Create;
  Columns := nil;
  try
    Columns := FExporter.GetExportColumns;
    // <cols> comes first (schema order) and now depends only on the grid
    // width / caption heuristic, never on data scanned later.
    ResolveColumnWidths(Columns);
    ColumnCount := Columns.Count;

    WriteUTF8Text(AStream,
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>');
    WriteUTF8Text(AStream,
      '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">');
    WriteUTF8Text(AStream, BuildColsXML(ColumnCount));
    WriteUTF8Text(AStream, '<sheetData>');

    Row := 1;
    if FExporter.Options.IncludeHeaders then
    begin
      Rows.Clear;
      Rows.Add(Format('<row r="%d">', [Row]));
      for I := 0 to Columns.Count - 1 do
        AddInlineTextCell(Rows, I, Row, FExporter.HeaderCaptionFor(Columns[I]));
      Rows.Add('</row>');
      WriteUTF8Text(AStream, Rows.Text);
      Inc(Row);
    end;

    // Prepare iteration: preserve position; when ExportFilteredOnly is False
    // and the dataset is filtered, export all records.
    Bookmark := FExporter.BeginExportIteration(FilteredToggledOff);
    FExporter.Dataset.DisableControls;
    try
      FExporter.FProgressTotal := FExporter.CaptureProgressTotal;
      FExporter.Dataset.First;
      RowCount := 0;

      while not FExporter.Dataset.Eof do
      begin
        if (FExporter.Options.MaxRows > 0) and
          (RowCount >= FExporter.Options.MaxRows) then
          Break;
        if FExporter.FCancelled then
          Break;

        if RowCount >= DataLimit then
        begin
          if (FExporter.Options.XlsxRowLimitAction = xraRaise) or
            ((FExporter.FOperationScope <> vdsDefault) and FExporter.Options.IncludeFooter) then
            raise EVittixExportError.CreateFmt(
              'The XLSX export exceeds the worksheet row limit of %d rows ' +
              '(including the header and footer rows).', [RowLimit]);
          Break;
        end;

        Rows.Clear;
        Rows.Add(Format('<row r="%d">', [Row]));
        for I := 0 to Columns.Count - 1 do
        begin
          Col := Columns[I];
          if Assigned(FExporter.ResolveField(Col)) then
            EmitDataCell(Rows, I, Row, FExporter.ResolveField(Col));
        end;
        Rows.Add('</row>');
        WriteUTF8Text(AStream, Rows.Text);

        Inc(Row);
        Inc(RowCount);
        if RowCount mod 100 = 0 then
          FExporter.CheckProgress(RowCount, FExporter.FProgressTotal);

        FExporter.Dataset.Next;
      end;
      TVittixDBGridDiagnostics.Inc(vdcExportRowsWritten, RowCount);
    finally
      // Restore must not prevent the controls from being re-enabled.
      try
        FExporter.EndExportIteration(Bookmark, FilteredToggledOff);
      finally
        FExporter.Dataset.EnableControls;
      end;
    end;

    // Footer row: display text, so it stays an inline string cell.
    if FExporter.Options.IncludeFooter then
    begin
      FooterRow := FExporter.BuildFooterRow(Columns);
      Rows.Clear;
      Rows.Add(Format('<row r="%d">', [Row]));
      for I := 0 to Columns.Count - 1 do
        AddInlineTextCell(Rows, I, Row, FooterRow[I]);
      Rows.Add('</row>');
      WriteUTF8Text(AStream, Rows.Text);
    end;

    WriteUTF8Text(AStream, '</sheetData></worksheet>');
  finally
    Rows.Free;
    Columns.Free;
  end;
end;

procedure TVittixExcelExporter.ExportToXLSX(Stream: TStream);
begin
  FExporter.ExecuteExport(procedure begin WriteXLSX(Stream); end);
end;

procedure TVittixExcelExporter.WriteXLSX(Stream: TStream);
var
  Zip: TZipFile;
  TempStream: TMemoryStream;
  SheetStream: TFileStream;
  SheetFileName: string;

  procedure AddEntry(const ZipPath, Content: string);
  var
    EntryStream: TMemoryStream;
    Bytes: TBytes;
  begin
    Bytes := TEncoding.UTF8.GetBytes(Content);
    EntryStream := TMemoryStream.Create;
    try
      if Length(Bytes) > 0 then
        EntryStream.WriteBuffer(Bytes[0], Length(Bytes));
      EntryStream.Position := 0;
      Zip.Add(EntryStream, ZipPath);
    finally
      EntryStream.Free;
    end;
  end;
begin
  if not Assigned(FExporter.Dataset) or not FExporter.Dataset.Active then
    raise EVittixExportError.Create('Dataset is not active');

  // The worksheet is generated straight into a temp file so the raw XML is
  // never held in memory; the zip reads it in chunks.
  SheetFileName := TPath.Combine(TPath.GetTempPath,
    TGuid.NewGuid.ToString + '.vittix-sheet.xml');
  SheetStream := TFileStream.Create(SheetFileName, fmCreate);
  TempStream := TMemoryStream.Create;
  Zip := TZipFile.Create;
  try
    WriteSheetXML(SheetStream);
    SheetStream.Position := 0;
    Zip.Open(TempStream, zmWrite);
    AddEntry('[Content_Types].xml',
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
      '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' +
      '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' +
      '<Default Extension="xml" ContentType="application/xml"/>' +
      '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>' +
      '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>' +
      '<Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>' +
      '</Types>');
    AddEntry('_rels/.rels',
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
      '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
      '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>' +
      '</Relationships>');
    AddEntry('xl/workbook.xml',
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
      '<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ' +
      'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">' +
      '<sheets><sheet name="Export" sheetId="1" r:id="rId1"/></sheets>' +
      '</workbook>');
    AddEntry('xl/_rels/workbook.xml.rels',
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
      '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
      '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/>' +
      '<Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>' +
      '</Relationships>');
    AddEntry('xl/styles.xml', BuildStylesXML);
    // Add the worksheet from its stream; TZipFile reads it in chunks.
    Zip.Add(SheetStream, 'xl/worksheets/sheet1.xml');
    Zip.Close;

    TempStream.Position := 0;
    Stream.CopyFrom(TempStream, TempStream.Size);
    TVittixDBGridDiagnostics.Inc(vdcExportBytesWritten, TempStream.Size);
  finally
    Zip.Free;
    TempStream.Free;
    SheetStream.Free;
    try
      TFile.Delete(SheetFileName);
    except
      // The temp file is best-effort cleanup; a locked file must not mask
      // the export result.
    end;
  end;
end;

end.
