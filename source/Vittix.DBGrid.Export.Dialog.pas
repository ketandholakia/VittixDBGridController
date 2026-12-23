unit Vittix.DBGrid.Export.Dialog;

{$REGION 'Documentation'}
/// <summary>
/// Export Dialog for Vittix.DBGrid Component Suite
/// 
/// Provides a user-friendly interface for configuring and executing exports.
/// 
/// USAGE:
///   if TVittixExportDialog.Execute(VittixGrid) then
///     ShowMessage('Export completed successfully');
/// </summary>
{$ENDREGION}

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Variants,
  System.Classes,
  System.IniFiles,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Dialogs,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ComCtrls,
  Vittix.DBGrid,
  Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Print.PDF;

type
  TfrmExportDialog = class(TForm)
    pnlTop: TPanel;
    lblTitle: TLabel;
    pnlButtons: TPanel;
    btnExport: TButton;
    btnCancel: TButton;
    PageControl1: TPageControl;
    tabFormat: TTabSheet;
    tabOptions: TTabSheet;
    tabPreview: TTabSheet;
    grpFormat: TGroupBox;
    rbCSV: TRadioButton;
    rbTSV: TRadioButton;
    rbExcel: TRadioButton;
    rbHTML: TRadioButton;
    rbXML: TRadioButton;
    rbJSON: TRadioButton;
    rbText: TRadioButton;
    rbPDF: TRadioButton;
    cbPDFLayout: TComboBox;
    grpDestination: TGroupBox;
    rbFile: TRadioButton;
    rbClipboard: TRadioButton;
    edtFileName: TEdit;
    btnBrowse: TButton;
    grpScope: TGroupBox;
    chkVisibleOnly: TCheckBox;
    chkFilteredOnly: TCheckBox;
    chkIncludeHeaders: TCheckBox;
    // chkIncludeFooter is NOT in the DFM - created dynamically in FormCreate
    grpFormatting: TGroupBox;
    lblDateFormat: TLabel;
    edtDateFormat: TEdit;
    lblTimeFormat: TLabel;
    edtTimeFormat: TEdit;
    lblCurrencyFormat: TLabel;
    edtCurrencyFormat: TEdit;
    memoPreview: TMemo;
    ProgressBar1: TProgressBar;
    lblProgress: TLabel;
    SaveDialog1: TSaveDialog;
    
    procedure FormCreate(Sender: TObject);
    procedure btnBrowseClick(Sender: TObject);
    procedure btnExportClick(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure rbFormatClick(Sender: TObject);
    procedure rbFileClick(Sender: TObject);
    procedure PageControl1Change(Sender: TObject);
    
  private
    FGrid: TVittixDBGrid;
    FExporter: TVittixDBGridExporter;
    // Export lifecycle: while FExporting is True, btnExportClick is still
    // on the stack. The exporter pumps messages (Application.ProcessMessages
    // inside CheckProgress), so a Cancel click can arrive and be dispatched
    // DURING the export. Keep the modal result pending until the export
    // handler has stopped and released its exporter; a confirmed cancel
    // still wins over a successful result.
    FExporting: Boolean;
    FCancelRequested: Boolean;
    chkIncludeFooter: TCheckBox; // Created dynamically in FormCreate (not in DFM)
    cbDataScope: TComboBox;
    procedure DataScopeChanged(Sender: TObject);
    function GetDataScope: TVittixDataScope;
    procedure SetDataScope(Value: TVittixDataScope);
    
    procedure ApplyCaptions;
    procedure LoadDefaults;
    procedure UpdateFileName;
    procedure GeneratePreview;
    procedure ExportProgress(Sender: TObject; Current, Total: Integer; var Cancel: Boolean);
    function GetSelectedFormat: TVittixExportFormat;
    function GetFileExtension: string;
    function GetStatePath: string;
    function GetIncludeFooterChecked: Boolean;
    procedure SetIncludeFooterChecked(const Value: Boolean);
    function GetTextFormatChecked: Boolean;
    procedure SetTextFormatChecked(const Value: Boolean);
    function GetFormatStateKey(AFormat: TVittixExportFormat): string;
    procedure LoadDestinationStateForFormat(Ini: TIniFile; AFormat: TVittixExportFormat);
    procedure SaveDestinationStateForFormat(Ini: TIniFile; AFormat: TVittixExportFormat);
    
  public
    class var StateFileName: string;
    class var RootPath: string;
    /// <summary>Opens the export dialog for an active dataset. Returns True
    /// after a successful export; raises when the grid or active dataset is
    /// missing.</summary>
    class function Execute(AGrid: TVittixDBGrid): Boolean;
    /// <summary>True while the export handler is running (the export loop
    /// is on the stack and pumping messages).</summary>
    property Exporting: Boolean read FExporting;
    /// <summary>A cancellation was requested during the active export.
    /// Writable so hosts/tests can pre-confirm the cancellation question;
    /// the Cancel click then routes straight to the exporter.</summary>
    property CancelRequested: Boolean read FCancelRequested write FCancelRequested;
    /// <summary>The grid the dialog exports from (set by Execute).</summary>
    property BoundGrid: TVittixDBGrid read FGrid write FGrid;
    /// <summary>Restores the dialog's saved format and destination choices.
    /// </summary>
    procedure LoadDialogState;
    /// <summary>Persists the current format and destination choices.</summary>
    procedure SaveDialogState;
    property IncludeFooterChecked: Boolean read GetIncludeFooterChecked write SetIncludeFooterChecked;
    property DataScope: TVittixDataScope read GetDataScope write SetDataScope;
    property TextFormatChecked: Boolean read GetTextFormatChecked write SetTextFormatChecked;
    function GetActivePageIndex: Integer;
    procedure SetActivePageIndex(Value: Integer);
    /// <summary>Returns an export preview capped at 50 dataset rows.</summary>
    function GetPreviewContent: string;
  end;

  TVittixExportDialog = TfrmExportDialog;

var
  frmExportDialog: TfrmExportDialog;

implementation

{$R *.dfm}

uses
  Vittix.DBGrid.Strings,
  System.IOUtils,
  System.UITypes,
  Vittix.DBGrid.Styles;

const
  EXPORT_PREVIEW_MAX_ROWS = 50;

function FileTypeFilter(const AKind, AExtension: string): string;
begin
  Result := Format(SVittixFileType, [AKind]) + ' (*.' + AExtension + ')|*.' +
    AExtension + '|' + SVittixAllFiles + ' (*.*)|*.*';
end;

{ TfrmExportDialog }

class function TfrmExportDialog.Execute(AGrid: TVittixDBGrid): Boolean;
var
  Dlg: TfrmExportDialog;
begin
  if not Assigned(AGrid) then
    raise Exception.Create('Grid is not assigned');
    
  if not Assigned(AGrid.DataSource) or not Assigned(AGrid.DataSource.DataSet) then
    raise Exception.Create('Grid does not have a valid DataSource');
    
  if not AGrid.DataSource.DataSet.Active then
    raise Exception.Create('Dataset is not active');
    
  Dlg := TfrmExportDialog.Create(nil);
  try
    Dlg.FGrid := AGrid;
    // LoadDefaults is called from FormCreate, not here.
    // Calling it before ShowModal means the form controls don't exist yet.
    Result := Dlg.ShowModal = mrOk;
  finally
    Dlg.Free;
  end;
end;

// The form file holds the same English text for the designer.
procedure TfrmExportDialog.ApplyCaptions;
begin
  Caption := SVittixExportData;
  btnExport.Caption := SVittixExport;
  btnCancel.Caption := SVittixCancel;
  tabFormat.Caption := SVittixTabFormat;
  grpFormat.Caption := SVittixGroupFormat;
  rbCSV.Caption := SVittixFormatCSV;
  rbTSV.Caption := SVittixFormatTSV;
  rbExcel.Caption := SVittixFormatExcel;
  rbHTML.Caption := SVittixFormatHTML;
  rbXML.Caption := SVittixFormatXML;
  rbJSON.Caption := SVittixFormatJSON;
  grpDestination.Caption := SVittixGroupDestination;
  rbFile.Caption := SVittixSaveToFile;
  rbClipboard.Caption := SVittixCopyToClipboard;
  btnBrowse.Caption := SVittixBrowse;
  tabOptions.Caption := SVittixTabOptions;
  grpScope.Caption := SVittixGroupScope;
  chkVisibleOnly.Caption := SVittixVisibleOnly;
  chkFilteredOnly.Caption := SVittixFilteredOnly;
  chkIncludeHeaders.Caption := SVittixIncludeHeaders;
  grpFormatting.Caption := SVittixGroupFormatting;
  lblDateFormat.Caption := SVittixDateFormat;
  lblTimeFormat.Caption := SVittixTimeFormat;
  lblCurrencyFormat.Caption := SVittixCurrencyFormat;
  tabPreview.Caption := SVittixTabPreview;
  lblProgress.Caption := SVittixExporting;
  lblTitle.Caption := SVittixExportHeading + sLineBreak + SVittixExportSubheading;
  edtFileName.TextHint := SVittixEnterFilePath;
end;

procedure TfrmExportDialog.FormCreate(Sender: TObject);
var ScopeLabel: TLabel;
begin
  ApplyCaptions;
  // chkIncludeFooter is not in the DFM — create it in code.
  // This must happen in FormCreate (not Execute) so controls exist before use.
  chkIncludeFooter := TCheckBox.Create(Self);
  chkIncludeFooter.Parent := grpScope;
  chkIncludeFooter.Name := 'chkIncludeFooter';
  chkIncludeFooter.Caption := SVittixExportIncludeFooter;
  chkIncludeFooter.Left := chkIncludeHeaders.Left;
  chkIncludeFooter.Top := chkIncludeHeaders.Top + chkIncludeHeaders.Height + 6;
  chkIncludeFooter.Width := chkIncludeHeaders.Width;

  grpScope.Height := Vittix.DBGrid.Styles.ScaleForPPI(133, Self);
  ScopeLabel := TLabel.Create(Self);
  ScopeLabel.Parent := grpScope;
  ScopeLabel.Caption := SVittixExportRows;
  ScopeLabel.SetBounds(Vittix.DBGrid.Styles.ScaleForPPI(288, Self),
    Vittix.DBGrid.Styles.ScaleForPPI(22, Self),
    Vittix.DBGrid.Styles.ScaleForPPI(260, Self),
    Vittix.DBGrid.Styles.ScaleForPPI(17, Self));
  cbDataScope := TComboBox.Create(Self);
  cbDataScope.Name := 'cbDataScope';
  cbDataScope.Parent := grpScope;
  cbDataScope.Style := csDropDownList;
  cbDataScope.SetBounds(Vittix.DBGrid.Styles.ScaleForPPI(288, Self),
    Vittix.DBGrid.Styles.ScaleForPPI(43, Self),
    Vittix.DBGrid.Styles.ScaleForPPI(260, Self),
    Vittix.DBGrid.Styles.ScaleForPPI(24, Self));
  cbDataScope.Anchors := [akLeft, akTop, akRight];
  cbDataScope.Items.Add(SVittixScopeLoaded);
  cbDataScope.Items.Add(SVittixScopePage);
  cbDataScope.Items.Add(SVittixScopeFiltered);
  cbDataScope.Items.Add(SVittixScopeAll);
  cbDataScope.Items.Add(SVittixScopeSelected);
  cbDataScope.ItemIndex := 0;
  cbDataScope.OnChange := DataScopeChanged;

  rbText := TRadioButton.Create(Self);
  rbText.Parent := grpFormat;
  rbText.Name := 'rbText';
  rbText.Caption := SVittixFormatText;
  rbText.Left := rbJSON.Left;
  rbText.Top := rbJSON.Top + rbJSON.Height + 6;
  rbText.Width := rbJSON.Width;
  rbText.OnClick := rbFormatClick;

  rbPDF := TRadioButton.Create(Self);
  rbPDF.Parent := grpFormat; rbPDF.Name := 'rbPDF';
  rbPDF.Caption := SVittixFormatPDF;
  rbPDF.SetBounds(rbJSON.Left, rbText.Top + rbText.Height + 6, rbJSON.Width, rbJSON.Height);
  rbPDF.OnClick := rbFormatClick;
  cbPDFLayout := TComboBox.Create(Self);
  cbPDFLayout.Name := 'cbPDFLayout'; cbPDFLayout.Parent := grpFormat;
  cbPDFLayout.Style := csDropDownList;
  cbPDFLayout.SetBounds(rbJSON.Left, rbPDF.Top + rbPDF.Height + 6, rbJSON.Width,
    Vittix.DBGrid.Styles.ScaleForPPI(24,Self));
  cbPDFLayout.Items.Add(SVittixA4Portrait); cbPDFLayout.Items.Add(SVittixA4Landscape);
  cbPDFLayout.Items.Add(SVittixLetterPortrait); cbPDFLayout.Items.Add(SVittixLetterLandscape);
  cbPDFLayout.ItemIndex := 0; cbPDFLayout.Enabled := False;
  PageControl1.ActivePageIndex := 0;
  ProgressBar1.Visible := False;
  lblProgress.Visible := False;

  // The DFM banner (dark panel, white title) is the unstyled look. A custom
  // VCL style must paint both: releasing ParentBackground lets the style
  // surface through and the label's seFont/seClient follow the style font.
  if TVittixStylePalette.IsCustomStyleActive(Self) then
  begin
    pnlTop.ParentBackground := True;
    lblTitle.StyleElements := [seFont, seClient];
  end;

  // Load defaults now that all controls exist
  LoadDefaults;
  LoadDialogState;
end;

function TfrmExportDialog.GetDataScope: TVittixDataScope;
begin
  if (cbDataScope.ItemIndex < 0) or (cbDataScope.ItemIndex > Ord(High(TVittixDataScope))) then
    Result := vdsDefault
  else Result := TVittixDataScope(cbDataScope.ItemIndex);
end;

procedure TfrmExportDialog.SetDataScope(Value: TVittixDataScope);
begin
  if (Ord(Value) < 0) or (Ord(Value) > Ord(High(TVittixDataScope))) then Value := vdsDefault;
  cbDataScope.ItemIndex := Ord(Value);
  DataScopeChanged(nil);
end;

procedure TfrmExportDialog.DataScopeChanged(Sender: TObject);
begin
  chkFilteredOnly.Enabled := GetDataScope = vdsDefault;
end;

procedure TfrmExportDialog.LoadDefaults;
begin
  // Format defaults
  rbCSV.Checked := True;
  rbFile.Checked := True;
  
  // Options defaults
  chkVisibleOnly.Checked := True;
  chkFilteredOnly.Checked := True;
  chkIncludeHeaders.Checked := True;
  chkIncludeFooter.Checked := False;
  
  // Formatting defaults
  edtDateFormat.Text := 'yyyy-mm-dd';
  edtTimeFormat.Text := 'hh:nn:ss';
  edtCurrencyFormat.Text := '#,##0.00';
  
  UpdateFileName;
end;

function TfrmExportDialog.GetStatePath: string;
begin
  if StateFileName <> '' then
    Exit(StateFileName);
  if RootPath <> '' then
    Exit(TPath.Combine(RootPath, 'export.ini'));
  Result := TPath.Combine(TPath.GetDocumentsPath, 'VittixDBGridExport.ini');
end;

function TfrmExportDialog.GetIncludeFooterChecked: Boolean;
begin
  Result := Assigned(chkIncludeFooter) and chkIncludeFooter.Checked;
end;

procedure TfrmExportDialog.SetIncludeFooterChecked(const Value: Boolean);
begin
  if Assigned(chkIncludeFooter) then
    chkIncludeFooter.Checked := Value;
end;

function TfrmExportDialog.GetTextFormatChecked: Boolean;
begin
  Result := Assigned(rbText) and rbText.Checked;
end;

procedure TfrmExportDialog.SetTextFormatChecked(const Value: Boolean);
begin
  if Assigned(rbText) then
    rbText.Checked := Value;
end;

function TfrmExportDialog.GetFormatStateKey(AFormat: TVittixExportFormat): string;
begin
  case AFormat of
    vefCSV: Result := 'CSV';
    vefTSV: Result := 'TSV';
    vefExcelXLSX: Result := 'Excel';
    vefHTML: Result := 'HTML';
    vefXML: Result := 'XML';
    vefJSON: Result := 'JSON';
    vefText: Result := 'Text';
    vefPDF: Result := 'PDF';
  else
    Result := 'CSV';
  end;
end;

procedure TfrmExportDialog.LoadDestinationStateForFormat(Ini: TIniFile;
  AFormat: TVittixExportFormat);
var
  Key: string;
begin
  Key := GetFormatStateKey(AFormat);
  rbFile.Checked := Ini.ReadBool('Export', 'DestinationFile_' + Key, rbFile.Checked);
  rbClipboard.Checked := not rbFile.Checked;
  edtFileName.Text := Ini.ReadString('Export', 'FileName_' + Key, edtFileName.Text);
end;

procedure TfrmExportDialog.SaveDestinationStateForFormat(Ini: TIniFile;
  AFormat: TVittixExportFormat);
var
  Key: string;
begin
  Key := GetFormatStateKey(AFormat);
  Ini.WriteBool('Export', 'DestinationFile_' + Key, rbFile.Checked);
  Ini.WriteString('Export', 'FileName_' + Key, edtFileName.Text);
end;

procedure TfrmExportDialog.LoadDialogState;
var
  Ini: TIniFile;
  FileName: string;
  FormatIndex, ScopeIndex: Integer;
begin
  FileName := GetStatePath;
  if (FileName = '') or not FileExists(FileName) then
    Exit;

  Ini := TIniFile.Create(FileName);
  try
    cbPDFLayout.ItemIndex := Ini.ReadInteger('Export','PDFLayout',0);
    if (cbPDFLayout.ItemIndex<0) or (cbPDFLayout.ItemIndex>3) then cbPDFLayout.ItemIndex:=0;
    FormatIndex := Ini.ReadInteger('Export', 'Format', 0);
    Left := Ini.ReadInteger('Export', 'Left', Left);
    Top := Ini.ReadInteger('Export', 'Top', Top);
    Width := Ini.ReadInteger('Export', 'Width', Width);
    Height := Ini.ReadInteger('Export', 'Height', Height);
    SetActivePageIndex(Ini.ReadInteger('Export', 'ActivePage', PageControl1.ActivePageIndex));
    case FormatIndex of
      0: rbCSV.Checked := True;
      1: rbTSV.Checked := True;
      2: rbExcel.Checked := True;
      3: rbHTML.Checked := True;
      4: rbXML.Checked := True;
      5: rbJSON.Checked := True;
      // Persisted enum ordinals: PDF=6, Text=8.
      6: rbPDF.Checked := True;
      8: rbText.Checked := True;
    end;

    rbFile.Checked := Ini.ReadBool('Export', 'DestinationFile', True);
    rbClipboard.Checked := not rbFile.Checked;
    chkVisibleOnly.Checked := Ini.ReadBool('Export', 'VisibleOnly', chkVisibleOnly.Checked);
    ScopeIndex := Ini.ReadInteger('Export', 'DataScope', 0);
    if (ScopeIndex < 0) or (ScopeIndex > Ord(High(TVittixDataScope))) then ScopeIndex := 0;
    SetDataScope(TVittixDataScope(ScopeIndex));
    chkFilteredOnly.Checked := Ini.ReadBool('Export', 'FilteredOnly', chkFilteredOnly.Checked);
    chkIncludeHeaders.Checked := Ini.ReadBool('Export', 'IncludeHeaders', chkIncludeHeaders.Checked);
    chkIncludeFooter.Checked := Ini.ReadBool('Export', 'IncludeFooter', chkIncludeFooter.Checked);
    edtDateFormat.Text := Ini.ReadString('Export', 'DateFormat', edtDateFormat.Text);
    edtTimeFormat.Text := Ini.ReadString('Export', 'TimeFormat', edtTimeFormat.Text);
    edtCurrencyFormat.Text := Ini.ReadString('Export', 'CurrencyFormat', edtCurrencyFormat.Text);
    rbFormatClick(Self);
    LoadDestinationStateForFormat(Ini, GetSelectedFormat);
    if GetSelectedFormat = vefPDF then rbFile.Checked := True;
    rbFileClick(Self);
  finally
    Ini.Free;
  end;
end;

procedure TfrmExportDialog.SaveDialogState;
var
  Ini: TIniFile;
  FileName: string;
begin
  FileName := GetStatePath;
  if FileName = '' then
    Exit;

  Ini := TIniFile.Create(FileName);
  try
    Ini.WriteInteger('Export', 'PDFLayout', cbPDFLayout.ItemIndex);
    Ini.WriteInteger('Export', 'Format', Ord(GetSelectedFormat));
    Ini.WriteInteger('Export', 'Left', Left);
    Ini.WriteInteger('Export', 'Top', Top);
    Ini.WriteInteger('Export', 'Width', Width);
    Ini.WriteInteger('Export', 'Height', Height);
    Ini.WriteInteger('Export', 'ActivePage', GetActivePageIndex);
    Ini.WriteBool('Export', 'VisibleOnly', chkVisibleOnly.Checked);
    Ini.WriteInteger('Export', 'DataScope', Ord(GetDataScope));
    Ini.WriteBool('Export', 'FilteredOnly', chkFilteredOnly.Checked);
    Ini.WriteBool('Export', 'IncludeHeaders', chkIncludeHeaders.Checked);
    Ini.WriteBool('Export', 'IncludeFooter', chkIncludeFooter.Checked);
    Ini.WriteString('Export', 'DateFormat', edtDateFormat.Text);
    Ini.WriteString('Export', 'TimeFormat', edtTimeFormat.Text);
    Ini.WriteString('Export', 'CurrencyFormat', edtCurrencyFormat.Text);
    SaveDestinationStateForFormat(Ini, GetSelectedFormat);
  finally
    Ini.Free;
  end;
end;

procedure TfrmExportDialog.UpdateFileName;
var
  BaseName: string;
begin
  if Assigned(FGrid) and Assigned(FGrid.Owner) and (FGrid.Owner is TForm) then
    BaseName := TForm(FGrid.Owner).Caption
  else
    BaseName := 'Export';
    
  BaseName := StringReplace(BaseName, ' ', '_', [rfReplaceAll]);
  BaseName := StringReplace(BaseName, '-', '_', [rfReplaceAll]);
  
  edtFileName.Text := TPath.Combine(
    TPath.GetDocumentsPath,
    Format('%s_%s%s', [
      BaseName,
      FormatDateTime('yyyymmdd_hhnnss', Now),
      GetFileExtension
    ])
  );
end;

function TfrmExportDialog.GetFileExtension: string;
begin
  case GetSelectedFormat of
    vefCSV:       Result := '.csv';
    vefTSV:       Result := '.tsv';
    vefExcelXLSX: Result := '.xlsx';
    vefHTML:      Result := '.html';
    vefXML:       Result := '.xml';
    vefJSON:      Result := '.json';
    vefText:      Result := '.txt';
    vefPDF:       Result := '.pdf';
  else
    Result := '.txt';
  end;
end;

function TfrmExportDialog.GetSelectedFormat: TVittixExportFormat;
begin
  if rbCSV.Checked then
    Result := vefCSV
  else if rbTSV.Checked then
    Result := vefTSV
  else if rbExcel.Checked then
    Result := vefExcelXLSX
  else if rbHTML.Checked then
    Result := vefHTML
  else if rbXML.Checked then
    Result := vefXML
  else if rbJSON.Checked then
    Result := vefJSON
  else if rbPDF.Checked then
    Result := vefPDF
  else if rbText.Checked then
    Result := vefText
  else
    Result := vefCSV;
end;

procedure TfrmExportDialog.rbFormatClick(Sender: TObject);
begin
  grpFormatting.Enabled := GetSelectedFormat <> vefPDF;
  cbPDFLayout.Enabled := GetSelectedFormat = vefPDF;
  rbClipboard.Enabled := GetSelectedFormat <> vefPDF;
  if GetSelectedFormat = vefPDF then rbFile.Checked := True;
  rbFileClick(Self);
  UpdateFileName;
  
  // Update SaveDialog filter
  case GetSelectedFormat of
    vefCSV:
      SaveDialog1.Filter := FileTypeFilter('CSV', 'csv');
    vefTSV:
      SaveDialog1.Filter := FileTypeFilter('TSV', 'tsv');
    vefExcelXLSX:
      SaveDialog1.Filter := FileTypeFilter('Excel', 'xlsx');
    vefHTML:
      SaveDialog1.Filter := FileTypeFilter('HTML', 'html');
    vefXML:
      SaveDialog1.Filter := FileTypeFilter('XML', 'xml');
    vefJSON:
      SaveDialog1.Filter := FileTypeFilter('JSON', 'json');
    vefText:
      SaveDialog1.Filter := FileTypeFilter(SVittixFormatText, 'txt');
    vefPDF:
      SaveDialog1.Filter := FileTypeFilter('PDF', 'pdf');
  end;
end;

procedure TfrmExportDialog.rbFileClick(Sender: TObject);
begin
  edtFileName.Enabled := rbFile.Checked;
  btnBrowse.Enabled := rbFile.Checked;
end;

procedure TfrmExportDialog.btnBrowseClick(Sender: TObject);
begin
  SaveDialog1.FileName := edtFileName.Text;
  
  if SaveDialog1.Execute then
    edtFileName.Text := SaveDialog1.FileName;
end;

procedure TfrmExportDialog.PageControl1Change(Sender: TObject);
begin
  if PageControl1.ActivePage = tabPreview then
    GeneratePreview;
end;

procedure TfrmExportDialog.GeneratePreview;
begin
  memoPreview.Lines.Text := GetPreviewContent;

  // Truncate if too long
  if memoPreview.Lines.Count > 50 then
  begin
    while memoPreview.Lines.Count > 50 do
      memoPreview.Lines.Delete(memoPreview.Lines.Count - 1);
    memoPreview.Lines.Add('...');
    memoPreview.Lines.Add(SVittixPreviewTruncated);
  end;
end;

function TfrmExportDialog.GetPreviewContent: string;
var
  Exporter: TVittixDBGridExporter;
begin
  Result := SVittixPreviewUnavailable;
  if GetSelectedFormat = vefPDF then
    Exit(SVittixPreviewPDF);
  if not Assigned(FGrid) or not Assigned(FGrid.DataSource) or not Assigned(FGrid.DataSource.DataSet) then
    Exit;

  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := GetDataScope;
    Exporter.Options.ExportVisibleOnly := chkVisibleOnly.Checked;
    Exporter.Options.ExportFilteredOnly := chkFilteredOnly.Checked;
    Exporter.Options.IncludeHeaders := chkIncludeHeaders.Checked;
    Exporter.Options.MaxRows := EXPORT_PREVIEW_MAX_ROWS;
    Exporter.Options.DateFormat := edtDateFormat.Text;
    Exporter.Options.TimeFormat := edtTimeFormat.Text;
    Exporter.Options.CurrencyFormat := edtCurrencyFormat.Text;

    case GetSelectedFormat of
      vefCSV, vefTSV, vefText,
      vefHTML, vefXML, vefJSON:
        Result := Exporter.ExportToString(GetSelectedFormat);
    end;
  finally
    Exporter.Free;
  end;
end;

function TfrmExportDialog.GetActivePageIndex: Integer;
begin
  Result := PageControl1.ActivePageIndex;
end;

procedure TfrmExportDialog.SetActivePageIndex(Value: Integer);
begin
  if Value < 0 then
    Value := 0;
  if Value > PageControl1.PageCount - 1 then
    Value := PageControl1.PageCount - 1;
  PageControl1.ActivePageIndex := Value;
end;

procedure TfrmExportDialog.btnExportClick(Sender: TObject);
var
  ExportFormat: TVittixExportFormat;
begin
  // Validate
  if rbFile.Checked and (Trim(edtFileName.Text) = '') then
  begin
    MessageDlg(SVittixFileNameRequired, mtError, [mbOK], 0);
    edtFileName.SetFocus;
    Exit;
  end;
  
  ExportFormat := GetSelectedFormat;
  
  // Create exporter
  FExporter := TVittixDBGridExporter.Create(FGrid);
  try
    // Configure options
    if cbPDFLayout.ItemIndex >= 2 then FExporter.PDFOptions.Paper := vppLetter;
    if Odd(cbPDFLayout.ItemIndex) then FExporter.PDFOptions.Orientation := vpoLandscape;
    FExporter.Options.Scope := GetDataScope;
    FExporter.Options.ExportVisibleOnly := chkVisibleOnly.Checked;
    FExporter.Options.ExportFilteredOnly := chkFilteredOnly.Checked;
    FExporter.Options.IncludeHeaders := chkIncludeHeaders.Checked;
    FExporter.Options.IncludeFooter := chkIncludeFooter.Checked;
    FExporter.Options.DateFormat := edtDateFormat.Text;
    FExporter.Options.TimeFormat := edtTimeFormat.Text;
    FExporter.Options.CurrencyFormat := edtCurrencyFormat.Text;
    FExporter.OnProgress := ExportProgress;
    
    // Show progress
    ProgressBar1.Visible := True;
    lblProgress.Visible := True;
    btnExport.Enabled := False;
    btnCancel.Caption := SVittixCancel;
    FExporting := True;
    FCancelRequested := False;

    try
      // Export
      if rbFile.Checked then
      begin
        FExporter.ExportToFile(edtFileName.Text, ExportFormat);
        MessageDlg(
          SVittixExportCompleted + sLineBreak + sLineBreak +
            Format(SVittixExportFile, [edtFileName.Text]),
          mtInformation,
          [mbOK],
          0
        );
      end
      else // Clipboard
      begin
        FExporter.ExportToClipboard(ExportFormat);
        MessageDlg(
          SVittixExportedToClipboard,
          mtInformation,
          [mbOK],
          0
        );
      end;

      SaveDialogState;
      ModalResult := mrOk;

    except
      // A cancelled file export raises EAbort from the atomic staging
      // helper BEFORE the target is touched - that is a normal outcome,
      // not an error, and the dialog closes through FCancelRequested.
      on E: EAbort do
        ;
      on E: Exception do
      begin
        MessageDlg(
          Format(SVittixExportFailed, [E.Message]),
          mtError,
          [mbOK],
          0
        );
      end;
    end;

  finally
    FExporting := False;
    ProgressBar1.Visible := False;
    lblProgress.Visible := False;
    btnExport.Enabled := True;
    btnCancel.Caption := SVittixClose;
    FExporter.Free;
    FExporter := nil;
    // Apply a cancel that arrived (via the exporter's message pump) while
    // this handler was on the stack. Apply the modal result after exporter
    // cleanup so the dialog closes only after the cancellation has finished.
    // A cancel wins over a completed export's mrOk.
    if FCancelRequested then
      ModalResult := mrCancel;
  end;
end;

procedure TfrmExportDialog.btnCancelClick(Sender: TObject);
begin
  if FExporting then
  begin
    // This click is dispatched from the exporter's message pump while
    // btnExportClick is on the stack. Record the request and stop the
    // exporter here; btnExportClick applies ModalResult after cleanup.
    if not FCancelRequested then
    begin
      if MessageDlg(SVittixCancelExport, mtConfirmation, [mbYes, mbNo], 0) = mrYes then
        FCancelRequested := True;
    end;
    if FCancelRequested and Assigned(FExporter) then
      FExporter.Cancel;
  end
  else
    ModalResult := mrCancel;
end;

procedure TfrmExportDialog.ExportProgress(Sender: TObject; Current, Total: Integer;
  var Cancel: Boolean);
begin
  if Total > 0 then
  begin
    ProgressBar1.Max := Total;
    ProgressBar1.Position := Current;
    if GetSelectedFormat = vefPDF then
      lblProgress.Caption := Format(SVittixPreparingPDF, [Current, Total])
    else lblProgress.Caption := Format(SVittixExportingRecords, [Current, Total]);
  end;
  // Surface a pending cancel straight into the engine so the row loop
  // stops at the next progress callback even without a pump dispatch.
  Cancel := FCancelRequested;
end;

initialization
  TfrmExportDialog.StateFileName := '';
  TfrmExportDialog.RootPath := '';

end.
