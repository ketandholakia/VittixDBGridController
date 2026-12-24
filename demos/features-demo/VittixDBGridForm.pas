unit VittixDBGridForm;

// Feature demo. Tick a feature on the left to switch it on; the panel below the
// list shows the code. Everything is in SetFeature and the setup methods.

interface

uses
  System.SysUtils, System.Classes, System.Types, System.UITypes, System.Variants,
  System.IOUtils,
  Winapi.Windows, Winapi.Messages,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.Grids, Vcl.StdCtrls,
  Vcl.ExtCtrls, Vcl.CheckLst, Vcl.DBGrids, Vcl.Menus, Vcl.Themes,
  Vcl.Styles, // loads the styles in the Style box
  Data.DB, Datasnap.DBClient,
  FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.Stan.Def,
  FireDAC.Stan.Async, FireDAC.DApt, FireDAC.Phys.SQLite, FireDAC.VCLUI.Wait,

  // Vittix DBGrid
  Vittix.DBGrid,
  Vittix.DBGrid.Controller,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Editors,
  Vittix.DBGrid.Export.Dialog,
  Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.FilterSets.Dialog,
  Vittix.DBGrid.Grouping,
  Vittix.DBGrid.MasterDetail,
  Vittix.DBGrid.Print.PDF,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Provider.FireDAC;

type
  TDemoFeature = (dfBands, dfStripes, dfColors, dfWrap,
    dfFreezeLeft, dfFreezeRight,
    dfChecklist, dfFilterRow,
    dfGrouping, dfDetails, dfCheckboxes, dfEditing,
    dfFooter, dfFormula);
  TDemoFeatures = set of TDemoFeature;

  TfrmVittixDemo = class(TForm)
    VittixGrid: TVittixDBGrid;
    DataSource1: TDataSource;
    ClientDataSet1: TClientDataSet;

    pnlToolbar: TPanel;
    edtGlobalSearch: TEdit;
    btnClearFilters: TButton;
    btnRecord: TButton;
    btnColumns: TButton;
    btnFilters: TButton;
    btnLayout: TButton;
    btnExport: TButton;
    btnTips: TButton;
    pnlSetup: TPanel;
    lblData: TLabel;
    cmbData: TComboBox;
    lblStyle: TLabel;
    cmbStyle: TComboBox;

    pnlFeatures: TPanel;
    lstFeatures: TCheckListBox;
    pnlInfo: TPanel;
    lblInfoTitle: TLabel;
    lblInfoText: TLabel;
    memCode: TMemo;

    pnlStatus: TPanel;
    lblRecordCount: TLabel;
    lblFilterStatus: TLabel;
    lblSortStatus: TLabel;
    lblSearchStatus: TLabel;
    lblMessage: TLabel;

    ClientDataSet1ID: TIntegerField;
    ClientDataSet1CompanyName: TStringField;
    ClientDataSet1ContactName: TStringField;
    ClientDataSet1Email: TStringField;
    ClientDataSet1Phone: TStringField;
    ClientDataSet1Country: TStringField;
    ClientDataSet1City: TStringField;
    ClientDataSet1OrderDate: TDateTimeField;
    ClientDataSet1TotalAmount: TBCDField;
    ClientDataSet1Quantity: TIntegerField;
    ClientDataSet1Status: TStringField;
    ClientDataSet1Notes: TMemoField;
    ClientDataSet1Discount: TBCDField;
    ClientDataSet1ShippingDate: TDateTimeField;
    ClientDataSet1PaymentMethod: TStringField;

    // Also the grid's own right-click menu
    mnuRecord: TPopupMenu;
    mnuAddRecord: TMenuItem;
    mnuEditRecord: TMenuItem;
    mnuDeleteRecord: TMenuItem;
    N1: TMenuItem;
    mnuCopyCell: TMenuItem;
    mnuCopyRow: TMenuItem;

    mnuColumns: TPopupMenu;
    mnuColumnChooser: TMenuItem;
    mnuColumnSettings: TMenuItem;

    mnuFilters: TPopupMenu;
    mnuSaveFilterSet: TMenuItem;
    mnuManageFilterSets: TMenuItem;

    mnuLayout: TPopupMenu;
    mnuSaveLayout: TMenuItem;
    mnuLoadLayout: TMenuItem;
    N2: TMenuItem;
    mnuResetView: TMenuItem;

    mnuExport: TPopupMenu;
    mnuExportDialog: TMenuItem;
    mnuExportXlsx: TMenuItem;
    mnuExportPDF: TMenuItem;

    SaveDialog1: TSaveDialog;
    OpenDialog1: TOpenDialog;
    tmrSearchDelay: TTimer;

    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);

    procedure MenuButtonClick(Sender: TObject);
    procedure btnTipsClick(Sender: TObject);
    procedure edtGlobalSearchChange(Sender: TObject);
    procedure tmrSearchDelayTimer(Sender: TObject);
    procedure btnClearFiltersClick(Sender: TObject);
    procedure cmbDataChange(Sender: TObject);
    procedure cmbStyleChange(Sender: TObject);

    procedure lstFeaturesClick(Sender: TObject);
    procedure lstFeaturesClickCheck(Sender: TObject);

    procedure mnuAddRecordClick(Sender: TObject);
    procedure mnuEditRecordClick(Sender: TObject);
    procedure mnuDeleteRecordClick(Sender: TObject);
    procedure mnuCopyCellClick(Sender: TObject);
    procedure mnuCopyRowClick(Sender: TObject);
    procedure mnuColumnChooserClick(Sender: TObject);
    procedure mnuColumnSettingsClick(Sender: TObject);
    procedure mnuSaveFilterSetClick(Sender: TObject);
    procedure mnuManageFilterSetsClick(Sender: TObject);
    procedure mnuSaveLayoutClick(Sender: TObject);
    procedure mnuLoadLayoutClick(Sender: TObject);
    procedure mnuResetViewClick(Sender: TObject);
    procedure mnuExportDialogClick(Sender: TObject);
    procedure mnuExportXlsxClick(Sender: TObject);
    procedure mnuExportPDFClick(Sender: TObject);

    procedure VittixGridTitleClick(Column: TColumn);
    procedure GridIncrementalSearch(Sender: TObject; const SearchText: string;
      Found: Boolean);
    procedure GridFilterApplied(Sender: TObject; const FilterText: string);
    procedure DataSetChanged(DataSet: TDataSet);

  private
    FNextID: Integer;
    FDefaultLayout: TMemoryStream;
    // The server modes show this grid, bound to a SQLite query. It is created
    // when one of them is first chosen.
    FServerGrid: TVittixDBGrid;
    FServerConnection: TFDConnection;
    FServerQuery: TFDQuery;

    function ActiveGrid: TVittixDBGrid;
    function GetDemoStatePath: string;
    function Info(const FieldName: string): TVittixDBGridColumnInfo;

    procedure ConfigurePersistence;
    procedure CreateSalesRepLookup;
    procedure LoadSampleData;
    procedure ConfigureColumns;

    procedure FillFeatureList;
    function FeatureActive(Feature: TDemoFeature): Boolean;
    procedure SetFeature(Feature: TDemoFeature; Enable: Boolean);
    procedure SyncFeatures;
    procedure ShowTips;
    procedure ShowInfo(const Title, Text, Code: string);
    procedure ShowStatus(const Text: string);
    procedure UpdateStatusBar;
    procedure ResetView;

    function AskFileName(const DefaultName, Filter: string): Boolean;
    procedure LoadOrderDetails(Sender: TObject; const MasterKey: Variant;
      Details: TClientDataSet);

    procedure CreateServerTable(RowCount: Integer);
    procedure CreateServerGrid;

    procedure InitStyleCombo;
    procedure SelectActiveStyle;
    procedure LoadStyleFilesFromFolder;
    procedure UpdateListColors;
  end;

var
  frmVittixDemo: TfrmVittixDemo;

implementation

{$R *.dfm}

uses
  Clipbrd;

const
  ServerRowCount = 100000;
  LayoutFilter = 'Layout files (*.json)|*.json|All files (*.*)|*.*';

  DefaultFeatures: TDemoFeatures =
    [dfBands, dfStripes, dfColors, dfChecklist, dfFooter];

type
  TFeatureText = record
    Group, Name, Text, Code: string;
  end;

const
  // Group is set on the first feature of each group.
  Features: array[TDemoFeature] of TFeatureText = (
    (Group: 'Look'; Name: 'Column bands';
     Text: 'Related columns share a heading. Drag a column away and its band splits.';
     Code: 'Info.HeaderBandPath := ''Order/Amounts'';'#13#10'Grid.ColumnBandsVisible := True;'),
    (Group: ''; Name: 'Alternating rows';
     Text: 'Every second row gets a light background.';
     Code: 'Grid.AlternatingRowColors := True;'),
    (Group: ''; Name: 'Colored status';
     Text: 'Cells are colored by rules on their value. See the Status column.';
     Code: 'with Info.CellConditions.Add do'#13#10'begin'#13#10'  Value := ''Completed'';'#13#10'  BackgroundColor := $00D8F0D8;'#13#10'end;'),
    (Group: ''; Name: 'Wrapped notes';
     Text: 'Rows are three lines high and long notes wrap. Scroll right to Notes and change its width.';
     Code: 'Info.WordWrap := True;'#13#10'Grid.DataRowLines := 3;'),

    (Group: 'Columns'; Name: 'Freeze first two';
     Text: 'ID and Company stay in place while you scroll sideways. Users can also freeze columns from the title menu.';
     Code: 'Grid.FrozenColumns := 2;'),
    (Group: ''; Name: 'Freeze last';
     Text: 'The last column stays at the right edge while you scroll sideways.';
     Code: 'Grid.RightFrozenColumns := 1;'),

    (Group: 'Filtering'; Name: 'Checklist filter';
     Text: 'Right-click a title and choose the filter: tick the values you want. When off, the filter asks for an operator and a value.';
     Code: 'Grid.FilterPopupStyle := vfpChecklist;'),
    (Group: ''; Name: 'Filter row';
     Text: 'Type under a title and press Enter. Esc undoes, Ctrl+Delete clears.';
     Code: 'Grid.FilterRowVisible := True;'),

    (Group: 'Rows'; Name: 'Grouping';
     Text: 'Rows are grouped by country and status, with subtotals. Double-click a group to open or close it. Turns order lines off.';
     Code: 'Grid.Grouping.Fields.Add(''Country'');'#13#10'Grid.Grouping.Fields.Add(''Status'');'#13#10'Grid.Grouping.Enabled := True;'),
    (Group: ''; Name: 'Order lines';
     Text: 'Click + or press Enter to open an order. Its lines load only then. Turns grouping off.';
     Code: 'Grid.OnLoadDetails := LoadOrderDetails;'#13#10'Grid.MasterDetail.KeyField := ''ID'';'#13#10'Grid.MasterDetail.Enabled := True;'),
    (Group: ''; Name: 'Checkboxes';
     Text: 'Tick rows at the left edge. The footer then totals the ticked rows, and Ctrl+C copies them.';
     Code: 'Grid.SelectionCheckboxes := True;'),
    (Group: ''; Name: 'Edit in the grid';
     Text: 'Type into cells, or paste cells from a spreadsheet with Ctrl+V. When off, typing searches the current column.';
     Code: 'Grid.Options := Grid.Options'#13#10'  - [dgRowSelect] + [dgEditing];'#13#10'Grid.AllowPaste := True;'),

    (Group: 'Totals'; Name: 'Footer';
     Text: 'Totals follow the filter. Right-click a footer cell to choose another total or copy it.';
     Code: 'Info.AggregationType := vatSum;'#13#10'Grid.FooterVisible := True;'),
    (Group: ''; Name: 'Calculated total';
     Text: 'The footer of Amount shows the total after discount, calculated from two columns.';
     Code: 'Info.SummaryExpression :='#13#10'  ''SUM([TotalAmount]*(100-[Discount]))/100'';'#13#10'Info.FooterPrefix := ''Net '';'#13#10'Grid.Controller.Refresh;')
  );

{ TfrmVittixDemo }

procedure TfrmVittixDemo.FormCreate(Sender: TObject);
var
  Feature: TDemoFeature;
begin
  ConfigurePersistence;

  // Lookup fields must be added while the dataset is closed.
  CreateSalesRepLookup;
  ClientDataSet1.CreateDataSet;
  ClientDataSet1.LogChanges := False;
  LoadSampleData;

  VittixGrid.CellTooltips := True;        // hover a cut-off cell to read it
  VittixGrid.AllowPaste := True;          // needs "Edit in the grid"
  VittixGrid.AllowColumnSettings := True; // adds "Column Settings..." to the title menu
  VittixGrid.OnLoadDetails := LoadOrderDetails;
  VittixGrid.OnIncrementalSearch := GridIncrementalSearch;
  VittixGrid.OnFilterApplied := GridFilterApplied;
  ConfigureColumns;

  FillFeatureList;
  for Feature := Low(TDemoFeature) to High(TDemoFeature) do
    SetFeature(Feature, Feature in DefaultFeatures);
  SyncFeatures;

  // "Reset view" returns to this layout.
  FDefaultLayout := TMemoryStream.Create;
  VittixGrid.Controller.SaveLayoutToStream(FDefaultLayout);

  InitStyleCombo;
  UpdateListColors;
  ShowTips;
  UpdateStatusBar;
end;

procedure TfrmVittixDemo.FormDestroy(Sender: TObject);
begin
  FDefaultLayout.Free;
end;

function TfrmVittixDemo.ActiveGrid: TVittixDBGrid;
begin
  if Assigned(FServerGrid) and FServerGrid.Visible then
    Result := FServerGrid
  else
    Result := VittixGrid;
end;

function TfrmVittixDemo.Info(const FieldName: string): TVittixDBGridColumnInfo;
begin
  Result := VittixGrid.ColumnInfo.FindByFieldName(FieldName);
  if Result = nil then
    raise Exception.CreateFmt('The demo has no column for %s.', [FieldName]);
end;

function TfrmVittixDemo.GetDemoStatePath: string;
begin
  Result := TPath.Combine(ExtractFilePath(ParamStr(0)), 'features-demo-state');
  try
    ForceDirectories(Result);
  except
    Result := TPath.Combine(TPath.GetTempPath, 'VittixDBGridDemo');
    ForceDirectories(Result);
  end;
end;

procedure TfrmVittixDemo.ConfigurePersistence;
var
  StatePath: string;
begin
  StatePath := GetDemoStatePath;

  VittixGrid.PersistenceRootPath := StatePath;
  VittixGrid.LayoutStorageFileName := TPath.Combine(StatePath, 'layout.json');
  VittixGrid.ChooserStateFileName := TPath.Combine(StatePath, 'chooser.ini');
  VittixGrid.FilterHistoryFileName := TPath.Combine(StatePath, 'filter.ini');
  VittixGrid.FilterSetsFileName := TPath.Combine(StatePath, 'filtersets.json');

  TfrmExportDialog.RootPath := StatePath;
  TfrmExportDialog.StateFileName := TPath.Combine(StatePath, 'export.ini');
end;

{ Sample data }

procedure TfrmVittixDemo.CreateSalesRepLookup;
var
  Lookup: TClientDataSet;
  KeyField: TIntegerField;
  LookupField: TStringField;
begin
  // SalesRepId holds a number; the SalesRep lookup field shows the name.
  Lookup := TClientDataSet.Create(Self);
  Lookup.FieldDefs.Add('Code', ftInteger);
  Lookup.FieldDefs.Add('Name', ftString, 30);
  Lookup.CreateDataSet;
  Lookup.LogChanges := False;
  Lookup.AppendRecord([1, 'Priya Nair']);
  Lookup.AppendRecord([2, 'Tom Becker']);
  Lookup.AppendRecord([3, 'Aiko Mori']);

  KeyField := TIntegerField.Create(Self);
  KeyField.FieldName := 'SalesRepId';
  KeyField.DataSet := ClientDataSet1;

  LookupField := TStringField.Create(Self);
  LookupField.FieldName := 'SalesRep';
  LookupField.DisplayLabel := 'Sales Rep';
  LookupField.Size := 30;
  LookupField.FieldKind := fkLookup;
  LookupField.KeyFields := 'SalesRepId';
  LookupField.LookupDataSet := Lookup;
  LookupField.LookupKeyFields := 'Code';
  LookupField.LookupResultField := 'Name';
  LookupField.DataSet := ClientDataSet1;
end;

procedure TfrmVittixDemo.LoadSampleData;
const
  Companies: array[0..9] of string = (
    'Acme Corp', 'TechnoSoft', 'Global Industries', 'Innovative Solutions',
    'Premier Systems', 'Digital Dynamics', 'Enterprise Group',
    'Summit Technologies', 'Apex Corporation', 'Quantum Systems');
  Contacts: array[0..9] of string = (
    'John Smith', 'Jane Doe', 'Robert Johnson', 'Mary Williams',
    'Michael Brown', 'Sarah Davis', 'David Wilson', 'Emily Taylor',
    'James Anderson', 'Lisa Martinez');
  // City and dialing code belong to the country at the same position.
  Countries: array[0..4] of string = ('USA', 'UK', 'Germany', 'France', 'Japan');
  Cities: array[0..4, 0..1] of string = (
    ('New York', 'Chicago'), ('London', 'Leeds'), ('Berlin', 'Hamburg'),
    ('Paris', 'Lyon'), ('Tokyo', 'Osaka'));
  DialCodes: array[0..4] of string = ('1', '44', '49', '33', '81');
  Statuses: array[0..3] of string = ('Active', 'Pending', 'Completed', 'Cancelled');
  Payments: array[0..3] of string = ('Credit Card', 'Bank Transfer', 'PayPal', 'Cash');
  Notes: array[0..3] of string = (
    'Deliver to the back entrance. Call the contact half an hour before arrival.',
    'Repeat customer. Send the invoice by e-mail and a printed copy with the goods.',
    'Fragile items: pack them separately and mark the boxes on all sides.',
    'Customer asked for a single delivery, so wait until every item is in stock.');
var
  I, Place: Integer;
  Contact: string;
  Ordered: TDateTime;
begin
  RandSeed := 2026; // the same rows on every run
  ClientDataSet1.DisableControls;
  try
    for I := 1 to 200 do
    begin
      Place := Random(Length(Countries));
      Contact := Contacts[Random(Length(Contacts))];
      Ordered := Date - Random(365);

      ClientDataSet1.Append;
      ClientDataSet1ID.AsInteger := I;
      ClientDataSet1CompanyName.AsString := Companies[Random(Length(Companies))];
      ClientDataSet1ContactName.AsString := Contact;
      ClientDataSet1Email.AsString :=
        LowerCase(StringReplace(Contact, ' ', '.', [])) + '@example.com';
      ClientDataSet1Phone.AsString :=
        Format('+%s 555 %.4d', [DialCodes[Place], Random(10000)]);
      ClientDataSet1Country.AsString := Countries[Place];
      ClientDataSet1City.AsString := Cities[Place, Random(2)];
      ClientDataSet1OrderDate.AsDateTime := Ordered;
      ClientDataSet1TotalAmount.AsCurrency := 100 + Random(10000) + Random(100) / 100;
      ClientDataSet1Quantity.AsInteger := 1 + Random(100);
      ClientDataSet1Discount.AsInteger := Random(7) * 5;
      ClientDataSet1Status.AsString := Statuses[Random(Length(Statuses))];
      ClientDataSet1PaymentMethod.AsString := Payments[Random(Length(Payments))];
      ClientDataSet1.FieldByName('SalesRepId').AsInteger := 1 + Random(3);
      // Every fifth order has no notes and is not shipped, to show empty cells.
      if I mod 5 <> 0 then
      begin
        ClientDataSet1Notes.AsString := Notes[Random(Length(Notes))];
        ClientDataSet1ShippingDate.AsDateTime := Ordered + 2 + Random(12);
      end;
      ClientDataSet1.Post;
    end;
    FNextID := 201;
    ClientDataSet1.First;
  finally
    ClientDataSet1.EnableControls;
  end;
end;

procedure TfrmVittixDemo.ConfigureColumns;

  procedure Band(const FieldName, Path: string);
  begin
    Info(FieldName).HeaderBandPath := Path;
  end;

  procedure Total(const FieldName: string; Kind: TVittixAggregationType);
  begin
    VittixGrid.Controller.SetColumnAggregation(
      VittixGrid.Controller.FindColumnByFieldName(FieldName), Kind);
  end;

begin
  // Editors: F2 or double-click opens them.
  Info('Status').EditorKind := vePickList;
  Info('Status').PickItems := 'Active'#13#10'Pending'#13#10'Completed'#13#10'Cancelled';
  Info('Status').Required := True;

  Info('TotalAmount').EditorKind := veMaskedNumber;
  Info('TotalAmount').HasMin := True;
  Info('TotalAmount').MinValue := 0;
  Info('TotalAmount').DecimalPlaces := 2;

  Info('TotalAmount').DisplayFormat := ',0.00';

  Info('SalesRep').EditorKind := veLookup;

  Total('ID', vatCount);
  Total('TotalAmount', vatSum);
  Total('Quantity', vatSum);

  Band('CompanyName', 'Customer/Name');
  Band('ContactName', 'Customer/Name');
  Band('Country', 'Customer/Location');
  Band('City', 'Customer/Location');
  Band('OrderDate', 'Order/Dates');
  Band('ShippingDate', 'Order/Dates');
  Band('TotalAmount', 'Order/Amounts');
  Band('Quantity', 'Order/Amounts');
  Band('Discount', 'Order/Amounts');
  Band('Status', 'Order/Progress');
  Band('PaymentMethod', 'Order/Progress');
  Band('Email', 'Contact details');
  Band('Phone', 'Contact details');
end;

{ Features }

procedure TfrmVittixDemo.SetFeature(Feature: TDemoFeature; Enable: Boolean);

  procedure AddStatusColor(const Status: string; Background, Text: TColor);
  var
    Rule: TVittixDBGridCellCondition;
  begin
    Rule := Info('Status').CellConditions.Add;
    Rule.OperatorKind := vccoEquals;
    Rule.Value := Status;
    Rule.BackgroundColor := Background;
    Rule.FontColor := Text;
  end;

begin
  case Feature of
    dfBands:
      VittixGrid.ColumnBandsVisible := Enable;

    dfStripes:
      VittixGrid.AlternatingRowColors := Enable;

    dfColors:
      begin
        Info('Status').CellConditions.Clear;
        if Enable then
        begin
          AddStatusColor('Completed', $00D8F0D8, $00205A20);
          AddStatusColor('Pending', $00C8EEFF, $00004A7A);
          AddStatusColor('Cancelled', $00DCDCFA, $0020208C);
        end;
      end;

    dfWrap:
      begin
        Info('Notes').WordWrap := Enable;
        if Enable then
          VittixGrid.DataRowLines := 3
        else
          VittixGrid.DataRowLines := 1;
      end;

    dfFreezeLeft:
      if Enable then
        VittixGrid.FrozenColumns := 2
      else
        VittixGrid.FrozenColumns := 0;

    dfFreezeRight:
      if Enable then
        VittixGrid.RightFrozenColumns := 1
      else
        VittixGrid.RightFrozenColumns := 0;

    dfChecklist:
      if Enable then
        VittixGrid.FilterPopupStyle := vfpChecklist
      else
        VittixGrid.FilterPopupStyle := vfpOperator;

    dfFilterRow:
      VittixGrid.FilterRowVisible := Enable;

    dfGrouping:
      begin
        if Enable then
        begin
          VittixGrid.MasterDetail.Enabled := False;
          VittixGrid.Grouping.Fields.CommaText := 'Country,Status';
        end;
        VittixGrid.Grouping.Enabled := Enable;
        if Enable then
          VittixGrid.RefreshGrouping;
      end;

    dfDetails:
      begin
        if Enable then
        begin
          VittixGrid.Grouping.Enabled := False;
          VittixGrid.MasterDetail.KeyField := 'ID';
        end;
        VittixGrid.MasterDetail.Enabled := Enable;
        if Enable then
          VittixGrid.RefreshMasterDetail;
      end;

    dfCheckboxes:
      VittixGrid.SelectionCheckboxes := Enable;

    dfEditing:
      if Enable then
        VittixGrid.Options := VittixGrid.Options - [dgRowSelect] + [dgEditing]
      else
        VittixGrid.Options := VittixGrid.Options - [dgEditing] + [dgRowSelect];

    dfFooter:
      VittixGrid.FooterVisible := Enable;

    dfFormula:
      begin
        if Enable then
        begin
          Info('TotalAmount').SummaryExpression := 'SUM([TotalAmount]*(100-[Discount]))/100';
          Info('TotalAmount').FooterPrefix := 'Net ';
          VittixGrid.FooterVisible := True;
        end
        else
        begin
          Info('TotalAmount').SummaryExpression := '';
          Info('TotalAmount').FooterPrefix := '';
        end;
        // Needed after setting a formula in code; group subtotals refresh apart.
        VittixGrid.Controller.Refresh;
        if VittixGrid.Grouping.Enabled then
          VittixGrid.RefreshGrouping;
      end;
  end;
end;

// Read from the grid, because menus and saved layouts change it too.
function TfrmVittixDemo.FeatureActive(Feature: TDemoFeature): Boolean;
begin
  case Feature of
    dfBands: Result := VittixGrid.ColumnBandsVisible;
    dfStripes: Result := VittixGrid.AlternatingRowColors;
    dfColors: Result := Info('Status').CellConditions.Count > 0;
    dfWrap: Result := VittixGrid.DataRowLines > 1;
    dfFreezeLeft: Result := VittixGrid.FrozenColumns > 0;
    dfFreezeRight: Result := VittixGrid.RightFrozenColumns > 0;
    dfChecklist: Result := VittixGrid.FilterPopupStyle = vfpChecklist;
    dfFilterRow: Result := VittixGrid.FilterRowVisible;
    dfGrouping: Result := VittixGrid.Grouping.Enabled;
    dfDetails: Result := VittixGrid.MasterDetail.Enabled;
    dfCheckboxes: Result := VittixGrid.SelectionCheckboxes;
    dfEditing: Result := dgEditing in VittixGrid.Options;
    dfFooter: Result := VittixGrid.FooterVisible;
    dfFormula: Result := Info('TotalAmount').SummaryExpression <> '';
  else
    Result := False;
  end;
end;

procedure TfrmVittixDemo.FillFeatureList;
var
  Feature: TDemoFeature;
begin
  lstFeatures.Items.BeginUpdate;
  try
    lstFeatures.Items.Clear;
    for Feature := Low(TDemoFeature) to High(TDemoFeature) do
    begin
      if Features[Feature].Group <> '' then
        lstFeatures.Header[lstFeatures.Items.AddObject(Features[Feature].Group,
          TObject(-1))] := True;
      lstFeatures.Items.AddObject(Features[Feature].Name, TObject(Ord(Feature)));
    end;
  finally
    lstFeatures.Items.EndUpdate;
  end;
end;

procedure TfrmVittixDemo.SyncFeatures;
var
  I: Integer;
begin
  for I := 0 to lstFeatures.Items.Count - 1 do
    if not lstFeatures.Header[I] then
      lstFeatures.Checked[I] :=
        FeatureActive(TDemoFeature(NativeInt(lstFeatures.Items.Objects[I])));
end;

procedure TfrmVittixDemo.lstFeaturesClick(Sender: TObject);
var
  I: Integer;
begin
  I := lstFeatures.ItemIndex;
  if (I < 0) or lstFeatures.Header[I] then
    Exit;
  with Features[TDemoFeature(NativeInt(lstFeatures.Items.Objects[I]))] do
    ShowInfo(Name, Text, Code);
end;

procedure TfrmVittixDemo.lstFeaturesClickCheck(Sender: TObject);
var
  I: Integer;
begin
  I := lstFeatures.ItemIndex;
  if (I < 0) or lstFeatures.Header[I] then
    Exit;
  lstFeaturesClick(Sender);
  try
    SetFeature(TDemoFeature(NativeInt(lstFeatures.Items.Objects[I])),
      lstFeatures.Checked[I]);
  finally
    // Also when it failed, or switched another feature off.
    SyncFeatures;
    UpdateStatusBar;
  end;
end;

procedure TfrmVittixDemo.ShowInfo(const Title, Text, Code: string);
begin
  lblInfoTitle.Caption := Title;
  lblInfoText.Caption := Text;
  memCode.Text := Code;
  memCode.Visible := Code <> '';
end;

procedure TfrmVittixDemo.ShowTips;
begin
  ShowInfo('Try this',
    'Tick a feature above to switch it on.'#13#10#13#10 +
    'Click a title to sort; Ctrl+click adds a column.'#13#10 +
    'Right-click a title to filter, freeze or change it.'#13#10 +
    'Drag a title to move the column.'#13#10 +
    'Type in the grid to search the column.'#13#10 +
    'Press F2 to edit a cell.'#13#10 +
    'Right-click a total to change it.', '');
end;

procedure TfrmVittixDemo.btnTipsClick(Sender: TObject);
begin
  lstFeatures.ItemIndex := -1;
  ShowTips;
end;

{ Status bar }

procedure TfrmVittixDemo.ShowStatus(const Text: string);
begin
  lblMessage.Caption := Text;
end;

procedure TfrmVittixDemo.UpdateStatusBar;
var
  Grid: TVittixDBGrid;
  Item: TVittixDBGridColumnInfo;
  SortText: string;
  Filtered: Boolean;
  I: Integer;
begin
  Grid := ActiveGrid;
  // A query fetches rows on demand, so its RecordCount is not the total; the
  // server grid's footer count is.
  if Grid = VittixGrid then
    lblRecordCount.Caption := Format('Records: %d', [ClientDataSet1.RecordCount])
  else
    lblRecordCount.Caption := 'Records: ' + Grid.Controller.FooterDisplayText('id');

  Filtered := (edtGlobalSearch.Text <> '') or
    (Grid.Controller.ActiveFilterSetName <> '');
  SortText := '';
  for I := 0 to Grid.ColumnInfo.Count - 1 do
  begin
    Item := Grid.ColumnInfo[I];
    Filtered := Filtered or Item.HasFilter;
    if Item.SortOrder = vsoNone then
      Continue;
    if SortText <> '' then
      SortText := SortText + ', ';
    SortText := SortText + Item.FieldName;
    if Item.SortOrder = vsoDesc then
      SortText := SortText + ' (Z-A)'
    else
      SortText := SortText + ' (A-Z)';
  end;

  if Filtered then
    lblFilterStatus.Caption := 'Filter: on'
  else
    lblFilterStatus.Caption := 'Filter: none';
  btnClearFilters.Enabled := Filtered;

  if SortText = '' then
    SortText := 'none';
  lblSortStatus.Caption := 'Sort: ' + SortText;
end;

procedure TfrmVittixDemo.DataSetChanged(DataSet: TDataSet);
begin
  UpdateStatusBar;
end;

procedure TfrmVittixDemo.GridFilterApplied(Sender: TObject; const FilterText: string);
begin
  UpdateStatusBar;
end;

procedure TfrmVittixDemo.VittixGridTitleClick(Column: TColumn);
begin
  // The grid raises this before it sorts, so read the sort state afterwards.
  TThread.ForceQueue(nil,
    procedure
    begin
      UpdateStatusBar;
    end);
end;

procedure TfrmVittixDemo.GridIncrementalSearch(Sender: TObject;
  const SearchText: string; Found: Boolean);
begin
  if SearchText = '' then
    lblSearchStatus.Caption := 'Search: -'
  else if Found then
    lblSearchStatus.Caption := 'Search: ' + SearchText
  else
    lblSearchStatus.Caption := 'Search: ' + SearchText + ' (no match)';
end;

{ Toolbar }

procedure TfrmVittixDemo.MenuButtonClick(Sender: TObject);
var
  Button: TButton;
  P: TPoint;
begin
  Button := Sender as TButton;
  P := Button.ClientToScreen(Point(0, Button.Height));
  Button.PopupMenu.Popup(P.X, P.Y);
end;

procedure TfrmVittixDemo.edtGlobalSearchChange(Sender: TObject);
begin
  // Wait for a pause in typing.
  tmrSearchDelay.Enabled := False;
  tmrSearchDelay.Enabled := True;
end;

procedure TfrmVittixDemo.tmrSearchDelayTimer(Sender: TObject);
begin
  tmrSearchDelay.Enabled := False;
  ActiveGrid.Controller.SetGlobalFilter(edtGlobalSearch.Text);
  UpdateStatusBar;
end;

procedure TfrmVittixDemo.btnClearFiltersClick(Sender: TObject);
begin
  edtGlobalSearch.Clear;
  tmrSearchDelay.Enabled := False;
  ActiveGrid.Controller.ClearFilters;
  UpdateStatusBar;
end;

{ Records }

procedure TfrmVittixDemo.mnuAddRecordClick(Sender: TObject);
begin
  ClientDataSet1.Append;
  ClientDataSet1ID.AsInteger := FNextID;
  ClientDataSet1CompanyName.AsString := 'New Company';
  ClientDataSet1OrderDate.AsDateTime := Date;
  ClientDataSet1TotalAmount.AsCurrency := 0;
  ClientDataSet1Quantity.AsInteger := 1;
  ClientDataSet1Discount.AsInteger := 0;
  ClientDataSet1Status.AsString := 'Pending';
  ClientDataSet1.Post;
  ShowStatus(Format('Order %d added.', [FNextID]));
  Inc(FNextID);
end;

procedure TfrmVittixDemo.mnuEditRecordClick(Sender: TObject);
begin
  if not ClientDataSet1.IsEmpty then
    TVittixDBGridEditors.EditField(VittixGrid,
      VittixGrid.Controller.FindColumnByFieldName('Notes'));
end;

procedure TfrmVittixDemo.mnuDeleteRecordClick(Sender: TObject);
var
  ID: Integer;
begin
  if ClientDataSet1.IsEmpty then
    Exit;
  ID := ClientDataSet1ID.AsInteger;
  if MessageDlg(Format('Delete order %d?', [ID]), mtConfirmation,
    [mbYes, mbNo], 0) <> mrYes then
    Exit;
  ClientDataSet1.Delete;
  ShowStatus(Format('Order %d deleted.', [ID]));
end;

procedure TfrmVittixDemo.mnuCopyCellClick(Sender: TObject);
begin
  if Assigned(VittixGrid.SelectedField) then
  begin
    Clipboard.AsText := VittixGrid.SelectedField.DisplayText;
    ShowStatus('Cell copied.');
  end;
end;

procedure TfrmVittixDemo.mnuCopyRowClick(Sender: TObject);
var
  I: Integer;
  RowText: string;
begin
  RowText := '';
  for I := 0 to VittixGrid.Columns.Count - 1 do
    if VittixGrid.Columns[I].Visible and Assigned(VittixGrid.Columns[I].Field) then
    begin
      if RowText <> '' then
        RowText := RowText + #9;
      RowText := RowText + VittixGrid.Columns[I].Field.DisplayText;
    end;
  Clipboard.AsText := RowText;
  ShowStatus('Row copied.');
end;

{ Columns, filters and layout }

procedure TfrmVittixDemo.mnuColumnChooserClick(Sender: TObject);
begin
  ActiveGrid.Controller.ShowColumnChooser;
end;

procedure TfrmVittixDemo.mnuColumnSettingsClick(Sender: TObject);
begin
  ActiveGrid.Controller.ShowColumnSettings;
  SyncFeatures;
end;

procedure TfrmVittixDemo.mnuSaveFilterSetClick(Sender: TObject);
var
  FilterName: string;
begin
  FilterName := '';
  if not InputQuery('Save Filters', 'Name:', FilterName) or
    (Trim(FilterName) = '') then
    Exit;
  VittixGrid.Controller.SaveCurrentFilterAs(Trim(FilterName));
  ShowStatus('Filters saved as "' + Trim(FilterName) + '".');
end;

procedure TfrmVittixDemo.mnuManageFilterSetsClick(Sender: TObject);
var
  Columns: TStringList;
  I: Integer;
  AppliedName: string;
begin
  Columns := TStringList.Create;
  try
    for I := 0 to VittixGrid.Columns.Count - 1 do
      if VittixGrid.Columns[I].FieldName <> '' then
        Columns.Add(VittixGrid.Columns[I].FieldName);

    with TVittixDBGridFilterSetManager.CreateManager(Self,
      VittixGrid.Controller.FilterSetList, Columns,
      procedure
      begin
        VittixGrid.Controller.PersistFilterSets;
      end,
      procedure(AName: string)
      begin
        VittixGrid.Controller.SaveCurrentFilterAs(AName);
      end) do
    try
      if Execute(AppliedName) and (AppliedName <> '') then
        VittixGrid.Controller.ApplyFilterSet(AppliedName);
    finally
      Free;
    end;
  finally
    Columns.Free;
  end;
  UpdateStatusBar;
end;

function TfrmVittixDemo.AskFileName(const DefaultName, Filter: string): Boolean;
begin
  SaveDialog1.InitialDir := GetDemoStatePath;
  SaveDialog1.FileName := DefaultName;
  SaveDialog1.DefaultExt := Copy(ExtractFileExt(DefaultName), 2, MaxInt);
  SaveDialog1.Filter := Filter;
  Result := SaveDialog1.Execute;
end;

procedure TfrmVittixDemo.mnuSaveLayoutClick(Sender: TObject);
begin
  if not AskFileName('grid_layout.json', LayoutFilter) then
    Exit;
  VittixGrid.Controller.SaveLayoutToFile(SaveDialog1.FileName);
  ShowStatus('Layout saved to ' + SaveDialog1.FileName);
end;

procedure TfrmVittixDemo.mnuLoadLayoutClick(Sender: TObject);
begin
  OpenDialog1.InitialDir := GetDemoStatePath;
  OpenDialog1.Filter := LayoutFilter;
  if not OpenDialog1.Execute then
    Exit;
  try
    VittixGrid.Controller.LoadLayoutFromFile(OpenDialog1.FileName);
  finally
    SyncFeatures;
    UpdateStatusBar;
  end;
  ShowStatus('Layout loaded from ' + OpenDialog1.FileName);
end;

procedure TfrmVittixDemo.mnuResetViewClick(Sender: TObject);
begin
  ResetView;
  ShowStatus('The view is back to how the demo started.');
end;

procedure TfrmVittixDemo.ResetView;
var
  Feature: TDemoFeature;
begin
  btnClearFiltersClick(nil);
  for Feature := Low(TDemoFeature) to High(TDemoFeature) do
    SetFeature(Feature, Feature in DefaultFeatures);
  FDefaultLayout.Position := 0;
  VittixGrid.Controller.LoadLayoutFromStream(FDefaultLayout);
  SyncFeatures;
  UpdateStatusBar;
end;

{ Export }

procedure TfrmVittixDemo.mnuExportDialogClick(Sender: TObject);
begin
  TVittixExportDialog.Execute(VittixGrid);
end;

procedure TfrmVittixDemo.mnuExportXlsxClick(Sender: TObject);
var
  Exporter: TVittixDBGridExporter;
begin
  if not AskFileName('orders.xlsx', 'Excel files (*.xlsx)|*.xlsx') then
    Exit;
  Exporter := TVittixDBGridExporter.Create(VittixGrid);
  try
    Exporter.ExportToExcel(SaveDialog1.FileName);
  finally
    Exporter.Free;
  end;
  ShowStatus('Saved ' + SaveDialog1.FileName);
end;

procedure TfrmVittixDemo.mnuExportPDFClick(Sender: TObject);
var
  Exporter: TVittixDBGridExporter;
begin
  if not AskFileName('orders.pdf', 'PDF files (*.pdf)|*.pdf') then
    Exit;
  Exporter := TVittixDBGridExporter.Create(VittixGrid);
  pnlToolbar.Enabled := False;
  try
    Exporter.Options.IncludeFooter := VittixGrid.FooterVisible;
    Exporter.PDFOptions.Orientation := vpoLandscape;
    Exporter.PDFOptions.Title := 'Orders';
    Exporter.ExportToPDF(SaveDialog1.FileName);
  finally
    pnlToolbar.Enabled := True;
    Exporter.Free;
  end;
  ShowStatus('Saved ' + SaveDialog1.FileName);
end;

{ Order lines }

procedure TfrmVittixDemo.LoadOrderDetails(Sender: TObject; const MasterKey: Variant;
  Details: TClientDataSet);
const
  Products: array[0..4] of string = (
    'Desk lamp', 'Office chair', 'Notebook, pack of 5', 'Monitor stand', 'USB cable');
var
  I, Order: Integer;
begin
  Details.FieldDefs.Add('Line', ftInteger);
  Details.FieldDefs.Add('Product', ftWideString, 100);
  Details.FieldDefs.Add('Quantity', ftInteger);
  Details.FieldDefs.Add('UnitPrice', ftCurrency);
  Details.CreateDataSet;
  Order := MasterKey;
  for I := 1 to 2 + Order mod 3 do
    Details.AppendRecord([I, Products[(Order + I) mod Length(Products)],
      1 + (Order * I) mod 9, Currency(5 + ((Order * 7 + I * 13) mod 90) + 0.5)]);
end;

{ Server modes: filters and sorting run as SQL }

procedure TfrmVittixDemo.CreateServerTable(RowCount: Integer);
begin
  FServerConnection.ExecSQL(
    'CREATE TABLE orders (id INTEGER PRIMARY KEY, ' +
    'name VARCHAR(80), amount REAL, created TIMESTAMP, active INTEGER)');
  // One recursive INSERT, with some empty names and amounts.
  FServerConnection.ExecSQL(
    'INSERT INTO orders (id, name, amount, created, active) ' +
    'WITH RECURSIVE seq(i) AS (' +
    '  SELECT 1 UNION ALL SELECT i + 1 FROM seq WHERE i < ' +
    IntToStr(RowCount) + ') ' +
    'SELECT i, ' +
    '  CASE WHEN i % 7 = 0 THEN NULL ' +
    '       WHEN i % 3 = 0 THEN ''Émile '' || i ' +
    '       ELSE ''Customer '' || i END, ' +
    '  CASE WHEN i % 5 = 0 THEN NULL ELSE i * 1.25 END, ' +
    '  DATE(''2020-01-01'', ''+'' || (i % 2000) || '' days''), ' +
    '  CASE WHEN i % 2 = 0 THEN 1 ELSE 0 END ' +
    'FROM seq');
end;

procedure TfrmVittixDemo.CreateServerGrid;
var
  Source: TDataSource;

  procedure AddColumn(const AFieldName: string; AWidth: Integer);
  var
    Column: TColumn;
  begin
    Column := FServerGrid.Columns.Add;
    Column.FieldName := AFieldName;
    Column.Width := AWidth;
  end;

begin
  if Assigned(FServerGrid) then
    Exit;

  if FServerConnection = nil then
  begin
    FServerConnection := TFDConnection.Create(Self);
    FServerConnection.DriverName := 'SQLite';
    FServerConnection.Params.Values['Database'] := ':memory:';
    CreateServerTable(ServerRowCount);
  end;

  FServerQuery := TFDQuery.Create(Self);
  FServerQuery.Connection := FServerConnection;
  FServerQuery.SQL.Text := 'SELECT id, name, amount, created, active FROM orders';
  FServerQuery.Open;

  Source := TDataSource.Create(Self);
  Source.DataSet := FServerQuery;

  FServerGrid := TVittixDBGrid.Create(Self);
  FServerGrid.Visible := False;
  FServerGrid.Parent := VittixGrid.Parent;
  FServerGrid.Align := alClient;
  FServerGrid.Options := VittixGrid.Options - [dgMultiSelect, dgEditing];
  FServerGrid.ReadOnly := True;
  FServerGrid.AllowColumnSettings := True;
  FServerGrid.DataSource := Source;
  // Declared columns keep their widths when a filter or sort reopens the query.
  AddColumn('id', 70);
  AddColumn('name', 220);
  AddColumn('amount', 130);
  AddColumn('created', 110);
  AddColumn('active', 60);
  FServerGrid.OnTitleClick := VittixGridTitleClick;
  FServerGrid.OnIncrementalSearch := GridIncrementalSearch;
  FServerGrid.OnFilterApplied := GridFilterApplied;

  // A provider bound to the same query enables the server modes.
  FServerGrid.Controller.Provider := TVittixFireDACProvider.Create(FServerQuery);
  FServerGrid.Controller.SetColumnAggregation(
    FServerGrid.Controller.FindColumnByFieldName('id'), vatCount);
  FServerGrid.Controller.SetColumnAggregation(
    FServerGrid.Controller.FindColumnByFieldName('amount'), vatSum);
end;

procedure TfrmVittixDemo.cmbDataChange(Sender: TObject);
var
  UseServer: Boolean;
begin
  UseServer := cmbData.ItemIndex > 0;
  Screen.Cursor := crHourGlass;
  try
    if UseServer then
    begin
      CreateServerGrid;
      if cmbData.ItemIndex = 1 then
        FServerGrid.FilterMode := vcmServer
      else
        FServerGrid.FilterMode := vcmAuto;
      // Show the new grid before hiding the old one so the area never blanks.
      FServerGrid.Visible := True;
      VittixGrid.Visible := False;
    end
    else
    begin
      VittixGrid.Visible := True;
      if Assigned(FServerGrid) then
        FServerGrid.Visible := False;
    end;

    // The features and these menus belong to the sample orders.
    lstFeatures.Enabled := not UseServer;
    btnRecord.Enabled := not UseServer;
    btnFilters.Enabled := not UseServer;
    btnLayout.Enabled := not UseServer;
    btnExport.Enabled := not UseServer;

    // Send the current search and sort through the chosen mode.
    ActiveGrid.Controller.SetGlobalFilter(edtGlobalSearch.Text);
    ActiveGrid.Controller.RefreshSorting;
    UpdateStatusBar;
  finally
    Screen.Cursor := crDefault;
  end;

  case cmbData.ItemIndex of
    1: ShowInfo('Server mode',
         'Filters, sorting and totals run as SQL on 100,000 rows. Click a title or search to try it.',
         'Grid.Controller.Provider :='#13#10'  TVittixFireDACProvider.Create(Query);'#13#10'Grid.FilterMode := vcmServer;');
    2: ShowInfo('Auto mode',
         'Runs in the database when it can, and in the application when it cannot.',
         'Grid.Controller.Provider :='#13#10'  TVittixFireDACProvider.Create(Query);'#13#10'Grid.FilterMode := vcmAuto;');
  else
    btnTipsClick(nil);
  end;
end;

{ VCL styles }

procedure TfrmVittixDemo.UpdateListColors;
begin
  lstFeatures.HeaderColor := StyleServices.GetSystemColor(clWindowText);
  lstFeatures.HeaderBackgroundColor := StyleServices.GetSystemColor(clBtnFace);
end;

procedure TfrmVittixDemo.InitStyleCombo;
var
  StyleName: string;
  Names: TStringList;
begin
  cmbStyle.Items.BeginUpdate;
  try
    cmbStyle.Items.Clear;
    cmbStyle.Items.Add('System default');

    // Styles embedded through the project resources are already registered
    // here. When the executable was built without them, fall back to .vsf
    // files in a styles folder next to it; a build with neither still works
    // and simply offers the system default.
    if Length(TStyleManager.StyleNames) <= 1 then
      LoadStyleFilesFromFolder;

    Names := TStringList.Create;
    try
      for StyleName in TStyleManager.StyleNames do
        if not SameText(StyleName, TStyleManager.SystemStyle.Name) then
          Names.Add(StyleName);
      Names.Sort;
      cmbStyle.Items.AddStrings(Names);
    finally
      Names.Free;
    end;
  finally
    cmbStyle.Items.EndUpdate;
  end;

  SelectActiveStyle;
end;

procedure TfrmVittixDemo.LoadStyleFilesFromFolder;
var
  StyleDir: string;
  FileName: string;
begin
  StyleDir := TPath.Combine(ExtractFilePath(ParamStr(0)), 'styles');
  if not TDirectory.Exists(StyleDir) then
    Exit;

  for FileName in TDirectory.GetFiles(StyleDir, '*.vsf') do
  begin
    try
      TStyleManager.LoadFromFile(FileName);
    except
      // An unreadable style file must not break demo startup.
    end;
  end;
end;

procedure TfrmVittixDemo.SelectActiveStyle;
var
  I: Integer;
  Active: string;
begin
  Active := TStyleManager.ActiveStyle.Name;
  if SameText(Active, TStyleManager.SystemStyle.Name) then
    Active := 'System default';
  I := cmbStyle.Items.IndexOf(Active);
  if I >= 0 then
    cmbStyle.ItemIndex := I;
end;

procedure TfrmVittixDemo.cmbStyleChange(Sender: TObject);
var
  StyleName: string;
begin
  StyleName := cmbStyle.Text;
  if StyleName = 'System default' then
    StyleName := TStyleManager.SystemStyle.Name;

  // TrySetStyle returns False (instead of raising) when the style is not
  // registered, e.g. a build without the style resources.
  if not TStyleManager.TrySetStyle(StyleName, False) then
  begin
    ShowMessage(Format('The style "%s" is not available in this build.',
      [cmbStyle.Text]));
    SelectActiveStyle;
  end;
  UpdateListColors;
end;

end.
