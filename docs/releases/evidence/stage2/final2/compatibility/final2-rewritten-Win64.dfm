object frmVittixDemo: TfrmVittixDemo
  Left = 130
  Top = 130
  Caption = 'Vittix DBGrid - Complete Feature Demo'
  ClientHeight = 700
  ClientWidth = 1200
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  TextHeight = 13
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 1200
    Height = 70
    Align = alTop
    BevelOuter = bvNone
    Color = 2763306
    ParentBackground = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 16
      Top = 12
      Width = 373
      Height = 30
      Caption = 'Vittix DBGrid Complete Feature Demo'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWhite
      Font.Height = -21
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSubtitle: TLabel
      Left = 16
      Top = 43
      Width = 446
      Height = 15
      Caption = 
        'Sorting, filtering, chooser shortcuts, footer actions, export, a' +
        'nd persisted layout state.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWhite
      Font.Height = -12
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object pnlToolbar: TPanel
    Left = 0
    Top = 70
    Width = 1200
    Height = 120
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 1
    object grpDataOperations: TGroupBox
      AlignWithMargins = True
      Left = 8
      Top = 3
      Width = 185
      Height = 114
      Margins.Left = 8
      Align = alLeft
      Caption = ' Data Operations '
      TabOrder = 0
      object btnAddRecord: TButton
        Left = 8
        Top = 20
        Width = 169
        Height = 25
        Caption = 'Add New Record'
        TabOrder = 0
        OnClick = btnAddRecordClick
      end
      object btnEditRecord: TButton
        Left = 8
        Top = 47
        Width = 169
        Height = 25
        Caption = 'Edit Notes (Memo Editor)'
        TabOrder = 1
        OnClick = btnEditRecordClick
      end
      object btnDeleteRecord: TButton
        Left = 8
        Top = 74
        Width = 169
        Height = 25
        Caption = 'Delete Selected Record'
        TabOrder = 2
        OnClick = btnDeleteRecordClick
      end
    end
    object grpFiltering: TGroupBox
      AlignWithMargins = True
      Left = 199
      Top = 3
      Width = 265
      Height = 114
      Align = alLeft
      Caption = ' Filtering, Search & History '
      TabOrder = 1
      object lblGlobalSearch: TLabel
        Left = 8
        Top = 20
        Width = 69
        Height = 13
        Caption = 'Global Search:'
      end
      object edtGlobalSearch: TEdit
        Left = 8
        Top = 39
        Width = 249
        Height = 21
        TabOrder = 0
        TextHint = 'Search across all columns...'
        OnChange = edtGlobalSearchChange
      end
      object btnClearFilters: TButton
        Left = 8
        Top = 66
        Width = 120
        Height = 25
        Caption = 'Clear All Filters'
        TabOrder = 1
        OnClick = btnClearFiltersClick
      end
      object chkShowFiltered: TCheckBox
        Left = 134
        Top = 70
        Width = 123
        Height = 17
        Caption = 'Apply Dataset Filter'
        TabOrder = 2
        OnClick = chkShowFilteredClick
      end
      object btnSaveFilterSet: TButton
        Left = 8
        Top = 92
        Width = 120
        Height = 21
        Caption = 'Save Filter Set...'
        TabOrder = 3
        OnClick = btnSaveFilterSetClick
      end
      object btnManageFilterSets: TButton
        Left = 134
        Top = 92
        Width = 123
        Height = 21
        Caption = 'Manage Filter Sets...'
        TabOrder = 4
        OnClick = btnManageFilterSetsClick
      end
    end
    object grpDisplay: TGroupBox
      AlignWithMargins = True
      Left = 470
      Top = 3
      Width = 225
      Height = 114
      Align = alLeft
      Caption = ' Display & Layout '
      TabOrder = 2
      object chkAlternateRows: TCheckBox
        Left = 8
        Top = 24
        Width = 161
        Height = 17
        Caption = 'Alternating Row Colors'
        Checked = True
        State = cbChecked
        TabOrder = 0
        OnClick = chkAlternateRowsClick
      end
      object chkShowFooter: TCheckBox
        Left = 8
        Top = 47
        Width = 161
        Height = 17
        Caption = 'Show Footer Panel'
        Checked = True
        State = cbChecked
        TabOrder = 1
        OnClick = chkShowFooterClick
      end
      object btnColumnChooser: TButton
        Left = 8
        Top = 70
        Width = 209
        Height = 25
        Caption = 'Column Chooser...'
        TabOrder = 2
        OnClick = btnColumnChooserClick
      end
    end
    object grpExport: TGroupBox
      AlignWithMargins = True
      Left = 701
      Top = 3
      Width = 185
      Height = 114
      Align = alLeft
      Caption = ' Export && Configuration '
      TabOrder = 3
      object btnExportDialog: TButton
        Left = 8
        Top = 24
        Width = 80
        Height = 25
        Caption = 'Export...'
        TabOrder = 0
        OnClick = btnExportDialogClick
      end
      object btnExportXlsx: TButton
        Left = 94
        Top = 24
        Width = 84
        Height = 25
        Caption = 'XLSX File'
        TabOrder = 1
        OnClick = btnExportXlsxClick
      end
      object btnSaveConfig: TButton
        Left = 8
        Top = 55
        Width = 80
        Height = 25
        Caption = 'Save Layout...'
        TabOrder = 2
        OnClick = btnSaveConfigClick
      end
      object btnLoadConfig: TButton
        Left = 94
        Top = 55
        Width = 84
        Height = 25
        Caption = 'Load Layout...'
        TabOrder = 3
        OnClick = btnLoadConfigClick
      end
      object btnPrintPreview: TButton
        Left = 8
        Top = 84
        Width = 170
        Height = 25
        Caption = 'HTML Print Preview...'
        TabOrder = 4
        OnClick = btnPrintPreviewClick
      end
    end
    object grpStyles: TGroupBox
      Left = 892
      Top = 3
      Width = 145
      Height = 114
      Caption = ' VCL Style '
      TabOrder = 4
      object lblStyle: TLabel
        Left = 8
        Top = 24
        Width = 36
        Height = 13
        Caption = 'Theme:'
      end
      object cmbStyle: TComboBox
        Left = 8
        Top = 43
        Width = 155
        Height = 21
        Style = csDropDownList
        TabOrder = 0
        OnChange = cmbStyleChange
      end
    end
    object btnRefreshData: TButton
      Left = 1072
      Top = 120
      Width = 120
      Height = 25
      Caption = 'Refresh Grid'
      TabOrder = 5
      OnClick = btnRefreshDataClick
    end
    object grpServer: TGroupBox
      Left = 1043
      Top = 3
      Width = 200
      Height = 114
      Caption = ' Data Mode (SQLite 100k) '
      TabOrder = 6
      object lblFilterMode: TLabel
        Left = 8
        Top = 24
        Width = 52
        Height = 13
        Caption = 'Filter/Sort:'
      end
      object lblServerInfo: TLabel
        Left = 8
        Top = 72
        Width = 12
        Height = 13
        Caption = '...'
      end
      object cmbFilterMode: TComboBox
        Left = 8
        Top = 43
        Width = 155
        Height = 21
        Style = csDropDownList
        TabOrder = 0
        OnChange = cmbFilterModeChange
      end
    end
  end
  object pnlStatus: TPanel
    Left = 0
    Top = 679
    Width = 1200
    Height = 21
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 2
    object lblRecordCount: TLabel
      AlignWithMargins = True
      Left = 8
      Top = 3
      Width = 58
      Height = 15
      Margins.Left = 8
      Align = alLeft
      Caption = 'Records: 0'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -12
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblFilterStatus: TLabel
      AlignWithMargins = True
      Left = 97
      Top = 3
      Width = 61
      Height = 15
      Align = alLeft
      Caption = 'Filter: None'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -12
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
      ExplicitLeft = 135
    end
    object lblSortStatus: TLabel
      AlignWithMargins = True
      Left = 164
      Top = 3
      Width = 56
      Height = 15
      Align = alLeft
      Caption = 'Sort: None'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -12
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
      ExplicitLeft = 219
    end
    object lblSearchStatus: TLabel
      AlignWithMargins = True
      Left = 226
      Top = 3
      Width = 46
      Height = 15
      Align = alLeft
      Caption = 'Search: -'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -12
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object VittixGrid: TVittixDBGrid
    Left = 0
    Top = 190
    Width = 1200
    Height = 489
    Align = alClient
    DataSource = DataSource1
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'Tahoma'
    Font.Style = []
    Options = [dgTitles, dgIndicator, dgColumnResize, dgColLines, dgRowLines, dgTabs, dgRowSelect, dgConfirmDelete, dgCancelOnExit, dgMultiSelect, dgTitleClick, dgTitleHotTrack]
    ParentFont = False
    PopupMenu = PopupMenu1
    TabOrder = 3
    TitleFont.Charset = DEFAULT_CHARSET
    TitleFont.Color = clWindowText
    TitleFont.Height = -11
    TitleFont.Name = 'Tahoma'
    TitleFont.Style = [fsBold]
    OnDblClick = VittixGridDblClick
    OnTitleClick = VittixGridTitleClick
    ColumnInfo = <
      item
        FieldName = 'ID'
        CellConditions = <>
      end
      item
        FieldName = 'CompanyName'
        CellConditions = <>
      end
      item
        FieldName = 'ContactName'
        CellConditions = <>
      end
      item
        FieldName = 'Email'
        CellConditions = <>
      end
      item
        FieldName = 'Phone'
        CellConditions = <>
      end
      item
        FieldName = 'Country'
        CellConditions = <>
      end
      item
        FieldName = 'City'
        CellConditions = <>
      end
      item
        FieldName = 'OrderDate'
        CellConditions = <>
      end
      item
        FieldName = 'TotalAmount'
        CellConditions = <>
      end
      item
        FieldName = 'Quantity'
        CellConditions = <>
      end
      item
        FieldName = 'Status'
        CellConditions = <>
      end
      item
        FieldName = 'Notes'
        CellConditions = <>
      end
      item
        FieldName = 'Discount'
        CellConditions = <>
      end
      item
        FieldName = 'ShippingDate'
        CellConditions = <>
      end
      item
        FieldName = 'PaymentMethod'
        CellConditions = <>
      end>
    Columns = <
      item
        Expanded = False
        FieldName = 'ID'
        Width = 50
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'CompanyName'
        Title.Caption = 'Company Name'
        Width = 150
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'ContactName'
        Title.Caption = 'Contact Name'
        Width = 120
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Email'
        Width = 150
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Phone'
        Width = 100
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Country'
        Width = 80
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'City'
        Width = 100
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'OrderDate'
        Title.Caption = 'Order Date'
        Width = 100
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'TotalAmount'
        Title.Caption = 'Total Amount'
        Width = 100
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Quantity'
        Width = 70
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Status'
        Width = 80
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Notes'
        Width = 200
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Discount'
        Title.Caption = 'Discount %'
        Width = 80
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'ShippingDate'
        Title.Caption = 'Shipping Date'
        Width = 100
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'PaymentMethod'
        Title.Caption = 'Payment Method'
        Width = 120
        Visible = True
      end>
  end
  object DataSource1: TDataSource
    DataSet = ClientDataSet1
    Left = 600
    Top = 400
  end
  object ClientDataSet1: TClientDataSet
    Aggregates = <>
    Params = <>
    Left = 520
    Top = 400
    object ClientDataSet1ID: TIntegerField
      FieldName = 'ID'
    end
    object ClientDataSet1CompanyName: TStringField
      FieldName = 'CompanyName'
      Size = 100
    end
    object ClientDataSet1ContactName: TStringField
      FieldName = 'ContactName'
      Size = 100
    end
    object ClientDataSet1Email: TStringField
      FieldName = 'Email'
      Size = 100
    end
    object ClientDataSet1Phone: TStringField
      FieldName = 'Phone'
    end
    object ClientDataSet1Country: TStringField
      FieldName = 'Country'
      Size = 50
    end
    object ClientDataSet1City: TStringField
      FieldName = 'City'
      Size = 50
    end
    object ClientDataSet1OrderDate: TDateTimeField
      FieldName = 'OrderDate'
    end
    object ClientDataSet1TotalAmount: TCurrencyField
      FieldName = 'TotalAmount'
    end
    object ClientDataSet1Quantity: TIntegerField
      FieldName = 'Quantity'
    end
    object ClientDataSet1Status: TStringField
      FieldName = 'Status'
    end
    object ClientDataSet1Notes: TMemoField
      FieldName = 'Notes'
      BlobType = ftMemo
    end
    object ClientDataSet1Discount: TFloatField
      FieldName = 'Discount'
      DisplayFormat = '0.00'
    end
    object ClientDataSet1ShippingDate: TDateTimeField
      FieldName = 'ShippingDate'
    end
    object ClientDataSet1PaymentMethod: TStringField
      FieldName = 'PaymentMethod'
    end
  end
  object PopupMenu1: TPopupMenu
    Left = 680
    Top = 400
    object mnuEditRecord: TMenuItem
      Caption = 'Edit Record'
      OnClick = mnuEditRecordClick
    end
    object mnuDeleteRecord: TMenuItem
      Caption = 'Delete Record'
      OnClick = mnuDeleteRecordClick
    end
    object N1: TMenuItem
      Caption = '-'
    end
    object mnuCopyCell: TMenuItem
      Caption = 'Copy Cell'
      OnClick = mnuCopyCellClick
    end
    object mnuCopyRow: TMenuItem
      Caption = 'Copy Row'
      OnClick = mnuCopyRowClick
    end
  end
  object SaveDialog1: TSaveDialog
    Left = 760
    Top = 400
  end
  object OpenDialog1: TOpenDialog
    Left = 840
    Top = 400
  end
  object FDConnection1: TFDConnection
    Left = 1000
    Top = 400
  end
  object FDQuery1: TFDQuery
    Left = 1040
    Top = 400
  end
  object tmrSearchDelay: TTimer
    Enabled = False
    OnTimer = tmrSearchDelayTimer
    Left = 920
    Top = 400
  end
end
