object frmVittixDemo: TfrmVittixDemo
  Left = 0
  Top = 0
  Caption = 'Vittix DBGrid - Feature Demo'
  ClientHeight = 740
  ClientWidth = 1280
  Color = clBtnFace
  Constraints.MinHeight = 560
  Constraints.MinWidth = 1240
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  OldCreateOrder = False
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  PixelsPerInch = 96
  TextHeight = 15
  object pnlToolbar: TPanel
    Left = 0
    Top = 0
    Width = 1240
    Height = 43
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object edtGlobalSearch: TEdit
      Left = 8
      Top = 10
      Width = 214
      Height = 23
      TabOrder = 0
      TextHint = 'Search all columns'
      OnChange = edtGlobalSearchChange
    end
    object btnClearFilters: TButton
      Left = 228
      Top = 8
      Width = 86
      Height = 27
      Caption = 'Clear filters'
      TabOrder = 1
      OnClick = btnClearFiltersClick
    end
    object btnRecord: TButton
      Left = 330
      Top = 8
      Width = 76
      Height = 27
      Caption = 'Record '#9662
      PopupMenu = mnuRecord
      TabOrder = 2
      OnClick = MenuButtonClick
    end
    object btnColumns: TButton
      Left = 410
      Top = 8
      Width = 82
      Height = 27
      Caption = 'Columns '#9662
      PopupMenu = mnuColumns
      TabOrder = 3
      OnClick = MenuButtonClick
    end
    object btnFilters: TButton
      Left = 496
      Top = 8
      Width = 76
      Height = 27
      Caption = 'Filters '#9662
      PopupMenu = mnuFilters
      TabOrder = 4
      OnClick = MenuButtonClick
    end
    object btnLayout: TButton
      Left = 576
      Top = 8
      Width = 76
      Height = 27
      Caption = 'Layout '#9662
      PopupMenu = mnuLayout
      TabOrder = 5
      OnClick = MenuButtonClick
    end
    object btnExport: TButton
      Left = 656
      Top = 8
      Width = 76
      Height = 27
      Caption = 'Export '#9662
      PopupMenu = mnuExport
      TabOrder = 6
      OnClick = MenuButtonClick
    end
    object btnTips: TButton
      Left = 736
      Top = 8
      Width = 52
      Height = 27
      Caption = 'Tips'
      TabOrder = 7
      OnClick = btnTipsClick
    end
    object pnlSetup: TPanel
      Left = 812
      Top = 0
      Width = 428
      Height = 43
      Align = alRight
      BevelOuter = bvNone
      TabOrder = 8
      object lblData: TLabel
        Left = 0
        Top = 14
        Width = 27
        Height = 15
        Caption = 'Data:'
      end
      object cmbData: TComboBox
        Left = 32
        Top = 10
        Width = 190
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 0
        Text = 'Sample orders'
        OnChange = cmbDataChange
        Items.Strings = (
          'Sample orders'
          'SQLite 100,000 rows, server'
          'SQLite 100,000 rows, auto')
      end
      object lblStyle: TLabel
        Left = 234
        Top = 14
        Width = 28
        Height = 15
        Caption = 'Style:'
      end
      object cmbStyle: TComboBox
        Left = 268
        Top = 10
        Width = 152
        Height = 23
        Style = csDropDownList
        TabOrder = 1
        OnChange = cmbStyleChange
      end
    end
  end
  object pnlFeatures: TPanel
    Left = 0
    Top = 43
    Width = 230
    Height = 672
    Align = alLeft
    BevelOuter = bvNone
    TabOrder = 1
    object lstFeatures: TCheckListBox
      AlignWithMargins = True
      Left = 8
      Top = 0
      Width = 214
      Height = 420
      Margins.Left = 8
      Margins.Top = 0
      Margins.Right = 8
      Margins.Bottom = 0
      Align = alClient
      ItemHeight = 19
      Style = lbOwnerDrawFixed
      TabOrder = 0
      OnClick = lstFeaturesClick
      OnClickCheck = lstFeaturesClickCheck
    end
    object pnlInfo: TPanel
      Left = 0
      Top = 420
      Width = 230
      Height = 252
      Align = alBottom
      BevelOuter = bvNone
      TabOrder = 1
      object lblInfoTitle: TLabel
        AlignWithMargins = True
        Left = 8
        Top = 10
        Width = 214
        Height = 17
        Margins.Left = 8
        Margins.Top = 10
        Margins.Right = 8
        Align = alTop
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -13
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblInfoText: TLabel
        AlignWithMargins = True
        Left = 8
        Top = 30
        Width = 214
        Height = 15
        Margins.Left = 8
        Margins.Top = 0
        Margins.Right = 8
        Align = alTop
        WordWrap = True
      end
      object memCode: TMemo
        AlignWithMargins = True
        Left = 8
        Top = 150
        Width = 214
        Height = 94
        Margins.Left = 8
        Margins.Right = 8
        Margins.Bottom = 8
        Align = alClient
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'Consolas'
        Font.Style = []
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssHorizontal
        TabOrder = 0
        WordWrap = False
      end
    end
  end
  object pnlStatus: TPanel
    Left = 0
    Top = 715
    Width = 1240
    Height = 25
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 2
    object lblRecordCount: TLabel
      AlignWithMargins = True
      Left = 8
      Top = 4
      Width = 60
      Height = 17
      Margins.Left = 8
      Margins.Right = 8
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
      Left = 100
      Top = 4
      Width = 60
      Height = 17
      Margins.Left = 8
      Margins.Right = 8
      Align = alLeft
      Caption = 'Filter: none'
    end
    object lblSortStatus: TLabel
      AlignWithMargins = True
      Left = 200
      Top = 4
      Width = 60
      Height = 17
      Margins.Left = 8
      Margins.Right = 8
      Align = alLeft
      Caption = 'Sort: none'
    end
    object lblSearchStatus: TLabel
      AlignWithMargins = True
      Left = 300
      Top = 4
      Width = 60
      Height = 17
      Margins.Left = 8
      Margins.Right = 8
      Align = alLeft
      Caption = 'Search: -'
    end
    object lblMessage: TLabel
      AlignWithMargins = True
      Left = 400
      Top = 4
      Width = 60
      Height = 17
      Margins.Left = 8
      Margins.Right = 8
      Align = alClient
      Caption = ''
      Alignment = taRightJustify
      EllipsisPosition = epPathEllipsis
    end
  end
  object VittixGrid: TVittixDBGrid
    Left = 230
    Top = 43
    Width = 1010
    Height = 672
    Align = alClient
    DataSource = DataSource1
    Options = [dgTitles, dgIndicator, dgColumnResize, dgColLines, dgRowLines, dgTabs, dgRowSelect, dgConfirmDelete, dgCancelOnExit, dgMultiSelect, dgTitleClick, dgTitleHotTrack]
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -12
    Font.Name = 'Segoe UI'
    Font.Style = []
    ParentFont = False
    PopupMenu = mnuRecord
    TabOrder = 3
    TitleFont.Charset = DEFAULT_CHARSET
    TitleFont.Color = clWindowText
    TitleFont.Height = -12
    TitleFont.Name = 'Segoe UI'
    TitleFont.Style = [fsBold]
    OnTitleClick = VittixGridTitleClick
    FooterVisible = True
    Columns = <
      item
        Expanded = False
        FieldName = 'ID'
        Width = 70
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'CompanyName'
        Title.Caption = 'Company'
        Width = 140
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'ContactName'
        Title.Caption = 'Contact'
        Width = 110
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Country'
        Width = 75
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'City'
        Width = 75
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'OrderDate'
        Title.Caption = 'Ordered'
        Width = 80
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'ShippingDate'
        Title.Caption = 'Shipped'
        Width = 80
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'TotalAmount'
        Title.Caption = 'Amount'
        Width = 105
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Quantity'
        Width = 72
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Discount'
        Width = 105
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
        FieldName = 'PaymentMethod'
        Title.Caption = 'Payment'
        Width = 95
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Email'
        Width = 180
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Phone'
        Width = 95
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'Notes'
        Width = 240
        Visible = True
      end
      item
        Expanded = False
        FieldName = 'SalesRep'
        Title.Caption = 'Sales Rep'
        Width = 90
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
    AfterPost = DataSetChanged
    AfterDelete = DataSetChanged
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
    object ClientDataSet1TotalAmount: TBCDField
      FieldName = 'TotalAmount'
      DisplayFormat = ',0.00'
      Precision = 15
      Size = 2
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
    object ClientDataSet1Discount: TBCDField
      FieldName = 'Discount'
      DisplayFormat = '0"%"'
      Precision = 5
      Size = 2
    end
    object ClientDataSet1ShippingDate: TDateTimeField
      FieldName = 'ShippingDate'
    end
    object ClientDataSet1PaymentMethod: TStringField
      FieldName = 'PaymentMethod'
    end
  end
  object mnuRecord: TPopupMenu
    Left = 680
    Top = 400
    object mnuAddRecord: TMenuItem
      Caption = 'Add order'
      OnClick = mnuAddRecordClick
    end
    object mnuEditRecord: TMenuItem
      Caption = 'Edit notes...'
      OnClick = mnuEditRecordClick
    end
    object mnuDeleteRecord: TMenuItem
      Caption = 'Delete order...'
      OnClick = mnuDeleteRecordClick
    end
    object N1: TMenuItem
      Caption = '-'
    end
    object mnuCopyCell: TMenuItem
      Caption = 'Copy cell'
      OnClick = mnuCopyCellClick
    end
    object mnuCopyRow: TMenuItem
      Caption = 'Copy row'
      OnClick = mnuCopyRowClick
    end
  end
  object mnuColumns: TPopupMenu
    Left = 740
    Top = 400
    object mnuColumnChooser: TMenuItem
      Caption = 'Choose columns...'
      OnClick = mnuColumnChooserClick
    end
    object mnuColumnSettings: TMenuItem
      Caption = 'Column settings...'
      OnClick = mnuColumnSettingsClick
    end
  end
  object mnuFilters: TPopupMenu
    Left = 800
    Top = 400
    object mnuSaveFilterSet: TMenuItem
      Caption = 'Save current filters...'
      OnClick = mnuSaveFilterSetClick
    end
    object mnuManageFilterSets: TMenuItem
      Caption = 'Saved filters...'
      OnClick = mnuManageFilterSetsClick
    end
  end
  object mnuLayout: TPopupMenu
    Left = 860
    Top = 400
    object mnuSaveLayout: TMenuItem
      Caption = 'Save layout...'
      OnClick = mnuSaveLayoutClick
    end
    object mnuLoadLayout: TMenuItem
      Caption = 'Load layout...'
      OnClick = mnuLoadLayoutClick
    end
    object N2: TMenuItem
      Caption = '-'
    end
    object mnuResetView: TMenuItem
      Caption = 'Reset view'
      OnClick = mnuResetViewClick
    end
  end
  object mnuExport: TPopupMenu
    Left = 920
    Top = 400
    object mnuExportDialog: TMenuItem
      Caption = 'Export...'
      OnClick = mnuExportDialogClick
    end
    object mnuExportXlsx: TMenuItem
      Caption = 'Excel file...'
      OnClick = mnuExportXlsxClick
    end
    object mnuExportPDF: TMenuItem
      Caption = 'PDF file...'
      OnClick = mnuExportPDFClick
    end
  end
  object SaveDialog1: TSaveDialog
    Options = [ofOverwritePrompt, ofHideReadOnly, ofPathMustExist, ofEnableSizing]
    Left = 760
    Top = 480
  end
  object OpenDialog1: TOpenDialog
    Options = [ofHideReadOnly, ofFileMustExist, ofEnableSizing]
    Left = 840
    Top = 480
  end
  object tmrSearchDelay: TTimer
    Enabled = False
    Interval = 400
    OnTimer = tmrSearchDelayTimer
    Left = 920
    Top = 480
  end
end
