object LegacyGrid: TVittixDBGrid
  Left = 0
  Top = 0
  Width = 320
  Height = 120
  TitleFont.Charset = DEFAULT_CHARSET
  TitleFont.Color = clWindowText
  TitleFont.Height = -12
  TitleFont.Name = 'Segoe UI'
  TitleFont.Style = []
  ColumnInfo = <
    item
      FieldName = 'Amount'
      DisplayFormat = '0.0000'
      EditorKind = vePickList
      PickItems = 'A'
      Required = True
      DecimalPlaces = 4
    end>
  FooterVisible = False
  IncrementalSearchTimeout = 321
  IncrementalSearchMode = ismAlways
  IncrementalAggregation = True
  AggregationScope = vdsCurrentPage
  LayoutStorageFileName = 'layout-v1.json'
  FilterSetsFileName = 'sets-v1.json'
  Columns = <
    item
      Expanded = False
      FieldName = 'Amount'
      Width = 145
      Visible = True
    end>
end
