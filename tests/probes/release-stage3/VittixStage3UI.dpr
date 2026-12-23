program VittixStage3UI;
uses Winapi.Windows, System.SysUtils, System.Classes, System.IOUtils, System.Math,
  System.Variants, Data.DB, Datasnap.DBClient,
  Vcl.Forms, Vcl.Controls, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.DBGrids,
  Vcl.Themes, Vcl.Styles, Vittix.DBGrid, Vittix.DBGrid.Controller, Vittix.DBGrid.Styles,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Grouping, Vittix.DBGrid.MasterDetail,
  Vittix.DBGrid.Export.Dialog, Vittix.Stage3.Common;
type
  TUIFixture = class(TForm)
  public
    Data: TDataSet;
    Grid: TVittixDBGrid;
    Instructions: TLabel;
    StyleIndex, PPIIndex: Integer;
    LogPath: string;
    constructor Create(AOwner: TComponent); override;
    procedure KeyAction(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure Details(Sender: TObject; const Key: Variant; Rows: TClientDataSet);
    procedure RecordState(const Action: string);
    procedure Closed(Sender: TObject; var Action: TCloseAction);
  end;
const PPIs: array[0..3] of Integer=(96,120,144,192);
  Styles: array[0..2] of string=('Windows','Aqua Light Slate','Carbon');
var Fixture: TUIFixture; Panel: TPanel; Source: TDataSource; I: Integer;
  StylePath: string;
constructor TUIFixture.Create(AOwner: TComponent);
begin inherited CreateNew(AOwner) end;
procedure TUIFixture.RecordState(const Action: string);
begin
  Caption := Format('Vittix Stage 3 %s | actual window DPI %d | programmatic PPI %d | %s',
    [PlatformName,GetDpiForWindow(Handle),Grid.CurrentPPI,TStyleManager.ActiveStyle.Name]);
  TFile.AppendAllText(LogPath,Format('%s action=%s actualWindowDPI=%d systemDPI=%d programmaticPPI=%d monitorCount=%d style=%s grouping=%s detail=%s ID=%d'+sLineBreak,
    [DateTimeToStr(Now),Action,GetDpiForWindow(Handle),GetDpiForSystem,Grid.CurrentPPI,Screen.MonitorCount,
     TStyleManager.ActiveStyle.Name,BoolToStr(Grid.Grouping.Enabled,True),BoolToStr(Grid.MasterDetail.Enabled,True),Data.Fields[0].AsInteger]));
end;
procedure TUIFixture.Details(Sender: TObject; const Key: Variant; Rows: TClientDataSet);
begin
  Rows.FieldDefs.Add('Line',ftInteger); Rows.FieldDefs.Add('Description',ftWideString,100);
  Rows.FieldDefs.Add('ExactUnits',ftLargeint); Rows.CreateDataSet;
  Rows.AppendRecord([1,'Synthetic detail for '+VarToStr(Key),Int64(9007199254740993)]);
  Rows.AppendRecord([2,'Second detail line',Int64(-7)]);
end;
procedure TUIFixture.KeyAction(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if ssAlt in Shift then Exit;
  case Key of
    VK_F2: begin
      StyleIndex := (StyleIndex+1) mod 3;
      Require(TStyleManager.TrySetStyle(Styles[StyleIndex],False),'Installed style unavailable');
      TPanel(Instructions.Parent).ParentBackground := False;
      TPanel(Instructions.Parent).Color := TVittixStylePalette.FaceColor;
      Instructions.Font.Color := TVittixStylePalette.TextColor;
    end;
    VK_F3: begin
      PPIIndex := (PPIIndex+1) mod 4; Grid.ScaleForPPI(PPIs[PPIIndex]);
    end;
    VK_F4: begin Grid.MasterDetail.Enabled := False; Grid.Grouping.Enabled := not Grid.Grouping.Enabled; if Grid.Grouping.Enabled then Grid.RefreshGrouping end;
    VK_F5: begin Grid.Grouping.Enabled := False; Grid.MasterDetail.Enabled := not Grid.MasterDetail.Enabled; if Grid.MasterDetail.Enabled then begin Grid.RefreshMasterDetail; Grid.DetailView.ExpandMaster(Data.Fields[0].Value) end end;
    VK_F6: TfrmExportDialog.Execute(Grid);
    VK_F7: begin Grid.Controller.ClearFilters; Data.First end;
    else Exit;
  end;
  Key := 0; RecordState('keyboard action');
end;
procedure TUIFixture.Closed(Sender: TObject; var Action: TCloseAction);
begin RecordState('close'); end;
begin
  SetProcessDpiAwarenessContext(DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2);
  ReportMemoryLeaksOnShutdown := True;
  Application.Initialize; Application.MainFormOnTaskbar := True;
  Application.CreateForm(TUIFixture,Fixture);
  try
    Fixture.LogPath := ExpandFileName(ParamStr(1));
    Require(ParamCount=1,'Provide UI evidence log file');
    Fixture.Width := 1120; Fixture.Height := 700; Fixture.Position := poScreenCenter;
    Fixture.KeyPreview := True; Fixture.OnKeyDown := Fixture.KeyAction; Fixture.OnClose := Fixture.Closed;
    for StylePath in ['C:\Users\Public\Documents\Embarcadero\Studio\23.0\Styles\AquaLightSlate.vsf',
      'C:\Users\Public\Documents\Embarcadero\Studio\23.0\Styles\Carbon.vsf'] do
      if TFile.Exists(StylePath) then TStyleManager.LoadFromFile(StylePath);
    Fixture.Data := BuildNative(False,140);
    Panel := TPanel.Create(Fixture); Panel.Parent := Fixture; Panel.Align := alTop; Panel.Height := 65;
    Fixture.Instructions := TLabel.Create(Fixture); Fixture.Instructions.Parent := Panel;
    Fixture.Instructions.Align := alClient; Fixture.Instructions.WordWrap := True;
    Fixture.Instructions.Caption := 'Synthetic 140 rows. F2: native/light/dark; F3: programmatic PPI 96/120/144/192 (actual monitor DPI in title). '+
      'F4: grouping; F5: master-detail; F6: export/PDF dialog; F7: clear filters. Resize headers, scroll, check rows and edit the filter row.';
    Source := TDataSource.Create(Fixture); Source.DataSet := Fixture.Data;
    Fixture.Grid := TVittixDBGrid.Create(Fixture); Fixture.Grid.Parent := Fixture;
    Fixture.Grid.Align := alClient; Fixture.Grid.DataSource := Source;
    Fixture.Grid.DataRowLines := 3; Fixture.Grid.FilterRowVisible := True;
    Fixture.Grid.FooterVisible := True; Fixture.Grid.SelectionCheckboxes := True;
    Fixture.Grid.Options := Fixture.Grid.Options+[dgMultiSelect]; Fixture.Grid.FrozenColumns := 1;
    for I := 0 to Fixture.Grid.Columns.Count-1 do begin
      Fixture.Grid.Columns[I].Width := 170;
      Fixture.Grid.ColumnInfo.FindByFieldName(Fixture.Grid.Columns[I].FieldName).HeaderBandPath := 'Synthetic/Native values';
    end;
    Fixture.Grid.Columns[0].Width := 75; Fixture.Grid.Columns[5].Width := 280;
    Fixture.Grid.ColumnInfo.FindByFieldName('Notes').WordWrap := True;
    Fixture.Grid.ColumnInfo.FindByFieldName('Amount').AggregationType := vatSum;
    Fixture.Grid.ColumnInfo.FindByFieldName('Rate').SummaryExpression := 'SUM(Rate)';
    Fixture.Grid.Controller.AggregationNumericMode := vanExact;
    Fixture.Grid.Controller.AggregationEngine.Recalculate;
    Fixture.Grid.ColumnBandsVisible := True; Fixture.Grid.ShowHint := True;
    Fixture.Grid.Grouping.Fields.Add('Category'); Fixture.Grid.MasterDetail.KeyField := 'ID';
    Fixture.Grid.OnLoadDetails := Fixture.Details;
    Fixture.Show; Application.ProcessMessages; Fixture.RecordState('startup');
    Application.Run;
  finally Fixture.Data.Free; Fixture.Free end;
end.
