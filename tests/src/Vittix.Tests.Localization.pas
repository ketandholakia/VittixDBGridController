unit Vittix.Tests.Localization;

interface

uses
  System.SysUtils,
  Data.DB,
  Datasnap.DBClient,
  Vcl.Forms,
  DUnitX.TestFramework,
  Vittix.DBGrid;

type
  /// Swaps resource strings at run time, as translation tools do.
  [TestFixture]
  TVittixLocalizationTests = class
  private
    type
      TSwap = record
        Target: PResStringRec;
        Original: NativeUInt;
      end;
  private
    FSwaps: TArray<TSwap>;
    FData: TClientDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    procedure Translate(ATarget: PResStringRec; AText: PChar);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure PopupUsesTranslatedText;
    [Test] procedure OperatorNamesFollowTheLanguageButPrefixesDoNot;
    [Test] procedure ExportDialogReplacesItsFormCaptions;
    [Test] procedure SaveFiltersKeepTheirEnglishForm;
  end;

implementation

uses
  Winapi.Windows,
  Vittix.DBGrid.Strings,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Filter.Popup,
  Vittix.DBGrid.Export.Dialog,
  Vittix.Tests.TestData;

procedure SetIdentifier(ATarget: PResStringRec; AValue: NativeUInt);
var
  Old: DWORD;
begin
  Win32Check(VirtualProtect(ATarget, SizeOf(TResStringRec),
    PAGE_EXECUTE_READWRITE, Old));
  ATarget^.Identifier := AValue;
  VirtualProtect(ATarget, SizeOf(TResStringRec), Old, Old);
end;

// LoadResString reads an Identifier of 64K or more as a pointer to the text.
procedure TVittixLocalizationTests.Translate(ATarget: PResStringRec;
  AText: PChar);
var
  Swap: TSwap;
begin
  Swap.Target := ATarget;
  Swap.Original := ATarget^.Identifier;
  FSwaps := FSwaps + [Swap];
  SetIdentifier(ATarget, NativeUInt(AText));
end;

procedure TVittixLocalizationTests.Setup;
begin
  FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('Region', ftString, 30);
  FData.CreateDataSet;
  FData.AppendRecord(['East']);
  FData.AppendRecord([nil]);
  FGrid := CreateHeadlessGrid(FData, FForm);
  FGrid.FilterPopupStyle := vfpChecklist;
end;

procedure TVittixLocalizationTests.TearDown;
var
  I: Integer;
begin
  for I := High(FSwaps) downto 0 do
    SetIdentifier(FSwaps[I].Target, FSwaps[I].Original);
  FSwaps := nil;
  FreeAndNil(FForm);
  FreeAndNil(FData);
end;

procedure TVittixLocalizationTests.PopupUsesTranslatedText;
var
  Popup: TVittixDBGridFilterPopup;
begin
  Translate(@SVittixFilterColumn, 'Spalte filtern');
  Translate(@SVittixBlankValue, '(Leer)');
  Popup := TVittixDBGridFilterPopup.CreatePopup(FGrid,
    FGrid.ColumnInfo.FindByFieldName('Region'));
  try
    Assert.AreEqual('Spalte filtern', Popup.Caption);
    Assert.AreEqual('(Leer)', Popup.ListValueCaption(0));
    Popup.SetListValueChecked(0, False);
    Popup.CommitCurrentValue;
    Assert.AreEqual('@notin:[null]',
      FGrid.ColumnInfo.FindByFieldName('Region').FilterText,
      'stored filters do not depend on the language');
  finally
    Popup.Free;
  end;
end;

procedure TVittixLocalizationTests.OperatorNamesFollowTheLanguageButPrefixesDoNot;
var
  Index: Integer;
begin
  Index := VittixFilterOperatorIndexByPrefix('empty');
  Assert.AreEqual('Is Empty', VittixFilterOperatorDefinition(Index).DisplayName);
  Translate(@SVittixOpIsEmpty, 'Ist leer');
  Assert.AreEqual('Ist leer', VittixFilterOperatorDefinition(Index).DisplayName);
  Assert.AreEqual('empty', VittixFilterOperatorDefinition(Index).Prefix);
end;

procedure TVittixLocalizationTests.ExportDialogReplacesItsFormCaptions;
var
  Dialog: TfrmExportDialog;
begin
  Translate(@SVittixExport, 'Exportieren');
  Dialog := TfrmExportDialog.Create(nil);
  try
    Assert.AreEqual('Exportieren', Dialog.btnExport.Caption);
    Assert.AreEqual('Export Data', Dialog.Caption);
  finally
    Dialog.Free;
  end;
end;

procedure TVittixLocalizationTests.SaveFiltersKeepTheirEnglishForm;
var
  Dialog: TfrmExportDialog;
begin
  Dialog := TfrmExportDialog.Create(nil);
  try
    Dialog.rbCSV.Checked := True;
    Dialog.rbFormatClick(Dialog.rbCSV);
    Assert.AreEqual('CSV Files (*.csv)|*.csv|All Files (*.*)|*.*',
      Dialog.SaveDialog1.Filter);
  finally
    Dialog.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixLocalizationTests);

end.
