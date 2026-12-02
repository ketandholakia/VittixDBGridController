program LegacyConsumerProbe;
{$APPTYPE CONSOLE}
uses System.SysUtils, System.Classes, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Dialogs, Vcl.Menus, Data.DB, Datasnap.DBClient, FireDAC.Comp.Client,
  Vittix.DBGrid, VittixDBGridForm in 'VittixDBGridForm.pas';
var TextStream, BinaryStream, Saved: TMemoryStream; Form: TfrmVittixDemo;
begin
  try
    Application.Initialize;
    RegisterClasses([TButton,TCheckBox,TComboBox,TEdit,TGroupBox,TLabel,TPanel,
      TMenuItem,TPopupMenu,TOpenDialog,TSaveDialog,TTimer,TClientDataSet,
      TDataSource,TCurrencyField,TDateTimeField,TFloatField,TIntegerField,
      TMemoField,TStringField,TFDConnection,TFDQuery,TVittixDBGrid]);
    TextStream := TMemoryStream.Create; BinaryStream := TMemoryStream.Create;
    Saved := TMemoryStream.Create; Form := TfrmVittixDemo.CreateNew(nil);
    try
      // CreateNew avoids demo FormCreate: no database, UI or persisted-state access.
      TextStream.LoadFromFile(ParamStr(1)); ObjectTextToBinary(TextStream,BinaryStream);
      BinaryStream.Position := 0; BinaryStream.ReadComponent(Form);
      if (Form.VittixGrid = nil) or (Form.ClientDataSet1 = nil) then
        raise Exception.Create('Missing original components');
      if Form.VittixGrid.DataSource <> Form.DataSource1 then
        raise Exception.Create('Original data-source reference was not streamed');
      Saved.WriteComponent(Form); Saved.Position := 0;
      TextStream.Clear; ObjectBinaryToText(Saved,TextStream); TextStream.SaveToFile(ParamStr(2)); // exercises writing legacy-loaded current components
      Writeln('PASS actual v2.2.0 consumer compiled; original DFM loaded and rewritten; components=',Form.ComponentCount);
    finally Form.Free; Saved.Free; BinaryStream.Free; TextStream.Free end;
  except on E:Exception do begin Writeln(E.ClassName,': ',E.Message); Halt(1) end end;
end.
