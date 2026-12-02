unit Vittix.Tests.CellConditions.Compatibility;

interface

uses System.Classes, System.SysUtils, System.Types, Data.DB, Datasnap.DBClient,
  Vcl.Forms, Vcl.Graphics, DUnitX.TestFramework,
  Vittix.DBGrid, Vittix.DBGrid.Controller, Vittix.DBGrid.ColumnInfo;

type
  // Only APIs available before batch 11: the same probe compiles at that checkpoint.
  [TestFixture]
  TVittixConditionCompatibilityTests = class
  public
    [TestCase('Cross field', '0')]
    [TestCase('Null predicate', '1')]
    [TestCase('ISO date range', '2')]
    [TestCase('Fraction below Int64 maximum', '3')]
    [TestCase('Legacy text', '4')]
    procedure PaintedCell(CaseIndex: Integer);
    [Test] procedure LegacyConditionsSurviveDfm;
  end;

implementation

uses Vittix.Tests.TestData;

procedure TVittixConditionCompatibilityTests.PaintedCell(CaseIndex: Integer);
var Data: TClientDataSet; Grid: TVittixDBGrid; Form: TForm; Json: string;
begin
  Data := TClientDataSet.Create(nil); Form := nil;
  try
    case CaseIndex of
      1: Data.FieldDefs.Add('Value', ftString, 40);
      2: Data.FieldDefs.Add('Value', ftDateTime);
      4: Data.FieldDefs.Add('Value', ftString, 40);
    else Data.FieldDefs.Add('Value', ftLargeint) end;
    Data.FieldDefs.Add('Other', ftLargeint); Data.CreateDataSet;
    Data.Append; Data.FieldByName('Other').AsLargeInt := 30;
    case CaseIndex of
      0: Data.Fields[0].AsLargeInt := 5;
      2: Data.Fields[0].AsDateTime := EncodeDate(2026, 12, 2);
      3: Data.Fields[0].AsLargeInt := High(Int64);
      4: Data.Fields[0].AsString := '  Alpha  ';
    end;
    Data.Post;
    case CaseIndex of
      0: Json := '"fieldName":"Other","operatorKind":5,"value":"20","valueMode":1';
      1: Json := '"operatorKind":11,"value":"unused","valueMode":1';
      2: Json := '"operatorKind":9,"value":"2026-12-01","value2":"2026-12-03","valueMode":1';
      3: Json := '"operatorKind":5,"value":"9223372036854775806.9999999999999999999999999999","valueMode":1';
      4: Json := '"operatorKind":0,"value":"alpha"';
    end;
    Grid := CreateHeadlessGrid(Data, Form); Grid.AlternatingRowColors := False;
    CellConditionsFromJson(Grid.ColumnInfo[0].CellConditions, '[{' + Json + ',"backgroundColor":255}]');
    Grid.Canvas.Brush.Color := clWhite;
    Grid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 24), 0, Grid.Columns[0], []);
    Assert.AreEqual<TColor>(clRed, Grid.Canvas.Brush.Color);
  finally Form.Free; Data.Free end;
end;

procedure TVittixConditionCompatibilityTests.LegacyConditionsSurviveDfm;
var Grid, Copy: TVittixDBGrid; Binary: TMemoryStream;
begin
  Grid := TVittixDBGrid.Create(nil); Copy := TVittixDBGrid.Create(nil);
  Binary := TMemoryStream.Create;
  try
    Grid.Columns.Add.FieldName := 'Value'; Grid.ColumnInfo.Add.FieldName := 'Value';
    Grid.ColumnInfo[0].CellConditions.Add.Value := 'legacy';
    Binary.WriteComponent(Grid); Binary.Position := 0; Binary.ReadComponent(Copy);
    Assert.AreEqual(1, Copy.ColumnInfo.Count);
    Assert.AreEqual(1, Copy.ColumnInfo[0].CellConditions.Count);
    Assert.AreEqual('legacy', Copy.ColumnInfo[0].CellConditions[0].Value);
  finally Binary.Free; Copy.Free; Grid.Free end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixConditionCompatibilityTests);
end.
