unit Vittix.DBGrid.ColumnStyle;

/// Per-column look chosen at run time (fonts, colors, alignment) and the code
/// that puts it on the live TColumn and takes it off again. Only values the
/// user changed are held, so columns keep following the design otherwise.

interface

uses
  System.Classes,
  System.SysUtils,
  System.JSON,
  System.Generics.Collections,
  Vcl.Graphics,
  Vcl.DBGrids,
  Data.DB;

type
  TVittixColumnStyleValue = (vcsFont, vcsColor, vcsAlignment, vcsTitleFont,
    vcsTitleColor, vcsTitleAlignment);
  TVittixColumnStyleValues = set of TVittixColumnStyleValue;

  /// <summary>Font with its size in points, so it does not depend on the
  /// display scaling it was chosen at.</summary>
  TVittixFontSpec = record
    Name: string;
    Size: Integer;
    Style: TFontStyles;
    Color: TColor;
    class function FromFont(AFont: TFont; APPI: Integer): TVittixFontSpec; static;
    procedure AssignTo(AFont: TFont; APPI: Integer);
    class operator Equal(const A, B: TVittixFontSpec): Boolean;
    class operator NotEqual(const A, B: TVittixFontSpec): Boolean;
  end;

  /// <summary>Values are only meaningful when listed in Assigned.</summary>
  TVittixColumnStyle = record
    Assigned: TVittixColumnStyleValues;
    Font: TVittixFontSpec;
    Color: TColor;
    Alignment: TAlignment;
    TitleFont: TVittixFontSpec;
    TitleColor: TColor;
    TitleAlignment: TAlignment;
    class function Empty: TVittixColumnStyle; static;
    /// <summary>Missing or unusable values are left unassigned.</summary>
    class function FromJson(AObject: TJSONObject): TVittixColumnStyle; static;
    /// <summary>The caller owns the result.</summary>
    function ToJson: TJSONObject;
    /// <summary>The same as JSON text; an empty style is an empty string and
    /// text that is not a JSON object is an empty style.</summary>
    class function FromText(const AText: string): TVittixColumnStyle; static;
    function ToText: string;
    class operator Equal(const A, B: TVittixColumnStyle): Boolean;
    class operator NotEqual(const A, B: TVittixColumnStyle): Boolean;
  end;

  /// <summary>What a column looks like without run-time overrides. Every
  /// Style value is assigned.</summary>
  TVittixColumnDefaults = record
    Caption: string;
    DisplayFormat: string;
    Style: TVittixColumnStyle;
  end;

  /// <summary>Applies overrides to live columns and remembers the values they
  /// replace, by field name, so that dropping an override restores them.</summary>
  TVittixColumnOverrides = class
  private
    type
      TKind = (okFont, okColor, okAlignment, okTitleFont, okTitleColor,
        okTitleAlignment, okCaption, okFormat);
      TKinds = set of TKind;
      TOriginal = class
        Saved: TKinds;
        Assigned: TColumnValues;
        Values: TVittixColumnDefaults;
      end;
  private
    FOriginals: TObjectDictionary<string, TOriginal>;
    class function Live(AColumn: TColumn; APPI: Integer): TVittixColumnDefaults; static;
    class procedure Clear(AColumn: TColumn; AValues: TColumnValues); static;
    class procedure SetFormat(AField: TField; const AFormat: string); static;
    procedure Restore(AColumn: TColumn; AOriginal: TOriginal; AKinds: TKinds;
      APPI: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    /// <summary>True while an override is in effect for the field.</summary>
    function Applied(const AFieldName: string): Boolean;
    /// <summary>An empty caption or format means no override.</summary>
    procedure Apply(AColumn: TColumn; const ACaption, AFormat: string;
      const AStyle: TVittixColumnStyle; APPI: Integer);
    function Defaults(AColumn: TColumn; APPI: Integer): TVittixColumnDefaults;
    class function TryGetFormat(AField: TField; out AFormat: string): Boolean; static;
  end;

implementation

uses
  Winapi.Windows,
  System.Math,
  Vcl.Controls;

type
  TColumnAccess = class(TColumn);

const
  ALIGNMENT_NAMES: array[TAlignment] of string = ('left', 'right', 'center');
  // Column value behind each kind; the display format belongs to the field.
  COLUMN_VALUES: array[TVittixColumnOverrides.TKind] of TColumnValues = (
    [cvFont], [cvColor], [cvAlignment], [cvTitleFont], [cvTitleColor],
    [cvTitleAlignment], [cvTitleCaption], []);

{ TVittixFontSpec }

class function TVittixFontSpec.FromFont(AFont: TFont; APPI: Integer): TVittixFontSpec;
begin
  Result.Name := AFont.Name;
  Result.Size := Abs(MulDiv(AFont.Height, 72, Max(1, APPI)));
  Result.Style := AFont.Style;
  Result.Color := AFont.Color;
end;

procedure TVittixFontSpec.AssignTo(AFont: TFont; APPI: Integer);
var
  Temp: TFont;
begin
  // One change notification instead of one for each property.
  Temp := TFont.Create;
  try
    Temp.Assign(AFont);
    if Name <> '' then Temp.Name := Name;
    if Size > 0 then Temp.Height := -MulDiv(Size, Max(1, APPI), 72);
    Temp.Style := Style;
    Temp.Color := Color;
    AFont.Assign(Temp);
  finally
    Temp.Free;
  end;
end;

class operator TVittixFontSpec.Equal(const A, B: TVittixFontSpec): Boolean;
begin
  Result := SameText(A.Name, B.Name) and (A.Size = B.Size) and
    (A.Style = B.Style) and (A.Color = B.Color);
end;

class operator TVittixFontSpec.NotEqual(const A, B: TVittixFontSpec): Boolean;
begin
  Result := not (A = B);
end;

{ TVittixColumnStyle }

class function TVittixColumnStyle.Empty: TVittixColumnStyle;
begin
  Result := System.Default(TVittixColumnStyle);
end;

class operator TVittixColumnStyle.Equal(const A, B: TVittixColumnStyle): Boolean;
begin
  Result := (A.Assigned = B.Assigned) and
    (not (vcsFont in A.Assigned) or (A.Font = B.Font)) and
    (not (vcsColor in A.Assigned) or (A.Color = B.Color)) and
    (not (vcsAlignment in A.Assigned) or (A.Alignment = B.Alignment)) and
    (not (vcsTitleFont in A.Assigned) or (A.TitleFont = B.TitleFont)) and
    (not (vcsTitleColor in A.Assigned) or (A.TitleColor = B.TitleColor)) and
    (not (vcsTitleAlignment in A.Assigned) or (A.TitleAlignment = B.TitleAlignment));
end;

class operator TVittixColumnStyle.NotEqual(const A, B: TVittixColumnStyle): Boolean;
begin
  Result := not (A = B);
end;

function TVittixColumnStyle.ToJson: TJSONObject;

  function FontObject(const ASpec: TVittixFontSpec): TJSONObject;
  begin
    Result := TJSONObject.Create;
    Result.AddPair('name', ASpec.Name);
    Result.AddPair('size', TJSONNumber.Create(ASpec.Size));
    Result.AddPair('color', TJSONNumber.Create(Integer(ASpec.Color)));
    if fsBold in ASpec.Style then Result.AddPair('bold', TJSONBool.Create(True));
    if fsItalic in ASpec.Style then Result.AddPair('italic', TJSONBool.Create(True));
    if fsUnderline in ASpec.Style then Result.AddPair('underline', TJSONBool.Create(True));
    if fsStrikeOut in ASpec.Style then Result.AddPair('strikeOut', TJSONBool.Create(True));
  end;

begin
  Result := TJSONObject.Create;
  if vcsFont in Assigned then Result.AddPair('font', FontObject(Font));
  if vcsColor in Assigned then
    Result.AddPair('color', TJSONNumber.Create(Integer(Color)));
  if vcsAlignment in Assigned then
    Result.AddPair('alignment', ALIGNMENT_NAMES[Alignment]);
  if vcsTitleFont in Assigned then Result.AddPair('titleFont', FontObject(TitleFont));
  if vcsTitleColor in Assigned then
    Result.AddPair('titleColor', TJSONNumber.Create(Integer(TitleColor)));
  if vcsTitleAlignment in Assigned then
    Result.AddPair('titleAlignment', ALIGNMENT_NAMES[TitleAlignment]);
end;

class function TVittixColumnStyle.FromText(const AText: string): TVittixColumnStyle;
var
  Value: TJSONValue;
begin
  Result := Empty;
  if AText = '' then Exit;
  Value := TJSONObject.ParseJSONValue(AText);
  try
    if Value is TJSONObject then Result := FromJson(TJSONObject(Value));
  finally
    Value.Free;
  end;
end;

function TVittixColumnStyle.ToText: string;
var
  Value: TJSONObject;
begin
  if Assigned = [] then Exit('');
  Value := ToJson;
  try
    Result := Value.ToJSON;
  finally
    Value.Free;
  end;
end;

class function TVittixColumnStyle.FromJson(AObject: TJSONObject): TVittixColumnStyle;

  function ReadInteger(AParent: TJSONObject; const AName: string;
    out AValue: Integer): Boolean;
  var
    Item: TJSONValue;
  begin
    Item := AParent.GetValue(AName);
    Result := (Item is TJSONNumber) and TryStrToInt(Item.Value, AValue);
  end;

  function ReadFont(const AName: string; out ASpec: TVittixFontSpec): Boolean;
  var
    Item: TJSONValue;
    Source: TJSONObject;
    Number: Integer;

    procedure Flag(const AFlag: string; AStyle: TFontStyle);
    begin
      if Source.GetValue(AFlag) is TJSONTrue then Include(ASpec.Style, AStyle)
      else if (Source.GetValue(AFlag) is TJSONBool) and
        TJSONBool(Source.GetValue(AFlag)).AsBoolean then Include(ASpec.Style, AStyle);
    end;

  begin
    ASpec := System.Default(TVittixFontSpec);
    Item := AObject.GetValue(AName);
    if not (Item is TJSONObject) then Exit(False);
    Source := TJSONObject(Item);
    if Source.GetValue('name') is TJSONString then
      ASpec.Name := Source.GetValue('name').Value;
    Result := (ASpec.Name <> '') and ReadInteger(Source, 'size', Number) and
      InRange(Number, 1, 200);
    if not Result then Exit;
    ASpec.Size := Number;
    ASpec.Color := clWindowText;
    if ReadInteger(Source, 'color', Number) then ASpec.Color := TColor(Number);
    Flag('bold', fsBold);
    Flag('italic', fsItalic);
    Flag('underline', fsUnderline);
    Flag('strikeOut', fsStrikeOut);
  end;

  function ReadAlignment(const AName: string; out AValue: TAlignment): Boolean;
  var
    Candidate: TAlignment;
  begin
    AValue := taLeftJustify;
    if AObject.GetValue(AName) is TJSONString then
      for Candidate := Low(TAlignment) to High(TAlignment) do
        if SameText(AObject.GetValue(AName).Value, ALIGNMENT_NAMES[Candidate]) then
        begin
          AValue := Candidate;
          Exit(True);
        end;
    Result := False;
  end;

var
  Number: Integer;
begin
  Result := Empty;
  if AObject = nil then Exit;
  if ReadFont('font', Result.Font) then Include(Result.Assigned, vcsFont);
  if ReadInteger(AObject, 'color', Number) then
  begin
    Result.Color := TColor(Number);
    Include(Result.Assigned, vcsColor);
  end;
  if ReadAlignment('alignment', Result.Alignment) then
    Include(Result.Assigned, vcsAlignment);
  if ReadFont('titleFont', Result.TitleFont) then
    Include(Result.Assigned, vcsTitleFont);
  if ReadInteger(AObject, 'titleColor', Number) then
  begin
    Result.TitleColor := TColor(Number);
    Include(Result.Assigned, vcsTitleColor);
  end;
  if ReadAlignment('titleAlignment', Result.TitleAlignment) then
    Include(Result.Assigned, vcsTitleAlignment);
end;

{ TVittixColumnOverrides }

constructor TVittixColumnOverrides.Create;
begin
  inherited Create;
  FOriginals := TObjectDictionary<string, TOriginal>.Create([doOwnsValues]);
end;

destructor TVittixColumnOverrides.Destroy;
begin
  FOriginals.Free;
  inherited;
end;

function TVittixColumnOverrides.Applied(const AFieldName: string): Boolean;
begin
  Result := FOriginals.ContainsKey(AnsiUpperCase(AFieldName));
end;

class function TVittixColumnOverrides.TryGetFormat(AField: TField;
  out AFormat: string): Boolean;
begin
  AFormat := '';
  Result := True;
  if AField is TNumericField then
    AFormat := TNumericField(AField).DisplayFormat
  else if AField is TDateTimeField then
    AFormat := TDateTimeField(AField).DisplayFormat
  else if AField is TSQLTimeStampField then
    AFormat := TSQLTimeStampField(AField).DisplayFormat
  else
    Result := False;
end;

class procedure TVittixColumnOverrides.SetFormat(AField: TField;
  const AFormat: string);
begin
  if AField is TNumericField then
    TNumericField(AField).DisplayFormat := AFormat
  else if AField is TDateTimeField then
    TDateTimeField(AField).DisplayFormat := AFormat
  else if AField is TSQLTimeStampField then
    TSQLTimeStampField(AField).DisplayFormat := AFormat;
end;

class function TVittixColumnOverrides.Live(AColumn: TColumn;
  APPI: Integer): TVittixColumnDefaults;
begin
  Result.Caption := AColumn.Title.Caption;
  TryGetFormat(AColumn.Field, Result.DisplayFormat);
  Result.Style.Assigned := [Low(TVittixColumnStyleValue)..High(TVittixColumnStyleValue)];
  Result.Style.Font := TVittixFontSpec.FromFont(AColumn.Font, APPI);
  Result.Style.Color := AColumn.Color;
  Result.Style.Alignment := AColumn.Alignment;
  Result.Style.TitleFont := TVittixFontSpec.FromFont(AColumn.Title.Font, APPI);
  Result.Style.TitleColor := AColumn.Title.Color;
  Result.Style.TitleAlignment := AColumn.Title.Alignment;
end;

function TVittixColumnOverrides.Defaults(AColumn: TColumn;
  APPI: Integer): TVittixColumnDefaults;
var
  Original: TOriginal;

  // The replaced value was the column's own rather than an inherited one.
  function Own(AKind: TKind): Boolean;
  begin
    Result := COLUMN_VALUES[AKind] * Original.Assigned <> [];
  end;

begin
  Result := Live(AColumn, APPI);
  if not FOriginals.TryGetValue(AnsiUpperCase(AColumn.FieldName), Original) then Exit;
  if okFont in Original.Saved then
    if Own(okFont) then Result.Style.Font := Original.Values.Style.Font
    else Result.Style.Font := TVittixFontSpec.FromFont(AColumn.DefaultFont, APPI);
  if okColor in Original.Saved then
    if Own(okColor) then Result.Style.Color := Original.Values.Style.Color
    else Result.Style.Color := AColumn.DefaultColor;
  if okAlignment in Original.Saved then
    Result.Style.Alignment := Original.Values.Style.Alignment;
  if okTitleFont in Original.Saved then
    if Own(okTitleFont) then Result.Style.TitleFont := Original.Values.Style.TitleFont
    else Result.Style.TitleFont := TVittixFontSpec.FromFont(AColumn.Title.DefaultFont, APPI);
  if okTitleColor in Original.Saved then
    if Own(okTitleColor) then Result.Style.TitleColor := Original.Values.Style.TitleColor
    else Result.Style.TitleColor := AColumn.Title.DefaultColor;
  if okTitleAlignment in Original.Saved then
    Result.Style.TitleAlignment := Original.Values.Style.TitleAlignment;
  if okCaption in Original.Saved then Result.Caption := Original.Values.Caption;
  if okFormat in Original.Saved then
    Result.DisplayFormat := Original.Values.DisplayFormat;
end;

// The VCL can only drop all of a column's own values at once, so the ones to
// keep are read first and written back.
class procedure TVittixColumnOverrides.Clear(AColumn: TColumn;
  AValues: TColumnValues);
var
  Keep: TColumnValues;
  Stored, Visible, ReadOnly: Boolean;
  Font, TitleFont: TFont;
  PickList: TStringList;
  Color, TitleColor: TColor;
  Alignment, TitleAlignment: TAlignment;
  Caption: string;
  Width: Integer;
  ButtonStyle: TColumnButtonStyle;
  ImeMode: TImeMode;
  ImeName: TImeName;
  BiDiMode: TBiDiMode;
begin
  if AValues * AColumn.AssignedValues = [] then Exit;
  Keep := AColumn.AssignedValues - AValues;
  Font := nil;
  TitleFont := nil;
  PickList := nil;
  Stored := TColumnAccess(AColumn).IsStored;
  Visible := AColumn.Visible;
  try
    Font := TFont.Create;
    TitleFont := TFont.Create;
    PickList := TStringList.Create;
    // A column made from the dataset would write to its field instead.
    TColumnAccess(AColumn).IsStored := True;
    AColumn.Visible := True; // a hidden column reports no width
    Font.Assign(AColumn.Font);
    TitleFont.Assign(AColumn.Title.Font);
    PickList.Assign(AColumn.PickList);
    Color := AColumn.Color;
    TitleColor := AColumn.Title.Color;
    Alignment := AColumn.Alignment;
    TitleAlignment := AColumn.Title.Alignment;
    Caption := AColumn.Title.Caption;
    Width := AColumn.Width;
    ReadOnly := AColumn.ReadOnly;
    ButtonStyle := AColumn.ButtonStyle;
    ImeMode := AColumn.ImeMode;
    ImeName := AColumn.ImeName;
    BiDiMode := AColumn.BiDiMode;

    if AValues <= ColumnTitleValues then
      AColumn.Title.RestoreDefaults
    else
      AColumn.RestoreDefaults;

    if cvTitleCaption in Keep then AColumn.Title.Caption := Caption;
    if cvTitleColor in Keep then AColumn.Title.Color := TitleColor;
    if cvTitleAlignment in Keep then AColumn.Title.Alignment := TitleAlignment;
    if cvTitleFont in Keep then AColumn.Title.Font := TitleFont;
    if AValues <= ColumnTitleValues then Exit;
    if cvFont in Keep then AColumn.Font := Font;
    if cvColor in Keep then AColumn.Color := Color;
    if cvAlignment in Keep then AColumn.Alignment := Alignment;
    if cvWidth in Keep then AColumn.Width := Width;
    if cvReadOnly in Keep then AColumn.ReadOnly := ReadOnly;
    if cvImeMode in Keep then AColumn.ImeMode := ImeMode;
    if cvImeName in Keep then AColumn.ImeName := ImeName;
    if cvBiDiMode in Keep then AColumn.BiDiMode := BiDiMode;
    AColumn.ButtonStyle := ButtonStyle;
    if PickList.Count > 0 then AColumn.PickList := PickList;
  finally
    AColumn.Visible := Visible;
    TColumnAccess(AColumn).IsStored := Stored;
    PickList.Free;
    TitleFont.Free;
    Font.Free;
  end;
end;

procedure TVittixColumnOverrides.Restore(AColumn: TColumn; AOriginal: TOriginal;
  AKinds: TKinds; APPI: Integer);
var
  Kind: TKind;
  Unset: TColumnValues;
  Values: TVittixColumnDefaults;
begin
  Unset := [];
  Values := AOriginal.Values;
  for Kind in AKinds do
  begin
    // A column made from the dataset passes these two on to its field.
    if not TColumnAccess(AColumn).IsStored and (Kind in [okAlignment, okCaption]) then
    begin
      if Kind = okAlignment then AColumn.Alignment := Values.Style.Alignment
      else AColumn.Title.Caption := Values.Caption;
      Continue;
    end;
    if (Kind <> okFormat) and (COLUMN_VALUES[Kind] * AOriginal.Assigned = []) then
    begin
      Unset := Unset + COLUMN_VALUES[Kind];
      Continue;
    end;
    case Kind of
      okFont: Values.Style.Font.AssignTo(AColumn.Font, APPI);
      okColor: AColumn.Color := Values.Style.Color;
      okAlignment: AColumn.Alignment := Values.Style.Alignment;
      okTitleFont: Values.Style.TitleFont.AssignTo(AColumn.Title.Font, APPI);
      okTitleColor: AColumn.Title.Color := Values.Style.TitleColor;
      okTitleAlignment: AColumn.Title.Alignment := Values.Style.TitleAlignment;
      okCaption: AColumn.Title.Caption := Values.Caption;
      okFormat: SetFormat(AColumn.Field, Values.DisplayFormat);
    end;
  end;
  Clear(AColumn, Unset);
  AOriginal.Saved := AOriginal.Saved - AKinds;
end;

procedure TVittixColumnOverrides.Apply(AColumn: TColumn; const ACaption,
  AFormat: string; const AStyle: TVittixColumnStyle; APPI: Integer);
var
  Key, Format: string;
  Original: TOriginal;
  Wanted, Added: TKinds;
  Now: TVittixColumnDefaults;
  Kind: TKind;
begin
  if (AColumn = nil) or (AColumn.FieldName = '') then Exit;
  Wanted := [];
  if vcsFont in AStyle.Assigned then Include(Wanted, okFont);
  if vcsColor in AStyle.Assigned then Include(Wanted, okColor);
  if vcsAlignment in AStyle.Assigned then Include(Wanted, okAlignment);
  if vcsTitleFont in AStyle.Assigned then Include(Wanted, okTitleFont);
  if vcsTitleColor in AStyle.Assigned then Include(Wanted, okTitleColor);
  if vcsTitleAlignment in AStyle.Assigned then Include(Wanted, okTitleAlignment);
  if ACaption <> '' then Include(Wanted, okCaption);
  if (AFormat <> '') and TryGetFormat(AColumn.Field, Format) then
    Include(Wanted, okFormat);

  Key := AnsiUpperCase(AColumn.FieldName);
  if not FOriginals.TryGetValue(Key, Original) then
  begin
    if Wanted = [] then Exit;
    Original := TOriginal.Create;
    FOriginals.Add(Key, Original);
  end;

  if AColumn.Collection <> nil then AColumn.Collection.BeginUpdate;
  try
    Restore(AColumn, Original, Original.Saved - Wanted, APPI);

    Now := Live(AColumn, APPI);
    Added := Wanted - Original.Saved;
    for Kind in Added do
    begin
      Original.Assigned := Original.Assigned - COLUMN_VALUES[Kind] +
        COLUMN_VALUES[Kind] * AColumn.AssignedValues;
      case Kind of
        okFont: Original.Values.Style.Font := Now.Style.Font;
        okColor: Original.Values.Style.Color := Now.Style.Color;
        okAlignment: Original.Values.Style.Alignment := Now.Style.Alignment;
        okTitleFont: Original.Values.Style.TitleFont := Now.Style.TitleFont;
        okTitleColor: Original.Values.Style.TitleColor := Now.Style.TitleColor;
        okTitleAlignment:
          Original.Values.Style.TitleAlignment := Now.Style.TitleAlignment;
        okCaption: Original.Values.Caption := Now.Caption;
        okFormat: Original.Values.DisplayFormat := Now.DisplayFormat;
      end;
    end;
    Original.Saved := Wanted;

    if (okFont in Wanted) and ((Now.Style.Font <> AStyle.Font) or
      not (cvFont in AColumn.AssignedValues)) then
      AStyle.Font.AssignTo(AColumn.Font, APPI);
    if okColor in Wanted then AColumn.Color := AStyle.Color;
    if okAlignment in Wanted then AColumn.Alignment := AStyle.Alignment;
    if (okTitleFont in Wanted) and ((Now.Style.TitleFont <> AStyle.TitleFont) or
      not (cvTitleFont in AColumn.AssignedValues)) then
      AStyle.TitleFont.AssignTo(AColumn.Title.Font, APPI);
    if okTitleColor in Wanted then AColumn.Title.Color := AStyle.TitleColor;
    if okTitleAlignment in Wanted then
      AColumn.Title.Alignment := AStyle.TitleAlignment;
    if (okCaption in Wanted) and (Now.Caption <> ACaption) then
      AColumn.Title.Caption := ACaption;
    if (okFormat in Wanted) and (Now.DisplayFormat <> AFormat) then
      SetFormat(AColumn.Field, AFormat);
  finally
    if AColumn.Collection <> nil then AColumn.Collection.EndUpdate;
  end;
  if Original.Saved = [] then FOriginals.Remove(Key);
end;

end.
