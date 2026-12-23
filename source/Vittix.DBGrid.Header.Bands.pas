unit Vittix.DBGrid.Header.Bands;

interface

uses System.SysUtils, System.Types, System.Generics.Collections;

type
  EVittixHeaderBandsError = class(Exception);
  TVittixHeaderBandColumn = record
    Path: TArray<string>;
    Bounds: TRect;
    ColumnIndex: Integer;
    Frozen: Boolean;
  end;
  TVittixHeaderBandCell = record
    Caption, Path: string;
    Level, FirstColumn, LastColumn: Integer;
    Frozen: Boolean;
    Bounds: TRect;
  end;
  TVittixHeaderBands = class
  public
    class function ParsePath(const Value: string): TArray<string>; static;
    class function NormalizePath(const Value: string): string; static;
    class function Depth(const Columns: TArray<TVittixHeaderBandColumn>): Integer; static;
    class function Build(const Columns: TArray<TVittixHeaderBandColumn>;
      LevelHeight: Integer): TArray<TVittixHeaderBandCell>; static;
  end;

implementation

class function TVittixHeaderBands.ParsePath(const Value: string): TArray<string>;
var Text, Part: string; I, Start, N, J: Integer;
begin
  Result:=nil; Text:=Trim(Value); if Text='' then Exit;
  if Length(Text)>1024 then raise EVittixHeaderBandsError.Create('Header band paths are limited to 1024 characters');
  Start:=1; N:=0;
  for I:=1 to Length(Text)+1 do
    if (I>Length(Text)) or (Text[I]='/') then
    begin
      Part:=Trim(Copy(Text,Start,I-Start));
      if (Part='') or (Length(Part)>128) then raise EVittixHeaderBandsError.Create('Header band captions require 1..128 characters');
      for J:=1 to Length(Part) do if Ord(Part[J])<32 then
        raise EVittixHeaderBandsError.Create('Header band captions cannot contain control characters');
      if N>=8 then raise EVittixHeaderBandsError.Create('Header band paths are limited to eight levels');
      SetLength(Result,N+1); Result[N]:=Part; Inc(N); Start:=I+1;
    end;
end;
class function TVittixHeaderBands.NormalizePath(const Value: string): string;
begin Result:=string.Join('/',ParsePath(Value)) end;
class function TVittixHeaderBands.Depth(const Columns: TArray<TVittixHeaderBandColumn>): Integer;
var C: TVittixHeaderBandColumn;
begin Result:=0; for C in Columns do if Length(C.Path)>Result then Result:=Length(C.Path) end;
function SamePrefix(const A,B: TArray<string>; Level: Integer): Boolean;
var I: Integer;
begin
  Result:=False; if (Length(A)<=Level) or (Length(B)<=Level) then Exit;
  for I:=0 to Level do if A[I]<>B[I] then Exit;
  Result:=True;
end;
class function TVittixHeaderBands.Build(const Columns: TArray<TVittixHeaderBandColumn>;
  LevelHeight: Integer): TArray<TVittixHeaderBandCell>;
var Cells: TList<TVittixHeaderBandCell>; Cell: TVittixHeaderBandCell;
  Level,I,First: Integer; Have: Boolean; R: TRect;
  procedure Flush;
  begin if Have and (Cell.Bounds.Right>Cell.Bounds.Left) then Cells.Add(Cell); Have:=False end;
begin
  if LevelHeight<1 then raise EVittixHeaderBandsError.Create('Header band height must be positive');
  Cells:=TList<TVittixHeaderBandCell>.Create;
  try
    for Level:=0 to Depth(Columns)-1 do
    begin
      Have:=False; First:=-1;
      for I:=0 to High(Columns) do
      begin
        if Length(Columns[I].Path)<=Level then begin Flush; Continue end;
        if Have and ((Columns[I].Frozen<>Cell.Frozen) or not SamePrefix(Columns[First].Path,Columns[I].Path,Level)) then Flush;
        if not Have then
        begin
          Cell:=Default(TVittixHeaderBandCell); Cell.Level:=Level;
          Cell.Caption:=Columns[I].Path[Level]; Cell.Path:=string.Join('/',Copy(Columns[I].Path,0,Level+1));
          Cell.FirstColumn:=Columns[I].ColumnIndex; Cell.Frozen:=Columns[I].Frozen;
          Cell.Bounds:=Rect(0,Level*LevelHeight,0,(Level+1)*LevelHeight);
          First:=I; Have:=True;
        end;
        Cell.LastColumn:=Columns[I].ColumnIndex;
        if Columns[I].Bounds.Right>Columns[I].Bounds.Left then
        begin
          R:=Rect(Columns[I].Bounds.Left,Level*LevelHeight,Columns[I].Bounds.Right,(Level+1)*LevelHeight);
          if Cell.Bounds.Right<=Cell.Bounds.Left then Cell.Bounds:=R
          else UnionRect(Cell.Bounds,Cell.Bounds,R);
        end;
      end;
      Flush;
    end;
    Result:=Cells.ToArray;
  finally Cells.Free end;
end;

end.
