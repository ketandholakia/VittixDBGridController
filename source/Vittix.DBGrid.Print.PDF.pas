unit Vittix.DBGrid.Print.PDF;

interface

uses System.Classes, System.SysUtils, System.Types;

type
  EVittixPDFError = class(Exception);
  TVittixPDFPaper = (vppA4, vppLetter);
  TVittixPDFOrientation = (vpoPortrait, vpoLandscape);
  TVittixPDFOptions = class(TPersistent)
  private
    FPaper: TVittixPDFPaper;
    FOrientation: TVittixPDFOrientation;
    FDPI, FFontSize, FMarginMM, FMaxPages: Integer;
    FTitle, FFontName: string;
  public
    constructor Create;
    procedure Assign(Source: TPersistent); override;
  published
    property Paper: TVittixPDFPaper read FPaper write FPaper default vppA4;
    property Orientation: TVittixPDFOrientation read FOrientation write FOrientation default vpoPortrait;
    property DPI: Integer read FDPI write FDPI default 200;
    property FontSize: Integer read FFontSize write FFontSize default 10;
    property FontName: string read FFontName write FFontName;
    property MarginMM: Integer read FMarginMM write FMarginMM default 12;
    property Title: string read FTitle write FTitle;
    property MaxPages: Integer read FMaxPages write FMaxPages default 1000;
  end;
  TVittixPDFColumn = record
    Caption, BandPath: string;
    Width: Integer;
    Alignment: TAlignment;
    Numeric: Boolean;
  end;
  TVittixPDFRow = TArray<string>;
  TVittixPDFDocument = record
    Columns: TArray<TVittixPDFColumn>;
    Rows: TArray<TVittixPDFRow>;
    Footer: TVittixPDFRow;
    IncludeHeaders: Boolean;
  end;
  // Called during layout and before every page. Raising EAbort cancels output.
  TVittixPDFProgress = reference to procedure(Current, Total: Integer);
  TVittixPDFPrinter = class
  public
    // Image-based PDF 1.4: native GDI Unicode rendering, no printer driver.
    // The complete file is staged before copying to Stream. Copy I/O failures
    // can still leave a partial stream; file callers should use atomic staging.
    class procedure Write(Stream: TStream; const Document: TVittixPDFDocument;
      Options: TVittixPDFOptions; const Progress: TVittixPDFProgress = nil); static;
  end;

implementation

uses Winapi.Windows, Vcl.Graphics, Vittix.DBGrid.Strings, System.Math, System.IOUtils, System.ZLib,
  System.Generics.Collections, Vittix.DBGrid.Header.Bands;

constructor TVittixPDFOptions.Create;
begin
  inherited Create;
  FDPI := 200; FFontSize := 10; FMarginMM := 12; FMaxPages := 1000;
  FFontName := 'Segoe UI'; FTitle := 'Grid report';
end;

procedure TVittixPDFOptions.Assign(Source: TPersistent);
var S: TVittixPDFOptions;
begin
  if not (Source is TVittixPDFOptions) then begin inherited; Exit end;
  S := TVittixPDFOptions(Source);
  FPaper := S.Paper; FOrientation := S.Orientation; FDPI := S.DPI;
  FFontSize := S.FontSize; FFontName := S.FontName; FTitle := S.Title;
  FMarginMM := S.MarginMM; FMaxPages := S.MaxPages;
end;

class procedure TVittixPDFPrinter.Write(Stream: TStream;
  const Document: TVittixPDFDocument; Options: TVittixPDFOptions;
  const Progress: TVittixPDFProgress);
const PadMM = 1.2;
var
  O: TVittixPDFOptions;
  Bitmap: TBitmap;
  C: TCanvas;
  Stage: TFileStream;
  StageName, Content, Kids, HexTitle: string;
  Widths, Minimums, Heights, PageStarts: TArray<Integer>;
  Bands: TArray<TVittixHeaderBandColumn>;
  BandCells: TArray<TVittixHeaderBandCell>;
  Offsets: TList<Int64>;
  WP, HP, PageWidth, PageHeight, Margin, Pad, LineH,
    TitleH, HeaderH, BandH, BandDepth, BodyTop, BodyBottom, BodyHeight,
    I, J, X, Y, H, N, P, Count, Used, Available, SumMin, Weight,
    Extra, Remaining, FooterH, SaveDCIndex, ImageID, LengthID, TextUnits,
    ContentID, PageID: Integer;
  R: TRect;
  Row: TVittixPDFRow;
  B: TVittixHeaderBandCell;
  Z: TCompressionStream;
  RGB: TBytes;
  Pixels: PByte;
  ImageStart, ImageLength, XRef: Int64;

  procedure Put(const S: string);
  var Bytes: TBytes;
  begin
    Bytes := TEncoding.ASCII.GetBytes(S);
    if Length(Bytes)>0 then Stage.WriteBuffer(Bytes[0],Length(Bytes));
  end;
  procedure Obj(ID: Integer);
  begin
    while Offsets.Count<=ID do Offsets.Add(0);
    Offsets[ID] := Stage.Position; Put(IntToStr(ID)+' 0 obj'#10);
  end;
  procedure FinishObj;
  begin Put(#10'endobj'#10) end;
  procedure Tick(Current, Total: Integer);
  begin if Assigned(Progress) then Progress(Current,Total) end;
  function Flags(Alignment: TAlignment): Cardinal;
  begin
    Result := DT_NOPREFIX or DT_WORDBREAK or DT_EDITCONTROL or DT_EXPANDTABS;
    case Alignment of
      taRightJustify: Result := Result or DT_RIGHT;
      taCenter: Result := Result or DT_CENTER;
    end;
  end;
  procedure ValidateText(const S: string);
  var K: Integer;
  begin
    if Length(S)>65536 then raise EVittixPDFError.Create('PDF cells are limited to 65536 characters');
    for K:=1 to Length(S) do
    begin
      if (Ord(S[K])<32) and not CharInSet(S[K],[#9,#10,#13]) then
        raise EVittixPDFError.Create('PDF text contains an unsupported control character');
      if (Ord(S[K]) >= $D800) and (Ord(S[K]) <= $DBFF) then
        if (K=Length(S)) or (Ord(S[K+1])<$DC00) or (Ord(S[K+1])>$DFFF) then
          raise EVittixPDFError.Create('PDF text contains an incomplete surrogate pair');
      if (Ord(S[K]) >= $DC00) and (Ord(S[K]) <= $DFFF) then
        if (K=1) or (Ord(S[K-1])<$D800) or (Ord(S[K-1])>$DBFF) then
          raise EVittixPDFError.Create('PDF text contains an incomplete surrogate pair');
    end;
  end;
  function Measure(const S: string; Width: Integer; Alignment: TAlignment): Integer;
  var Bounds: TRect;
  begin
    ValidateText(S);
    Bounds := Rect(0,0,Width,0);
    if S='' then Exit(LineH);
    if DrawText(C.Handle,PChar(S),Length(S),Bounds,Flags(Alignment) or DT_CALCRECT)=0 then
      raise EVittixPDFError.Create('Cannot measure PDF text');
    if Bounds.Right>Width then
      raise EVittixPDFError.Create('PDF text cannot fit its column; use landscape or a smaller font');
    Result := Max(LineH, Bounds.Bottom);
  end;
  function RowHeight(const Values: TVittixPDFRow): Integer;
  var K: Integer;
  begin
    if Length(Values)<>N then raise EVittixPDFError.Create('PDF row has an invalid column count');
    Result := LineH+2*Pad;
    for K:=0 to N-1 do
      Result := Max(Result,Measure(Values[K],Widths[K]-2*Pad,Document.Columns[K].Alignment)+2*Pad);
  end;
  procedure Cell(const Text: string; Bounds: TRect; Alignment: TAlignment; Shaded: Boolean);
  var TextBounds: TRect;
  begin
    C.Brush.Color := clWhite;
    if Shaded then C.Brush.Color := $00EEEEEE;
    C.Pen.Color := $00B0B0B0;
    C.Rectangle(Bounds);
    TextBounds := Bounds; InflateRect(TextBounds,-Pad,-Pad);
    SaveDCIndex := SaveDC(C.Handle);
    try
      IntersectClipRect(C.Handle,TextBounds.Left,TextBounds.Top,TextBounds.Right,TextBounds.Bottom);
      SetBkMode(C.Handle,TRANSPARENT);
      DrawText(C.Handle,PChar(Text),Length(Text),TextBounds,Flags(Alignment));
    finally RestoreDC(C.Handle,SaveDCIndex) end;
  end;
  procedure PaintRow(const Values: TVittixPDFRow; Top, Height: Integer; Shaded: Boolean);
  var K, Left: Integer;
  begin
    Left:=Margin;
    for K:=0 to N-1 do
    begin
      Cell(Values[K],Rect(Left,Top,Left+Widths[K],Top+Height),Document.Columns[K].Alignment,Shaded);
      Inc(Left,Widths[K]);
    end;
  end;
begin
  if (Stream=nil) or (Options=nil) then raise EVittixPDFError.Create('PDF stream and options are required');
  O:=TVittixPDFOptions.Create; Bitmap:=nil; Stage:=nil; Offsets:=nil; StageName:='';
  try
    O.Assign(Options);
    if (O.DPI<96) or (O.DPI>300) or (O.FontSize<6) or (O.FontSize>24) or
       (O.MarginMM<5) or (O.MarginMM>50) or (O.MaxPages<1) or (O.MaxPages>10000) or
       (Length(O.Title)>1024) or (Trim(O.FontName)='') then
      raise EVittixPDFError.Create('Invalid PDF DPI, font, margin, title or page limit');
    if (Ord(O.Paper)>Ord(High(TVittixPDFPaper))) or
       (Ord(O.Orientation)>Ord(High(TVittixPDFOrientation))) then
      raise EVittixPDFError.Create('Invalid PDF paper or orientation');
    N:=Length(Document.Columns);
    if (N<1) or (N>256) or (Length(Document.Rows)>100000) then
      raise EVittixPDFError.Create('PDF requires 1..256 columns and at most 100000 rows');
    ValidateText(O.Title);
    // US Letter uses exact 612 x 792 points, rather than rounded millimetres.
    WP:=595; HP:=842;
    if O.Paper=vppLetter then begin WP:=612; HP:=792 end;
    if O.Orientation=vpoLandscape then begin I:=WP; WP:=HP; HP:=I end;
    PageWidth:=Round(WP*O.DPI/72); PageHeight:=Round(HP*O.DPI/72);
    Margin:=Round(O.MarginMM*O.DPI/25.4); Pad:=Max(2,Round(PadMM*O.DPI/25.4));
    Bitmap:=TBitmap.Create; Bitmap.PixelFormat:=pf24bit;
    Bitmap.SetSize(PageWidth,PageHeight); C:=Bitmap.Canvas;
    C.Font.Name:=O.FontName; C.Font.Height:=-Round(O.FontSize*O.DPI/72);
    LineH:=C.TextHeight('Wg'); C.Font.Color:=clBlack;
    Available:=PageWidth-2*Margin;
    SetLength(Widths,N); SetLength(Minimums,N); SetLength(Bands,N);
    Weight:=0; SumMin:=0;
    for I:=0 to N-1 do
    begin
      ValidateText(Document.Columns[I].Caption);
      Minimums[I]:=2*Pad+Max(LineH,C.TextWidth('W'));
      if (Document.Columns[I].Width<1) or (Document.Columns[I].Width>100000) then
        raise EVittixPDFError.Create('Invalid PDF column width');
      Inc(Weight,Document.Columns[I].Width);
      Bands[I].Path:=TVittixHeaderBands.ParsePath(Document.Columns[I].BandPath);
      Bands[I].ColumnIndex:=I;
    end;
    // Reserve numeric widths before distributing remaining width by grid width.
    TextUnits:=0;
    for J:=0 to High(Document.Rows) do
    begin
      if Length(Document.Rows[J])<>N then raise EVittixPDFError.Create('Invalid PDF row shape');
      for I:=0 to N-1 do
      begin
        ValidateText(Document.Rows[J][I]);
        Inc(TextUnits,Length(Document.Rows[J][I]));
        if TextUnits>16*1024*1024 then raise EVittixPDFError.Create('PDF snapshot text limit exceeded');
        if Document.Columns[I].Numeric then
        begin
          if (Pos(#10,Document.Rows[J][I])>0) or (Pos(#13,Document.Rows[J][I])>0) or (Pos(#9,Document.Rows[J][I])>0) then
            raise EVittixPDFError.Create('PDF numeric values must occupy one line');
          Minimums[I]:=Max(Minimums[I],C.TextWidth(Document.Rows[J][I])+2*Pad);
        end;
      end;
      if J mod 100=0 then Tick(J,Length(Document.Rows));
    end;
    if Length(Document.Footer)>0 then
    begin
      if Length(Document.Footer)<>N then raise EVittixPDFError.Create('Invalid PDF footer shape');
      for I:=0 to N-1 do
      begin
        ValidateText(Document.Footer[I]);
        // Every footer must fit; labels may wrap and numbers remain unbroken.
        if Document.Columns[I].Numeric then
        begin
          if (Pos(#10,Document.Footer[I])>0) or (Pos(#13,Document.Footer[I])>0) or (Pos(#9,Document.Footer[I])>0) then
            raise EVittixPDFError.Create('PDF numeric footers must occupy one line');
          Minimums[I]:=Max(Minimums[I],C.TextWidth(Document.Footer[I])+2*Pad);
        end;
      end;
    end;
    for I:=0 to N-1 do Inc(SumMin,Minimums[I]);
    if SumMin>Available then raise EVittixPDFError.Create('PDF columns cannot fit; use landscape, fewer columns or a smaller font');
    Extra:=Available-SumMin; Remaining:=Available; X:=Margin;
    for I:=0 to N-1 do
    begin
      Widths[I]:=Minimums[I]+Trunc(Int64(Extra)*Document.Columns[I].Width/Weight);
      if I=N-1 then Widths[I]:=Remaining;
      Dec(Remaining,Widths[I]); Bands[I].Bounds:=Rect(X,0,X+Widths[I],1); Inc(X,Widths[I]);
    end;
    TitleH:=0;
    if O.Title<>'' then TitleH:=Measure(O.Title,Available,taLeftJustify)+2*Pad;
    HeaderH:=0; BandH:=LineH+2*Pad; BandDepth:=0;
    if Document.IncludeHeaders then
    begin
      HeaderH:=LineH+2*Pad;
      for I:=0 to N-1 do HeaderH:=Max(HeaderH,Measure(Document.Columns[I].Caption,Widths[I]-2*Pad,taLeftJustify)+2*Pad);
      BandDepth:=TVittixHeaderBands.Depth(Bands);
      BandCells:=TVittixHeaderBands.Build(Bands,BandH);
      for B in BandCells do BandH:=Max(BandH,Measure(B.Caption,B.Bounds.Width-2*Pad,taCenter)+2*Pad);
      BandCells:=TVittixHeaderBands.Build(Bands,BandH);
    end;
    BodyTop:=Margin+TitleH+BandDepth*BandH+HeaderH;
    BodyBottom:=PageHeight-Margin-LineH-2*Pad;
    BodyHeight:=BodyBottom-BodyTop;
    if BodyHeight<LineH+2*Pad then raise EVittixPDFError.Create('PDF headers leave no room for rows');
    FooterH:=0;
    if Length(Document.Footer)>0 then FooterH:=RowHeight(Document.Footer);
    if FooterH>BodyHeight then raise EVittixPDFError.Create('PDF footer is taller than a page');
    Count:=Length(Document.Rows); SetLength(Heights,Count); SetLength(PageStarts,1); PageStarts[0]:=0; Used:=0;
    for J:=0 to Count-1 do
    begin
      Heights[J]:=RowHeight(Document.Rows[J]);
      if Heights[J]>BodyHeight then raise EVittixPDFError.CreateFmt('PDF row %d is taller than a page; reduce its text or font size',[J+1]);
      if Used+Heights[J]>BodyHeight then
      begin
        SetLength(PageStarts,Length(PageStarts)+1); PageStarts[High(PageStarts)]:=J; Used:=0;
      end;
      Inc(Used,Heights[J]);
      if Length(PageStarts)>O.MaxPages then raise EVittixPDFError.Create('PDF page limit exceeded');
      if J mod 100=0 then Tick(J,Count);
    end;
    if Used+FooterH>BodyHeight then
    begin SetLength(PageStarts,Length(PageStarts)+1); PageStarts[High(PageStarts)]:=Count end;
    if Length(PageStarts)>O.MaxPages then raise EVittixPDFError.Create('PDF page limit exceeded');
    Tick(0,Length(PageStarts));
    StageName:=TPath.GetTempFileName; Stage:=TFileStream.Create(StageName,fmCreate);
    Offsets:=TList<Int64>.Create; Offsets.Add(0);
    Put('%PDF-1.4'#10'% Vittix native grid print'#10);
    Obj(1); Put('<< /Type /Catalog /Pages 2 0 R >>'); FinishObj;
    Kids:='';
    for P:=0 to High(PageStarts) do Kids:=Kids+IntToStr(7+P*4)+' 0 R ';
    Obj(2); Put('<< /Type /Pages /Count '+IntToStr(Length(PageStarts))+' /Kids ['+Kids+'] >>'); FinishObj;
    HexTitle:='FEFF';
    for I:=1 to Length(O.Title) do HexTitle:=HexTitle+IntToHex(Ord(O.Title[I]),4);
    Obj(3); Put('<< /Title <'+HexTitle+'> /Producer (Vittix DBGrid raster PDF printer) >>'); FinishObj;
    for P:=0 to High(PageStarts) do
    begin
      Tick(P,Length(PageStarts));
      C.Brush.Color:=clWhite; C.FillRect(Rect(0,0,PageWidth,PageHeight));
      C.Font.Style:=[];
      if O.Title<>'' then
      begin
        R:=Rect(Margin,Margin,PageWidth-Margin,Margin+TitleH);
        SetBkMode(C.Handle,TRANSPARENT);
        DrawText(C.Handle,PChar(O.Title),Length(O.Title),R,Flags(taLeftJustify));
      end;
      if Document.IncludeHeaders then
      begin
        for B in BandCells do
        begin R:=B.Bounds; OffsetRect(R,0,Margin+TitleH); Cell(B.Caption,R,taCenter,True) end;
        SetLength(Row,N); for I:=0 to N-1 do Row[I]:=Document.Columns[I].Caption;
        PaintRow(Row,BodyTop-HeaderH,HeaderH,True);
      end;
      Y:=BodyTop; J:=PageStarts[P];
      H:=Count; if P<High(PageStarts) then H:=PageStarts[P+1];
      while J<H do begin PaintRow(Document.Rows[J],Y,Heights[J],False); Inc(Y,Heights[J]); Inc(J) end;
      if (P=High(PageStarts)) and (FooterH>0) then PaintRow(Document.Footer,Y,FooterH,True);
      Content:=Format(SVittixPageOf,[P+1,Integer(Length(PageStarts))]);
      R:=Rect(Margin,BodyBottom+Pad,PageWidth-Margin,PageHeight-Margin);
      SetBkMode(C.Handle,TRANSPARENT);
      DrawText(C.Handle,PChar(Content),Length(Content),R,DT_RIGHT or DT_SINGLELINE or DT_NOPREFIX);
      ImageID:=4+P*4; LengthID:=ImageID+1; ContentID:=ImageID+2; PageID:=ImageID+3;
      Obj(ImageID);
      Put('<< /Type /XObject /Subtype /Image /Width '+IntToStr(PageWidth)+' /Height '+IntToStr(PageHeight)+
        ' /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /FlateDecode /Length '+IntToStr(LengthID)+' 0 R >>'#10'stream'#10);
      ImageStart:=Stage.Position;
      Z:=TCompressionStream.Create(clDefault,Stage);
      try
        SetLength(RGB,PageWidth*3);
        for Y:=0 to PageHeight-1 do
        begin
          Pixels:=Bitmap.ScanLine[Y];
          for X:=0 to PageWidth-1 do
          begin RGB[X*3]:=Pixels[X*3+2]; RGB[X*3+1]:=Pixels[X*3+1]; RGB[X*3+2]:=Pixels[X*3] end;
          Z.WriteBuffer(RGB[0],Length(RGB));
        end;
      finally Z.Free end;
      ImageLength:=Stage.Position-ImageStart;
      Put(#10'endstream'); FinishObj;
      Obj(LengthID); Put(IntToStr(ImageLength)); FinishObj;
      Content:='q '+IntToStr(WP)+' 0 0 '+IntToStr(HP)+' 0 0 cm /Im0 Do Q'#10;
      Obj(ContentID); Put('<< /Length '+IntToStr(Length(Content))+' >>'#10'stream'#10+Content+'endstream'); FinishObj;
      Obj(PageID); Put('<< /Type /Page /Parent 2 0 R /MediaBox [0 0 '+IntToStr(WP)+' '+IntToStr(HP)+
        '] /Resources << /XObject << /Im0 '+IntToStr(ImageID)+' 0 R >> >> /Contents '+IntToStr(ContentID)+' 0 R >>'); FinishObj;
    end;
    XRef:=Stage.Position; Put('xref'#10'0 '+IntToStr(Offsets.Count)+#10'0000000000 65535 f '#10);
    for I:=1 to Offsets.Count-1 do
    begin
      if Offsets[I]>9999999999 then raise EVittixPDFError.Create('PDF exceeds classic cross-reference limits');
      Put(Format('%.10d 00000 n '#10,[Offsets[I]]));
    end;
    Put('trailer'#10'<< /Size '+IntToStr(Offsets.Count)+' /Root 1 0 R /Info 3 0 R >>'#10+
      'startxref'#10+IntToStr(XRef)+#10'%%EOF'#10);
    Tick(Length(PageStarts),Length(PageStarts));
    Stage.Position:=0; Stream.CopyFrom(Stage,Stage.Size);
  finally
    Offsets.Free; Stage.Free; Bitmap.Free; O.Free;
    if (StageName<>'') and TFile.Exists(StageName) then TFile.Delete(StageName);
  end;
end;

end.
