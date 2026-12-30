unit ULCDPreview;

{$MODE Delphi}

interface

uses Classes, Controls, Graphics, UConfig;

type
  // Cached native-pixel glyphs, shared by the main LCD and the setup previews.
  TLCDDotRenderer = class(TComponent)
  private
    FGlyphs: TGlyphBank;
    FTiles: array[32..255] of TBitmap;
    FForeground, FBackground, FInactive: TColor;
    FPitchX, FPitchY, FDotWidth, FDotHeight: Integer;
    FShowInactive: Boolean;
    procedure ClearTiles;
    function GlyphTile(Code: Byte): TBitmap;
  public
    destructor Destroy; override;
    procedure Configure(const Glyphs: TGlyphBank; Foreground, Background: TColor;
      PitchX, PitchY, DotWidth, DotHeight: Integer; ShowInactive: Boolean);
    procedure DrawRow(Target: TCanvas; const Text: String; Columns, XStart, YStart, CellWidth: Integer);
  end;

  TLCDPreview = class(TCustomControl)
  private
    FColumns, FRows: Integer;
    FGlyphs: TGlyphBank;
    FVisibleText: TScreenText;
    FForeground, FBackground: TColor;
    FScrollStart: QWord;
    FRenderer: TLCDDotRenderer;
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
    procedure UpdateFrame(const Lines: TScreenText; const ScreenData: UConfig.TScreen;
      const Glyphs: TGlyphBank; Columns, Rows, ScrollPeriod: Integer;
      Foreground, Background: TColor; Animate, ResetScroll: Boolean);
  end;

function LCDGlyphSlot(Code: Byte): Integer;

implementation

uses SysUtils, Math, Types, Windows, DEFFONT;

function LCDGlyphCode(Code: Byte): Byte;
begin
  // Both renderers use exactly the same legacy character aliases.
  case Code of
    176: Code := 0;
    158: Code := 1;
    131..136: Dec(Code);
  end;
  if Code < 32 then Code := 128 + (Code mod 8);
  Result := Code;
end;

function LCDGlyphSlot(Code: Byte): Integer;
begin
  Code := LCDGlyphCode(Code);
  if (Code >= 128) and (Code <= 135) then Result := Code - 127
  else Result := 0;
end;

procedure TLCDDotRenderer.ClearTiles;
var Code: Integer;
begin
  for Code := Low(FTiles) to High(FTiles) do FreeAndNil(FTiles[Code]);
end;

destructor TLCDDotRenderer.Destroy;
begin
  ClearTiles;
  inherited Destroy;
end;

procedure TLCDDotRenderer.Configure(const Glyphs: TGlyphBank; Foreground, Background: TColor;
  PitchX, PitchY, DotWidth, DotHeight: Integer; ShowInactive: Boolean);
var Fore, Back: LongWord; Slot: Integer;
  function Mix(Background, Foreground: Byte): Byte;
  begin
    Result := (Integer(Background) * 9 + Foreground) div 10;
  end;
begin
  if (FForeground <> Foreground) or (FBackground <> Background) or
    (FPitchX <> PitchX) or (FPitchY <> PitchY) or (FDotWidth <> DotWidth) or
    (FDotHeight <> DotHeight) or (FShowInactive <> ShowInactive) then
    ClearTiles
  else
    for Slot := 1 to 8 do
      if not CompareMem(@FGlyphs[Slot], @Glyphs[Slot], SizeOf(TCustomArray)) then
        FreeAndNil(FTiles[127 + Slot]);
  FGlyphs := Glyphs;
  FForeground := Foreground;
  FBackground := Background;
  FPitchX := PitchX;
  FPitchY := PitchY;
  FDotWidth := DotWidth;
  FDotHeight := DotHeight;
  FShowInactive := ShowInactive;
  Fore := ColorToRGB(Foreground);
  Back := ColorToRGB(Background);
  FInactive := RGBToColor(Mix(GetRValue(Back), GetRValue(Fore)),
    Mix(GetGValue(Back), GetGValue(Fore)), Mix(GetBValue(Back), GetBValue(Fore)));
end;

function TLCDDotRenderer.GlyphTile(Code: Byte): Graphics.TBitmap;
var X, Y, Slot: Integer; Bits: Byte; Tile: Graphics.TBitmap;
begin
  Code := LCDGlyphCode(Code);
  if Assigned(FTiles[Code]) then Exit(FTiles[Code]);
  Tile := Graphics.TBitmap.Create;
  try
    Tile.SetSize((CharWidth - 1) * FPitchX + FDotWidth,
      (CharHeight - 1) * FPitchY + FDotHeight);
    Tile.Canvas.Brush.Color := FBackground;
    Tile.Canvas.FillRect(Types.Rect(0, 0, Tile.Width, Tile.Height));
    if (Code >= 128) and (Code <= 135) then Slot := Code - 127 else Slot := 0;
    for Y := 0 to CharHeight - 1 do
    begin
      if Slot > 0 then Bits := FGlyphs[Slot][Y]
      else Bits := DefaultFont[Code, Y];
      for X := 0 to CharWidth - 1 do
      begin
        if (Bits and (1 shl (CharWidth - 1 - X))) <> 0 then Tile.Canvas.Brush.Color := FForeground
        else if FShowInactive then Tile.Canvas.Brush.Color := FInactive
        else Continue;
        Tile.Canvas.FillRect(Types.Rect(X * FPitchX, Y * FPitchY,
          X * FPitchX + FDotWidth, Y * FPitchY + FDotHeight));
      end;
    end;
    FTiles[Code] := Tile;
    Result := Tile;
  except
    Tile.Free;
    raise;
  end;
end;

procedure TLCDDotRenderer.DrawRow(Target: TCanvas; const Text: String;
  Columns, XStart, YStart, CellWidth: Integer);
var Column: Integer; Code: Byte;
begin
  for Column := 1 to Columns do
  begin
    if Column <= Length(Text) then Code := Ord(Text[Column]) else Code := 32;
    Target.Draw(XStart + (Column - 1) * CellWidth, YStart, GlyphTile(Code));
  end;
end;

constructor TLCDPreview.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  DoubleBuffered := True;
  Color := clBtnFace;
  FForeground := clBlack;
  FBackground := $0001FFA8;
  FScrollStart := GetTickCount64;
  FRenderer := TLCDDotRenderer.Create(Self);
end;

procedure TLCDPreview.UpdateFrame(const Lines: TScreenText; const ScreenData: UConfig.TScreen;
  const Glyphs: TGlyphBank; Columns, Rows, ScrollPeriod: Integer;
  Foreground, Background: TColor; Animate, ResetScroll: Boolean);
var
  Row, Offset: Integer;
  Text: String;
  Changed: Boolean;
  Tick: QWord;
begin
  Columns := EnsureRange(Columns, 1, MaxCols);
  Rows := EnsureRange(Rows, 1, MaxLines);
  Tick := GetTickCount64;
  if ResetScroll or not Animate then FScrollStart := Tick;
  ScrollPeriod := Max(1, ScrollPeriod);

  Changed := ResetScroll or (FColumns <> Columns) or (FRows <> Rows)
    or (FForeground <> Foreground) or (FBackground <> Background)
    or not CompareMem(@FGlyphs, @Glyphs, SizeOf(FGlyphs));
  FColumns := Columns;
  FRows := Rows;
  FForeground := Foreground;
  FBackground := Background;
  FGlyphs := Glyphs;

  for Row := 1 to Rows do
  begin
    Text := Lines[Row];
    if Animate and not ScreenData.line[Row].noscroll and
      not ScreenData.line[Row].contNextLine and (Length(Text) > Columns) then
    begin
      Offset := ((Tick - FScrollStart) div QWord(ScrollPeriod)) mod QWord(Length(Text));
      Text := Copy(Text, Offset + 1, Columns) + Copy(Text, 1, Offset);
    end;
    Text := Copy(Text + StringOfChar(' ', Columns), 1, Columns);
    if Text <> FVisibleText[Row] then
    begin
      FVisibleText[Row] := Text;
      Changed := True;
    end;
  end;
  if Changed then Invalidate;
end;

procedure TLCDPreview.Paint;
const
  CellWidth = CharWidth + 3;
  CellHeight = CharHeight + 2;
var
  DotSize, NativeWidth, NativeHeight, FitWidth, FitHeight: Integer;
  Scale: Double;
  Bitmap: Graphics.TBitmap;

  procedure DrawLCD(Target: TCanvas; TargetWidth, TargetHeight, Dots: Integer);
  var
    DotInset, XStart, YStart, LCDWidth, LCDHeight: Integer;
    Row: Integer;
  begin
    Target.Brush.Color := Color;
    Target.FillRect(Types.Rect(0, 0, TargetWidth, TargetHeight));
    LCDWidth := (FColumns * CellWidth - 3) * Dots;
    LCDHeight := (FRows * CellHeight - 2) * Dots;
    XStart := (TargetWidth - LCDWidth) div 2;
    YStart := (TargetHeight - LCDHeight) div 2;
    Target.Brush.Color := $00474747;
    Target.Pen.Color := $00474747;
    Target.RoundRect(XStart - 9, YStart - 8, XStart + LCDWidth + 9,
      YStart + LCDHeight + 8, 8, 8);
    Target.Brush.Color := FBackground;
    Target.FillRect(Types.Rect(XStart - 5, YStart - 4,
      XStart + LCDWidth + 5, YStart + LCDHeight + 4));
    DotInset := Ord(Dots >= 3);
    FRenderer.Configure(FGlyphs, FForeground, FBackground, Dots, Dots,
      Dots - DotInset, Dots - DotInset, Dots >= 2);
    for Row := 1 to FRows do
      FRenderer.DrawRow(Target, FVisibleText[Row], FColumns, XStart,
        YStart + (Row - 1) * CellHeight * Dots, CellWidth * Dots);
  end;

begin
  Canvas.Brush.Color := Color;
  Canvas.FillRect(ClientRect);
  if (FColumns <= 0) or (FRows <= 0) or (Width <= 0) or (Height <= 0) then Exit;
  DotSize := Min((Width - 24) div (FColumns * CellWidth - 3),
    (Height - 22) div (FRows * CellHeight - 2));
  if DotSize >= 1 then
    DrawLCD(Canvas, Width, Height, Min(DotSize, 8))
  else
  begin
    // Fit large displays into a smaller viewport using a native-pixel bitmap.
    // Select 1x or greater to inspect the full pixels using the scrollbars.
    NativeWidth := FColumns * CellWidth - 3 + 24;
    NativeHeight := FRows * CellHeight - 2 + 22;
    Scale := Math.Min(Width / NativeWidth, Height / NativeHeight);
    FitWidth := Max(1, Round(NativeWidth * Scale));
    FitHeight := Max(1, Round(NativeHeight * Scale));
    Bitmap := Graphics.TBitmap.Create;
    try
      Bitmap.SetSize(NativeWidth, NativeHeight);
      DrawLCD(Bitmap.Canvas, NativeWidth, NativeHeight, 1);
      Canvas.StretchDraw(Types.Rect((Width - FitWidth) div 2, (Height - FitHeight) div 2,
        (Width + FitWidth) div 2, (Height + FitHeight) div 2), Bitmap);
    finally
      Bitmap.Free;
    end;
  end;
end;

end.
