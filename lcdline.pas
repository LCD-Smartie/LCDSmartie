unit lcdline;

{$MODE Delphi}

interface

uses
  Windows, SysUtils, Variants, Classes, Graphics, Controls, Forms,
  Dialogs, ExtCtrls, UConfig, ULCDPreview;

const
  MaxWidth = 100;
  DefaultWidth = 20;

type

  { TLCDLineFrame }

  TLCDLineFrame = class(TFrame)
    LCDPanel: TPanel;
    PaintBox: TPaintBox;
    procedure PaintBoxClick(Sender: TObject);
    procedure PaintBoxPaint(Sender: TObject);
  private
    { Private declarations }
    fForegroundColor : TColor;
    fBackgroundColor : TColor;
    fCaption : string;
    fLineWidth : integer;
    FDisplayScale: Integer;
    FRenderer: TLCDDotRenderer;
    FGlyphs: TGlyphBank;
    FDisplayText: String;
    FOnLineClicked   : TNotifyEvent;

    procedure ScreenWrite(S : string);
    procedure SetLineWidth(NewWidth : integer);
    procedure SetDisplayScale(Value: Integer);
    procedure SetBackgroundColor(Color : TColor);
    procedure SetForegroundColor(Color : TColor);
  public
    { Public declarations }
    Property OnLineClicked : TNotifyEvent Read FOnLineClicked write FOnLineClicked ;
    property Caption : string read fCaption write ScreenWrite;
    property LineWidth : integer read fLineWidth write SetLineWidth;
    property DisplayScale: Integer read FDisplayScale write SetDisplayScale;
    property Renderer: TLCDDotRenderer read FRenderer write FRenderer;
    procedure SetGlyphs(const Glyphs: TGlyphBank);
    property LineColor : TColor read fBackgroundColor write SetBackgroundColor;
    property FontColor : TColor read fForegroundColor write SetForegroundColor;
    constructor Create(AOwner: TComponent); override;
  end;

implementation

{$R *.lfm}

uses
  DEFFONT, Math, Types;

procedure TLCDLineFrame.SetBackgroundColor(Color: TColor);
begin
  if fBackgroundColor = Color then Exit;
  fBackgroundColor := Color;
  LCDPanel.Color := Color;
  PaintBox.Invalidate;
end;

procedure TLCDLineFrame.SetForegroundColor(Color: TColor);
begin
  if fForegroundColor = Color then Exit;
  fForegroundColor := Color;
  PaintBox.Invalidate;
end;

procedure TLCDLineFrame.SetLineWidth(NewWidth: Integer);
begin
  NewWidth := EnsureRange(NewWidth, 1, MaxWidth);
  if fLineWidth <> NewWidth then
  begin
    fLineWidth := NewWidth;
    PaintBox.Invalidate;
  end;
  Width := NewWidth * 8 * FDisplayScale;
end;

procedure TLCDLineFrame.SetDisplayScale(Value: Integer);
begin
  if Value <> 2 then Value := 1;
  if FDisplayScale = Value then Exit;
  FDisplayScale := Value;
  Width := fLineWidth * 8 * FDisplayScale;
  PaintBox.Invalidate;
end;

constructor TLCDLineFrame.Create(AOwner: TComponent);
begin
  inherited;
  fForegroundColor := clBlack;
  fBackgroundColor := clWhite;
  fLineWidth := DefaultWidth;
  FDisplayScale := 1;
  fCaption := '';
end;

procedure TLCDLineFrame.SetGlyphs(const Glyphs: TGlyphBank);
var Index, Slot: Integer; Repaint: Boolean;
begin
  if CompareMem(@FGlyphs, @Glyphs, SizeOf(FGlyphs)) then Exit;
  Repaint := False;
  for Index := 1 to Min(Length(FDisplayText), fLineWidth) do
  begin
    Slot := LCDGlyphSlot(Ord(FDisplayText[Index]));
    if (Slot > 0) and not CompareMem(@FGlyphs[Slot], @Glyphs[Slot], SizeOf(TCustomArray)) then
    begin
      Repaint := True;
      Break;
    end;
  end;
  FGlyphs := Glyphs;
  if Repaint then PaintBox.Invalidate;
end;

procedure TLCDLineFrame.PaintBoxPaint(Sender: TObject);
var CellWidth, Pitch, DotSize, XStart, YStart, Columns: Integer;
begin
  PaintBox.Canvas.Brush.Color := fBackgroundColor;
  PaintBox.Canvas.FillRect(PaintBox.ClientRect);
  if not Assigned(FRenderer) then Exit;
  CellWidth := 8 * FDisplayScale;
  Columns := Min(fLineWidth, PaintBox.Width div CellWidth);
  if Columns <= 0 then Exit;
  // At 2x the wider cells accommodate the preview's 3-pixel pitch and 2-pixel dots.
  // The actual number of LCD columns and the surrounding skin stay the same.
  if FDisplayScale = 2 then
  begin
    Pitch := 3;
    DotSize := 2;
  end
  else
  begin
    Pitch := 1;
    DotSize := 1;
  end;
  XStart := (CellWidth - ((CharWidth - 1) * Pitch + DotSize)) div 2;
  YStart := Max(0, (PaintBox.Height - ((CharHeight - 1) * Pitch + DotSize)) div 2);
  FRenderer.Configure(FGlyphs, fForegroundColor, fBackgroundColor,
    Pitch, Pitch, DotSize, DotSize, True);
  FRenderer.DrawRow(PaintBox.Canvas, FDisplayText, Columns, XStart, YStart, CellWidth);
end;

procedure TLCDLineFrame.PaintBoxClick(Sender: TObject);
begin
  if Assigned(FOnLineClicked) then FOnLineClicked(Self);
end;

procedure TLCDLineFrame.ScreenWrite(S: String);
begin
  if fCaption = S then Exit;
  fCaption := S;
  FDisplayText := StringReplace(S, '&&', '&', [rfReplaceAll]);
  PaintBox.Invalidate;
end;

end.
