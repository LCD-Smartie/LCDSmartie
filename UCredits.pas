unit UCredits;

{$MODE Delphi}

{******************************************************************************
 *
 *  LCD Smartie - LCD control software.
 *  Copyright (C) 2000-2003  BassieP
 *
 *  This program is free software; you can redistribute it and/or
 *  modify it under the terms of the GNU General Public License
 *  as published by the Free Software Foundation; either version 2
 *  of the License, or (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful, 
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program; if not, write to the Free Software
 *  Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA  02111-1307, USA.
 *
 *  $Source: /root/lcdsmartie-cvsbackup/lcdsmartie/UCredits.pas,v $
 *  $Revision: 1.12 $ $Date: 2011/06/04 16:48:30 $
 *****************************************************************************}

interface

uses Forms, ExtCtrls, Classes, StdCtrls, Graphics, Controls;

type

  { TCreditsForm }

  TCreditsForm = class(TForm)
    ThisVersion: TLabel;
    RootPanel: TPanel;
    CoreGroup: TGroupBox;
    SupportGroup: TGroupBox;
    SupportPaintBox: TPaintBox;
    OrigLabel: TLabel;
    Image1: TImage;
    Timer1: TTimer;
    HTMLLabel: TLabel;
    ForumLabel: TLabel;
    OKButton: TButton;
    procedure HTMLLabelClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure ThisVersionClick(Sender: TObject);
    procedure Timer1Timer(Sender: TObject);
    procedure ForumLabelClick(Sender: TObject);
    procedure SupportPaintBoxPaint(Sender: TObject);
  private
    SupportStarted: QWord;
  end;

procedure DoCreditsForm(Anchor: TCustomForm);

implementation

uses UInterfaceStyle, Windows, ShellApi, Types, UWindowPlacement;

{$R *.lfm}

procedure DoCreditsForm(Anchor: TCustomForm);
var
  CreditsForm: TCreditsForm;
  Target: TMonitor;
  WorkArea, Outer: TRect;
  X, Y, OuterWidth, OuterHeight: Integer;
begin
  CreditsForm := TCreditsForm.Create(nil);
  try
    // The mouse identifies the monitor where the user opened the menu,
    // including the tray menu when the main window is hidden.
    Target := Screen.MonitorFromPoint(Mouse.CursorPos, mdNearest);
    if Target = nil then Target := Screen.PrimaryMonitor;
    if Target <> nil then
    begin
      WorkArea := Target.WorkareaRect;
      OuterWidth := CreditsForm.Width;
      OuterHeight := CreditsForm.Height;
      if GetWindowRect(CreditsForm.Handle, Outer) then
      begin
        OuterWidth := Outer.Right - Outer.Left;
        OuterHeight := Outer.Bottom - Outer.Top;
      end;
      X := WorkArea.Left + (WorkArea.Right - WorkArea.Left - OuterWidth) div 2;
      Y := WorkArea.Top + (WorkArea.Bottom - WorkArea.Top - OuterHeight) div 2;
      RestoreWindowBounds(CreditsForm, Anchor, X, Y, 0, 0);
    end;
    CreditsForm.ShowModal;
  finally
    CreditsForm.Free;
  end;
end;

procedure TCreditsForm.HTMLLabelClick(Sender: TObject);
begin
  ShellExecute(0, Nil, pchar('https://lcdsmartie.sourceforge.net'), Nil, Nil,
    SW_NORMAL);
end;

procedure TCreditsForm.ForumLabelClick(Sender: TObject);
begin
  ShellExecute(0, Nil, pchar('https://www.lcdsmartie.org'), Nil, Nil,
    SW_NORMAL);
end;

procedure TCreditsForm.ThisVersionClick(Sender: TObject);
begin
  ShellExecute(0, Nil, pchar('https://github.com/LCD-Smartie/LCDSmartie'), Nil, Nil,
    SW_NORMAL);
end;

procedure TCreditsForm.FormCreate(Sender: TObject);
begin
  {$ifopt D+}
    Image1.Picture.LoadFromResourceName(HInstance, 'ABOUT LOGO BLUE');
  {$else}
    Image1.Picture.LoadFromResourceName(HInstance, 'ABOUT LOGO RED');
  {$endif}

  StyleNativeSections(Self);
  SupportStarted := GetTickCount64;
  Timer1.Enabled := True;
end;

procedure TCreditsForm.Timer1Timer(Sender: TObject);
begin
  SupportPaintBox.Invalidate;
end;

procedure TCreditsForm.SupportPaintBoxPaint(Sender: TObject);
const
  SupportNames: array[0..2] of String = (
    'Nikos Georgousis (Limbo)',
    'Jason Jacobs (X7JAY7X)',
    'James (hydrolisk1792)');
  ArrivalTime = 750;
  HoldTime = 1000;
  DepartureTime = 650;
  CycleTime = ArrivalTime + HoldTime + DepartureTime;
var
  Elapsed, Phase: QWord;
  Name: String;
  NameWidth, CenterX, X, Y: Integer;
  T, Ease: Double;
begin
  Elapsed := GetTickCount64 - SupportStarted;
  Phase := Elapsed mod CycleTime;
  Name := SupportNames[(Elapsed div CycleTime) mod Length(SupportNames)];
  with SupportPaintBox.Canvas do
  begin
    Brush.Color := SupportGroup.Color;
    FillRect(SupportPaintBox.ClientRect);
    Font.Assign(SupportPaintBox.Font);
    NameWidth := TextWidth(Name);
    CenterX := (SupportPaintBox.Width - NameWidth) div 2;
    if Phase < ArrivalTime then
    begin
      // Ease out with a small overshoot before settling at the center.
      T := Phase / ArrivalTime - 1;
      Ease := 1 + 2.2 * T * T * T + 1.2 * T * T;
      X := Round(SupportPaintBox.Width + (CenterX - SupportPaintBox.Width) * Ease);
    end
    else if Phase < ArrivalTime + HoldTime then X := CenterX
    else
    begin
      // Pull back briefly, then accelerate out to the left.
      T := (Phase - ArrivalTime - HoldTime) / DepartureTime;
      Ease := 2.2 * T * T * T - 1.2 * T * T;
      X := Round(CenterX + (-NameWidth - CenterX) * Ease);
    end;
    Y := (SupportPaintBox.Height - TextHeight(Name)) div 2;
    Brush.Style := bsClear;
    TextOut(X, Y, Name);
    Brush.Style := bsSolid;
  end;
end;

end.
