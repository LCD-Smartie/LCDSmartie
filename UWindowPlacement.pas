unit UWindowPlacement;

{$MODE Delphi}

interface

uses Forms;

const
  UnsetWindowPosition = Low(Integer);

procedure RestoreWindowBounds(Window, Anchor: TCustomForm; X, Y, W, H: Integer);
procedure CaptureWindowPosition(Window: TCustomForm; var X, Y: Integer);
procedure CaptureWindowBounds(Window: TCustomForm; var X, Y, W, H: Integer);

implementation

uses Types, Math, Windows;

function UsablePosition(X, Y: Integer): Boolean;
begin
  // Windows places an iconic window at (-32000,-32000).
  Result := not ((X = -32000) and (Y = -32000)) and
    (X > Low(Integer) div 2) and (Y > Low(Integer) div 2) and
    (X < High(Integer) div 2) and (Y < High(Integer) div 2);
end;

procedure RestoreWindowBounds(Window, Anchor: TCustomForm; X, Y, W, H: Integer);
const
  Gap = 10;
var
  Target: TMonitor;
  WorkArea, AnchorBounds, Outer, Client: TRect;
  BorderWidth, BorderHeight, OuterWidth, OuterHeight: Integer;
  UseSavedPosition: Boolean;
begin
  Window.Position := poDesigned;
  Window.WindowState := wsNormal;

  if W <= 0 then W := Window.Width;
  if H <= 0 then H := Window.Height;
  W := Max(W, Window.Constraints.MinWidth);
  H := Max(H, Window.Constraints.MinHeight);

  Target := nil;
  if UsablePosition(X, Y) then
    Target := Forms.Screen.MonitorFromPoint(Types.Point(X, Y), mdNull);
  UseSavedPosition := Assigned(Target);
  if not UseSavedPosition then
  begin
    if Assigned(Anchor) then
      Target := Anchor.Monitor
    else
      Target := Forms.Screen.PrimaryMonitor;
  end;
  if not Assigned(Target) then Exit;

  WorkArea := Target.WorkareaRect;
  BorderWidth := 0;
  BorderHeight := 0;
  if Windows.GetWindowRect(Window.Handle, Outer) and
    Windows.GetClientRect(Window.Handle, Client) then
  begin
    BorderWidth := Max(0, (Outer.Right - Outer.Left) - (Client.Right - Client.Left));
    BorderHeight := Max(0, (Outer.Bottom - Outer.Top) - (Client.Bottom - Client.Top));
  end;
  W := Min(W, Max(1, WorkArea.Right - WorkArea.Left - BorderWidth));
  H := Min(H, Max(1, WorkArea.Bottom - WorkArea.Top - BorderHeight));
  OuterWidth := W + BorderWidth;
  OuterHeight := H + BorderHeight;
  if not UseSavedPosition then
  begin
    if Assigned(Anchor) then
    begin
      AnchorBounds := Anchor.BoundsRect;
      if AnchorBounds.Right + Gap + OuterWidth <= WorkArea.Right then
        X := AnchorBounds.Right + Gap
      else if AnchorBounds.Left - Gap - OuterWidth >= WorkArea.Left then
        X := AnchorBounds.Left - Gap - OuterWidth
      else
        X := AnchorBounds.Left + (Anchor.Width - OuterWidth) div 2;
      Y := AnchorBounds.Top + (Anchor.Height - OuterHeight) div 2;
    end
    else
    begin
      X := WorkArea.Left + (WorkArea.Right - WorkArea.Left - OuterWidth) div 2;
      Y := WorkArea.Top + (WorkArea.Bottom - WorkArea.Top - OuterHeight) div 2;
    end;
  end;

  X := EnsureRange(X, WorkArea.Left, Max(WorkArea.Left, WorkArea.Right - OuterWidth));
  Y := EnsureRange(Y, WorkArea.Top, Max(WorkArea.Top, WorkArea.Bottom - OuterHeight));
  Window.SetBounds(X, Y, W, H);
end;

procedure CaptureWindowPosition(Window: TCustomForm; var X, Y: Integer);
var
  W, H: Integer;
begin
  W := Window.Width;
  H := Window.Height;
  CaptureWindowBounds(Window, X, Y, W, H);
end;

procedure CaptureWindowBounds(Window: TCustomForm; var X, Y, W, H: Integer);
var
  Bounds: TRect;
begin
  if Window.WindowState = wsNormal then
    Bounds := Window.BoundsRect
  else
    Bounds := Types.Rect(Window.RestoredLeft, Window.RestoredTop,
      Window.RestoredLeft + Window.RestoredWidth, Window.RestoredTop + Window.RestoredHeight);

  if not UsablePosition(Bounds.Left, Bounds.Top) or
    (Bounds.Right <= Bounds.Left) or (Bounds.Bottom <= Bounds.Top) then
    Exit;
  X := Bounds.Left;
  Y := Bounds.Top;
  W := Bounds.Right - Bounds.Left;
  H := Bounds.Bottom - Bounds.Top;
end;

end.
