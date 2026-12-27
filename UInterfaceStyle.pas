unit UInterfaceStyle;

{$mode Delphi}

interface

uses Controls, Graphics, ExtCtrls;

const
  UiAccentText = TColor($00964C14);
  UiSelectedLine = TColor($00F7E7D6);
  UiInfoSurface = TColor($00F8F2EA);
  UiSectionSurface = TColor($00F7F5F2);
  UiSeparator = TColor($00D6CEC5);
  UiSuccessText = TColor($00006020);
  UiSuccessSurface = TColor($00E7F4E8);
  UiTriggeredSurface = TColor($00D4EED9);
  UiWarningText = TColor($0000759A);
  UiWarningSurface = TColor($00E1F1FF);
  UiErrorText = TColor($0025259B);
  UiErrorSurface = TColor($00ECE7FC);
  UiNeutralSurface = TColor($00F1F1F1);
  UiLedActive = TColor($004FA027);
  UiLedWaiting = TColor($00D7732D);
  UiLedError = TColor($003737CD);
  UiLedIdle = TColor($00969696);

procedure StyleNativeSections(Container: TWinControl);
procedure StyleStatusLed(Led: TShape; StatusColor: TColor);

implementation

uses SysUtils, StdCtrls, TypInfo;

procedure ApplyInterfaceFont(Control: TControl);
var FontProperty: PPropInfo; Value: TObject; ControlFont: TFont;
begin
  // Native controls do not all publish Font. Inspect the real control class
  // instead of casting unrelated controls to a descendant access class.
  FontProperty := GetPropInfo(Control.ClassInfo, 'Font');
  if not Assigned(FontProperty) then Exit;
  if not Assigned(FontProperty^.GetProc) then Exit;
  if FontProperty^.PropType^.Kind <> tkClass then Exit;
  Value := GetObjectProp(Control, FontProperty);
  if not (Value is TFont) then Exit;
  ControlFont := TFont(Value);
  if (ControlFont.Pitch <> fpFixed) and (SameText(ControlFont.Name, 'Tahoma') or
    SameText(ControlFont.Name, 'MS Sans Serif')) then
    ControlFont.Name := 'Segoe UI';
end;

procedure PreserveChildFont(Control: TControl);
var ParentFontProperty: PPropInfo;
begin
  ParentFontProperty := GetPropInfo(Control.ClassInfo, 'ParentFont');
  if not Assigned(ParentFontProperty) then Exit;
  if not Assigned(ParentFontProperty^.GetProc) or not Assigned(ParentFontProperty^.SetProc) then Exit;
  if not (ParentFontProperty^.PropType^.Kind in [tkBool, tkEnumeration]) then Exit;
  if GetOrdProp(Control, ParentFontProperty) <> 0 then
    SetOrdProp(Control, ParentFontProperty, 0);
end;

procedure StyleNativeSections(Container: TWinControl);
var I: Integer; Child: TControl; Group: TGroupBox;
begin
  ApplyInterfaceFont(Container);
  // Keep the control classes, font sizes, custom fonts and all event handlers.
  // Group headings use a stronger weight while their content keeps its font.
  if Container is TGroupBox then
  begin
    Group := TGroupBox(Container);
    if not (fsBold in Group.Font.Style) then
    begin
      for I := 0 to Group.ControlCount - 1 do
        PreserveChildFont(Group.Controls[I]);
      Group.Font.Style := Group.Font.Style + [fsBold];
    end;
  end;
  for I := 0 to Container.ControlCount - 1 do
  begin
    Child := Container.Controls[I];
    if not (Child is TWinControl) then ApplyInterfaceFont(Child);
    if Child is TLabel then
      if (fsBold in TLabel(Child).Font.Style) and
        ((TLabel(Child).Font.Color = clBlack) or (TLabel(Child).Font.Color = clWindowText) or
         (TLabel(Child).Font.Color = clDefault)) then
        TLabel(Child).Font.Color := UiAccentText;
    if Child is TWinControl then StyleNativeSections(TWinControl(Child));
  end;
end;

procedure StyleStatusLed(Led: TShape; StatusColor: TColor);
begin
  Led.Brush.Color := StatusColor;
  Led.Pen.Color := StatusColor;
end;

end.
