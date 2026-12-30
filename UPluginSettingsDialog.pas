unit UPluginSettingsDialog;

{$mode Delphi}

interface

uses Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, Dialogs,
  UPluginSettings;

type
  TApplyPluginSettings = function(const Name: String; const Values: TPluginSettingValues;
    out ErrorText: String): Boolean of object;

  TPluginSettingsDialog = class(TForm)
  private
    FPluginName: String;
    FDefinitions: TPluginSettingDefinitions;
    FControls: array of TWinControl;
    FMessage: TLabel;
    FSaveButton, FCancelButton: TButton;
    FInitialValues: TPluginSettingValues;
    FUpdatingValues: Boolean;
    FInitialWarning: String;
    procedure SetValues(const Values: TPluginSettingValues);
    procedure ReadValues(out Values: TPluginSettingValues);
    procedure ValuesChanged(Sender: TObject);
    procedure SaveClick(Sender: TObject);
    procedure DefaultsClick(Sender: TObject);
    procedure BrowseClick(Sender: TObject);
  public
    OnApplySettings: TApplyPluginSettings;
    constructor CreateSettings(AOwner: TComponent; const PluginName: String;
      const Definitions: TPluginSettingDefinitions; const Values: TPluginSettingValues;
      const Warning: String; const ConfigFile: String = '');
  end;

implementation

uses Graphics, Math;

constructor TPluginSettingsDialog.CreateSettings(AOwner: TComponent; const PluginName: String;
  const Definitions: TPluginSettingDefinitions; const Values: TPluginSettingValues;
  const Warning: String; const ConfigFile: String);
var Scroll: TScrollBox; Header, Bottom, Buttons: TPanel; LabelControl, DescriptionLabel: TLabel;
    EditControl: TEdit; Combo: TComboBox; Check: TCheckBox; Browse, Defaults, CancelButton: TButton;
    I, J, Y, W: Integer; Def: TPluginSettingDefinition; Title: String;
begin
  inherited CreateNew(AOwner, 0);
  FUpdatingValues := True;
  Caption := 'Plugin settings - ' + PluginName;
  Name := 'PluginSettingsDialog';
  FPluginName := PluginName;
  FDefinitions := Definitions;
  FInitialValues := Copy(Values);
  FInitialWarning := Warning;
  Position := poOwnerFormCenter;
  BorderStyle := bsSizeable;
  ClientWidth := 540;
  ClientHeight := EnsureRange(Length(Definitions) * 80 + 147, 265, 620);
  Constraints.MinWidth := 430;
  Constraints.MinHeight := 235;

  Header := TPanel.Create(Self);
  Header.Parent := Self;
  Header.Align := alTop;
  Header.BevelOuter := bvNone;
  Header.Height := 54;
  Header.BorderWidth := 8;
  LabelControl := TLabel.Create(Self);
  LabelControl.Parent := Header;
  LabelControl.Align := alTop;
  LabelControl.AutoSize := False;
  LabelControl.Height := 19;
  LabelControl.Font.Style := [fsBold];
  LabelControl.Caption := 'Configuration: ' + ExtractFileName(ConfigFile);
  LabelControl.Hint := ConfigFile;
  LabelControl.ShowHint := True;
  LabelControl := TLabel.Create(Self);
  LabelControl.Parent := Header;
  LabelControl.Align := alTop;
  LabelControl.AutoSize := False;
  LabelControl.Height := 18;
  LabelControl.Caption := 'These settings apply to all calls to this plugin in this INI.';

  Bottom := TPanel.Create(Self);
  Bottom.Parent := Self;
  Bottom.Align := alBottom;
  Bottom.Height := 91;
  Bottom.BevelOuter := bvNone;
  Bottom.BorderWidth := 8;
  FMessage := TLabel.Create(Self);
  FMessage.Parent := Bottom;
  FMessage.Align := alTop;
  FMessage.AutoSize := False;
  FMessage.WordWrap := True;
  FMessage.Height := 40;
  FMessage.Caption := Warning;
  if Warning <> '' then FMessage.Font.Color := clMaroon;
  if Warning = '' then FMessage.Caption := 'Save settings to apply them immediately. Command arguments are edited in the Plugins tab.';
  FMessage.Hint := FMessage.Caption;
  FMessage.ShowHint := True;

  Buttons := TPanel.Create(Self);
  Buttons.Parent := Bottom;
  Buttons.Align := alBottom;
  Buttons.Height := 33;
  Buttons.BevelOuter := bvNone;
  Defaults := TButton.Create(Self);
  Defaults.Parent := Buttons;
  Defaults.Align := alLeft;
  Defaults.Width := 96;
  Defaults.Caption := 'Defaults';
  Defaults.Hint := 'Restore plugin defaults in the form. Click Save to apply.';
  Defaults.ShowHint := True;
  Defaults.OnClick := DefaultsClick;
  CancelButton := TButton.Create(Self);
  CancelButton.Parent := Buttons;
  CancelButton.Align := alRight;
  CancelButton.Width := 82;
  CancelButton.Caption := 'Cancel';
  CancelButton.ModalResult := mrCancel;
  CancelButton.Cancel := True;
  FCancelButton := CancelButton;
  FSaveButton := TButton.Create(Self);
  FSaveButton.Parent := Buttons;
  FSaveButton.Align := alRight;
  FSaveButton.BorderSpacing.Right := 6;
  FSaveButton.Width := 116;
  FSaveButton.Caption := 'Save settings';
  FSaveButton.Default := True;
  FSaveButton.OnClick := SaveClick;

  Scroll := TScrollBox.Create(Self);
  Scroll.Parent := Self;
  Scroll.Align := alClient;
  Scroll.HorzScrollBar.Visible := False;
  Scroll.BorderStyle := bsNone;
  W := ClientWidth - 37;
  SetLength(FControls, Length(Definitions));
  for I := 0 to High(Definitions) do
  begin
    Def := Definitions[I];
    Y := 8 + I * 80;
    Title := Def.Name;
    if Def.Required then Title := Title + ' *';
    LabelControl := TLabel.Create(Self);
    LabelControl.Parent := Scroll;
    LabelControl.AutoSize := False;
    LabelControl.SetBounds(10, Y, W, 20);
    LabelControl.Anchors := [akLeft, akTop, akRight];
    LabelControl.Caption := Title;
    LabelControl.Hint := Def.Description;
    LabelControl.ShowHint := True;
    if Def.Kind = 'boolean' then
    begin
      Check := TCheckBox.Create(Self);
      Check.Parent := Scroll;
      Check.SetBounds(10, Y, W, 25);
      Check.Caption := Title;
      LabelControl.Visible := False;
      Check.OnChange := ValuesChanged;
      FControls[I] := Check;
    end
    else if Def.Kind = 'choice' then
    begin
      Combo := TComboBox.Create(Self);
      Combo.Parent := Scroll;
      Combo.Style := csDropDownList;
      Combo.SetBounds(10, Y + 23, W, 25);
      if not Def.Required then Combo.Items.Add('');
      for J := 0 to High(Def.Choices) do
        if Combo.Items.IndexOf(Def.Choices[J]) < 0 then Combo.Items.Add(Def.Choices[J]);
      Combo.OnChange := ValuesChanged;
      FControls[I] := Combo;
    end
    else
    begin
      EditControl := TEdit.Create(Self);
      EditControl.Parent := Scroll;
      EditControl.SetBounds(10, Y + 23, W, 25);
      EditControl.MaxLength := 4096;
      EditControl.OnChange := ValuesChanged;
      if Def.Kind = 'password' then EditControl.PasswordChar := '*';
      if Def.Kind = 'file' then
      begin
        EditControl.Width := W - 77;
        Browse := TButton.Create(Self);
        Browse.Parent := Scroll;
        Browse.SetBounds(10 + W - 73, Y + 23, 73, 25);
        Browse.Anchors := [akTop, akRight];
        Browse.Caption := 'Browse...';
        Browse.Tag := I;
        Browse.OnClick := BrowseClick;
      end;
      FControls[I] := EditControl;
    end;
    FControls[I].Name := 'PluginSetting' + IntToStr(I + 1);
    FControls[I].Anchors := [akLeft, akTop, akRight];
    FControls[I].AccessibleName := Def.Name;
    FControls[I].Hint := Def.Description;
    FControls[I].ShowHint := True;
    LabelControl.FocusControl := FControls[I];
    DescriptionLabel := TLabel.Create(Self);
    DescriptionLabel.Parent := Scroll;
    DescriptionLabel.AutoSize := False;
    DescriptionLabel.WordWrap := True;
    if Def.Kind = 'boolean' then DescriptionLabel.SetBounds(10, Y + 28, W, 42)
    else DescriptionLabel.SetBounds(10, Y + 49, W, 29);
    DescriptionLabel.Anchors := [akLeft, akTop, akRight];
    DescriptionLabel.Font.Color := clGrayText;
    DescriptionLabel.Caption := Def.Description;
    DescriptionLabel.Hint := Def.Description;
    DescriptionLabel.ShowHint := True;
  end;
  FUpdatingValues := True;
  try SetValues(Values);
  finally FUpdatingValues := False; end;
end;

procedure TPluginSettingsDialog.SetValues(const Values: TPluginSettingValues);
var I, J: Integer; Value: String; Combo: TComboBox;
begin
  for I := 0 to High(FControls) do
  begin
    Value := '';
    if I <= High(Values) then Value := Values[I].Value;
    if FControls[I] is TCheckBox then TCheckBox(FControls[I]).Checked := SameText(Value, 'true')
    else if FControls[I] is TComboBox then
    begin
      Combo := TComboBox(FControls[I]);
      J := Combo.Items.IndexOf(Value);
      if J < 0 then J := Combo.Items.Add(Value); // Show an old/invalid selection for correction.
      Combo.ItemIndex := J;
    end
    else TEdit(FControls[I]).Text := Value;
  end;
end;

procedure TPluginSettingsDialog.ReadValues(out Values: TPluginSettingValues);
var I: Integer;
begin
  Values := DefaultPluginSettings(FDefinitions);
  for I := 0 to High(FControls) do
  begin
    if FControls[I] is TCheckBox then
      if TCheckBox(FControls[I]).Checked then Values[I].Value := 'true'
      else Values[I].Value := 'false'
    else if FControls[I] is TComboBox then Values[I].Value := TComboBox(FControls[I]).Text
    else Values[I].Value := TEdit(FControls[I]).Text;
  end;
end;

procedure TPluginSettingsDialog.ValuesChanged(Sender: TObject);
var Values: TPluginSettingValues; I: Integer; Dirty: Boolean;
begin
  if FUpdatingValues or not Assigned(FMessage) then Exit;
  ReadValues(Values);
  Dirty := Length(Values) <> Length(FInitialValues);
  if not Dirty then
    for I := 0 to High(Values) do
      if Values[I].Value <> FInitialValues[I].Value then
      begin Dirty := True; Break; end;
  FMessage.Font.Color := clWindowText;
  FCancelButton.Caption := 'Cancel';
  if Dirty then
  begin
    FMessage.Caption := 'Unsaved changes. Save settings to apply them before inserting a command.';
    FCancelButton.Caption := 'Discard';
  end
  else if FInitialWarning <> '' then
  begin
    FMessage.Font.Color := clMaroon;
    FMessage.Caption := FInitialWarning;
  end
  else FMessage.Caption := 'Save settings to apply them immediately. Command arguments are edited in the Plugins tab.';
  FMessage.Hint := FMessage.Caption;
end;

procedure TPluginSettingsDialog.SaveClick(Sender: TObject);
var Values: TPluginSettingValues; ErrorText: String;
begin
  ReadValues(Values);
  if ValidatePluginSettings(FDefinitions, Values, ErrorText) and Assigned(OnApplySettings) then
  begin
    FSaveButton.Enabled := False;
    try
      if OnApplySettings(FPluginName, Values, ErrorText) then
      begin ModalResult := mrOK; Exit; end;
    finally FSaveButton.Enabled := True; end;
  end;
  FMessage.Font.Color := clMaroon;
  FMessage.Caption := ErrorText;
  FMessage.Hint := ErrorText;
  FMessage.ShowHint := True;
end;

procedure TPluginSettingsDialog.DefaultsClick(Sender: TObject);
begin
  FUpdatingValues := True;
  try SetValues(DefaultPluginSettings(FDefinitions));
  finally FUpdatingValues := False; end;
  ValuesChanged(nil);
end;

procedure TPluginSettingsDialog.BrowseClick(Sender: TObject);
var Picker: TOpenDialog; EditControl: TEdit;
begin
  EditControl := TEdit(FControls[TButton(Sender).Tag]);
  Picker := TOpenDialog.Create(Self);
  try
    Picker.FileName := EditControl.Text;
    if Picker.Execute then EditControl.Text := Picker.FileName;
  finally Picker.Free; end;
end;

end.
