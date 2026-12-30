unit USetupOptions;

{$mode Delphi}

interface

uses Forms, UConfig;

function ScreenMatchesFilter(const ScreenData: TScreen; const Filter: TScreenFilter; Rows: Integer;
  const ThemeName: String = ''): Boolean;
function EditScreenFilter(Owner: TForm; Profile: TConfig; Rows: Integer; var Filter: TScreenFilter): Boolean;
function EditWebProxy(Owner: TForm; var Server: String; var Port: Integer): Boolean;

implementation

uses UInterfaceStyle, Classes, SysUtils, Controls, StdCtrls, ExtCtrls, Spin, Dialogs, Graphics, Math, LazUTF8;

type
  TFilterDialog = class(TForm)
  private
    FStatus, FContent: TRadioGroup;
    FSpecificTheme: TCheckBox;
    FTheme: TSpinEdit;
    FCount, FThemeName: TLabel;
    FNameSearch: TEdit;
    FProfile: TConfig;
    FRows: Integer;
    function SelectedFilter: TScreenFilter;
    procedure Changed(Sender: TObject);
    procedure ClearClick(Sender: TObject);
  public
    constructor CreateFilter(Owner: TForm; Profile: TConfig; Rows: Integer; const Filter: TScreenFilter);
  end;

  TProxyDialog = class(TForm)
  private
    FAddress: TEdit;
    FPort: TSpinEdit;
    procedure Accept(Sender: TObject);
    procedure ClearClick(Sender: TObject);
  public
    constructor CreateProxy(Owner: TForm; const Server: String; Port: Integer);
  end;

function ScreenMatchesFilter(const ScreenData: TScreen; const Filter: TScreenFilter; Rows: Integer;
  const ThemeName: String): Boolean;
var I: Integer; HasText: Boolean; Query: String;
begin
  if (Filter.Status = 1) and not ScreenData.settings.enabled then Exit(False);
  if (Filter.Status = 2) and ScreenData.settings.enabled then Exit(False);
  if (Filter.Theme > 0) and (ScreenData.settings.theme <> Filter.Theme - 1) then Exit(False);
  Query := UTF8LowerCase(Trim(Filter.NameQuery));
  if (Query <> '') and (Pos(Query, UTF8LowerCase(ScreenData.Name)) = 0) and
    (Pos(Query, UTF8LowerCase(ThemeName)) = 0) then Exit(False);
  if Filter.Content = 0 then Exit(True);
  HasText := False;
  for I := 1 to EnsureRange(Rows, 1, MaxLines) do
    if Trim(ScreenData.line[I].Text) <> '' then begin HasText := True; Break; end;
  Result := ((Filter.Content = 1) and HasText) or ((Filter.Content = 2) and not HasText);
end;

constructor TFilterDialog.CreateFilter(Owner: TForm; Profile: TConfig; Rows: Integer; const Filter: TScreenFilter);
var Group: TGroupBox; Button: TButton; HelpLabel: TLabel;
  function NewRadio(const Title, A, B, C: String; Top: Integer): TRadioGroup;
  begin
    Result := TRadioGroup.Create(Self);
    Result.Parent := Self;
    Result.SetBounds(14, Top, ClientWidth - 28, 62);
    Result.Caption := Title;
    Result.Columns := 3;
    Result.Items.Add(A); Result.Items.Add(B); Result.Items.Add(C);
  end;
  procedure AddButton(const Text: String; X, W: Integer; Modal: TModalResult; Handler: TNotifyEvent);
  begin
    Button := TButton.Create(Self);
    Button.Parent := Self;
    Button.SetBounds(X, 354, W, 30);
    Button.Caption := Text;
    Button.ModalResult := Modal;
    Button.OnClick := Handler;
    Button.Default := Modal = mrOK;
    Button.Cancel := Modal = mrCancel;
  end;
begin
  inherited CreateNew(Owner, 1);
  Caption := 'Filter screens';
  Position := poOwnerFormCenter;
  BorderStyle := bsDialog;
  ClientWidth := 520;
  ClientHeight := 397;
  FProfile := Profile;
  FRows := Rows;
  FStatus := NewRadio('Screen status', 'All', 'Enabled', 'Disabled', 12);
  FContent := NewRadio('Screen content', 'All', 'With text', 'Empty', 82);
  Group := TGroupBox.Create(Self);
  Group.Parent := Self;
  Group.SetBounds(14, 152, ClientWidth - 28, 64);
  Group.Caption := 'Belongs to theme';
  FSpecificTheme := TCheckBox.Create(Self);
  FSpecificTheme.Parent := Group;
  FSpecificTheme.SetBounds(10, 8, 190, 23);
  FSpecificTheme.Caption := 'Only show a specific theme';
  FTheme := TSpinEdit.Create(Self);
  FTheme.Parent := Group;
  FTheme.SetBounds(212, 7, 64, 25);
  FTheme.MinValue := 1;
  FTheme.MaxValue := MaxThemes;
  FThemeName := TLabel.Create(Self);
  FThemeName.Parent := Group;
  FThemeName.SetBounds(286, 11, Group.ClientWidth - 296, 20);
  FThemeName.AutoSize := False;
  FThemeName.ShowHint := True;
  HelpLabel := TLabel.Create(Self);
  HelpLabel.Parent := Self;
  HelpLabel.SetBounds(14, 224, ClientWidth - 28, 19);
  HelpLabel.Caption := 'Find screen or theme name';
  FNameSearch := TEdit.Create(Self);
  FNameSearch.Parent := Self;
  FNameSearch.SetBounds(14, 246, ClientWidth - 28, 25);
  FNameSearch.MaxLength := 80;
  FNameSearch.TextHint := 'Optional name or part of a name';
  FNameSearch.Text := Filter.NameQuery;
  FNameSearch.OnChange := Changed;
  HelpLabel := TLabel.Create(Self);
  HelpLabel.Parent := Self;
  HelpLabel.SetBounds(14, 279, ClientWidth - 28, 28);
  HelpLabel.AutoSize := False;
  HelpLabel.WordWrap := True;
  HelpLabel.Caption := 'A screen must match all selected criteria. Screen numbers stay the same.';
  FCount := TLabel.Create(Self);
  FCount.Parent := Self;
  FCount.SetBounds(14, 318, ClientWidth - 28, 22);
  FCount.AutoSize := False;
  FCount.Font.Style := [fsBold];
  FStatus.ItemIndex := Filter.Status;
  FContent.ItemIndex := Filter.Content;
  FSpecificTheme.Checked := Filter.Theme <> 0;
  FTheme.Value := Max(1, Filter.Theme);
  FStatus.OnClick := Changed;
  FContent.OnClick := Changed;
  FSpecificTheme.OnChange := Changed;
  FTheme.OnChange := Changed;
  AddButton('Clear filters', 14, 108, mrNone, ClearClick);
  AddButton('Cancel', ClientWidth - 204, 92, mrCancel, nil);
  AddButton('Apply', ClientWidth - 106, 92, mrOK, nil);
  Changed(nil);
end;

function TFilterDialog.SelectedFilter: TScreenFilter;
begin
  Result.Status := Max(0, FStatus.ItemIndex);
  Result.Content := Max(0, FContent.ItemIndex);
  Result.NameQuery := Trim(FNameSearch.Text);
  if FSpecificTheme.Checked then Result.Theme := FTheme.Value else Result.Theme := 0;
end;

procedure TFilterDialog.Changed(Sender: TObject);
var Filter: TScreenFilter; I, Count: Integer;
begin
  FTheme.Enabled := FSpecificTheme.Checked;
  Filter := SelectedFilter;
  if FSpecificTheme.Checked then FThemeName.Caption := FProfile.ThemeName(FTheme.Value)
  else FThemeName.Caption := '';
  FThemeName.Hint := FThemeName.Caption;
  Count := 0;
  for I := 1 to MaxScreens do
    if ScreenMatchesFilter(FProfile.screen[I], Filter, FRows,
      FProfile.ThemeName(FProfile.screen[I].settings.theme + 1)) then Inc(Count);
  if Count = 0 then FCount.Caption := 'No matching screens'
  else if Count = 1 then FCount.Caption := '1 matching screen'
  else FCount.Caption := IntToStr(Count) + ' matching screens';
end;

procedure TFilterDialog.ClearClick(Sender: TObject);
begin
  FStatus.ItemIndex := 0;
  FContent.ItemIndex := 0;
  FSpecificTheme.Checked := False;
  FNameSearch.Clear;
  Changed(nil);
end;

function EditScreenFilter(Owner: TForm; Profile: TConfig; Rows: Integer; var Filter: TScreenFilter): Boolean;
var Dialog: TFilterDialog;
begin
  Dialog := TFilterDialog.CreateFilter(Owner, Profile, Rows, Filter);
  try
    StyleNativeSections(Dialog);
    Result := Dialog.ShowModal = mrOK;
    if Result then Filter := Dialog.SelectedFilter;
  finally Dialog.Free; end;
end;

constructor TProxyDialog.CreateProxy(Owner: TForm; const Server: String; Port: Integer);
var LabelControl: TLabel; Button: TButton;
  procedure AddLabel(const Text: String; X, Y, W, H: Integer; Wrap: Boolean);
  begin
    LabelControl := TLabel.Create(Self);
    LabelControl.Parent := Self;
    LabelControl.AutoSize := False;
    LabelControl.WordWrap := Wrap;
    LabelControl.SetBounds(X, Y, W, H);
    LabelControl.Caption := Text;
  end;
  procedure AddButton(const Text: String; X, W: Integer; Modal: TModalResult; Action: TNotifyEvent);
  begin
    Button := TButton.Create(Self);
    Button.Parent := Self;
    Button.SetBounds(X, 180, W, 30);
    Button.Caption := Text;
    Button.ModalResult := Modal;
    Button.OnClick := Action;
    Button.Cancel := Modal = mrCancel;
    Button.Default := Text = 'OK';
  end;
begin
  inherited CreateNew(Owner, 1);
  Caption := 'Advanced network settings - Web proxy';
  Position := poOwnerFormCenter;
  BorderStyle := bsDialog;
  ClientWidth := 440;
  ClientHeight := 224;
  AddLabel('Use a proxy for built-in RSS, BOINC, Folding@Home and HTTP actions when your network requires one.', 14, 12, 412, 40, True);
  AddLabel('Proxy address', 14, 66, 110, 20, False);
  FAddress := TEdit.Create(Self);
  FAddress.Parent := Self;
  FAddress.SetBounds(132, 62, 294, 25);
  FAddress.Text := Server;
  AddLabel('Proxy port', 14, 103, 110, 20, False);
  FPort := TSpinEdit.Create(Self);
  FPort.Parent := Self;
  FPort.SetBounds(132, 99, 100, 25);
  FPort.MinValue := 0;
  FPort.MaxValue := 65535;
  FPort.Value := EnsureRange(Port, 0, 65535);
  AddLabel('Leave the address empty for a direct connection.', 14, 138, 412, 28, True);
  AddButton('Clear proxy', 14, 110, mrNone, ClearClick);
  AddButton('Cancel', ClientWidth - 198, 88, mrCancel, nil);
  AddButton('OK', ClientWidth - 102, 88, mrNone, Accept);
end;

procedure TProxyDialog.Accept(Sender: TObject);
begin
  if (Trim(FAddress.Text) <> '') and (FPort.Value = 0) then
  begin
    MessageDlg('Enter a port between 1 and 65535 for the proxy server.', mtWarning, [mbOK], 0);
    FPort.SetFocus;
    Exit;
  end;
  ModalResult := mrOK;
end;

procedure TProxyDialog.ClearClick(Sender: TObject);
begin
  FAddress.Clear;
  FPort.Value := 8080;
end;

function EditWebProxy(Owner: TForm; var Server: String; var Port: Integer): Boolean;
var Dialog: TProxyDialog;
begin
  Dialog := TProxyDialog.CreateProxy(Owner, Server, Port);
  try
    StyleNativeSections(Dialog);
    Result := Dialog.ShowModal = mrOK;
    if Result then
    begin
      Server := Trim(Dialog.FAddress.Text);
      Port := Dialog.FPort.Value;
    end;
  finally Dialog.Free; end;
end;

end.
