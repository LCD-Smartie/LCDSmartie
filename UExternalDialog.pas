unit UExternalDialog;

{$mode Delphi}

interface

uses Forms;

procedure ShowExternalDialog(Owner: TForm; Diagnostics: Boolean; IsJson: Boolean = False);

implementation

uses UInterfaceStyle, Classes, SysUtils, Controls, Graphics, StdCtrls, ExtCtrls, Clipbrd, Dialogs, ShellApi, Windows, UExternalControl, UExternalJson;

type
  TExternalDialog = class(TForm)
  private
    Memo: TMemo;
    FJson: Boolean;
    Timer: TTimer;
    procedure Refresh(Sender: TObject);
    procedure ClearValues(Sender: TObject);
    procedure CopySend(Sender: TObject);
    procedure OpenFolder(Sender: TObject);
    procedure CloseClick(Sender: TObject);
  public
    constructor CreateDialog(Owner: TForm; Diagnostics, IsJson: Boolean);
  end;

constructor TExternalDialog.CreateDialog(Owner: TForm; Diagnostics, IsJson: Boolean);
var Bar, Content: TPanel; Button: TButton; Section: TGroupBox; Overview: TLabel;
  procedure AddButton(const Text: String; X, W: Integer; Action: TNotifyEvent;
    RightAligned: Boolean = False);
  begin
    Button := TButton.Create(Self);
    Button.Parent := Bar;
    Button.SetBounds(X, 10, W, 32);
    if RightAligned then Button.Anchors := [akTop, akRight];
    Button.Caption := Text;
    Button.OnClick := Action;
    if RightAligned then
    begin
      Button.Default := True;
      Button.Cancel := True;
    end;
  end;

  procedure AddSection(const Title: String; Top, Height: Integer);
  begin
    Section := TGroupBox.Create(Self);
    Section.Parent := Content;
    Section.SetBounds(14, Top, Content.ClientWidth - 28, Height);
    Section.Anchors := [akTop, akLeft, akRight];
    Section.Caption := Title;
    Section.Font.Style := [fsBold];
  end;

  procedure AddText(const Text: String; Top, Height: Integer; Bold: Boolean = False);
  var LabelControl: TLabel;
  begin
    LabelControl := TLabel.Create(Self);
    LabelControl.Parent := Section;
    LabelControl.Font.Style := [];
    if Bold then LabelControl.Font.Style := [fsBold];
    LabelControl.AutoSize := False;
    LabelControl.WordWrap := True;
    LabelControl.SetBounds(12, Top, Section.ClientWidth - 24, Height);
    LabelControl.Anchors := [akTop, akLeft, akRight];
    LabelControl.Caption := Text;
  end;

begin
  inherited CreateNew(Owner, 1);
  FJson := IsJson;
  if FJson then Caption := 'External Application Control (JSON)'
  else Caption := 'External Application Control (Registry)';
  if Diagnostics then Caption := Caption + ' - Diagnostics'
  else Caption := Caption + ' - How-to guide';
  ClientWidth := 660;
  ClientHeight := 532;
  Constraints.MinWidth := 610;
  Constraints.MinHeight := 510;
  Position := poOwnerFormCenter;
  BorderStyle := bsSizeable;
  Bar := TPanel.Create(Self);
  Bar.Parent := Self;
  Bar.Align := alBottom;
  Bar.Height := 52;
  Bar.BevelOuter := bvNone;
  if Diagnostics then
  begin
    Memo := TMemo.Create(Self);
    Memo.Parent := Self;
    Memo.Align := alClient;
    Memo.BorderSpacing.Around := 12;
    Memo.ReadOnly := True;
    Memo.ScrollBars := ssAutoVertical;
    Memo.TabStop := False;
    AddButton('Clear external values', 14, 170, ClearValues);
    Timer := TTimer.Create(Self);
    Timer.Interval := 500;
    Timer.OnTimer := Refresh;
    Refresh(nil);
  end
  else
  begin
    Content := TPanel.Create(Self);
    Content.Parent := Self;
    Content.Align := alClient;
    Content.BevelOuter := bvNone;
    Overview := TLabel.Create(Self);
    Overview.Parent := Content;
    Overview.SetBounds(14, 12, Content.ClientWidth - 28, 40);
    Overview.Anchors := [akTop, akLeft, akRight];
    Overview.AutoSize := False;
    Overview.WordWrap := True;
    if FJson then
      Overview.Caption := 'Use a local JSON file to supply LCD Smartie values and permitted commands. Both transports use the same screen commands; explicit JSON values take priority.'
    else
      Overview.Caption := 'Let other applications on this PC supply values to LCD Smartie and, with your permission, change enabled screens or the active theme.';
    AddSection('1. Display external values', 56, 120);
    if FJson then AddText('Enable JSON application control in Remote Data and click Apply.', 7, 22)
    else AddText('Enable external application control in Remote Data and click Apply.', 7, 22);
    AddText('$(direct1) to $(direct32)', 30, 20, True);
    AddText('Insert one of these commands into a screen line. Whenever another application updates its value, the screen displays the new content.', 53, 43);
    AddSection('2. Optional controls', 184, 121);
    AddText('Action trigger  $(directact)   -   Use a value of 0 or 1 in an action.', 7, 22);
    AddText('Screens   -   +5 enables screen 5; -5 disables it. For multiple screens, use +2,+4,-7.', 30, 31);
    AddText('Themes   -   2 selects theme 2; 0 releases external control. Manual changes take priority.', 64, 34);
    AddSection('3. Try it yourself', 313, 147);
    if FJson then
    begin
      AddText('Put $(direct1) on an enabled screen. Click Copy JSON example, paste into Notepad and save as SmartieExternal.json (All files, UTF-8). Use Open folder for the location.', 7, 55);
      AddText('The file must be writable by your Windows user. LCD Smartie checks it every 200 ms. Feedback is written into SmartieExternal.feedback.json.', 64, 34);
      AddText('See project documentation for safe file updates and the complete format.', 101, 19);
      AddButton('Copy JSON example', 14, 170, CopySend);
      AddButton('Open folder', 194, 110, OpenFolder);
    end
    else
    begin
      AddText('Put $(direct1) on an enabled screen. Click Copy batch example, paste into Notepad and save the file as SmartieTest.bat. Double-click it to send a test value.', 7, 48);
      AddText('No administrator permissions or additional software are needed. Optional screen, theme and action examples are commented in the batch file.', 57, 35);
      AddText('See the project documentation for the full registry reference.', 95, 22);
      AddButton('Copy batch example', 14, 170, CopySend);
    end;
    Constraints.MinHeight := Height;
  end;
  AddButton('OK', Bar.ClientWidth - 114, 100, CloseClick, True);
end;

procedure TExternalDialog.Refresh(Sender: TObject);
var Lines: TStringList; Previous: Integer;
begin
  Lines := TStringList.Create;
  try
    if FJson then JsonExternalDiagnostics(Lines) else ExternalDiagnostics(Lines);
    if Memo.Lines.Text <> Lines.Text then
    begin
      Previous := Memo.SelStart;
      Memo.Lines.Assign(Lines);
      Memo.SelStart := Previous;
    end;
  finally Lines.Free; end;
end;

procedure TExternalDialog.ClearValues(Sender: TObject);
begin
  if FJson then
  begin
    if MessageDlg('Clear values and commands in the JSON input file?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
  end
  else if MessageDlg('Clear all shared registry values and commands?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
  if FJson then
  begin
    if not ClearJsonInputs then MessageDlg('Could not clear the JSON file. Check file access.', mtWarning, [mbOK], 0);
  end
  else if not ClearExternalInputs then MessageDlg('Some values could not be cleared. Check registry access.', mtWarning, [mbOK], 0);
  Refresh(nil);
end;

procedure TExternalDialog.CopySend(Sender: TObject);
begin
  if FJson then
  begin
    Clipboard.AsText := '{' + LineEnding +
      '  "Lines": {"1": "Hello from JSON", "2": "$Time(ss)"},' + LineEnding +
      '  "Status": {"Command": 0},' + LineEnding +
      '  "Control": {"Screen": "", "Theme": 0}' + LineEnding +
      '}' + LineEnding;
    Exit;
  end;
  Clipboard.AsText := '@echo off' + LineEnding +
    'setlocal' + LineEnding +
    'set "ROOT=HKCU\Software\VB and VBA Program Settings\LCDSmartieDirect"' + LineEnding +
    'rem Put $(direct1) on a screen before running this file.' + LineEnding +
    'reg add "%ROOT%\Lines" /v 1 /t REG_SZ /d "Hello from my app" /f' + LineEnding +
    'if errorlevel 1 (' + LineEnding +
    '  echo Could not write the external value.' + LineEnding +
    '  pause' + LineEnding +
    '  exit /b 1' + LineEnding +
    ')' + LineEnding +
    'rem Optional examples: remove REM to enable the command you want.' + LineEnding +
    'rem reg add "%ROOT%\Status" /v Command /t REG_SZ /d "1" /f' + LineEnding +
    'rem reg add "%ROOT%\Control" /v Screen /t REG_SZ /d "+5,-7" /f' + LineEnding +
    'rem reg add "%ROOT%\Control" /v Theme /t REG_SZ /d "2" /f' + LineEnding +
    'rem reg add "%ROOT%\Control" /v Theme /t REG_SZ /d "0" /f' + LineEnding +
    'echo Value sent. Check your LCD Smartie screen.' + LineEnding +
    'pause' + LineEnding +
    'endlocal' + LineEnding;
end;

procedure TExternalDialog.OpenFolder(Sender: TObject);
begin
  ShellExecuteW(Handle, 'open', PWideChar(UTF8Decode(ExtractFileDir(JsonInputPath))), nil, nil, SW_SHOWNORMAL);
end;

procedure TExternalDialog.CloseClick(Sender: TObject);
begin ModalResult := mrOK; end;

procedure ShowExternalDialog(Owner: TForm; Diagnostics: Boolean; IsJson: Boolean);
var D: TExternalDialog;
begin
  D := TExternalDialog.CreateDialog(Owner, Diagnostics, IsJson);
  try
    StyleNativeSections(D);
    D.ShowModal;
  finally D.Free; end;
end;

end.
