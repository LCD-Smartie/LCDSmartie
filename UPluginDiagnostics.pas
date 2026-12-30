unit UPluginDiagnostics;

{$mode Delphi}

interface

uses Classes, SysUtils, Forms, Controls, StdCtrls, ComCtrls, ExtCtrls,
  UData, UPluginSupport, UPluginHost;

type
  TSupportProbeThread = class(TThread)
  private
    FRoot: String;
    FDone: LongInt;
  protected
    procedure Execute; override;
  public
    Results: array[Boolean] of TPluginSupportProbe;
    Tested: array[Boolean] of Boolean;
    constructor Create(const Root: String);
    function Done: Boolean;
  end;

  TPluginDiagnosticsForm = class(TForm)
  private
    FData: TData;
    FRoot, FActivityText: String;
    FFiles: TSupportFiles;
    FProbe: TSupportProbeThread;
    FList: TListView;
    FDetails, FActivity: TMemo;
    FSummary: TLabel;
    FConsoleCheck: TCheckBox;
    FRecheck, FTest: TButton;
    FTimer: TTimer;
    procedure Populate;
    procedure ShowSelected;
    procedure SelectFile(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure RecheckClick(Sender: TObject);
    procedure TestClick(Sender: TObject);
    procedure CopyClick(Sender: TObject);
    procedure Tick(Sender: TObject);
    procedure ConsoleChanged(Sender: TObject);
  public
    constructor CreateDiagnostics(AOwner: TComponent; Data: TData);
    destructor Destroy; override;
  end;

implementation

uses Windows, Clipbrd, UWindowPlacement, Graphics, UConfig;

constructor TSupportProbeThread.Create(const Root: String);
begin
  inherited Create(True);
  FRoot := Root;
  Start;
end;

procedure TSupportProbeThread.Execute;
begin
  try
    if Supports64BitWorkers and not Terminated then
    begin
      Results[False] := ProbePluginSupport(FRoot, False);
      Tested[False] := True;
    end;
    if not Terminated then
    begin
      Results[True] := ProbePluginSupport(FRoot, True);
      Tested[True] := True;
    end;
  finally InterlockedExchange(FDone, 1); end;
end;

function TSupportProbeThread.Done: Boolean;
begin
  Result := InterlockedCompareExchange(FDone, 0, 0) <> 0;
end;

constructor TPluginDiagnosticsForm.CreateDiagnostics(AOwner: TComponent; Data: TData);
var Pages: TPageControl; SupportTab, ActivityTab: TTabSheet;
    TopPanel, BottomPanel: TPanel; Button: TButton; LabelText: TLabel;
  procedure AddColumn(const Title: String; ColumnWidth: Integer);
  var Column: TListColumn;
  begin
    Column := FList.Columns.Add;
    Column.Caption := Title;
    Column.Width := ColumnWidth;
  end;
  function MakeButton(Parent: TWinControl; const Title: String; X, Width: Integer;
    Handler: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(Self);
    Result.Parent := Parent;
    Result.SetBounds(X, 4, Width, 29);
    Result.Caption := Title;
    Result.OnClick := Handler;
  end;
begin
  inherited CreateNew(AOwner, 0);
  FData := Data;
  FRoot := ExtractFilePath(Application.ExeName);
  Caption := 'Plugin diagnostics';
  Width := 1090;
  Height := 660;
  Constraints.MinWidth := 820;
  Constraints.MinHeight := 460;
  Position := poOwnerFormCenter;
  BorderWidth := 8;
  Font.Name := 'Segoe UI';
  Font.Height := -13;

  BottomPanel := TPanel.Create(Self);
  BottomPanel.Parent := Self;
  BottomPanel.Align := alBottom;
  BottomPanel.Height := 39;
  BottomPanel.BevelOuter := bvNone;
  Button := TButton.Create(Self);
  Button.Parent := BottomPanel;
  Button.Align := alRight;
  Button.Width := 94;
  Button.Caption := 'Close';
  Button.ModalResult := mrOK;
  Button.Cancel := True;
  Button := MakeButton(BottomPanel, 'Copy report', 0, 112, CopyClick);
  Button.Hint := 'Copy support-file results and recent plugin events to the clipboard.';
  Button.ShowHint := True;

  Pages := TPageControl.Create(Self);
  Pages.Parent := Self;
  Pages.Align := alClient;
  SupportTab := TTabSheet.Create(Self);
  SupportTab.PageControl := Pages;
  SupportTab.Caption := 'Support files';
  ActivityTab := TTabSheet.Create(Self);
  ActivityTab.PageControl := Pages;
  ActivityTab.Caption := 'Plugin activity';
  Pages.ActivePage := SupportTab;

  TopPanel := TPanel.Create(Self);
  TopPanel.Parent := SupportTab;
  TopPanel.Align := alTop;
  TopPanel.Height := 67;
  TopPanel.BevelOuter := bvNone;
  FRecheck := MakeButton(TopPanel, 'Recheck files', 5, 120, RecheckClick);
  FTest := MakeButton(TopPanel, 'Test support files', 131, 146, TestClick);
  FTest.Name := 'TestSupportFiles';
  FTest.Hint := 'Launch each host, verify the protocol and load the managed bridge in a temporary process.';
  FTest.ShowHint := True;
  LabelText := TLabel.Create(Self);
  LabelText.Parent := TopPanel;
  LabelText.SetBounds(289, 8, 460, 28);
  LabelText.Anchors := [akLeft, akTop, akRight];
  LabelText.AutoSize := False;
  LabelText.WordWrap := True;
  LabelText.Caption := 'Tests run in temporary hosts. No user plugins are executed.';
  FSummary := TLabel.Create(Self);
  FSummary.Parent := TopPanel;
  FSummary.Name := 'SupportSummary';
  FSummary.SetBounds(5, 38, 740, 25);
  FSummary.AutoSize := False;
  FSummary.Anchors := [akLeft, akTop, akRight];
  FSummary.Font.Style := [fsBold];

  FDetails := TMemo.Create(Self);
  FDetails.Parent := SupportTab;
  FDetails.Name := 'SupportDetails';
  FDetails.Align := alBottom;
  FDetails.Height := 118;
  FDetails.ReadOnly := True;
  FDetails.ScrollBars := ssAutoVertical;
  FDetails.WordWrap := True;
  FList := TListView.Create(Self);
  FList.Parent := SupportTab;
  FList.Name := 'SupportFileList';
  FList.Align := alClient;
  FList.ViewStyle := vsReport;
  FList.RowSelect := True;
  FList.ReadOnly := True;
  FList.HideSelection := False;
  FList.OnSelectItem := SelectFile;
  AddColumn('Arch.', 75);
  AddColumn('Support file / component', 320);
  AddColumn('File status', 150);
  AddColumn('Version', 210);
  AddColumn('Load / test', 190);

  TopPanel := TPanel.Create(Self);
  TopPanel.Parent := ActivityTab;
  TopPanel.Align := alTop;
  TopPanel.Height := 58;
  TopPanel.BevelOuter := bvNone;
  FConsoleCheck := TCheckBox.Create(Self);
  FConsoleCheck.Parent := TopPanel;
  FConsoleCheck.SetBounds(5, 6, 330, 23);
  FConsoleCheck.Caption := 'Show 32-bit plugin host console';
  FConsoleCheck.Checked := Assigned(config) and config.ShowLegacyLoader;
  FConsoleCheck.OnChange := ConsoleChanged;
  LabelText := TLabel.Create(Self);
  LabelText.Parent := TopPanel;
  LabelText.SetBounds(5, 32, 740, 20);
  LabelText.Anchors := [akLeft, akTop, akRight];
  LabelText.AutoSize := False;
  LabelText.Caption := 'For troubleshooting. Applies when a 32-bit host starts; restart the selected plugin if it is already loaded.';

  FActivity := TMemo.Create(Self);
  FActivity.Parent := ActivityTab;
  FActivity.Align := alClient;
  FActivity.ReadOnly := True;
  FActivity.ScrollBars := ssBoth;
  FActivity.WordWrap := False;
  FActivity.Font.Name := 'Consolas';
  FActivity.Font.Size := 10;

  FTimer := TTimer.Create(Self);
  FTimer.Enabled := False;
  FTimer.Interval := 500;
  FTimer.OnTimer := Tick;
  RecheckClick(nil);
  Tick(nil);
  FTimer.Enabled := True;
end;

procedure TPluginDiagnosticsForm.ConsoleChanged(Sender: TObject);
begin
  if Assigned(config) then config.ShowLegacyLoader := FConsoleCheck.Checked;
end;

destructor TPluginDiagnosticsForm.Destroy;
begin
  if Assigned(FTimer) then FTimer.Enabled := False;
  if Assigned(FProbe) then
  begin
    FProbe.Terminate;
    FProbe.WaitFor;
    FreeAndNil(FProbe);
  end;
  inherited Destroy;
end;

procedure TPluginDiagnosticsForm.Populate;
var I, SelectedIndex, Available, Issues: Integer; Item: TListItem;
begin
  SelectedIndex := 0;
  if Assigned(FList.Selected) then SelectedIndex := FList.Selected.Index;
  Available := 0;
  Issues := 0;
  FList.Items.BeginUpdate;
  try
    FList.Items.Clear;
    for I := 0 to High(FFiles) do
    begin
      Item := FList.Items.Add;
      Item.Caption := FFiles[I].Architecture;
      Item.SubItems.Add(FFiles[I].RelativePath);
      Item.SubItems.Add(FFiles[I].Status);
      Item.SubItems.Add(FFiles[I].Version);
      Item.SubItems.Add(FFiles[I].LoadStatus);
      if FFiles[I].Required then
      begin
        if FFiles[I].Valid then Inc(Available)
        else Inc(Issues);
      end;
    end;
    if SelectedIndex < FList.Items.Count then FList.Items[SelectedIndex].Selected := True;
  finally FList.Items.EndUpdate; end;
  FSummary.Caption := Format('%d required files present   |   %d missing or invalid', [Available, Issues]);
  if Assigned(FProbe) then FSummary.Caption := FSummary.Caption + '   |   Testing support files...'
  else if Issues > 0 then FSummary.Font.Color := clMaroon else FSummary.Font.Color := clWindowText;
  ShowSelected;
end;

procedure TPluginDiagnosticsForm.ShowSelected;
var I: Integer;
begin
  if not Assigned(FList.Selected) then Exit;
  I := FList.Selected.Index;
  if (I < 0) or (I > High(FFiles)) then Exit;
  FDetails.Text := FFiles[I].Detail;
  if FFiles[I].ProbeDetail <> '' then
    FDetails.Text := FDetails.Text + LineEnding + FFiles[I].ProbeDetail;
end;

procedure TPluginDiagnosticsForm.SelectFile(Sender: TObject; Item: TListItem; Selected: Boolean);
begin
  if Selected then ShowSelected;
end;

procedure TPluginDiagnosticsForm.RecheckClick(Sender: TObject);
begin
  if Assigned(FProbe) then Exit;
  FFiles := ScanPluginSupport(FRoot);
  Populate;
end;

procedure TPluginDiagnosticsForm.TestClick(Sender: TObject);
begin
  if Assigned(FProbe) then Exit;
  FFiles := ScanPluginSupport(FRoot);
  FRecheck.Enabled := False;
  FTest.Enabled := False;
  FProbe := TSupportProbeThread.Create(FRoot);
  Populate;
end;

procedure TPluginDiagnosticsForm.CopyClick(Sender: TObject);
begin
  Clipboard.AsText := SupportReport(FRoot, FFiles) + LineEnding + FActivityText;
end;

procedure TPluginDiagnosticsForm.Tick(Sender: TObject);
var Text: String; Arch: Boolean; Tests, Passed: Integer;
begin
  if Assigned(FData) then
  begin
    Text := FData.PluginDiagnostics;
    if Text <> FActivityText then
    begin FActivityText := Text; FActivity.Text := Text; end;
  end;
  if Assigned(FProbe) and FProbe.Done then
  begin
    FProbe.WaitFor;
    Tests := 0;
    Passed := 0;
    for Arch := False to True do
      if FProbe.Tested[Arch] then
      begin
        ApplySupportProbe(FFiles, FRoot, Arch, FProbe.Results[Arch]);
        Inc(Tests, 3);
        if FProbe.Results[Arch].HostOK then Inc(Passed);
        if FProbe.Results[Arch].BridgeOK then Inc(Passed);
        if FProbe.Results[Arch].ModernOK then Inc(Passed);
      end;
    FreeAndNil(FProbe);
    FRecheck.Enabled := True;
    FTest.Enabled := True;
    Populate;
    FSummary.Caption := FSummary.Caption + Format('   |   %d/%d host and CLR tests passed', [Passed, Tests]);
    if Passed < Tests then FSummary.Font.Color := clMaroon;
  end;
end;

end.
