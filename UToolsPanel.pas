unit UToolsPanel;

{$mode Delphi}

interface

uses Classes, SysUtils, Forms, Controls, StdCtrls, ComCtrls, ExtCtrls, UToolsScan;

type
  TToolLed = (tlSmartie, tlIni, tlHosts, tlSupport);
  TToolLedState = (tlsUnknown, tlsChecking, tlsOK, tlsError);

  TToolsPanel = class(TPanel)
  private
    FProfileGroup, FBackupGroup, FReportGroup, FLiveGroup: TGroupBox;
    FIniPath: TStaticText;
    FLeds: array[TToolLed] of TShape;
    FLedLabels: array[TToolLed] of TLabel;
    FBuildInfo, FBackupNote, FBackupCount, FReportStatus, FLiveInfo: TLabel;
    FRemoteSendLed, FRemoteReceiveLed: TShape;
    FRemoteSendLabel, FRemoteReceiveLabel, FRemoteState: TLabel;
    FAutoBackup: TCheckBox;
    FBackups: TListView;
    FBackupPaths: TStringList;
    FCreate, FRestore, FDelete, FFolder, FRefreshBackups: TButton;
    FRefreshReport, FCopyReport, FDiagnostics, FVerifySkins: TButton;
    FSkinStatus: TLabel;
    FReport: TMemo;
    FLiveTimer, FScanTimer: TTimer;
    FBackupJob, FReportJob, FSkinJob: TToolsScanJob;
    FBackupReference, FReportReference, FSkinReference: IInterface;
    FReportText, FSkinText, FBackupReportText, FProfilePath: String;
    FActive, FLayoutBusy, FReportReady: Boolean;
    FLastTick, FLastCPU: QWord;
    FPanelStarted: TDateTime;
    function NewGroup(const ACaption: String): TGroupBox;
    function NewLabel(AParent: TWinControl; const ACaption: String): TLabel;
    function NewButton(AParent: TWinControl; const ACaption, AHint: String;
      AClick: TNotifyEvent): TButton;
    function SelectedBackup: String;
    procedure RefreshBackups(Sender: TObject);
    procedure UpdateBackupSelection(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure BackupClick(Sender: TObject);
    procedure RestoreClick(Sender: TObject);
    procedure DeleteClick(Sender: TObject);
    procedure FolderClick(Sender: TObject);
    procedure RefreshReport(Sender: TObject);
    procedure CopyReport(Sender: TObject);
    procedure DiagnosticsClick(Sender: TObject);
    procedure LiveTick(Sender: TObject);
    function BuildReportHeader: String;
    procedure VerifySkinsClick(Sender: TObject);
    procedure PollScans(Sender: TObject);
    procedure PopulateBackups(Job: TToolsScanJob);
    procedure UpdateReportMemo;
    procedure SetLed(Which: TToolLed; State: TToolLedState; const Detail: String);
    procedure UpdateScanLeds(Job: TToolsScanJob);
  protected
    procedure Resize; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Activate;
    procedure Deactivate;
    procedure LoadSettings;
    procedure ApplySettings;
  end;

implementation

uses Windows, Graphics, Dialogs, Clipbrd, ShellApi, DateUtils, Math, LazFileUtils,
  JwaPsApi, UConfig, UMain, UPluginDiagnostics, UExternalJson,
  UWindowPlacement, URemoteDisplay, fpjson;

function TToolsPanel.NewGroup(const ACaption: String): TGroupBox;
begin
  Result := TGroupBox.Create(Self);
  Result.Parent := Self;
  Result.Caption := ACaption;
end;

function TToolsPanel.NewLabel(AParent: TWinControl; const ACaption: String): TLabel;
begin
  Result := TLabel.Create(Self);
  Result.Parent := AParent;
  Result.Caption := ACaption;
  Result.AutoSize := False;
end;

function TToolsPanel.NewButton(AParent: TWinControl; const ACaption, AHint: String;
  AClick: TNotifyEvent): TButton;
begin
  Result := TButton.Create(Self);
  Result.Parent := AParent;
  Result.Caption := ACaption;
  Result.Hint := AHint;
  Result.ShowHint := True;
  Result.OnClick := AClick;
end;

constructor TToolsPanel.Create(AOwner: TComponent);
var Led: TToolLed;
begin
  inherited Create(AOwner);
  FPanelStarted := Now;
  BevelOuter := bvNone;
  Align := alClient;
  FBackupPaths := TStringList.Create;

  FProfileGroup := NewGroup('Active configuration');
  FIniPath := TStaticText.Create(Self);
  FIniPath.Parent := FProfileGroup;
  FIniPath.AutoSize := False;
  FIniPath.TabStop := False;
  FIniPath.Transparent := False;
  FIniPath.ParentColor := False;
  FIniPath.Color := clBtnFace;
  FIniPath.BorderStyle := sbsSingle;
  FIniPath.ShowAccelChar := False;
  FIniPath.ShowHint := True;
  FBuildInfo := NewLabel(FProfileGroup, '');
  for Led := Low(TToolLed) to High(TToolLed) do
  begin
    FLeds[Led] := TShape.Create(Self);
    FLeds[Led].Parent := FProfileGroup;
    FLeds[Led].Shape := stCircle;
    FLeds[Led].ShowHint := True;
    FLedLabels[Led] := NewLabel(FProfileGroup, '');
    FLedLabels[Led].ShowHint := True;
    SetLed(Led, tlsUnknown, 'Status not checked');
  end;

  FBackupGroup := NewGroup('Configuration backups');
  FAutoBackup := TCheckBox.Create(Self);
  FAutoBackup.Parent := FBackupGroup;
  FAutoBackup.Caption := 'Automatically back up on successful exit';
  FAutoBackup.AutoSize := False;
  FAutoBackup.Hint := 'This preference is saved when you click Apply or OK.';
  FAutoBackup.ShowHint := True;
  FBackupNote := NewLabel(FBackupGroup,
    'Backs up the saved INI. Keeps 10 automatic backups; manual backups are kept until deleted.');
  FBackupNote.WordWrap := True;
  FBackupNote.Font.Color := clGrayText;
  FCreate := NewButton(FBackupGroup, 'Back up now', 'Create a manual backup of the saved INI. Apply edits first if you want to include them.', BackupClick);
  FRestore := NewButton(FBackupGroup, 'Restore...', 'Restore the selected valid backup and restart this profile.', RestoreClick);
  FDelete := NewButton(FBackupGroup, 'Delete...', 'Delete the selected backup after confirmation.', DeleteClick);
  FFolder := NewButton(FBackupGroup, 'Open folder', 'Open the backup folder for this INI.', FolderClick);
  FRefreshBackups := NewButton(FBackupGroup, 'Refresh', 'Recheck saved backups.', RefreshBackups);
  FBackups := TListView.Create(Self);
  FBackups.Parent := FBackupGroup;
  FBackups.ViewStyle := vsReport;
  FBackups.ReadOnly := True;
  FBackups.RowSelect := True;
  FBackups.HideSelection := False;
  FBackups.Columns.Add.Caption := 'Created (local)';
  FBackups.Columns[0].Width := 130;
  FBackups.Columns.Add.Caption := 'Type';
  FBackups.Columns[1].Width := 75;
  FBackups.Columns.Add.Caption := 'Size';
  FBackups.Columns[2].Width := 68;
  FBackups.Columns.Add.Caption := 'Status';
  FBackups.Columns[3].Width := 100;
  FBackups.ShowHint := True;
  FBackups.OnSelectItem := UpdateBackupSelection;
  FBackupCount := NewLabel(FBackupGroup, '');
  FRestore.Enabled := False;
  FDelete.Enabled := False;

  FReportGroup := NewGroup('Diagnostic report');
  FRefreshReport := NewButton(FReportGroup, 'Refresh', 'Inspect installed plugins, display driver and support files.', RefreshReport);
  FCopyReport := NewButton(FReportGroup, 'Copy info', 'Copy the displayed report to the clipboard for a bug report.', CopyReport);
  FDiagnostics := NewButton(FReportGroup, 'Plugin tests...', 'Open the existing plugin support diagnostics and isolated health tests.', DiagnosticsClick);
  FVerifySkins := NewButton(FReportGroup, 'Verify skins', 'Check the skin folders, bitmaps, palette, icons and repeated row patterns in the background.', VerifySkinsClick);
  FSkinStatus := NewLabel(FReportGroup, '');
  FSkinStatus.Font.Color := clGrayText;
  FReport := TMemo.Create(Self);
  FReport.Parent := FReportGroup;
  FReport.ReadOnly := True;
  FReport.WordWrap := False;
  FReport.ScrollBars := ssBoth;
  FReport.Font.Name := 'Consolas';
  FReport.Font.Height := -12;
  FReportStatus := NewLabel(FReportGroup, 'Review the report before sharing.');
  FReportStatus.Font.Color := clGrayText;
  FCopyReport.Enabled := False;

  FLiveGroup := NewGroup('Live process status');
  FLiveInfo := NewLabel(FLiveGroup, '');
  FRemoteSendLed := TShape.Create(Self);
  FRemoteSendLed.Parent := FLiveGroup;
  FRemoteSendLed.Shape := stCircle;
  FRemoteSendLed.ShowHint := True;
  FRemoteSendLabel := NewLabel(FLiveGroup, 'Remote TX: 0 frames');
  FRemoteSendLabel.ShowHint := True;
  FRemoteReceiveLed := TShape.Create(Self);
  FRemoteReceiveLed.Parent := FLiveGroup;
  FRemoteReceiveLed.Shape := stCircle;
  FRemoteReceiveLed.ShowHint := True;
  FRemoteReceiveLabel := NewLabel(FLiveGroup, 'Remote RX: 0 frames');
  FRemoteReceiveLabel.ShowHint := True;
  FRemoteState := NewLabel(FLiveGroup, 'Remote display disabled');
  FRemoteState.ShowHint := True;
  FLiveTimer := TTimer.Create(Self);
  FLiveTimer.Enabled := False;
  FLiveTimer.Interval := 1000;
  FLiveTimer.OnTimer := LiveTick;
  FScanTimer := TTimer.Create(Self);
  FScanTimer.Enabled := False;
  FScanTimer.Interval := 150;
  FScanTimer.OnTimer := PollScans;
  Resize;
end;

destructor TToolsPanel.Destroy;
begin
  if Assigned(FLiveTimer) then FLiveTimer.Enabled := False;
  if Assigned(FScanTimer) then FScanTimer.Enabled := False;
  if Assigned(FBackupJob) then FBackupJob.Cancel;
  if Assigned(FReportJob) then FReportJob.Cancel;
  if Assigned(FSkinJob) then FSkinJob.Cancel;
  FBackupReference := nil;
  FReportReference := nil;
  FSkinReference := nil;
  if Assigned(FBackups) then FBackups.OnSelectItem := nil;
  FreeAndNil(FBackupPaths);
  inherited Destroy;
end;

procedure TToolsPanel.Resize;
var W, H, LeftWidth, RightWidth, BodyHeight, BackupWidth, ReportWidth, LedWidth, LedLeft: Integer;
    Led: TToolLed; ButtonWidth: Integer;
begin
  inherited Resize;
  if not Assigned(FLiveTimer) or FLayoutBusy then Exit;
  FLayoutBusy := True;
  try
    W := ClientWidth;
    H := ClientHeight;
    LeftWidth := Max(290, (W - 20) div 2);
    RightWidth := Max(1, W - LeftWidth - 20);
    BodyHeight := Max(210, H - 224);
    FProfileGroup.SetBounds(6, 8, Max(1, W - 12), 104);
    FIniPath.SetBounds(8, 3, FProfileGroup.ClientWidth - 16, 23);
    FBuildInfo.SetBounds(8, 31, FProfileGroup.ClientWidth - 16, 20);
    LedWidth := Max(1, (FProfileGroup.ClientWidth - 16) div 4);
    for Led := Low(TToolLed) to High(TToolLed) do
    begin
      LedLeft := 8 + Ord(Led) * LedWidth;
      FLeds[Led].SetBounds(LedLeft, 57, 13, 13);
      FLedLabels[Led].SetBounds(LedLeft + 18, 54, Max(1, LedWidth - 20), 20);
    end;
    FBackupGroup.SetBounds(6, 120, LeftWidth, BodyHeight);
    FReportGroup.SetBounds(14 + LeftWidth, 120, RightWidth, BodyHeight);
    BackupWidth := FBackupGroup.ClientWidth;
    ReportWidth := FReportGroup.ClientWidth;
    FAutoBackup.SetBounds(8, 3, BackupWidth - 16, 22);
    FBackupNote.SetBounds(8, 30, BackupWidth - 16, 38);
    ButtonWidth := Min(100, Max(80, (BackupWidth - 28) div 3));
    FCreate.SetBounds(8, 72, ButtonWidth, 28);
    FRestore.SetBounds(14 + ButtonWidth, 72, ButtonWidth, 28);
    FDelete.SetBounds(20 + 2 * ButtonWidth, 72, ButtonWidth, 28);
    FFolder.SetBounds(8, 106, ButtonWidth, 28);
    FRefreshBackups.SetBounds(14 + ButtonWidth, 106, ButtonWidth, 28);
    FBackups.SetBounds(8, 142, BackupWidth - 16, Max(35, FBackupGroup.ClientHeight - 172));
    FBackups.Columns[0].Width := Max(116, FBackups.ClientWidth - 212);
    FBackups.Columns[1].Width := 53;
    FBackups.Columns[2].Width := 67;
    FBackups.Columns[3].Width := 92;
    FBackupCount.SetBounds(8, FBackupGroup.ClientHeight - 25, BackupWidth - 16, 20);
    ButtonWidth := Min(100, Max(80, (ReportWidth - 28) div 3));
    FRefreshReport.SetBounds(8, 4, ButtonWidth, 28);
    FCopyReport.SetBounds(14 + ButtonWidth, 4, ButtonWidth, 28);
    FDiagnostics.SetBounds(20 + 2 * ButtonWidth, 4, ButtonWidth, 28);
    FVerifySkins.SetBounds(8, 38, ButtonWidth, 28);
    FSkinStatus.SetBounds(14 + ButtonWidth, 42, Max(1, ReportWidth - ButtonWidth - 22), 20);
    FReport.SetBounds(8, 74, ReportWidth - 16, Max(40, FReportGroup.ClientHeight - 103));
    FReportStatus.SetBounds(8, FReportGroup.ClientHeight - 24, ReportWidth - 16, 20);
    FLiveGroup.SetBounds(6, 128 + BodyHeight, Max(1, W - 12), 88);
    FLiveInfo.SetBounds(8, 5, FLiveGroup.ClientWidth - 16, 24);
    LedWidth := Max(1, (FLiveGroup.ClientWidth - 16) div 3);
    FRemoteSendLed.SetBounds(8, 36, 13, 13);
    FRemoteSendLabel.SetBounds(26, 33, LedWidth - 20, 25);
    FRemoteReceiveLed.SetBounds(8 + LedWidth, 36, 13, 13);
    FRemoteReceiveLabel.SetBounds(26 + LedWidth, 33, LedWidth - 20, 25);
    FRemoteState.SetBounds(8 + 2 * LedWidth, 33, LedWidth - 4, 25);
  finally
    FLayoutBusy := False;
  end;
end;

procedure TToolsPanel.LoadSettings;
begin
  if Assigned(config) then FAutoBackup.Checked := config.AutoConfigBackup;
end;

procedure TToolsPanel.ApplySettings;
begin
  if Assigned(config) then config.AutoConfigBackup := FAutoBackup.Checked;
end;

procedure TToolsPanel.Activate;
begin
  if FActive or not Assigned(config) then Exit;
  FActive := True;
  FDiagnostics.Enabled := Assigned(LCDSmartieDisplayForm);
  FIniPath.Caption := config.FileName;
  FIniPath.Hint := config.FileName;
  FBuildInfo.Caption := 'LCD Smartie ' + GetFmtFileVersion +
    '  |  ' + IntToStr(SizeOf(Pointer) * 8) + '-bit';
  if not SameText(FProfilePath, config.FileName) then
  begin
    FProfilePath := config.FileName;
    FBackups.Items.Clear;
    FBackupPaths.Clear;
    FReportText := '';
    FSkinText := '';
    FBackupReportText := '';
    FReportReady := False;
    UpdateReportMemo;
    RefreshBackups(nil);
    RefreshReport(nil);
  end
  else
  begin
    // Reuse a completed report while the next snapshot is prepared.
    if FBackupJob = nil then RefreshBackups(nil);
    if FReportJob = nil then RefreshReport(nil);
  end;
  LiveTick(nil);
  PollScans(nil);
  FLiveTimer.Enabled := True;
end;

procedure TToolsPanel.Deactivate;
begin
  FActive := False;
  FLiveTimer.Enabled := False;
  FScanTimer.Enabled := False;
end;

function BackupDate(const Name: String): String;
var D: TDateTime;
begin
  Result := Name;
  try
    D := EncodeDateTime(StrToInt(Copy(Name, 1, 4)), StrToInt(Copy(Name, 5, 2)),
      StrToInt(Copy(Name, 7, 2)), StrToInt(Copy(Name, 10, 2)),
      StrToInt(Copy(Name, 12, 2)), StrToInt(Copy(Name, 14, 2)), 0);
    Result := FormatDateTime('yyyy-mm-dd hh:nn:ss', UniversalTimeToLocal(D));
  except
    // Older manually copied files may not have a generated timestamp.
  end;
end;

procedure TToolsPanel.RefreshBackups(Sender: TObject);
begin
  if not Assigned(config) then Exit;
  if Assigned(FBackupJob) then FBackupJob.Cancel;
  FBackupJob := TToolsScanJob.Create(tskBackups);
  FBackupReference := FBackupJob;
  FBackupJob.BackupDirectory := IncludeTrailingPathDelimiter(ConfigBackupDirectory(config.FileName));
  FBackupCount.Caption := 'Checking backups...';
  FRestore.Enabled := False;
  FDelete.Enabled := False;
  FBackupJob.Start;
  FScanTimer.Enabled := FActive;
end;

function ValidBackupStatus(const Status: String): Boolean;
begin
  Result := (Status = 'Valid') or (Status = 'Default-like') or (Status = 'Default-size');
end;

procedure TToolsPanel.PopulateBackups(Job: TToolsScanJob);
var I, ValidCount, DefaultCount: Integer; Item: TListItem;
    Name, Status, SizeText, Kind: String; Bytes: Int64; Report: TStringList;
begin
  Report := TStringList.Create;
  FBackups.Items.BeginUpdate;
  try
    FBackups.Items.Clear;
    FBackupPaths.Assign(Job.BackupPaths);
    ValidCount := 0;
    DefaultCount := 0;
    Report.Add('Configuration backups');
    if Job.DefaultBackupSize >= 0 then
      Report.Add('Fresh default INI size: ' + IntToStr(Job.DefaultBackupSize) + ' bytes');
    Report.Add('Default-like: no screen content, enabled screens, display driver or actions. Default-size: exact byte-size match only.');
    for I := 0 to Job.BackupPaths.Count - 1 do
    begin
      Name := ExtractFileName(Job.BackupPaths[I]);
      Item := FBackups.Items.Add;
      Item.Caption := BackupDate(Name);
      if Pos('_manual_', Name) > 0 then Kind := 'Manual' else Kind := 'Auto';
      Item.SubItems.Add(Kind);
      Bytes := StrToInt64Def(Job.BackupSizes[I], -1);
      if Bytes >= 0 then SizeText := Format('%.1f KB', [Bytes / 1024]) else SizeText := 'Unknown';
      Item.SubItems.Add(SizeText);
      Status := Job.BackupStatuses[I];
      Item.SubItems.Add(Status);
      if ValidBackupStatus(Status) then Inc(ValidCount);
      if (Status = 'Default-like') or (Status = 'Default-size') then Inc(DefaultCount);
      Report.Add(Name + ' | ' + Kind + ' | ' + Job.BackupSizes[I] + ' bytes | ' + Status);
    end;
    FBackupCount.Caption := Format('%d backups | %d valid | %d default warnings', [Job.BackupPaths.Count, ValidCount, DefaultCount]);
    FBackupReportText := Report.Text;
    if FBackups.Items.Count > 0 then FBackups.Items[0].Selected := True;
  finally
    FBackups.Items.EndUpdate;
    Report.Free;
  end;
  UpdateReportMemo;
end;

function TToolsPanel.SelectedBackup: String;
var I: Integer;
begin
  Result := '';
  if not Assigned(FBackups.Selected) then Exit;
  I := FBackups.Selected.Index;
  if (I >= 0) and (I < FBackupPaths.Count) then Result := FBackupPaths[I];
end;

procedure TToolsPanel.UpdateBackupSelection(Sender: TObject; Item: TListItem; Selected: Boolean);
begin
  FDelete.Enabled := (FBackupJob = nil) and (SelectedBackup <> '');
  FRestore.Enabled := Assigned(LCDSmartieDisplayForm) and FDelete.Enabled and Assigned(FBackups.Selected) and
    (FBackups.Selected.SubItems.Count >= 3) and ValidBackupStatus(FBackups.Selected.SubItems[2]);
  if Assigned(FBackups.Selected) and (FBackups.Selected.SubItems.Count >= 3) then
    FBackups.Hint := SelectedBackup + LineEnding + FBackups.Selected.SubItems[1] + ' | ' + FBackups.Selected.SubItems[2]
  else FBackups.Hint := 'Default-like backups have no screens, display driver or actions. Default-size means the file size matches a new default INI.';
end;

procedure TToolsPanel.BackupClick(Sender: TObject);
begin
  try
    BackUpConfig(config.FileName, True);
    RefreshBackups(nil);
  except on E: Exception do ShowMessage('Backup failed. ' + E.Message); end;
end;

procedure TToolsPanel.RestoreClick(Sender: TObject);
var Path, WarningText: String;
begin
  Path := SelectedBackup;
  if Path = '' then Exit;
  WarningText := '';
  if FBackups.Selected.SubItems[2] <> 'Valid' then
    WarningText := LineEnding + LineEnding + 'This backup is marked ' + FBackups.Selected.SubItems[2] + '. Check that it is the backup you intend to restore.';
  if MessageDlg('Restore selected backup', 'Restore ' + ExtractFileName(Path) +
    ' to the active configuration?' + LineEnding + config.FileName + LineEnding + LineEnding +
    'The current saved INI will be preserved. Smartie will restart with the restored settings. Unsaved Setup edits will be discarded.' + WarningText,
    mtConfirmation, [mbYes, mbCancel], 0) <> mrYes then Exit;
  try
    LCDSmartieDisplayForm.RestoreActiveConfig(Path);
  except on E: Exception do ShowMessage('Restore failed. ' + E.Message); end;
end;

procedure TToolsPanel.DeleteClick(Sender: TObject);
var Path: String;
begin
  Path := SelectedBackup;
  if Path = '' then Exit;
  if MessageDlg('Delete backup', 'Delete this backup?' + LineEnding + ExtractFileName(Path),
    mtConfirmation, [mbYes, mbCancel], 0) <> mrYes then Exit;
  if not SysUtils.DeleteFile(Path) then ShowMessage('Could not delete the selected backup.');
  RefreshBackups(nil);
end;

procedure TToolsPanel.FolderClick(Sender: TObject);
var Dir: String;
begin
  Dir := ConfigBackupDirectory(config.FileName);
  if not ForceDirectories(Dir) then
  begin ShowMessage('Could not open the backup directory.'); Exit; end;
  ShellExecuteW(0, nil, PWideChar(UTF8Decode(Dir)), nil, nil, SW_SHOWNORMAL);
end;

function TToolsPanel.BuildReportHeader: String;
var Report: TStringList; OS: TOSVersionInfo; Info: TJSONObject;
begin
  Report := TStringList.Create;
  try
    Report.Add('LCD Smartie diagnostic report');
    Report.Add('Generated: ' + FormatDateTime('yyyy-mm-dd hh:nn:ss', Now));
    Report.Add('Version: ' + GetFmtFileVersion);
    if SizeOf(Pointer) = 8 then Report.Add('Architecture: x64') else Report.Add('Architecture: x86');
    FillChar(OS, SizeOf(OS), 0);
    OS.dwOSVersionInfoSize := SizeOf(OS);
    if GetVersionEx(OS) then Report.Add(Format('Windows: %d.%d.%d', [OS.dwMajorVersion, OS.dwMinorVersion, OS.dwBuildNumber]));
    Report.Add('Executable: ' + Application.ExeName);
    Report.Add('Active INI: ' + config.FileName);
    Report.Add('Automatic backups: ' + BoolToStr(config.AutoConfigBackup, True));
    Report.Add('Backup folder: ' + ConfigBackupDirectory(config.FileName));
    Report.Add('Display: ' + Format('%d rows x %d characters', [config.Height, config.Width]));
    Report.Add('Display driver: ' + config.DisplayDLLName);
    Report.Add('External control (Registry): ' + BoolToStr(config.DirectEnabled, True));
    Report.Add('Registry screen/theme permissions: ' + BoolToStr(config.ExternalScreens, True) + ' / ' + BoolToStr(config.ExternalThemes, True));
    Report.Add('External control (JSON): ' + BoolToStr(config.JsonEnabled, True));
    Report.Add('JSON screen/theme permissions: ' + BoolToStr(config.JsonScreens, True) + ' / ' + BoolToStr(config.JsonThemes, True));
    Report.Add('JSON input: ' + JsonInputPath);
    Report.Add('JSON feedback: ' + JsonFeedbackPath);
    Report.Add('JSON status: ' + JsonInputStatus);
    Report.Add(Format('Refresh interval: %d ms', [config.refreshRate]));
    Report.Add(FLiveInfo.Caption);
    if Assigned(LCDSmartieDisplayForm) then
    begin
      Info := LCDSmartieDisplayForm.MirrorStatus;
      try
        Report.Add('Remote display: ' + Info.Get('State', 'Disabled'));
        Report.Add('Remote display detail: ' + Info.Get('Detail', ''));
        Report.Add('Remote display receivers: ' + IntToStr(Info.Get('Clients', 0)));
        Report.Add('Remote TX: ' + MirrorFlowDetail(Info, True));
        Report.Add('Remote RX: ' + MirrorFlowDetail(Info, False));
        if Info.Get('Width', 0) > 0 then
          Report.Add(Format('Remote source dimensions: %dx%d', [Info.Get('Width', 0), Info.Get('Height', 0)]));
      finally Info.Free; end;
    end;
    Result := Report.Text;
  finally Report.Free; end;
end;

procedure TToolsPanel.RefreshReport(Sender: TObject);
begin
  if not Assigned(config) then Exit;
  if Assigned(FReportJob) then FReportJob.Cancel;
  FReportJob := TToolsScanJob.Create(tskReport);
  FReportReference := FReportJob;
  FReportJob.Root := IncludeTrailingPathDelimiter(ExtractFilePath(Application.ExeName));
  FReportJob.Driver := config.DisplayDLLName;
  FReportJob.ActiveIni := config.FileName;
  SetLed(tlIni, tlsChecking, 'Validating active INI');
  SetLed(tlHosts, tlsChecking, 'Inspecting helper executables');
  SetLed(tlSupport, tlsChecking, 'Inspecting support files');
  LiveTick(nil);
  FReportJob.Header := BuildReportHeader;
  if Assigned(LCDSmartieDisplayForm) and Assigned(LCDSmartieDisplayForm.Data) then
    FReportJob.StatusAvailable := LCDSmartieDisplayForm.Data.TryPluginStatusSnapshot(FReportJob.PluginStatuses);
  if FReportText = '' then FReportText := FReportJob.Header + LineEnding + 'Inspecting plugin and support files...';
  UpdateReportMemo;
  FReportStatus.Caption := 'Preparing report in background...';
  FReportJob.Start;
  FScanTimer.Enabled := FActive;
end;

procedure TToolsPanel.VerifySkinsClick(Sender: TObject);
var SkinDirectory: String;
begin
  if Assigned(FSkinJob) or not Assigned(config) then Exit;
  SkinDirectory := 'skins';
  if Assigned(LCDSmartieDisplayForm) then SkinDirectory := LCDSmartieDisplayForm.sSkinDir
  else if not DirectoryExists(ExtractFilePath(Application.ExeName) + SkinDirectory) then SkinDirectory := 'images';
  FSkinJob := TToolsScanJob.Create(tskSkins);
  FSkinReference := FSkinJob;
  FSkinJob.SkinRoot := IncludeTrailingPathDelimiter(ExtractFilePath(Application.ExeName) + SkinDirectory);
  FSkinJob.ActiveSkin := config.sSkinPath;
  FSkinJob.MaxRows := MaxLines;
  FSkinStatus.Caption := 'Scanning skins...';
  FVerifySkins.Enabled := False;
  FSkinJob.Start;
  FScanTimer.Enabled := FActive;
end;

procedure TToolsPanel.UpdateReportMemo;
begin
  FReport.Text := FReportText;
  if FBackupReportText <> '' then FReport.Text := FReport.Text + LineEnding + FBackupReportText;
  if FSkinText <> '' then FReport.Text := FReport.Text + LineEnding + FSkinText;
  FCopyReport.Enabled := FReportReady;
end;

procedure TToolsPanel.PollScans(Sender: TObject);
begin
  if Assigned(FBackupJob) and FBackupJob.Done then
  begin
    if FBackupJob.ErrorText = '' then PopulateBackups(FBackupJob)
    else FBackupCount.Caption := 'Backup scan failed: ' + FBackupJob.ErrorText;
    FBackupJob := nil;
    FBackupReference := nil;
    UpdateBackupSelection(nil, FBackups.Selected, Assigned(FBackups.Selected));
  end;
  if Assigned(FReportJob) and FReportJob.Done then
  begin
    UpdateScanLeds(FReportJob);
    if FReportJob.ErrorText = '' then
    begin
      FReportText := FReportJob.ResultText;
      FReportReady := True;
      FReportStatus.Caption := 'Review the report before sharing.';
      UpdateReportMemo;
    end
    else FReportStatus.Caption := 'Report failed: ' + FReportJob.ErrorText;
    FReportJob := nil;
    FReportReference := nil;
  end;
  if Assigned(FSkinJob) and FSkinJob.Done then
  begin
    if FSkinJob.ErrorText = '' then
    begin
      FSkinText := FSkinJob.ResultText;
      FSkinStatus.Caption := 'Skin report ready';
      UpdateReportMemo;
      FReport.SelStart := Length(FReportText) + Length(LineEnding) + Length(FBackupReportText) + Length(LineEnding);
      if FReport.HandleAllocated then SendMessage(FReport.Handle, EM_SCROLLCARET, 0, 0);
    end
    else FSkinStatus.Caption := 'Skin scan failed';
    FSkinJob := nil;
    FSkinReference := nil;
    FVerifySkins.Enabled := True;
  end;
  FScanTimer.Enabled := FActive and (Assigned(FBackupJob) or Assigned(FReportJob) or Assigned(FSkinJob));
end;

procedure TToolsPanel.CopyReport(Sender: TObject);
begin
  Clipboard.AsText := FReport.Text;
  FReportStatus.Caption := 'Diagnostic report copied.';
end;

procedure TToolsPanel.DiagnosticsClick(Sender: TObject);
var Dialog: TPluginDiagnosticsForm;
begin
  Dialog := TPluginDiagnosticsForm.CreateDiagnostics(Self, LCDSmartieDisplayForm.Data);
  try
    RestoreWindowBounds(Dialog, GetParentForm(Self), UnsetWindowPosition, UnsetWindowPosition, Dialog.Width, Dialog.Height);
    Dialog.ShowModal;
  finally Dialog.Free; end;
end;

procedure TToolsPanel.SetLed(Which: TToolLed; State: TToolLedState; const Detail: String);
const
  Names: array[TToolLed] of String = ('Smartie', 'INI', 'Hosts', 'Support files');
  States: array[TToolLedState] of String = ('Unknown', 'Checking', 'OK', 'Issue');
var Colour: TColor;
begin
  case State of
    tlsChecking: Colour := RGB(45, 115, 215);
    tlsOK: Colour := RGB(39, 160, 79);
    tlsError: Colour := RGB(205, 55, 55);
  else Colour := RGB(150, 150, 150);
  end;
  FLeds[Which].Brush.Color := Colour;
  FLeds[Which].Pen.Color := Colour;
  FLedLabels[Which].Caption := Names[Which] + ': ' + States[State];
  FLeds[Which].Hint := Detail;
  FLedLabels[Which].Hint := Detail;
end;

procedure TToolsPanel.UpdateScanLeds(Job: TToolsScanJob);
  procedure SetFileLed(Which: TToolLed; Checked, Problems: Integer);
  var Detail: String;
  begin
    Detail := Format('%d applicable files inspected; %d issue(s). File checks only. Use Plugin tests for execution tests.', [Checked, Problems]);
    if Checked = 0 then SetLed(Which, tlsUnknown, 'No applicable results')
    else if Problems > 0 then SetLed(Which, tlsError, Detail)
    else SetLed(Which, tlsOK, Detail);
  end;
begin
  if not Job.IniChecked then SetLed(tlIni, tlsUnknown, 'INI could not be checked')
  else if Job.IniValid then SetLed(tlIni, tlsOK, 'The active INI file passed configuration validation')
  else SetLed(tlIni, tlsError, Job.IniError);
  SetFileLed(tlHosts, Job.HostsChecked, Job.HostsProblems);
  SetFileLed(tlSupport, Job.SupportChecked, Job.SupportProblems);
end;

procedure TToolsPanel.LiveTick(Sender: TObject);
var Creation, ExitTime, Kernel, UserTime: TFileTime; Tick, CPU: QWord;
    SystemInfo: TSystemInfo; Counters: TProcessMemoryCounters; CPULabel, MemLabel: String;
    Uptime: TDateTime; Info: TJSONObject; Colour: TColor; Role: Integer;
  function FileTimeValue(const Value: TFileTime): QWord;
  begin Result := (QWord(Value.dwHighDateTime) shl 32) or Value.dwLowDateTime; end;
begin
  if not Assigned(LCDSmartieDisplayForm) then SetLed(tlSmartie, tlsUnknown, 'Runtime unavailable')
  else if LCDSmartieDisplayForm.DisplayError then SetLed(tlSmartie, tlsError, 'Smartie reported a display error')
  else if Assigned(LCDSmartieDisplayForm.Data) then SetLed(tlSmartie, tlsOK, 'Smartie runtime is running')
  else SetLed(tlSmartie, tlsUnknown, 'Runtime unavailable');
  Tick := GetTickCount64;
  CPULabel := 'Sampling...';
  if GetProcessTimes(GetCurrentProcess, Creation, ExitTime, Kernel, UserTime) then
  begin
    CPU := FileTimeValue(Kernel) + FileTimeValue(UserTime);
    if (FLastTick > 0) and (Tick > FLastTick) and (CPU >= FLastCPU) then
    begin
      GetSystemInfo(SystemInfo);
      CPULabel := Format('%.1f%%', [(CPU - FLastCPU) / ((Tick - FLastTick) * 100.0 * Max(1, SystemInfo.dwNumberOfProcessors))]);
    end;
    FLastTick := Tick;
    FLastCPU := CPU;
  end;
  FillChar(Counters, SizeOf(Counters), 0);
  Counters.cb := SizeOf(Counters);
  MemLabel := 'Unavailable';
  if GetProcessMemoryInfo(GetCurrentProcess, Counters, SizeOf(Counters)) then
    MemLabel := Format('%.1f MB', [Counters.WorkingSetSize / 1048576]);
  if Assigned(LCDSmartieDisplayForm) then Uptime := Now - LCDSmartieDisplayForm.StartTime
  else Uptime := Now - FPanelStarted;
  FLiveInfo.Caption := 'Smartie CPU: ' + CPULabel + '     |     RAM: ' + MemLabel +
    '     |     Uptime: ' + IntToStr(Trunc(Uptime)) + 'd ' + FormatDateTime('hh:nn:ss', Uptime);
  Role := 0;
  if Assigned(config) then Role := config.MirrorRole;
  if Assigned(LCDSmartieDisplayForm) then Info := LCDSmartieDisplayForm.MirrorStatus
  else Info := TJSONObject.Create;
  try
    Colour := MirrorFlowColor(Info, True, Role);
    FRemoteSendLed.Brush.Color := Colour;
    FRemoteSendLed.Pen.Color := Colour;
    FRemoteSendLabel.Caption := 'Remote TX: ' + MirrorFlowText(Info, True);
    FRemoteSendLabel.Hint := MirrorFlowDetail(Info, True);
    FRemoteSendLed.Hint := FRemoteSendLabel.Hint;
    Colour := MirrorFlowColor(Info, False, Role);
    FRemoteReceiveLed.Brush.Color := Colour;
    FRemoteReceiveLed.Pen.Color := Colour;
    FRemoteReceiveLabel.Caption := 'Remote RX: ' + MirrorFlowText(Info, False);
    FRemoteReceiveLabel.Hint := MirrorFlowDetail(Info, False);
    FRemoteReceiveLed.Hint := FRemoteReceiveLabel.Hint;
    FRemoteState.Caption := 'Remote: ' + Info.Get('State', 'Disabled');
    if Role = 1 then FRemoteState.Caption := FRemoteState.Caption + ' | ' + IntToStr(Info.Get('Clients', 0)) + ' receivers';
    FRemoteState.Hint := Info.Get('Detail', '');
  finally Info.Free; end;
end;

end.
