unit UToolsScan;

{$mode Delphi}

interface

uses Classes, SysUtils;

type
  TToolsScanKind = (tskBackups, tskReport, tskSkins);
  // The form and worker each own a reference. A closing form never waits for disk IO.
  TToolsScanJob = class(TInterfacedObject)
  private
    FDone, FCancelled: LongInt;
  public
    Kind: TToolsScanKind;
    Root, BackupDirectory, Header, Driver, ActiveSkin, SkinRoot, ActiveIni: String;
    MaxRows: Integer;
    StatusAvailable, IniChecked, IniValid: Boolean;
    IniError: String;
    HostsChecked, HostsProblems, SupportChecked, SupportProblems: Integer;
    PluginStatuses, BackupPaths, BackupStatuses, BackupSizes: TStringList;
    DefaultBackupSize: Int64;
    ResultText, ErrorText: String;
    constructor Create(AKind: TToolsScanKind);
    destructor Destroy; override;
    procedure Start;
    procedure Cancel;
    function Done: Boolean;
    function Cancelled: Boolean;
  end;

implementation

uses Windows, LazFileUtils, UConfig, UMain, UPluginSupport, UPluginCatalog, USkinDiagnostics;

type
  TToolsScanThread = class(TThread)
  private
    FJob: TToolsScanJob;
    FJobReference: IInterface;
    procedure ScanBackups;
    procedure ScanReport;
  protected
    procedure Execute; override;
  public
    constructor Create(Job: TToolsScanJob);
  end;

constructor TToolsScanJob.Create(AKind: TToolsScanKind);
begin
  inherited Create;
  Kind := AKind;
  PluginStatuses := TStringList.Create;
  PluginStatuses.NameValueSeparator := #1;
  PluginStatuses.CaseSensitive := False;
  BackupPaths := TStringList.Create;
  BackupStatuses := TStringList.Create;
  BackupSizes := TStringList.Create;
  DefaultBackupSize := -1;
end;

destructor TToolsScanJob.Destroy;
begin
  BackupSizes.Free;
  BackupStatuses.Free;
  BackupPaths.Free;
  PluginStatuses.Free;
  inherited Destroy;
end;

procedure TToolsScanJob.Start;
begin
  TToolsScanThread.Create(Self);
end;

procedure TToolsScanJob.Cancel;
begin
  InterlockedExchange(FCancelled, 1);
end;

function TToolsScanJob.Cancelled: Boolean;
begin
  Result := InterlockedCompareExchange(FCancelled, 0, 0) <> 0;
end;

function TToolsScanJob.Done: Boolean;
begin
  Result := InterlockedCompareExchange(FDone, 0, 0) <> 0;
end;

constructor TToolsScanThread.Create(Job: TToolsScanJob);
begin
  inherited Create(True);
  FJob := Job;
  FJobReference := Job;
  FreeOnTerminate := True;
  Start;
end;

function DefaultConfigSize: Int64;
var Candidate: TConfig; ID: TGUID; Path: String;
begin
  Result := -1;
  if CreateGUID(ID) <> 0 then Exit;
  Path := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'smartie-default-' + GUIDToString(ID) + '.ini';
  try
    Candidate := TConfig.Create(Path);
    try
      Candidate.CreateDefaults;
      Result := FileSizeUTF8(Path);
    finally Candidate.Free; end;
  except
    Result := -1;
  end;
  DeleteFileUTF8(Path);
end;

function IsDefaultLike(Candidate: TConfig): Boolean;
var Screen, Row: Integer;
begin
  if (Candidate.DisplayDLLName <> '') or (Candidate.TotalActions > 0) then Exit(False);
  for Screen := 1 to MaxScreens do
  begin
    if Candidate.Screen[Screen].settings.enabled then Exit(False);
    for Row := 1 to MaxLines do
      if Trim(Candidate.Screen[Screen].line[Row].text) <> '' then Exit(False);
  end;
  Result := True;
end;

procedure TToolsScanThread.ScanBackups;
var Names: TStringList; I: Integer; Path, Status: String; Bytes: Int64; Candidate: TConfig;
begin
  Names := TStringList.Create;
  try
    ListConfigBackups(FJob.BackupDirectory, Names);
    if (Names.Count > 0) and not FJob.Cancelled then FJob.DefaultBackupSize := DefaultConfigSize;
    for I := Names.Count - 1 downto 0 do
    begin
      if FJob.Cancelled then Exit;
      Path := FJob.BackupDirectory + Names[I];
      FJob.BackupPaths.Add(Path);
      Bytes := FileSizeUTF8(Path);
      FJob.BackupSizes.Add(IntToStr(Bytes));
      Status := 'Unreadable';
      try
        Candidate := TConfig.Create(Path);
        try
          if not Candidate.Load then Status := 'Invalid'
          else if IsDefaultLike(Candidate) then Status := 'Default-like'
          else if (FJob.DefaultBackupSize >= 0) and (Bytes = FJob.DefaultBackupSize) then Status := 'Default-size'
          else Status := 'Valid';
        finally Candidate.Free; end;
      except Status := 'Unreadable'; end;
      FJob.BackupStatuses.Add(Status);
    end;
  finally Names.Free; end;
end;

procedure TToolsScanThread.ScanReport;
var Names, Report: TStringList; Root, FileName, Protocol, Status, Category: String;
    Search: TSearchRec; Info: TPluginFileInfo; Support: TSupportFiles; I: Integer;
  procedure AddFiles(const Folder, Pattern: String; PluginFiles: Boolean);
  var Path, RuntimeStatus: String; I, StatusIndex: Integer;
  begin
    Names.Clear;
    if FindFirst(Folder + Pattern, faAnyFile, Search) = 0 then
    try
      repeat
        if FJob.Cancelled then Exit;
        if (Search.Attr and faDirectory) = 0 then Names.Add(Search.Name);
      until FindNext(Search) <> 0;
    finally SysUtils.FindClose(Search); end;
    Names.Sort;
    for I := 0 to Names.Count - 1 do
    begin
      if FJob.Cancelled then Exit;
      FileName := Names[I];
      Path := Folder + FileName;
      if PluginFiles then
      begin
        Info := InspectPluginFile(Path);
        case Info.Kind of
          pfFunctional: Category := 'Plugin';
          pfSupport: Category := 'Supporting library';
        else Category := 'Unknown'; end;
        case Info.Protocol of
          ppV1: Protocol := 'V1';
          ppV2: Protocol := 'V2';
        else Protocol := 'API unknown'; end;
        if Info.Kind = pfSupport then Status := Category
        else
        begin
          RuntimeStatus := 'Runtime status busy or unavailable';
          if FJob.StatusAvailable then
          begin
            StatusIndex := FJob.PluginStatuses.IndexOfName(FileName);
            if StatusIndex >= 0 then RuntimeStatus := FJob.PluginStatuses.ValueFromIndex[StatusIndex]
            else RuntimeStatus := 'Not loaded';
          end;
          Status := Category + ' | ' + Protocol + ' | ' + RuntimeStatus;
        end;
        Report.Add(FileName + ' | ' + Status + ' | Version ' + FileVersion(Path));
      end
      else Report.Add(FileName + ' | Version ' + FileVersion(Path));
    end;
    if Names.Count = 0 then Report.Add('(none)');
  end;
begin
  Root := FJob.Root;
  Names := TStringList.Create;
  Report := TStringList.Create;
  try
    Report.Text := FJob.Header;
    if FJob.ActiveIni <> '' then
    begin
      FJob.IniValid := ValidConfigBackup(FJob.ActiveIni, FJob.IniError);
      FJob.IniChecked := True;
      if FJob.IniValid then Report.Add('Active INI validation: Valid')
      else Report.Add('Active INI validation: ' + FJob.IniError);
    end;
    if FJob.Cancelled then Exit;
    if FJob.Driver <> '' then
      if FileExists(Root + 'displays\' + FJob.Driver) then
        Report.Add('Display driver version: ' + FileVersion(Root + 'displays\' + FJob.Driver))
      else Report.Add('Display driver file missing');
    Report.Add('');
    Report.Add('Installed plugins and libraries');
    AddFiles(Root + 'plugins\', '*.dll', True);
    if FJob.Cancelled then Exit;
    Report.Add('');
    Report.Add('Display driver files');
    AddFiles(Root + 'displays\', '*.dll', False);
    if FJob.Cancelled then Exit;
    Report.Add('');
    Report.Add('Installation DLL files');
    AddFiles(Root, '*.dll', False);
    if FJob.Cancelled then Exit;
    Report.Add('');
    Support := ScanPluginSupport(Root);
    for I := 0 to High(Support) do
      with Support[I] do
      begin
        // Uninstalled optional components and runtime registry entries do not fail a file check.
        if (Status = 'Not applicable') or (Status = 'Runtime check') or
           (Status = 'Not needed') or (Status = 'Optional / absent') then Continue;
        if (Kind in [sfHost, sfModernHost]) or
           ((Kind = sfLegacy) and SameText(ExtractFileExt(RelativePath), '.exe')) then
        begin
          Inc(FJob.HostsChecked);
          if not Valid then Inc(FJob.HostsProblems);
        end
        else
        begin
          Inc(FJob.SupportChecked);
          if not Valid then Inc(FJob.SupportProblems);
        end;
      end;
    Report.Add(SupportReport(Root, Support));
    Report.Add('');
    Report.Add('Remote display helper');
    Inc(FJob.HostsChecked);
    FileName := Root + 'RemoteDisplay\SmartieRemoteDisplay.exe';
    if FileExists(FileName) then
      Report.Add('SmartieRemoteDisplay.exe | Present | Version ' + FileVersion(FileName) +
        ' | ' + IntToStr(FileSizeUTF8(FileName)) + ' bytes')
    else
    begin
      Inc(FJob.HostsProblems);
      Report.Add('SmartieRemoteDisplay.exe | Missing');
    end;
    FJob.ResultText := Report.Text;
  finally
    Report.Free;
    Names.Free;
  end;
end;

procedure TToolsScanThread.Execute;
begin
  try
    try
      case FJob.Kind of
        tskBackups: ScanBackups;
        tskReport: ScanReport;
        tskSkins: FJob.ResultText := ScanSkinIntegrity(FJob.SkinRoot, FJob.ActiveSkin,
          FJob.MaxRows, FJob.Cancelled);
      end;
    except on E: Exception do FJob.ErrorText := E.Message; end;
  finally InterlockedExchange(FJob.FDone, 1); end;
end;

end.
