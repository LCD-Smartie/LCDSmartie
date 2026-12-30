unit UDataPerf;

{$MODE Delphi}

interface

uses DataThread, UConfig, UPerfCounters, SysUtils, JwaPdh;

type
  TPerfDataThread = class(TDataThread)
  private
    FQuery: PDH_HQUERY;
    FHandles: array[1..MaxPerfCounters] of PDH_HCOUNTER;
    FSettings: TPerfSettingsArray;
    FReadings: TPerfReadings;
    FPublishedSettings: TPerfSettingsArray;
    FLastSample, FLastRetry: QWord;
    FInitialized, FHasSettings: Boolean;
    procedure SetupQuery(const Settings: TPerfSettingsArray);
  protected
    function AllowRefresh: Boolean; override;
    procedure DoUpdate; override;
  public
    constructor Create;
    destructor Destroy; override;
    procedure ResolveVariables(var Line: String); override;
  end;

implementation

uses UUtils, Windows, StrUtils;

constructor TPerfDataThread.Create;
begin
  inherited Create(1200);
end;

destructor TPerfDataThread.Destroy;
begin
  PerfCloseQuery(FQuery);
  inherited;
end;

function TPerfDataThread.AllowRefresh: Boolean;
begin
  Result := True;
end;

procedure TPerfDataThread.SetupQuery(const Settings: TPerfSettingsArray);
var I: Integer; Status: DWORD; Readings: TPerfReadings;
begin
  PerfCloseQuery(FQuery);
  Readings := Default(TPerfReadings);
  FillChar(FHandles, SizeOf(FHandles), 0);
  FSettings := Settings;
  FInitialized := True;
  FLastSample := 0;
  FLastRetry := GetTickCount64;
  FHasSettings := False;
  for I := 1 to MaxPerfCounters do
    if PerfSettingAssigned(Settings[I]) then FHasSettings := True;
  Status := 0;
  if FHasSettings then Status := PerfOpenQuery(FQuery);
  for I := 1 to MaxPerfCounters do
  begin
    if not PerfSettingAssigned(Settings[I]) then
    begin
      Readings[I].Status := 'Slot is empty';
      Continue;
    end;
    if Status <> 0 then Readings[I].Status := PerfStatusText(Status)
    else
    begin
      Readings[I].Status := PerfStatusText(PerfAddCounter(FQuery, Settings[I], FHandles[I]));
      if FHandles[I] <> 0 then Readings[I].Status := 'Collecting samples...';
    end;
  end;
  fDataLock.Enter;
  try FReadings := Readings; FPublishedSettings := Settings; finally fDataLock.Leave; end;
end;

procedure TPerfDataThread.DoUpdate;
var Settings: TPerfSettingsArray; Readings: TPerfReadings; I: Integer; Changed: Boolean;
    Status: DWORD; Tick: QWord;
begin
  Config.GetPerfSettings(Settings);
  Changed := not FInitialized;
  for I := 1 to MaxPerfCounters do
    if not SamePerfSetting(Settings[I], FSettings[I]) then Changed := True;
  if Changed then SetupQuery(Settings);
  if not FHasSettings then Exit;
  Tick := GetTickCount64;
  if (FLastSample <> 0) and (Tick - FLastSample < 1000) then Exit;
  if (Tick - FLastRetry >= 5000) then
  begin
    FLastRetry := Tick;
    if FQuery = 0 then SetupQuery(Settings)
    else for I := 1 to MaxPerfCounters do
      if PerfSettingAssigned(Settings[I]) and (FHandles[I] = 0) then PerfAddCounter(FQuery, Settings[I], FHandles[I]);
  end;
  if FQuery = 0 then Exit;
  FLastSample := Tick;
  Status := PerfCollect(FQuery);
  fDataLock.Enter;
  try Readings := FReadings; finally fDataLock.Leave; end;
  for I := 1 to MaxPerfCounters do
    if FHandles[I] <> 0 then
    begin
      if Status = 0 then Readings[I] := PerfRead(FHandles[I], Settings[I])
      else
      begin
        Readings[I].Valid := False;
        Readings[I].Value := '';
        Readings[I].Status := PerfStatusText(Status);
      end;
    end;
  fDataLock.Enter;
  try FReadings := Readings; FPublishedSettings := Settings; finally fDataLock.Leave; end;
end;

procedure TPerfDataThread.ResolveVariables(var Line: String);
var I, Slot, StartPos, EndPos: Integer; Readings: TPerfReadings;
    Settings, Published: TPerfSettingsArray; Key, Value: String;
begin
  StartPos := Pos('$Perf(', Line);
  if StartPos = 0 then Exit;
  Config.GetPerfSettings(Settings);
  fDataLock.Enter;
  try Readings := FReadings; Published := FPublishedSettings; finally fDataLock.Leave; end;
  while StartPos > 0 do
  begin
    CheckScreenEvaluation(Line, '$Perf');
    EndPos := PosEx(')', Line, StartPos + 6);
    if EndPos = 0 then Break;
    Key := Trim(Copy(Line, StartPos + 6, EndPos - StartPos - 6));
    Slot := 0;
    if not TryStrToInt(Key, Slot) then
      for I := 1 to MaxPerfCounters do
        if (Key <> '') and SameText(Settings[I].AliasName, Key) then
        begin Slot := I; Break; end;
    if (Slot < 1) or (Slot > MaxPerfCounters) then
      Value := PrintException('[Perf: Unknown counter ' + Key + ']')
    else if not PerfSettingAssigned(Settings[Slot]) then
      Value := PrintException('[Perf ' + Key + ': Slot is empty]')
    else if not SamePerfSetting(Settings[Slot], Published[Slot]) or (Readings[Slot].Status = '') then
      Value := PrintException('[Perf ' + Key + ': Collecting samples...]')
    else if Readings[Slot].Valid then Value := Readings[Slot].Value
    else Value := PrintException('[Perf ' + Key + ': ' + Readings[Slot].Status + ']');
    Delete(Line, StartPos, EndPos - StartPos + 1);
    Insert(Value, Line, StartPos);
    StartPos := PosEx('$Perf(', Line, StartPos + Length(Value));
  end;
end;

end.
