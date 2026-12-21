unit URemoteDisplay;
{$mode Delphi}
interface

uses Windows, SysUtils, Classes, Graphics, UConfig, fpjson, jsonparser;

type
  TRemoteFrame = packed record
    Width, Height, Theme, Screen, Backlight: LongInt;
    Glyphs: TGlyphBank;
    Rows: array[1..MaxLines, 1..MaxCols] of Byte;
  end;

  TRemoteDisplay = class
  private
    FMapping, FProcess: THandle;
    FView: Pointer;
    FLastSent, FLastReceived: TRemoteFrame;
    FSent: Boolean;
    FReceiveSequence: LongInt;
    FReceiveAt, FRetryAt: QWord;
    FSettings, FError, FLastStatus: String;
    procedure Launch(Renew: Boolean = False);
    function Buffer(Offset: Integer): Pointer;
  public
    destructor Destroy; override;
    procedure Configure(Role, Port: Integer; const Name, Code, Ini: String; LocalOnly: Boolean);
    procedure Stop;
    procedure RenewCode;
    procedure Poll;
    procedure Publish(const Lines: TScreenText; const Glyphs: TGlyphBank; Width, Height, Theme, Screen: Integer; Backlight: Boolean);
    function Receive(out Frame: TRemoteFrame): Boolean;
    function Status: TJSONObject;
  end;

function MirrorFlowColor(Info: TJSONObject; Sending: Boolean; Role: Integer): TColor;
function MirrorFlowText(Info: TJSONObject; Sending: Boolean): String;
function MirrorFlowDetail(Info: TJSONObject; Sending: Boolean): String;

implementation
uses LazFileUtils, LazUTF8;

const
  MapSize = 32768;
  SendOffset = 8;
  ReceiveOffset = 4096;
  StatusOffset = 8192;
  SettingsOffset = 24576;

function TRemoteDisplay.Buffer(Offset: Integer): Pointer;
begin
  Result := Pointer(PtrUInt(FView) + PtrUInt(Offset));
end;

destructor TRemoteDisplay.Destroy;
begin
  Stop;
  inherited;
end;

procedure TRemoteDisplay.Stop;
begin
  if FView <> nil then InterlockedExchange(PLongInt(FView)^, 1);
  if FProcess <> 0 then
  begin
    if WaitForSingleObject(FProcess, 500) = WAIT_TIMEOUT then
    begin
      TerminateProcess(FProcess, 1);
      WaitForSingleObject(FProcess, 500);
    end;
    CloseHandle(FProcess);
    FProcess := 0;
  end;
  if FView <> nil then UnmapViewOfFile(FView);
  FView := nil;
  if FMapping <> 0 then CloseHandle(FMapping);
  FMapping := 0;
  FSent := False;
  FReceiveSequence := 0;
  FReceiveAt := 0;
  FLastStatus := '';
end;

procedure TRemoteDisplay.Configure(Role, Port: Integer; const Name, Code, Ini: String; LocalOnly: Boolean);
var Obj: TJSONObject; Settings: String;
begin
  if Role = 0 then
  begin
    FSettings := '';
    FError := '';
    Stop;
    Exit;
  end;
  Obj := TJSONObject.Create;
  try
    Obj.Add('Role', Role);
    Obj.Add('Port', Port);
    Obj.Add('Name', Name);
    Obj.Add('Code', Code);
    Obj.Add('Ini', Ini);
    Obj.Add('LocalOnly', LocalOnly);
    Settings := Obj.AsJSON;
  finally Obj.Free; end;
  if Settings = FSettings then Exit;
  Stop;
  FSettings := Settings;
  Launch;
end;

procedure TRemoteDisplay.RenewCode;
begin
  if FSettings = '' then Exit;
  Stop;
  Launch(True);
end;

procedure TRemoteDisplay.Launch(Renew: Boolean);
var Guid: TGUID; Prefix, Executable, Command, DirectoryName: UnicodeString;
    Startup: TStartupInfoW; ProcessInfo: TProcessInformation;
    Settings: String; Obj: TJSONObject;
begin
  FError := '';
  try
    if SizeOf(TRemoteFrame) <> 3284 then raise Exception.Create('Invalid display frame size');
    Settings := FSettings;
    if Renew then
    begin
      Obj := GetJSON(Settings) as TJSONObject;
      try
        Obj.Add('Renew', True);
        Settings := Obj.AsJSON;
      finally Obj.Free; end;
    end;
    if Length(Settings) > MapSize - SettingsOffset - 4 then raise Exception.Create('Remote display settings are too long');
    DirectoryName := UTF8Decode(ExtractFilePath(ParamStrUTF8(0)));
    Executable := DirectoryName + 'RemoteDisplay\SmartieRemoteDisplay.exe';
    if not FileExistsUTF8(UTF8Encode(Executable)) then raise Exception.Create('RemoteDisplay support files are missing');
    if CreateGUID(Guid) <> 0 then raise Exception.Create('Cannot create remote display session');
    Prefix := 'Local\LCDSmartieRemote' + UnicodeString(GUIDToString(Guid));
    FMapping := CreateFileMappingW(INVALID_HANDLE_VALUE, nil, PAGE_READWRITE, 0, MapSize, PWideChar(Prefix));
    if FMapping = 0 then RaiseLastOSError;
    FView := MapViewOfFile(FMapping, FILE_MAP_ALL_ACCESS, 0, 0, MapSize);
    if FView = nil then RaiseLastOSError;
    FillChar(FView^, MapSize, 0);
    PLongInt(Buffer(SettingsOffset))^ := Length(Settings);
    Move(Settings[1], Buffer(SettingsOffset + 4)^, Length(Settings));
    FillChar(Startup, SizeOf(Startup), 0);
    FillChar(ProcessInfo, SizeOf(ProcessInfo), 0);
    Startup.cb := SizeOf(Startup);
    Command := '"' + Executable + '" "' + Prefix + '" ' + UnicodeString(IntToStr(GetCurrentProcessId));
    UniqueString(Command);
    if not CreateProcessW(PWideChar(Executable), PWideChar(Command), nil, nil, False, CREATE_NO_WINDOW,
      nil, PWideChar(DirectoryName), Startup, ProcessInfo) then RaiseLastOSError;
    FProcess := ProcessInfo.hProcess;
    CloseHandle(ProcessInfo.hThread);
  except
    on E: Exception do
    begin
      FError := E.Message;
      Stop;
      FRetryAt := GetTickCount64 + 5000;
    end;
  end;
end;

procedure TRemoteDisplay.Poll;
var S: TJSONObject;
begin
  if FSettings = '' then Exit;
  if (FProcess <> 0) and (WaitForSingleObject(FProcess, 0) = WAIT_OBJECT_0) then
  begin
    S := Status;
    try
      FError := '';
      if S.Get('State', '') = 'Error' then FError := S.Get('Detail', '');
      if FError = '' then FError := 'Remote display worker stopped. Check the RemoteDisplay support executable.';
    finally S.Free; end;
    Stop;
    FRetryAt := GetTickCount64 + 5000;
  end;
  if (FProcess = 0) and (GetTickCount64 >= FRetryAt) then Launch;
end;

procedure TRemoteDisplay.Publish(const Lines: TScreenText; const Glyphs: TGlyphBank; Width, Height, Theme, Screen: Integer; Backlight: Boolean);
var Frame: TRemoteFrame; Row, Col: Integer;
begin
  if (FView = nil) or (Width < 1) or (Width > MaxCols) or
    (Height < 1) or (Height > MaxLines) then Exit;
  FillChar(Frame, SizeOf(Frame), 0);
  Frame.Width := Width; Frame.Height := Height; Frame.Theme := Theme; Frame.Screen := Screen;
  Frame.Backlight := Ord(Backlight);
  Frame.Glyphs := Glyphs;
  for Row := 1 to Height do
    for Col := 1 to Width do
      if Col <= Length(Lines[Row]) then Frame.Rows[Row, Col] := Ord(Lines[Row][Col])
      else Frame.Rows[Row, Col] := Ord(' ');
  if FSent and CompareMem(@Frame, @FLastSent, SizeOf(Frame)) then Exit;
  InterlockedIncrement(PLongInt(Buffer(SendOffset))^);
  Move(Frame, Buffer(SendOffset + 4)^, SizeOf(Frame));
  InterlockedIncrement(PLongInt(Buffer(SendOffset))^);
  FLastSent := Frame;
  FSent := True;
end;

function TRemoteDisplay.Receive(out Frame: TRemoteFrame): Boolean;
var Seq: LongInt; Snapshot: TRemoteFrame;
begin
  Result := False;
  if FView = nil then Exit;
  Seq := InterlockedCompareExchange(PLongInt(Buffer(ReceiveOffset))^, 0, 0);
  if (Seq <> 0) and (Seq <> FReceiveSequence) and ((Seq and 1) = 0) then
  begin
    Move(Buffer(ReceiveOffset + 4)^, Snapshot, SizeOf(Snapshot));
    if (Seq = InterlockedCompareExchange(PLongInt(Buffer(ReceiveOffset))^, 0, 0)) and
      (Snapshot.Width >= 1) and (Snapshot.Width <= MaxCols) and
      (Snapshot.Height >= 1) and (Snapshot.Height <= MaxLines) then
    begin
      FLastReceived := Snapshot;
      FReceiveSequence := Seq;
      FReceiveAt := GetTickCount64;
    end;
  end;
  if (FReceiveSequence <> 0) and (GetTickCount64 - FReceiveAt < 4000) then
  begin
    Frame := FLastReceived;
    Result := True;
  end;
end;

function TRemoteDisplay.Status: TJSONObject;
var Seq, Len: LongInt; S: String; Parsed: TJSONData;
begin
  if FView <> nil then
  begin
    Seq := InterlockedCompareExchange(PLongInt(Buffer(StatusOffset))^, 0, 0);
    Len := PLongInt(Buffer(StatusOffset + 4))^;
    if (Seq <> 0) and ((Seq and 1) = 0) and (Len > 0) and (Len <= 16376) then
    begin
      SetLength(S, Len);
      Move(Buffer(StatusOffset + 8)^, S[1], Len);
      if Seq = InterlockedCompareExchange(PLongInt(Buffer(StatusOffset))^, 0, 0) then
      try
        Parsed := GetJSON(S);
        if Parsed is TJSONObject then
        begin
          FLastStatus := S;
          Exit(TJSONObject(Parsed));
        end;
        Parsed.Free;
      except end;
    end;
  end;
  // A concurrent worker status update is brief; retain the last coherent
  // snapshot rather than flickering back to Starting.
  if FLastStatus <> '' then
  try
    Parsed := GetJSON(FLastStatus);
    if Parsed is TJSONObject then Exit(TJSONObject(Parsed));
    Parsed.Free;
  except end;
  Result := TJSONObject.Create;
  if FSettings = '' then Result.Add('State', 'Disabled')
  else if FError <> '' then Result.Add('State', 'Error')
  else Result.Add('State', 'Starting');
  Result.Add('Detail', FError);
end;


function MirrorFlowColor(Info: TJSONObject; Sending: Boolean; Role: Integer): TColor;
var Age: Int64; State: String;
begin
  if (Sending and (Role <> 1)) or (not Sending and (Role <> 2)) then Exit(RGB(150, 150, 150));
  State := Info.Get('State', '');
  if (State = 'Error') or (State = 'Reconnecting') or (State = 'Pairing rejected') then Exit(RGB(205, 55, 55));
  if Sending then Age := Info.Get('LastSentMs', Int64(-1))
  else Age := Info.Get('LastReceivedMs', Int64(-1));
  if (Age >= 0) and (Age < 1800) and
    ((Sending and (Info.Get('Clients', 0) > 0)) or (not Sending and (State = 'Connected'))) then
    Result := RGB(39, 160, 79)
  else Result := RGB(45, 115, 215);
end;

function MirrorFlowText(Info: TJSONObject; Sending: Boolean): String;
var Count: Int64;
begin
  if Sending then Count := Info.Get('FramesSent', Int64(0))
  else Count := Info.Get('FramesReceived', Int64(0));
  Result := IntToStr(Count) + ' frames';
end;

function MirrorFlowDetail(Info: TJSONObject; Sending: Boolean): String;
var Count, Age: Int64;
begin
  if Sending then
  begin
    Count := Info.Get('FramesSent', Int64(0));
    Age := Info.Get('LastSentMs', Int64(-1));
  end
  else
  begin
    Count := Info.Get('FramesReceived', Int64(0));
    Age := Info.Get('LastReceivedMs', Int64(-1));
  end;
  Result := Format('%d frames | %d payload bytes', [Count, Count * 3284]);
  if Age >= 0 then Result := Result + Format(' | Last frame %.1f s ago', [Age / 1000])
  else Result := Result + ' | No frames yet';
end;

end.
