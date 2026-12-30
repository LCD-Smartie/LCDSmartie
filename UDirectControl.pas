unit UDirectControl;

{$mode Delphi}

interface

uses Classes, SysUtils, SyncObjs, Windows, fpjson;

const
  DirectDiscoveryKey = 'Software\LCDSmartie\Direct\Instances';
  DirectProtocolVersion = 1;
  DirectLegacyRoot = 'Software\VB and VBA Program Settings\LCDSmartieDirect\';
  DirectMaxMessage = 65536;

type
  TDirectPacket = class(TInterfacedObject)
  private
    State: Integer;
  public
    Text, Reply: String;
  end;

  TDirectPipe = class(TThread)
  private
    FHandle: THandle;
    FLock: SyncObjs.TCriticalSection;
    FPacket: TDirectPacket;
    FPacketRef: IInterface;
    FPipeName, FInstanceId, FRegistryKey: String;
    FStarted: Boolean;
    procedure RegisterInstance(const InstanceName, Profile: String; DefaultTarget: Boolean);
    function ReadRequest(out Text: String): Boolean;
    procedure WriteReply(const Text: String);
    function Dispatch(const Text: String): String;
  protected
    procedure Execute; override;
  public
    constructor Create(const InstanceName, Profile: String; DefaultTarget: Boolean);
    destructor Destroy; override;
    function TakeRequest(out Packet: TDirectPacket; out Reference: IInterface): Boolean;
    procedure Complete(Packet: TDirectPacket; const Reply: String);
    property PipeName: String read FPipeName;
    property InstanceId: String read FInstanceId;
  end;

type
  TDirectRegistryControl = class
  private
    FMutex: THandle;
    FOwner: Boolean;
    FLastWrite: QWord;
    function ReadCommand(out Command: String; out Stamp: QWord): Boolean;
    procedure Acquire;
  public
    constructor Create;
    destructor Destroy; override;
    function NextCommand(out Command: String): Boolean;
    procedure Acknowledge(const Command, Status, MessageText: String; Screen, Theme: Integer);
  end;

function DirectValue(const Name: String; LegacyEnabled: Boolean): String;
function ExternalDirectValue(const Name: String; RegistryEnabled, JsonEnabled: Boolean): String;
function LegacyDirectValue(FunctionId: Integer; const A, B: String; out Value: String;
  RegistryEnabled: Boolean = True; JsonEnabled: Boolean = False): Boolean;
function RegistryDirectLine(Row: Integer): String;
function PollLegacyDirect: Integer;
procedure SetDirectValues(Values: TJSONObject);
procedure ClearDirectValues;
procedure ValidateDirectValues(Values: TJSONObject);
function ParseDirectRequest(const Text: String): TJSONObject;

implementation

uses Registry, jsonparser, StrUtils, LazUTF8, UExternalControl, UExternalJson;

const
  LegacyRoot = DirectLegacyRoot;
  PipeRejectRemoteClients = $00000008;
  FirstPipeInstance = $00080000;

var
  ValueLock: SyncObjs.TCriticalSection;
  NativeValues, LegacyValues: TStringList;

function ConvertSidToStringSidW(Sid: Pointer; var StringSid: PWideChar): BOOL; stdcall;
  external 'advapi32.dll' name 'ConvertSidToStringSidW';
function ConvertStringSecurityDescriptorToSecurityDescriptorW(Text: PWideChar; Revision: DWORD;
  var Descriptor: Pointer; Size: PDWORD): BOOL; stdcall;
  external 'advapi32.dll' name 'ConvertStringSecurityDescriptorToSecurityDescriptorW';
function DirectProcessIdToSessionId(ProcessId: DWORD; var SessionId: DWORD): BOOL; stdcall;
  external 'kernel32.dll' name 'ProcessIdToSessionId';

function UserSecurityDescriptor: Pointer;
var Token: THandle; Required: DWORD; User: Pointer; SidText: PWideChar; SDDL: UnicodeString;
begin
  Result := nil;
  if not OpenProcessToken(GetCurrentProcess, TOKEN_QUERY, Token) then RaiseLastOSError;
  try
    Required := 0;
    GetTokenInformation(Token, TokenUser, nil, 0, Required);
    if Required = 0 then RaiseLastOSError;
    GetMem(User, Required);
    try
      if not GetTokenInformation(Token, TokenUser, User, Required, Required) then RaiseLastOSError;
      SidText := nil;
      if not ConvertSidToStringSidW(PTOKENUSER(User)^.User.Sid, SidText) then RaiseLastOSError;
      try
        // Only the current account may connect. A medium integrity label allows
        // its ordinary apps to communicate with a Smartie instance run as admin.
        SDDL := 'D:P(A;;GRGW;;;' + UnicodeString(SidText) + ')S:(ML;;NW;;;ME)';
        if not ConvertStringSecurityDescriptorToSecurityDescriptorW(PWideChar(SDDL), 1, Result, nil) then
          RaiseLastOSError;
      finally LocalFree(HLOCAL(SidText)); end;
    finally FreeMem(User); end;
  finally CloseHandle(Token); end;
end;

constructor TDirectPipe.Create(const InstanceName, Profile: String; DefaultTarget: Boolean);
var ID: TGUID; Security: TSecurityAttributes; Descriptor: Pointer;
begin
  inherited Create(True);
  FHandle := INVALID_HANDLE_VALUE;
  FLock := SyncObjs.TCriticalSection.Create;
  try
    if CreateGUID(ID) <> 0 then raise Exception.Create('Could not generate Direct instance ID');
    FInstanceId := IntToStr(GetCurrentProcessId) + '-' + GUIDToString(ID);
    FPipeName := '\\.\pipe\LCDSmartie.Direct.' + FInstanceId;
    Descriptor := UserSecurityDescriptor;
    try
      FillChar(Security, SizeOf(Security), 0);
      Security.nLength := SizeOf(Security);
      Security.lpSecurityDescriptor := Descriptor;
      FHandle := CreateNamedPipeW(PWideChar(UTF8Decode(FPipeName)), PIPE_ACCESS_DUPLEX or FirstPipeInstance,
        PIPE_TYPE_BYTE or PIPE_READMODE_BYTE or PIPE_NOWAIT or PipeRejectRemoteClients,
        1, DirectMaxMessage, DirectMaxMessage, 0, @Security);
      if FHandle = INVALID_HANDLE_VALUE then RaiseLastOSError;
    finally LocalFree(HLOCAL(Descriptor)); end;
    RegisterInstance(InstanceName, Profile, DefaultTarget);
    FStarted := True;
    Start;
  except
    Terminate;
    if not FStarted then begin FStarted := True; Start; end;
    raise;
  end;
end;

function ProcessStartTime(Handle: THandle): String;
var Creation, ExitTime, Kernel, UserTime: TFileTime;
begin
  Result := '';
  if GetProcessTimes(Handle, Creation, ExitTime, Kernel, UserTime) then
    Result := UIntToStr((QWord(Creation.dwHighDateTime) shl 32) or Creation.dwLowDateTime);
end;

procedure RemoveStaleDiscovery;
const QueryLimitedInformation = $1000;
var R: TRegistry; Names: TStringList; I: Integer; PID: Cardinal; Path, Started, Actual: String;
    Handle: THandle; Stale: Boolean;
begin
  R := TRegistry.Create(KEY_READ);
  Names := TStringList.Create;
  try
    R.RootKey := HKEY_CURRENT_USER;
    if not R.OpenKeyReadOnly(DirectDiscoveryKey) then Exit;
    R.GetKeyNames(Names);
    R.CloseKey;
    for I := 0 to Names.Count - 1 do
    begin
      Path := DirectDiscoveryKey + '\' + Names[I];
      if not R.OpenKeyReadOnly(Path) then Continue;
      try
        if not R.ValueExists('PID') then Continue;
        PID := StrToIntDef(R.ReadString('PID'), 0);
        if R.ValueExists('ProcessStart') then Started := R.ReadString('ProcessStart') else Started := '';
      finally R.CloseKey; end;
      if PID = 0 then Continue;
      Handle := OpenProcess(QueryLimitedInformation or SYNCHRONIZE, False, PID);
      if Handle = 0 then Stale := GetLastError = ERROR_INVALID_PARAMETER
      else
      try
        Actual := ProcessStartTime(Handle);
        Stale := (WaitForSingleObject(Handle, 0) = WAIT_OBJECT_0) or
          ((Started <> '') and (Actual <> '') and (Started <> Actual));
      finally CloseHandle(Handle); end;
      if Stale then RegDeleteKeyW(HKEY_CURRENT_USER, PWideChar(UTF8Decode(Path)));
    end;
  finally Names.Free; R.Free; end;
end;

procedure TDirectPipe.RegisterInstance(const InstanceName, Profile: String; DefaultTarget: Boolean);
var R: TRegistry; Key: HKEY; SessionId: DWORD; Code: LongInt;
  procedure WriteText(const Name, Value: UnicodeString);
  var Error: LongInt;
  begin
    Error := RegSetValueExW(Key, PWideChar(Name), 0, REG_SZ, Pointer(PWideChar(Value)),
      (Length(Value) + 1) * SizeOf(WideChar));
    if Error <> ERROR_SUCCESS then raise Exception.Create('Direct discovery registry error ' + IntToStr(Error));
  end;
begin
  try RemoveStaleDiscovery; except end;
  R := TRegistry.Create(KEY_READ or KEY_WRITE);
  try
    R.RootKey := HKEY_CURRENT_USER;
    if not R.OpenKey(DirectDiscoveryKey, True) then raise Exception.Create('Cannot open Direct discovery registry');
    Code := RegCreateKeyExW(R.CurrentKey, PWideChar(UTF8Decode(FInstanceId)), 0, nil,
      REG_OPTION_VOLATILE, KEY_WRITE, nil, Key, nil);
    if Code <> ERROR_SUCCESS then raise Exception.Create('Cannot register Direct instance: ' + IntToStr(Code));
    FRegistryKey := DirectDiscoveryKey + '\' + FInstanceId;
    try
      SessionId := 0;
      DirectProcessIdToSessionId(GetCurrentProcessId, SessionId);
      WriteText('Name', UTF8Decode(InstanceName));
      WriteText('Profile', UTF8Decode(ExtractFileName(Profile)));
      WriteText('Pipe', UTF8Decode(FPipeName));
      WriteText('PID', IntToStr(GetCurrentProcessId));
      WriteText('ProcessStart', ProcessStartTime(GetCurrentProcess));
      WriteText('Session', IntToStr(SessionId));
      WriteText('Protocol', IntToStr(DirectProtocolVersion));
      if DefaultTarget then WriteText('Default', '1') else WriteText('Default', '0');
      WriteText('Ready', '1');
    finally RegCloseKey(Key); end;
  finally R.Free; end;
end;

destructor TDirectPipe.Destroy;
begin
  if FRegistryKey <> '' then RegDeleteKeyW(HKEY_CURRENT_USER, PWideChar(UTF8Decode(FRegistryKey)));
  Terminate;
  if FStarted then WaitFor;
  FPacket := nil;
  FPacketRef := nil;
  if FHandle <> INVALID_HANDLE_VALUE then CloseHandle(FHandle);
  FLock.Free;
  inherited Destroy;
end;

function TDirectPipe.ReadRequest(out Text: String): Boolean;
var Data: array[0..4095] of AnsiChar; Available, Count: DWORD; Part: String;
    Limit: QWord; P: Integer;
begin
  Result := False;
  Text := '';
  Limit := GetTickCount64 + 5000;
  while not Terminated and (GetTickCount64 < Limit) do
  begin
    Available := 0;
    if not PeekNamedPipe(FHandle, nil, 0, nil, @Available, nil) then Exit;
    if Available = 0 then begin Sleep(10); Continue; end;
    if Available > SizeOf(Data) then Available := SizeOf(Data);
    if not ReadFile(FHandle, Data[0], Available, Count, nil) then Exit;
    if Count = 0 then begin Sleep(10); Continue; end;
    SetString(Part, PAnsiChar(@Data[0]), Count);
    Text := Text + Part;
    P := Pos(#10, Text);
    if P > 0 then
    begin
      if P - 1 > DirectMaxMessage then Exit;
      Text := TrimRight(Copy(Text, 1, P - 1));
      Exit(True);
    end;
    if Length(Text) > DirectMaxMessage then Exit;
  end;
end;

procedure TDirectPipe.WriteReply(const Text: String);
var MessageText: String; Offset: Integer; Count: DWORD; Limit: QWord;
begin
  MessageText := Text + #10;
  Offset := 1;
  Limit := GetTickCount64 + 5000;
  while not Terminated and (Offset <= Length(MessageText)) and (GetTickCount64 < Limit) do
  begin
    if not WriteFile(FHandle, MessageText[Offset], Length(MessageText) - Offset + 1, Count, nil) then Exit;
    Inc(Offset, Count);
    if Count = 0 then Sleep(10);
  end;
  // DisconnectNamedPipe discards unread data. Give the client time to read and
  // close its connection without a blocking FlushFileBuffers call.
  Limit := GetTickCount64 + 2000;
  while not Terminated and (GetTickCount64 < Limit) do
  begin
    if not PeekNamedPipe(FHandle, nil, 0, nil, nil, nil) then Break;
    Sleep(10);
  end;
end;

function TDirectPipe.Dispatch(const Text: String): String;
var Packet: TDirectPacket; Reference: IInterface; Limit: QWord;
begin
  Packet := TDirectPacket.Create;
  Reference := Packet;
  Packet.Text := Text;
  FLock.Enter;
  try
    FPacket := Packet;
    FPacketRef := Reference;
  finally FLock.Leave; end;
  Limit := GetTickCount64 + 15000;
  Result := '{"version":1,"status":"timeout","detail":"No response; query or retry with the same request ID"}';
  while not Terminated and (GetTickCount64 < Limit) do
  begin
    FLock.Enter;
    try
      if Packet.State = 2 then begin Result := Packet.Reply; Break; end;
    finally FLock.Leave; end;
    Sleep(10);
  end;
  FLock.Enter;
  try
    if Packet.State = 2 then Result := Packet.Reply;
    if Packet.State = 0 then Packet.State := 3;
    FPacket := nil;
    FPacketRef := nil;
  finally FLock.Leave; end;
end;

function TDirectPipe.TakeRequest(out Packet: TDirectPacket; out Reference: IInterface): Boolean;
begin
  Packet := nil;
  Reference := nil;
  FLock.Enter;
  try
    Result := Assigned(FPacket) and (FPacket.State = 0);
    if Result then
    begin
      Packet := FPacket;
      Reference := FPacketRef;
      Packet.State := 1;
    end;
  finally FLock.Leave; end;
end;

procedure TDirectPipe.Complete(Packet: TDirectPacket; const Reply: String);
begin
  FLock.Enter;
  try Packet.Reply := Reply; Packet.State := 2;
  finally FLock.Leave; end;
end;

procedure TDirectPipe.Execute;
var Text, Reply: String; Error: DWORD;
begin
  while not Terminated and (FHandle <> INVALID_HANDLE_VALUE) do
  begin
    if not ConnectNamedPipe(FHandle, nil) then
    begin
      Error := GetLastError;
      if Error = ERROR_NO_DATA then begin DisconnectNamedPipe(FHandle); Continue; end;
      if Error <> ERROR_PIPE_CONNECTED then begin Sleep(15); Continue; end;
    end;
    try
      if ReadRequest(Text) then Reply := Dispatch(Text)
      else Reply := '{"version":1,"status":"rejected","detail":"Expected a UTF-8 JSON line of at most 65536 bytes"}';
      if not Terminated then WriteReply(Reply);
    finally DisconnectNamedPipe(FHandle); end;
  end;
end;

function ValidName(const Name: String): Boolean;
var I: Integer;
begin
  Result := (Length(Name) > 0) and (Length(Name) <= 64);
  if Result then
    for I := 1 to Length(Name) do
      if not (Name[I] in ['A'..'Z', 'a'..'z', '0'..'9', '_', '-', '.']) then Exit(False);
end;

procedure ValidateDirectValues(Values: TJSONObject);
var I, J: Integer; Value: TJSONData;
begin
  if Values = nil then Exit;
  if Values.Count > 256 then raise Exception.Create('Too many Direct values');
  for I := 0 to Values.Count - 1 do
  begin
    if not ValidName(Values.Names[I]) then raise Exception.Create('Invalid Direct value name');
    for J := 0 to I - 1 do
      if SameText(Values.Names[I], Values.Names[J]) then raise Exception.Create('Duplicate Direct value name');
    Value := Values.Items[I];
    if Value.JSONType in [jtObject, jtArray] then raise Exception.Create('Direct values must be scalar');
    if (Value.JSONType <> jtNull) and ((Length(Value.AsString) > 4096) or (Pos(#0, Value.AsString) > 0)) then
      raise Exception.Create('Direct value exceeds text limits');
  end;
end;

procedure SetDirectValues(Values: TJSONObject);
var I, Index, Projected: Integer; Value: TJSONData; Name: String;
begin
  if Values = nil then Exit;
  ValidateDirectValues(Values);
  ValueLock.Enter;
  try
    // Bound the total number of slots before modifying any values.
    Projected := NativeValues.Count;
    for I := 0 to Values.Count - 1 do
    begin
      Index := NativeValues.IndexOfName(Values.Names[I]);
      if (Index >= 0) and (Values.Items[I].JSONType = jtNull) then Dec(Projected)
      else if (Index < 0) and (Values.Items[I].JSONType <> jtNull) then Inc(Projected);
    end;
    if Projected > 1024 then raise Exception.Create('Direct value storage limit');
    for I := 0 to Values.Count - 1 do
    begin
      Name := Values.Names[I];
      Value := Values.Items[I];
      if Value.JSONType = jtNull then
      begin
        Index := NativeValues.IndexOfName(Name);
        if Index >= 0 then NativeValues.Delete(Index);
      end
      else
      begin
        Index := NativeValues.IndexOfName(Name);
        // Values[] deletes empty strings, so preserve explicitly cleared slots.
        if Index >= 0 then NativeValues[Index] := Name + #1 + Value.AsString
        else NativeValues.Add(Name + #1 + Value.AsString);
      end;
    end;
  finally ValueLock.Leave; end;
end;

procedure ClearDirectValues;
begin
  ValueLock.Enter;
  try NativeValues.Clear; finally ValueLock.Leave; end;
end;

function DirectValue(const Name: String; LegacyEnabled: Boolean): String;
var Index: Integer;
begin
  Result := '';
  ValueLock.Enter;
  try
    Index := NativeValues.IndexOfName(Name);
    if Index >= 0 then Result := NativeValues.ValueFromIndex[Index]
    else if LegacyEnabled then Result := LegacyValues.Values[Name];
  finally ValueLock.Leave; end;
end;

function ExternalDirectValue(const Name: String; RegistryEnabled, JsonEnabled: Boolean): String;
begin
  Result := '';
  if JsonEnabled and JsonExternalValue(Name, Result) then Exit;
  if RegistryEnabled then Result := DirectValue(Name, True);
end;

function PollLegacyDirect: Integer;
var Registry: TRegistry; Values: TStringList; I: Integer;
  function ReadValue(const Name, DefaultValue: String): String;
  begin
    Result := DefaultValue;
    try
      if Registry.ValueExists(Name) and (Registry.GetDataSize(Name) <= 65536) then
        if Registry.GetDataType(Name) = rdInteger then Result := IntToStr(Registry.ReadInteger(Name))
        else Result := Registry.ReadString(Name);
    except end;
  end;
begin
  Result := 200;
  Values := TStringList.Create;
  Registry := TRegistry.Create(KEY_READ);
  try
    Values.NameValueSeparator := #1;
    Registry.RootKey := HKEY_CURRENT_USER;
    if Registry.OpenKeyReadOnly(LegacyRoot + 'Lines') then
    begin
      for I := 1 to 32 do Values.Add(IntToStr(I) + #1 + ReadValue(IntToStr(I), ''));
      Result := StrToIntDef(ReadValue('Refresh', '200'), 200);
      if Result < 25 then Result := 25;
      if Result > 5000 then Result := 5000;
    end;
    Registry.CloseKey;
    if Registry.OpenKeyReadOnly(LegacyRoot + 'Status') then
    begin
      Values.Add('Command' + #1 + ReadValue('Command', '0'));
      Values.Add('GeneralCommand' + #1 + ReadValue('GeneralCommand', '0'));
    end
    else
    begin Values.Values['Command'] := '0'; Values.Values['GeneralCommand'] := '0'; end;
    Values.Values['Screen'] := ExternalRead('Control', 'Screen', '');
    Values.Values['Theme'] := ExternalRead('Control', 'Theme', '0');
    ValueLock.Enter;
    try LegacyValues.Assign(Values); finally ValueLock.Leave; end;
  finally Registry.Free; Values.Free; end;
end;

function RegistryDirectLine(Row: Integer): String;
begin
  ValueLock.Enter;
  try Result := LegacyValues.Values[IntToStr(Row)]; finally ValueLock.Leave; end;
end;

constructor TDirectRegistryControl.Create;
begin
  inherited Create;
  FMutex := CreateMutexW(nil, False, 'Local\LCDSmartie.Direct.SimpleRegistry');
  Acquire;
end;

destructor TDirectRegistryControl.Destroy;
begin
  if FMutex <> 0 then
  begin
    if FOwner then ReleaseMutex(FMutex);
    CloseHandle(FMutex);
  end;
  inherited Destroy;
end;

function TDirectRegistryControl.ReadCommand(out Command: String; out Stamp: QWord): Boolean;
var R: TRegistry; Before, After: TFileTime;
begin
  Result := False;
  Stamp := 0;
  Command := '';
  R := TRegistry.Create(KEY_READ);
  try
    R.RootKey := HKEY_CURRENT_USER;
    if not R.OpenKeyReadOnly(LegacyRoot + 'Control') then Exit;
    if RegQueryInfoKeyW(R.CurrentKey, nil, nil, nil, nil, nil, nil, nil, nil, nil, nil, @Before) <> 0 then Exit;
    if R.ValueExists('Command') then Command := R.ReadString('Command');
    if RegQueryInfoKeyW(R.CurrentKey, nil, nil, nil, nil, nil, nil, nil, nil, nil, nil, @After) <> 0 then Exit;
    if (Before.dwLowDateTime <> After.dwLowDateTime) or (Before.dwHighDateTime <> After.dwHighDateTime) then Exit;
    Stamp := (QWord(After.dwHighDateTime) shl 32) or After.dwLowDateTime;
    Result := True;
  finally R.Free; end;
end;

procedure TDirectRegistryControl.Acquire;
var Command: String; Code: DWORD;
begin
  if FOwner or (FMutex = 0) then Exit;
  Code := WaitForSingleObject(FMutex, 0);
  if (Code = WAIT_OBJECT_0) or (Code = WAIT_ABANDONED) then
  begin
    FOwner := True;
    // Do not replay a persistent command from a previous Smartie run.
    try ReadCommand(Command, FLastWrite); except end;
  end;
end;

function TDirectRegistryControl.NextCommand(out Command: String): Boolean;
var Stamp, CurrentStamp: QWord; CurrentCommand: String; R: TRegistry;
begin
  Result := False;
  Acquire;
  if not FOwner then Exit;
  if not ReadCommand(Command, Stamp) then Exit;
  if Stamp = FLastWrite then Exit;
  FLastWrite := Stamp;
  Result := Trim(Command) <> '';
  if Result then
  begin
    // Consume the mailbox so writing the same command again is a new request.
    R := TRegistry.Create(KEY_READ or KEY_WRITE);
    try
      R.RootKey := HKEY_CURRENT_USER;
      if R.OpenKey(LegacyRoot + 'Control', False) and
         ReadCommand(CurrentCommand, CurrentStamp) and
         (CurrentStamp = Stamp) and (CurrentCommand = Command) then
        R.WriteString('Command', '');
    finally R.Free; end;
  end;
end;

procedure TDirectRegistryControl.Acknowledge(const Command, Status, MessageText: String; Screen, Theme: Integer);
var R: TRegistry;
begin
  if not FOwner then Exit;
  R := TRegistry.Create(KEY_WRITE);
  try
    R.RootKey := HKEY_CURRENT_USER;
    if R.OpenKey(LegacyRoot + 'Status', True) then
    begin
      R.WriteString('DirectCommand', Command);
      R.WriteString('DirectResult', Status);
      R.WriteString('DirectMessage', MessageText);
      R.WriteString('DirectScreen', IntToStr(Screen));
      R.WriteString('DirectTheme', IntToStr(Theme));
      R.WriteString('DirectTimestamp', FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now));
    end;
  finally R.Free; end;
end;

function LegacyDirectValue(FunctionId: Integer; const A, B: String; out Value: String;
  RegistryEnabled, JsonEnabled: Boolean): Boolean;
var Name, Description: String; Index: Integer;
begin
  Result := True;
  if (FunctionId >= 1) and (FunctionId <= 8) then
  begin Name := IntToStr(FunctionId); Description := 'Display line ' + Name; end
  else if FunctionId = 18 then begin Name := 'GeneralCommand'; Description := 'General command'; end
  else if FunctionId = 19 then begin Name := 'Command'; Description := 'Action command'; end
  else if FunctionId = 20 then
  begin
    if SameText(A, 'about') and SameText(B, 'function') then Value := 'Developer: Nikos Georgousis'
    else Value := 'Direct native compatibility';
    Exit;
  end
  else Exit(False);
  if SameText(A, 'about') or SameText(B, 'about') then begin Value := Description; Exit; end;
  if JsonEnabled and JsonExternalValue(Name, Value) then Exit;
  if not RegistryEnabled then
  begin
    if (FunctionId = 18) or (FunctionId = 19) then Value := '0' else Value := '';
    Exit;
  end;
  ValueLock.Enter;
  try
    Index := LegacyValues.IndexOfName(Name);
    if Index >= 0 then Value := LegacyValues.ValueFromIndex[Index]
    else if FunctionId = 18 then Value := '0'
    else if FunctionId = 19 then Value := '1'
    else Value := '';
  finally ValueLock.Leave; end;
end;

function ParseDirectRequest(const Text: String): TJSONObject;
var Data: TJSONData; I, Depth: Integer; Quoted, Escaped: Boolean;
begin
  if (Length(Text) = 0) or (Length(Text) > DirectMaxMessage) then raise Exception.Create('Invalid request length');
  if FindInvalidUTF8Codepoint(PChar(Text), Length(Text)) >= 0 then raise Exception.Create('Request must contain valid UTF-8');
  Depth := 0; Quoted := False; Escaped := False;
  // Bound nesting before passing untrusted input into the recursive parser.
  for I := 1 to Length(Text) do
    if Quoted then
    begin
      if Escaped then Escaped := False
      else if Text[I] = '\' then Escaped := True
      else if Text[I] = '"' then Quoted := False;
    end
    else case Text[I] of
      '"': Quoted := True;
      '{', '[': begin Inc(Depth); if Depth > 16 then raise Exception.Create('Request nested too deeply'); end;
      '}', ']': Dec(Depth);
    end;
  Data := GetJSON(Text, True);
  if not (Data is TJSONObject) then begin Data.Free; raise Exception.Create('Expected a JSON object'); end;
  Result := TJSONObject(Data);
end;

initialization
  ValueLock := SyncObjs.TCriticalSection.Create;
  NativeValues := TStringList.Create;
  NativeValues.CaseSensitive := False;
  NativeValues.NameValueSeparator := #1;
  LegacyValues := TStringList.Create;
  LegacyValues.CaseSensitive := False;
  LegacyValues.NameValueSeparator := #1;
finalization
  LegacyValues.Free;
  NativeValues.Free;
  ValueLock.Free;
end.
