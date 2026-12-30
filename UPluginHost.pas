unit UPluginHost;

{$mode Delphi}

interface

uses Classes, SysUtils, Windows, SyncObjs, UPluginDescription, UPluginSettings;

const
  PluginProtocolVersion = 2;
  PluginCapacity = 65536;
  PluginMaxFunctions = 20;
  PluginLoad = 1;
  PluginCall = 2;
  PluginInfo = 3;
  PluginDemo = 4;
  PluginClose = 5;
  PluginHealth = 6;
  PluginFunctions = 7;
  PluginDescription = 8;
  PluginSettings = 9;
  PluginConfigure = 10;

type
  TPluginSupportProbe = record
    HostOK, BridgeOK, ModernOK: Boolean;
    HostDetail, BridgeDetail, Modules, ModernDetail: String;
  end;

  // Must match LegacyLoader/PluginHost.cpp byte for byte.
  TPluginRequest = packed record
    Version, RequestId, ResponseId, Operation, Status, FunctionId: DWORD;
    FirstLength, SecondLength, ResultLength, Kind, Refresh: DWORD;
    First, Second, Reply: array[0..PluginCapacity - 1] of AnsiChar;
  end;
  PPluginRequest = ^TPluginRequest;

  TNativeFunction = function(A, B: PChar): PChar; stdcall;
  TNativeMetadata = function: PChar; stdcall;
  TNativeConfigure = function(Value: PChar): PChar; stdcall;
  TNativeLifecycle = procedure; stdcall;

  TPluginSession = class
  private
    FName, FPath: String;
    FProcess, FMapping, FRequestEvent, FReplyEvent: THandle;
    FShared: PPluginRequest;
    FRequestId, FGeneration, FKind, FInterval: DWORD;
    FNextRetry, FLastDuration, FLastSuccess: QWord;
    FFailureCount: Integer;
    FLastSuccessTime: TDateTime;
    FProcessId: DWORD;
    FLastError: String;
    FReady, FShowConsole, FDirect: Boolean;
    FLog: TStrings;
    FModule: HMODULE;
    FFunctions: array[1..PluginMaxFunctions] of TNativeFunction;
    FInfo, FDemo, FDescription, FSettingsMethod: TNativeMetadata;
    FConfigureMethod: TNativeConfigure;
    FFini: TNativeLifecycle;
    FInitialized: Boolean;
    FDescriptions: TPluginFunctionDescriptions;
    FDescriptionKnown: Boolean;
    FDescriptionGeneration: DWORD;
    FSettingsStore: TPluginSettingsStore;
    FSettingDefinitions: TPluginSettingDefinitions;
    FConfigurationError: String;
    procedure InitializeSettings;
    function SettingsRequest(Operation: DWORD; const Payload: String; out Reply: String): Boolean;
    function EnsureDescriptions(AllowLoad, Refresh: Boolean): Boolean;
    procedure Log(const MessageText: String);
    procedure Failed(const ErrorText: String);
    procedure StopHost;
    procedure UnloadDirect;
    procedure LaunchWorker(Is32: Boolean; const Root: String; Modern: Boolean = False);
    procedure StartHost;
    procedure LoadDirect;
    function Request(Operation, FunctionId: DWORD; const A, B: String; Timeout: DWORD;
      out Value: String): Boolean;
    function EnsureReady: Boolean;
  public
    constructor Create(const AName, APath: String; ShowConsole, Direct: Boolean; ALog: TStrings;
      SettingsStore: TPluginSettingsStore = nil);
    destructor Destroy; override;
    function Execute(Operation, FunctionId: DWORD; const A, B: String;
      ExpectedGeneration: DWORD = 0): String;
    function Alive: Boolean;
    procedure Restart(Direct: Boolean);
    procedure Close(Timeout: DWORD);
    function StatusText: String;
    property Name: String read FName;
    property Path: String read FPath;
    property Kind: DWORD read FKind;
    property Interval: DWORD read FInterval;
    property Generation: DWORD read FGeneration;
    property Direct: Boolean read FDirect;
  end;

  TPluginManager = class
  private
    FItems: TList;
    FLog: TStringList;
    FLock: TCriticalSection;
    FDirectory: String;
    FSettingsStore: TPluginSettingsStore;
    FSaveSettings: TPluginSettingsSave;
    function GetSession(Index: Integer): TPluginSession;
  public
    constructor Create(const DirectoryName: String; SettingsStore: TPluginSettingsStore = nil;
      SaveSettings: TPluginSettingsSave = nil);
    destructor Destroy; override;
    function Find(const Name: String; ShowConsole, Direct: Boolean): Integer;
    function Execute(Index: Integer; Operation, FunctionId: DWORD; const A, B: String;
      ExpectedGeneration: DWORD = 0): String;
    function GetSettings(Index: Integer; out Definitions: TPluginSettingDefinitions;
      out Values: TPluginSettingValues; out Warning: String): Boolean;
    function ApplySettings(Index: Integer; const Values: TPluginSettingValues;
      out ErrorText: String): Boolean;
    function TryCachedDescriptions(const Name: String; out Descriptions: TPluginFunctionDescriptions): Boolean;
    function DescribeFunctions(Index: Integer; Refresh: Boolean;
      out Descriptions: TPluginFunctionDescriptions): Boolean;
    function ResolveAlias(Index: Integer; const Alias: String; AllowLoad: Boolean;
      out FunctionId: Integer; out Generation: DWORD; out ErrorText: String): Boolean;
    function Status(const Name: String): String;
    function TryStatusSnapshot(Values: TStrings): Boolean;
    function Diagnostics: String;
    procedure Restart(Index: Integer; Direct: Boolean);
    procedure Shutdown;
    property Sessions[Index: Integer]: TPluginSession read GetSession;
  end;

function NormalizePluginName(const Name: String): String;
procedure InspectPluginPE(const Path: String; out Architecture: String; out IsDll: Boolean;
  out Bytes: Int64);
function ProbePluginSupport(const Root: String; Is32: Boolean): TPluginSupportProbe;

implementation

uses Math, LazFileUtils, LazUTF8, UUtils, UPluginCatalog;

type
  TMinRefresh = function: Integer; stdcall;

function NormalizePluginName(const Name: String): String;
begin
  Result := Trim(Name);
  if Result = '' then raise Exception.Create('Plugin name is empty');
  if not SameText(ExtractFileExt(Result), '.dll') then Result := Result + '.dll';
  // Retain subdirectories inside plugins, but reject absolute/traversal paths.
  Result := StringReplace(Result, '/', '\', [rfReplaceAll]);
  if (ExtractFileDrive(Result) <> '') or (Result[1] = '\') or
    (Pos(':', Result) > 0) or (Pos('\..\', '\' + Result + '\') > 0) then
    raise Exception.Create('Plugin paths must be relative to the plugins folder');
end;

procedure InspectPluginPE(const Path: String; out Architecture: String; out IsDll: Boolean;
  out Bytes: Int64);
var Handle: THandle; Stream: THandleStream; MZ, Machine, Sections, OptionalSize,
    Characteristics, Magic: Word; PE, Signature, RawSize, RawAddress: DWORD;
    SectionStart: Int64; I: Integer;
begin
  Handle := CreateFileW(PWideChar(UTF8Decode(Path)), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil, OPEN_EXISTING,
    FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then RaiseLastOSError;
  try Stream := THandleStream.Create(Handle);
  except CloseHandle(Handle); raise; end;
  try
    Bytes := Stream.Size;
    if Bytes < 64 then raise Exception.Create('Truncated executable header');
    Stream.ReadBuffer(MZ, SizeOf(MZ));
    if MZ <> $5A4D then raise Exception.Create('Missing MZ executable signature');
    Stream.Position := $3C;
    Stream.ReadBuffer(PE, SizeOf(PE));
    if (PE < 64) or (Int64(PE) + 26 > Bytes) then
      raise Exception.Create('Invalid PE header offset');
    Stream.Position := PE;
    Stream.ReadBuffer(Signature, SizeOf(Signature));
    if Signature <> $4550 then raise Exception.Create('Invalid PE signature');
    Stream.ReadBuffer(Machine, SizeOf(Machine));
    Stream.ReadBuffer(Sections, SizeOf(Sections));
    Stream.Position := Int64(PE) + 20;
    Stream.ReadBuffer(OptionalSize, SizeOf(OptionalSize));
    Stream.ReadBuffer(Characteristics, SizeOf(Characteristics));
    Stream.ReadBuffer(Magic, SizeOf(Magic));
    if (Characteristics and 2) = 0 then raise Exception.Create('PE image is not executable');
    if (Sections = 0) or (Sections > 96) or (OptionalSize < 2) or
      ((Magic <> $10B) and (Magic <> $20B)) then
      raise Exception.Create('Invalid PE optional header or section count');
    SectionStart := Int64(PE) + 24 + OptionalSize;
    if SectionStart + Int64(Sections) * 40 > Bytes then
      raise Exception.Create('Truncated PE section table');
    for I := 0 to Sections - 1 do
    begin
      Stream.Position := SectionStart + Int64(I) * 40 + 16;
      Stream.ReadBuffer(RawSize, SizeOf(RawSize));
      Stream.ReadBuffer(RawAddress, SizeOf(RawAddress));
      if (RawSize > 0) and ((RawAddress = 0) or (Int64(RawAddress) + RawSize > Bytes)) then
        raise Exception.Create('Truncated or invalid PE section data');
    end;
    case Machine of
      $14C: begin Architecture := 'x86'; if Magic <> $10B then raise Exception.Create('Inconsistent x86 PE header'); end;
      $8664: begin Architecture := 'x64'; if Magic <> $20B then raise Exception.Create('Inconsistent x64 PE header'); end;
      $AA64: Architecture := 'ARM64';
    else Architecture := 'PE ' + IntToHex(Machine, 4);
    end;
    IsDll := (Characteristics and $2000) <> 0;
  finally Stream.Free; CloseHandle(Handle); end;
end;

// Inspect the PE machine and CLR flags without executing the DLL. AnyCPU IL
// assemblies can use the 64-bit host, while x86-required assemblies use x86.
function PluginIs32Bit(const Path: String): Boolean;
var Stream: THandleStream; FileHandle: THandle; PE, Signature, CLRAddress, CLRSize, Flags,
    VirtualSize, VirtualAddress, RawSize, RawAddress: DWORD;
    Machine, Sections, OptionalSize, Magic: Word;
    OptionalStart, SectionStart: Int64; I: Integer;
begin
  FileHandle := CreateFileW(PWideChar(UTF8Decode(Path)), GENERIC_READ, FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  if FileHandle = INVALID_HANDLE_VALUE then RaiseLastOSError;
  Stream := THandleStream.Create(FileHandle);
  try
    if Stream.Size < 64 then raise Exception.Create('Invalid plugin PE header');
    Stream.Position := $3C;
    Stream.ReadBuffer(PE, SizeOf(PE));
    if Int64(PE) + 24 > Stream.Size then raise Exception.Create('Invalid plugin PE header');
    Stream.Position := PE;
    Stream.ReadBuffer(Signature, SizeOf(Signature));
    if Signature <> $4550 then raise Exception.Create('Invalid plugin PE signature');
    Stream.ReadBuffer(Machine, SizeOf(Machine));
    Stream.ReadBuffer(Sections, SizeOf(Sections));
    if Machine = $8664 then Exit(False);
    if Machine <> $14C then raise Exception.Create('Unsupported plugin processor architecture');
    Result := True;
    Stream.Position := PE + 20;
    Stream.ReadBuffer(OptionalSize, SizeOf(OptionalSize));
    OptionalStart := PE + 24;
    SectionStart := OptionalStart + OptionalSize;
    if (OptionalSize < 216) or (SectionStart > Stream.Size) then Exit;
    Stream.Position := OptionalStart;
    Stream.ReadBuffer(Magic, SizeOf(Magic));
    if Magic <> $10B then Exit;
    Stream.Position := OptionalStart + 96 + 14 * 8;
    Stream.ReadBuffer(CLRAddress, SizeOf(CLRAddress));
    Stream.ReadBuffer(CLRSize, SizeOf(CLRSize));
    if (CLRAddress = 0) or (CLRSize < 20) then Exit;
    for I := 0 to Sections - 1 do
    begin
      if SectionStart + Int64(I) * 40 + 40 > Stream.Size then Exit;
      Stream.Position := SectionStart + Int64(I) * 40 + 8;
      Stream.ReadBuffer(VirtualSize, SizeOf(VirtualSize));
      Stream.ReadBuffer(VirtualAddress, SizeOf(VirtualAddress));
      Stream.ReadBuffer(RawSize, SizeOf(RawSize));
      Stream.ReadBuffer(RawAddress, SizeOf(RawAddress));
      if (CLRAddress >= VirtualAddress) and
        (QWord(CLRAddress) + 20 <= QWord(VirtualAddress) + RawSize) and
        (QWord(RawAddress) + CLRAddress - VirtualAddress + 20 <= QWord(Stream.Size)) then
      begin
        Stream.Position := Int64(RawAddress) + CLRAddress - VirtualAddress + 16;
        Stream.ReadBuffer(Flags, SizeOf(Flags));
        if (Flags and 1 <> 0) and (Flags and 2 = 0) then Result := False;
        Exit;
      end;
    end;
  finally Stream.Free; CloseHandle(FileHandle); end;
end;

function NativeExport(Module: HMODULE; const Name: String; Bytes: Integer): Pointer;
begin
  Result := GetProcAddress(Module, PChar(Name));
  if Result = nil then Result := GetProcAddress(Module, PChar('_' + Name + '@' + IntToStr(Bytes)));
end;

function CopyNativeResult(Value: PChar): String;
var Count: Integer;
begin
  Result := '';
  if Value = nil then Exit;
  Count := 0;
  while (Count < PluginCapacity) and (Value[Count] <> #0) do Inc(Count);
  if Count >= PluginCapacity then raise Exception.Create('Plugin result exceeds 65535 bytes');
  SetString(Result, Value, Count);
end;

constructor TPluginSession.Create(const AName, APath: String; ShowConsole, Direct: Boolean; ALog: TStrings;
  SettingsStore: TPluginSettingsStore);
begin
  inherited Create;
  FName := AName;
  FPath := APath;
  FShowConsole := ShowConsole;
  FDirect := Direct and not IsModernManagedPlugin(FPath);
  FLog := ALog;
  FSettingsStore := SettingsStore;
  FInterval := 300;
end;

destructor TPluginSession.Destroy;
begin
  Close(500);
  inherited Destroy;
end;

procedure TPluginSession.Log(const MessageText: String);
var Entry: String;
begin
  Entry := FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now) + ' | ' + FName + ' | ' + MessageText;
  OutputDebugString(PChar(Entry));
  if Assigned(FLog) then
  begin
    while FLog.Count >= 1000 do FLog.Delete(0);
    FLog.Add(Entry);
  end;
end;

procedure TPluginSession.Failed(const ErrorText: String);
var Delay: QWord;
begin
  Inc(FFailureCount);
  Delay := Min(30000, 2000 shl Min(4, FFailureCount - 1));
  FNextRetry := GetTickCount64 + Delay;
  FLastError := ErrorText;
  Log(ErrorText + ' | retry in ' + IntToStr(Delay div 1000) + ' s');
  StopHost;
  if FDirect then UnloadDirect;
end;

function TPluginSession.Alive: Boolean;
begin
  if FDirect then Result := FReady and (FModule <> 0)
  else Result := FReady and (FProcess <> 0) and (WaitForSingleObject(FProcess, 0) = WAIT_TIMEOUT);
end;

procedure TPluginSession.StopHost;
begin
  FReady := False;
  FDescriptions := nil;
  FDescriptionKnown := False;
  FSettingDefinitions := nil;
  FConfigurationError := '';
  if FProcess <> 0 then
  begin
    if WaitForSingleObject(FProcess, 0) = WAIT_TIMEOUT then
    begin
      TerminateProcess(FProcess, 1);
      WaitForSingleObject(FProcess, 500);
    end;
    CloseHandle(FProcess);
    FProcess := 0;
    FProcessId := 0;
  end;
  if FShared <> nil then UnmapViewOfFile(FShared);
  FShared := nil;
  if FMapping <> 0 then CloseHandle(FMapping);
  if FRequestEvent <> 0 then CloseHandle(FRequestEvent);
  if FReplyEvent <> 0 then CloseHandle(FReplyEvent);
  FMapping := 0;
  FRequestEvent := 0;
  FReplyEvent := 0;
end;

procedure TPluginSession.LaunchWorker(Is32: Boolean; const Root: String; Modern: Boolean);
var Guid: TGUID; Prefix, Executable, Command, DirectoryName: UnicodeString;
    Startup: TStartupInfoW; ProcessInfo: TProcessInformation; Flags: DWORD;
    ActualArch, ExpectedArch: String; IsDll: Boolean; Bytes: Int64;
begin
  StopHost;
  DirectoryName := UTF8Decode(IncludeTrailingPathDelimiter(Root));
  if Modern then
  begin
    if Is32 then Executable := DirectoryName + 'PluginBridge\x86\Modern\PluginHostModern.exe'
    else Executable := DirectoryName + 'PluginBridge\x64\Modern\PluginHostModern.exe';
  end
  else if Is32 then Executable := DirectoryName + 'PluginHost32.exe'
  else Executable := DirectoryName + 'PluginHost64.exe';
  if not FileExistsUTF8(UTF8Encode(Executable)) then
    raise Exception.Create('Plugin host missing: ' + UTF8Encode(Executable));
  InspectPluginPE(UTF8Encode(Executable), ActualArch, IsDll, Bytes);
  if Is32 then ExpectedArch := 'x86' else ExpectedArch := 'x64';
  if IsDll or (ActualArch <> ExpectedArch) then
    raise Exception.Create('Plugin host has the wrong file type or architecture (expected ' + ExpectedArch + ')');
  if CreateGUID(Guid) <> 0 then raise Exception.Create('Cannot create plugin connection ID');
  Prefix := 'Local\LCDSmartiePluginV2' + UnicodeString(GUIDToString(Guid));
  FMapping := CreateFileMappingW(INVALID_HANDLE_VALUE, nil, PAGE_READWRITE, 0,
    SizeOf(TPluginRequest), PWideChar(Prefix + '.map'));
  if FMapping = 0 then RaiseLastOSError;
  FShared := MapViewOfFile(FMapping, FILE_MAP_ALL_ACCESS, 0, 0, SizeOf(TPluginRequest));
  if FShared = nil then RaiseLastOSError;
  FillChar(FShared^, SizeOf(TPluginRequest), 0);
  FRequestEvent := CreateEventW(nil, False, False, PWideChar(Prefix + '.request'));
  if FRequestEvent = 0 then RaiseLastOSError;
  FReplyEvent := CreateEventW(nil, False, False, PWideChar(Prefix + '.response'));
  if FReplyEvent = 0 then RaiseLastOSError;
  FillChar(Startup, SizeOf(Startup), 0);
  FillChar(ProcessInfo, SizeOf(ProcessInfo), 0);
  Startup.cb := SizeOf(Startup);
  if FShowConsole and Is32 then Flags := CREATE_NEW_CONSOLE else Flags := CREATE_NO_WINDOW;
  Command := '"' + Executable + '" "' + Prefix + '" ' + UnicodeString(IntToStr(GetCurrentProcessId));
  UniqueString(Command);
  if not CreateProcessW(PWideChar(Executable), PWideChar(Command), nil, nil, False, Flags,
    nil, PWideChar(DirectoryName), Startup, ProcessInfo) then RaiseLastOSError;
  FProcess := ProcessInfo.hProcess;
  FProcessId := ProcessInfo.dwProcessId;
  CloseHandle(ProcessInfo.hThread);
  Log('Host started (PID ' + IntToStr(ProcessInfo.dwProcessId) + ')');
end;

procedure TPluginSession.StartHost;
var Value: String; Modern: Boolean;
begin
  Modern := IsModernManagedPlugin(FPath);
  LaunchWorker(PluginIs32Bit(FPath), ExtractFilePath(ParamStrUTF8(0)), Modern);
  if not Request(PluginLoad, 0, FPath, '', 10000, Value) then
  begin
    if Modern and (Value = 'Plugin host exited during request') then
      Value := Value + '; check the .NET 10 runtime and modern host files for the plugin architecture';
    raise Exception.Create(Value);
  end;
  FKind := FShared^.Kind;
  FInterval := FShared^.Refresh;
  FReady := True;
  Inc(FGeneration);
  Log('Loaded; minimum refresh ' + IntToStr(FInterval) + ' ms');
end;

procedure ProbeModernSupport(const Root: String; Is32: Boolean; out OK: Boolean; out Detail: String);
var Session: TPluginSession; Reply, Expected, Ignored: String;
begin
  OK := False;
  Session := TPluginSession.Create('Modern support check', '', False, False, nil);
  try
    try
      Session.LaunchWorker(Is32, Root, True);
      if Session.Request(PluginHealth, 0, 'host', '', 4000, Reply) then
      begin
        if Is32 then Expected := 'x86' else Expected := 'x64';
        OK := (Pos('Protocol=' + IntToStr(PluginProtocolVersion) + #10, Reply) = 1) and
          (Pos('Architecture=' + Expected + #10, Reply) > 0) and
          (Pos('CLR=10.', Reply) > 0);
        Detail := Reply;
        if not OK then Detail := 'Unexpected modern host response: ' + Reply;
      end
      else Detail := Reply + '; check the .NET 10 runtime and modern host files';
      if Session.FProcess <> 0 then
        Session.Request(PluginClose, 0, '', '', 500, Ignored);
    except on E: Exception do Detail := E.Message; end;
  finally Session.Free; end;
end;

function ProbePluginSupport(const Root: String; Is32: Boolean): TPluginSupportProbe;
var Session: TPluginSession; Reply, Expected, Ignored: String;
begin
  Result := Default(TPluginSupportProbe);
  ProbeModernSupport(Root, Is32, Result.ModernOK, Result.ModernDetail);
  Result.BridgeDetail := 'Not tested because the host is unavailable.';
  Session := TPluginSession.Create('Support check', '', False, False, nil);
  try
    try
      Session.LaunchWorker(Is32, Root);
      if not Session.Request(PluginHealth, 0, 'host', '', 3000, Reply) then
      begin
        Result.HostDetail := Reply;
        Exit;
      end;
      if Is32 then Expected := 'x86' else Expected := 'x64';
      Result.HostOK := (Pos('Protocol=' + IntToStr(PluginProtocolVersion) + #10, Reply) = 1) and
        (Pos('Architecture=' + Expected, Reply) > 0);
      Result.HostDetail := Reply;
      if not Result.HostOK then
      begin
        Result.HostDetail := 'Unexpected host protocol or architecture: ' + Reply;
        Exit;
      end;
      Result.BridgeOK := Session.Request(PluginHealth, 0, 'bridge', '', 4000, Reply);
      if Result.BridgeOK and (Pos('CLR=', Reply) = 1) then
      begin
        Result.Modules := Reply;
        Result.BridgeDetail := Copy(Reply, 1, Pos(#10, Reply + #10) - 1);
      end
      else
      begin
        Result.BridgeOK := False;
        Result.BridgeDetail := Reply;
      end;
      if Session.FProcess <> 0 then
        Session.Request(PluginClose, 0, '', '', 500, Ignored);
    except
      on E: Exception do
        if Result.HostOK then Result.BridgeDetail := E.Message
        else Result.HostDetail := E.Message;
    end;
  finally
    Session.Free;
  end;
end;

function TPluginSession.Request(Operation, FunctionId: DWORD; const A, B: String;
  Timeout: DWORD; out Value: String): Boolean;
var Handles: array[0..1] of THandle; WaitResult: DWORD; Started: QWord;
begin
  Result := False;
  if (Length(A) >= PluginCapacity) or (Length(B) >= PluginCapacity) then
  begin Value := 'Plugin parameter exceeds 65535 bytes'; Exit; end;
  if (FShared = nil) or (FProcess = 0) then
  begin Value := 'Plugin host unavailable'; Exit; end;
  Inc(FRequestId);
  FShared^.Version := PluginProtocolVersion;
  FShared^.RequestId := FRequestId;
  FShared^.ResponseId := 0;
  FShared^.Operation := Operation;
  FShared^.FunctionId := FunctionId;
  FShared^.FirstLength := Length(A);
  FShared^.SecondLength := Length(B);
  if A <> '' then Move(A[1], FShared^.First[0], Length(A));
  if B <> '' then Move(B[1], FShared^.Second[0], Length(B));
  FShared^.ResultLength := 0;
  Handles[0] := FReplyEvent;
  Handles[1] := FProcess;
  Started := GetTickCount64;
  if not SetEvent(FRequestEvent) then RaiseLastOSError;
  WaitResult := WaitForMultipleObjects(2, @Handles[0], False, Timeout);
  FLastDuration := GetTickCount64 - Started;
  case WaitResult of
    WAIT_TIMEOUT: Value := 'Plugin request timed out after ' + IntToStr(Timeout) + ' ms';
    WAIT_OBJECT_0 + 1: Value := 'Plugin host exited during request';
    WAIT_OBJECT_0:
      begin
        if (FShared^.Version <> PluginProtocolVersion) or
          (FShared^.ResponseId <> FRequestId) or (FShared^.ResultLength >= PluginCapacity) then
          Value := 'Invalid or mismatched plugin response'
        else
        begin
          SetString(Value, PAnsiChar(@FShared^.Reply[0]), FShared^.ResultLength);
          Result := FShared^.Status = 0;
          Exit;
        end;
      end;
  else Value := 'Plugin communication failed (' + IntToStr(GetLastError) + ')';
  end;
  // The request may still be executing. Discard its entire channel before any
  // later request, preventing late replies from ever being attributed to it.
  StopHost;
end;

procedure TPluginSession.LoadDirect;
var I, Minimum: Integer; Found: Boolean; Init: TNativeLifecycle; IntervalFunc: TMinRefresh;
begin
  if PluginIs32Bit(FPath) <> (SizeOf(Pointer) = 4) then
    raise Exception.Create('Direct execution requires a native DLL matching Smartie architecture');
  FModule := LoadLibraryW(PWideChar(UTF8Decode(FPath)));
  if FModule = 0 then RaiseLastOSError;
  Found := False;
  for I := 1 to PluginMaxFunctions do
  begin
    FFunctions[I] := TNativeFunction(NativeExport(FModule, 'function' + IntToStr(I), 8));
    if Assigned(FFunctions[I]) then Found := True;
  end;
  if not Found then raise Exception.Create('Direct execution requires native function exports');
  Init := TNativeLifecycle(NativeExport(FModule, 'SmartieInit', 0));
  FFini := TNativeLifecycle(NativeExport(FModule, 'SmartieFini', 0));
  FInfo := TNativeMetadata(NativeExport(FModule, 'SmartieInfo', 0));
  FDemo := TNativeMetadata(NativeExport(FModule, 'SmartieDemo', 0));
  FDescription := TNativeMetadata(NativeExport(FModule, 'SmartieDescribe', 0));
  FSettingsMethod := TNativeMetadata(NativeExport(FModule, 'SmartieSettings', 0));
  FConfigureMethod := TNativeConfigure(NativeExport(FModule, 'SmartieConfigure', 4));
  IntervalFunc := TMinRefresh(NativeExport(FModule, 'GetMinRefreshInterval', 0));
  if Assigned(Init) then Init();
  FInitialized := True;
  FInterval := 300;
  if Assigned(IntervalFunc) then
  begin
    Minimum := IntervalFunc();
    if Minimum > 0 then FInterval := Minimum;
  end;
  if SizeOf(Pointer) = 8 then FKind := 1 else FKind := 2;
  FReady := True;
  Inc(FGeneration);
  Log('Loaded in direct compatibility mode (no process timeout protection)');
end;

procedure TPluginSession.UnloadDirect;
begin
  FReady := False;
  if FModule <> 0 then
  begin
    try
      if FInitialized and Assigned(FFini) then FFini();
    except on E: Exception do Log('SmartieFini: ' + E.Message); end;
    FInitialized := False;
    FreeLibrary(FModule);
    FModule := 0;
  end;
  FillChar(FFunctions, SizeOf(FFunctions), 0);
  FInfo := nil;
  FDemo := nil;
  FDescription := nil;
  FSettingsMethod := nil;
  FConfigureMethod := nil;
  FFini := nil;
end;

function TPluginSession.EnsureReady: Boolean;
begin
  Result := Alive;
  if Result then Exit;
  if GetTickCount64 < FNextRetry then Exit;
  if FReady and not FDirect then Log('Host exited between requests; restarting');
  try
    if not FileExistsUTF8(FPath) then raise Exception.Create('Plugin file not found');
    if FDirect then LoadDirect else StartHost;
    InitializeSettings;
    FLastError := '';
    Result := True;
  except on E: Exception do Failed(E.Message); end;
end;

// Do not log or persist the JSON sent to a plugin. The normal worker timeout
// still applies, and the optional settings operations do not alter protocol 2.
function TPluginSession.SettingsRequest(Operation: DWORD; const Payload: String;
  out Reply: String): Boolean;
begin
  Reply := '';
  if Length(Payload) >= PluginCapacity then Exit(False);
  if FDirect then
  begin
    if not Assigned(FSettingsMethod) or not Assigned(FConfigureMethod) then
      Exit(Operation = PluginSettings);
    if Operation = PluginSettings then Reply := CopyNativeResult(FSettingsMethod())
    else Reply := CopyNativeResult(FConfigureMethod(PChar(Payload)));
    Exit(True);
  end;
  Result := Request(Operation, 0, Payload, '', 4000, Reply);
  if (Operation = PluginConfigure) and Assigned(FShared) then
  begin
    FillChar(FShared^.First, SizeOf(FShared^.First), 0);
    FillChar(FShared^.Reply, SizeOf(FShared^.Reply), 0);
  end;
end;

procedure TPluginSession.InitializeSettings;
var Reply, Warning, ErrorText, Payload: String; Values: TPluginSettingValues;
begin
  FSettingDefinitions := nil;
  FConfigurationError := '';
  if not SettingsRequest(PluginSettings, '', Reply) then
  begin
    if not Alive then raise Exception.Create('Plugin settings discovery failed');
    Exit; // Previous workers do not implement this optional request.
  end;
  if Reply = '' then Exit;
  if IsPluginDiagnostic(Reply) or not ParsePluginSettings(Reply, FSettingDefinitions) then
  begin Log('Optional plugin settings description is invalid'); Exit; end;
  if Assigned(FSettingsStore) then FSettingsStore.ReadValues(FName, FSettingDefinitions, Values, Warning)
  else
  begin Values := DefaultPluginSettings(FSettingDefinitions); Warning := ''; end;
  if Warning <> '' then begin FConfigurationError := Warning; Exit; end;
  if not ValidatePluginSettings(FSettingDefinitions, Values, ErrorText) then
  begin FConfigurationError := ErrorText; Exit; end;
  Payload := PluginSettingsJSON(Values);
  if not SettingsRequest(PluginConfigure, Payload, Reply) then
  begin
    if not Alive then raise Exception.Create('Plugin settings application failed');
    FConfigurationError := 'Plugin settings could not be applied.';
  end
  else if Reply <> '' then FConfigurationError := SafeConfigurationError(FSettingDefinitions, Reply);
  if FConfigurationError <> '' then Log('Plugin settings need attention');
end;

function TPluginSession.EnsureDescriptions(AllowLoad, Refresh: Boolean): Boolean;
var Raw, AvailableText: String; Available: TStringList; Generation: DWORD;
begin
  Result := False;
  if FDescriptionKnown and (FDescriptionGeneration = FGeneration) and Alive and not Refresh then
    Exit(True);
  if not AllowLoad then Exit;
  if not EnsureReady then Exit;
  Generation := FGeneration;
  FDescriptions := nil;
  FDescriptionKnown := False;
  Raw := Execute(PluginDescription, 0, '', '');
  if not Alive or (Generation <> FGeneration) then Exit;
  if (Raw <> '') and not IsPluginDiagnostic(Raw) then
  begin
    AvailableText := Execute(PluginFunctions, 0, '', '');
    if not Alive or (Generation <> FGeneration) then Exit;
    if IsPluginDiagnostic(AvailableText) then Exit;
    Available := TStringList.Create;
    try
      Available.Delimiter := ',';
      Available.StrictDelimiter := True;
      Available.DelimitedText := AvailableText;
      ParsePluginDescription(Raw, Available, FDescriptions);
    finally Available.Free; end;
  end;
  FDescriptionGeneration := Generation;
  FDescriptionKnown := True;
  Result := True;
end;

function TPluginSession.Execute(Operation, FunctionId: DWORD; const A, B: String;
  ExpectedGeneration: DWORD): String;
var Value, Context: String; Started: QWord; Timeout: DWORD; I: Integer;
begin
  case Operation of
    PluginCall: Context := 'function' + IntToStr(FunctionId);
    PluginInfo: Context := 'SmartieInfo';
    PluginDemo: Context := 'SmartieDemo';
    PluginFunctions: Context := 'Function discovery';
    PluginDescription: Context := 'SmartieDescribe';
  else Context := 'request'; end;
  if not EnsureReady then Exit('[Dll: ' + FName + ': ' + FLastError + ']');
  if (Operation = PluginCall) and (FConfigurationError <> '') then
    Exit('[Dll: Plugin settings: ' + FConfigurationError + ']');
  // A named function was resolved for a particular worker generation. If the
  // worker restarted before invocation, never call a possibly different ID.
  if (ExpectedGeneration <> 0) and (FGeneration <> ExpectedGeneration) then
    Exit('[Dll: Plugin restarted; retry named function]');
  if (Length(A) >= PluginCapacity) or (Length(B) >= PluginCapacity) then
    Exit('[Dll: Plugin parameter exceeds 65535 bytes]');
  try
    if FDirect then
    begin
      Started := GetTickCount64;
      case Operation of
        PluginCall:
          if (FunctionId >= 1) and (FunctionId <= PluginMaxFunctions) and Assigned(FFunctions[FunctionId]) then
            Value := CopyNativeResult(FFunctions[FunctionId](PChar(A), PChar(B)))
          else
          begin
            if FLastError <> Context + ': Function not found' then
            begin FLastError := Context + ': Function not found'; Log(FLastError); end;
            Exit('[Dll: Function not found]');
          end;
        PluginInfo: if Assigned(FInfo) then Value := CopyNativeResult(FInfo()) else Value := '';
        PluginDemo: if Assigned(FDemo) then Value := CopyNativeResult(FDemo()) else Value := '';
        PluginDescription: if Assigned(FDescription) then Value := CopyNativeResult(FDescription()) else Value := '';
        PluginFunctions:
          begin
            Value := '';
            for I := 1 to PluginMaxFunctions do
              if Assigned(FFunctions[I]) then
              begin
                if Value <> '' then Value := Value + ',';
                Value := Value + IntToStr(I);
              end;
          end;
      end;
      FLastDuration := GetTickCount64 - Started;
    end
    else
    begin
      if Operation = PluginCall then Timeout := 5000 else Timeout := 4000;
      if not Request(Operation, FunctionId, A, B, Timeout, Value) then
      begin
        if not Alive then Failed(Context + ': ' + Value)
        else if Operation = PluginDescription then
        begin Log(Context + ': ' + Value); Exit(''); end
        else if FLastError <> Context + ': ' + Value then
        begin FLastError := Context + ': ' + Value; Log(FLastError); end;
        Exit('[Dll: ' + Value + ']');
      end;
    end;
    Result := Value;
    if IsPluginDiagnostic(Value) then
    begin
      if Operation = PluginDescription then
      begin Log(Context + ': ' + Value); Exit(''); end;
      if FLastError <> Context + ': ' + Value then
      begin FLastError := Context + ': ' + Value; Log(FLastError); end;
      Exit;
    end;
    if Operation = PluginDescription then Exit;
    FLastSuccess := GetTickCount64;
    FLastSuccessTime := Now;
    if Operation = PluginCall then FFailureCount := 0;
    FNextRetry := 0;
    FLastError := '';
  except
    on E: Exception do
    begin
      Failed(E.Message);
      Result := '[Dll: ' + FName + ': ' + E.Message + ']';
    end;
  end;
end;

procedure TPluginSession.Close(Timeout: DWORD);
var Ignored: String;
begin
  if FDirect then UnloadDirect
  else if Alive and (Timeout > 0) then
  begin
    try
      if Request(PluginClose, 0, '', '', Timeout, Ignored) then
        WaitForSingleObject(FProcess, 100)
      else Log('Shutdown: ' + Ignored);
    except on E: Exception do Log('Shutdown: ' + E.Message); end;
  end;
  StopHost;
end;

procedure TPluginSession.Restart(Direct: Boolean);
begin
  Close(500);
  FDirect := Direct and not IsModernManagedPlugin(FPath);
  FNextRetry := 0;
  FFailureCount := 0;
  FLastError := '';
  Inc(FGeneration);
  Log('Restart requested');
end;

function TPluginSession.StatusText: String;
var Tick: QWord;
begin
  Tick := GetTickCount64;
  if Alive then
  begin
    Result := 'Ready';
    if FConfigurationError <> '' then Result := Result + ' | Last error: Plugin settings: ' + FConfigurationError
    else if FLastError <> '' then Result := Result + ' | Last error: ' + FLastError;
  end
  else if FLastError <> '' then Result := 'Unavailable: ' + FLastError
  else Result := 'Not loaded';
  if FDirect then Result := Result + ' | Direct compatibility mode'
  else Result := Result + ' | Isolated';
  if FProcessId <> 0 then Result := Result + ' | PID ' + IntToStr(FProcessId);
  if FKind <> 0 then Result := Result + ' | Min refresh ' + IntToStr(FInterval) + ' ms';
  if FLastSuccess <> 0 then Result := Result + ' | Last success ' +
    FormatDateTime('hh:nn:ss', FLastSuccessTime) + ' | Call ' + IntToStr(FLastDuration) + ' ms';
  if FNextRetry > Tick then
    Result := Result + ' | Retry in ' + IntToStr((FNextRetry - Tick + 999) div 1000) + ' s';
end;

constructor TPluginManager.Create(const DirectoryName: String; SettingsStore: TPluginSettingsStore;
  SaveSettings: TPluginSettingsSave);
begin
  inherited Create;
  FDirectory := IncludeTrailingPathDelimiter(DirectoryName);
  FSettingsStore := SettingsStore;
  FSaveSettings := SaveSettings;
  FItems := TList.Create;
  FLog := TStringList.Create;
  FLock := TCriticalSection.Create;
end;

destructor TPluginManager.Destroy;
var I: Integer;
begin
  Shutdown;
  for I := 0 to FItems.Count - 1 do TObject(FItems[I]).Free;
  FItems.Free;
  FLog.Free;
  FLock.Free;
  inherited Destroy;
end;

function TPluginManager.GetSession(Index: Integer): TPluginSession;
begin
  Result := nil;
  if (Index >= 0) and (Index < FItems.Count) then Result := TPluginSession(FItems[Index]);
end;

function TPluginManager.Find(const Name: String; ShowConsole, Direct: Boolean): Integer;
var Canonical: String; I: Integer; Session: TPluginSession;
begin
  Canonical := NormalizePluginName(Name);
  FLock.Enter;
  try
    for I := 0 to FItems.Count - 1 do
    begin
      Session := GetSession(I);
      if SameText(Session.Name, Canonical) then
      begin
        Session.FShowConsole := ShowConsole;
        Exit(I);
      end;
    end;
    Result := FItems.Add(TPluginSession.Create(Canonical, FDirectory + Canonical, ShowConsole, Direct, FLog, FSettingsStore));
  finally FLock.Leave; end;
end;

function TPluginManager.Execute(Index: Integer; Operation, FunctionId: DWORD;
  const A, B: String; ExpectedGeneration: DWORD): String;
var Session: TPluginSession;
begin
  FLock.Enter;
  try
    Session := GetSession(Index);
    if Session = nil then Result := '[Dll: Plugin could not be loaded]'
    else Result := Session.Execute(Operation, FunctionId, A, B, ExpectedGeneration);
  finally FLock.Leave; end;
end;

function TPluginManager.GetSettings(Index: Integer; out Definitions: TPluginSettingDefinitions;
  out Values: TPluginSettingValues; out Warning: String): Boolean;
var Session: TPluginSession;
begin
  Definitions := nil;
  Values := nil;
  Warning := '';
  Result := False;
  FLock.Enter;
  try
    Session := GetSession(Index);
    if not Assigned(Session) or not Session.EnsureReady then Exit;
    Definitions := Session.FSettingDefinitions;
    if Length(Definitions) = 0 then Exit;
    if Assigned(FSettingsStore) then
      FSettingsStore.ReadValues(Session.Name, Definitions, Values, Warning)
    else Values := DefaultPluginSettings(Definitions);
    if Warning = '' then Warning := Session.FConfigurationError;
    Result := True;
  finally FLock.Leave; end;
end;

function TPluginManager.ApplySettings(Index: Integer; const Values: TPluginSettingValues;
  out ErrorText: String): Boolean;
var Session: TPluginSession; Previous, Candidate: TStringList; Payload, Reply: String;
    Accepted, StoreChanged: Boolean;
begin
  Result := False;
  ErrorText := 'Plugin settings are unavailable.';
  Previous := nil;
  Candidate := nil;
  FLock.Enter;
  try
    Session := GetSession(Index);
    if not Assigned(Session) or not Assigned(FSettingsStore) or not Session.EnsureReady then Exit;
    if Length(Session.FSettingDefinitions) = 0 then Exit;
    if not ValidatePluginSettings(Session.FSettingDefinitions, Values, ErrorText) then Exit;
    Payload := PluginSettingsJSON(Values);
    // Encode and protect secrets before changing the live plugin. Keep the
    // old persisted values until both configuration and saving succeed.
    StoreChanged := False;
    try
      Previous := FSettingsStore.Snapshot(Session.Name);
      Candidate := FSettingsStore.PrepareUpdate(Session.Name, Session.FSettingDefinitions, Values);
      Accepted := Session.SettingsRequest(PluginConfigure, Payload, Reply);
      if not Accepted or (Reply <> '') then
      begin
        if not Accepted then ErrorText := 'Plugin settings request failed.'
        else ErrorText := SafeConfigurationError(Session.FSettingDefinitions, Reply);
        Session.Restart(Session.Direct);
        Exit;
      end;
      FSettingsStore.Replace(Session.Name, Candidate);
      StoreChanged := True;
      if Assigned(FSaveSettings) then FSaveSettings();
      Session.FConfigurationError := '';
      Session.FDescriptionKnown := False;
      Session.FDescriptions := nil;
      Inc(Session.FGeneration);
      Session.Log('Plugin settings saved and applied');
      ErrorText := '';
      Result := True;
    except
      on E: Exception do
      begin
        if StoreChanged then FSettingsStore.Replace(Session.Name, Previous);
        Session.Restart(Session.Direct);
        ErrorText := 'Plugin settings could not be saved or applied. Previous settings retained.';
      end;
    end;
  finally
    Previous.Free;
    Candidate.Free;
    FLock.Leave;
  end;
end;

function TPluginManager.TryCachedDescriptions(const Name: String;
  out Descriptions: TPluginFunctionDescriptions): Boolean;
var I: Integer; Session: TPluginSession; Canonical: String;
begin
  Result := False;
  Descriptions := nil;
  Canonical := NormalizePluginName(Name);
  if not FLock.TryEnter then Exit;
  try
    for I := 0 to FItems.Count - 1 do
    begin
      Session := GetSession(I);
      if Assigned(Session) and SameText(Session.Name, Canonical) then
      begin
        Descriptions := Copy(Session.FDescriptions);
        Exit(Length(Descriptions) > 0);
      end;
    end;
  finally FLock.Leave; end;
end;

function TPluginManager.DescribeFunctions(Index: Integer; Refresh: Boolean;
  out Descriptions: TPluginFunctionDescriptions): Boolean;
var Session: TPluginSession;
begin
  Descriptions := nil;
  Result := False;
  FLock.Enter;
  try
    Session := GetSession(Index);
    if not Assigned(Session) or not Session.EnsureDescriptions(True, Refresh) then Exit;
    Descriptions := Session.FDescriptions;
    Result := Length(Descriptions) > 0;
  finally FLock.Leave; end;
end;

function TPluginManager.ResolveAlias(Index: Integer; const Alias: String; AllowLoad: Boolean;
  out FunctionId: Integer; out Generation: DWORD; out ErrorText: String): Boolean;
var Session: TPluginSession;
begin
  FunctionId := 0;
  Generation := 0;
  ErrorText := '';
  Result := False;
  if not IsPluginFunctionAlias(Alias) then
  begin ErrorText := 'Invalid function name'; Exit; end;
  FLock.Enter;
  try
    Session := GetSession(Index);
    if not Assigned(Session) then
    begin ErrorText := 'Plugin could not be loaded'; Exit; end;
    if not Session.EnsureDescriptions(AllowLoad, False) then
    begin
      if AllowLoad then
      begin
        ErrorText := Session.FLastError;
        if ErrorText = '' then ErrorText := 'Function descriptions unavailable';
      end;
      Exit;
    end;
    if not FindPluginFunctionAlias(Session.FDescriptions, Alias, FunctionId) then
    begin ErrorText := 'Unknown function name "' + Alias + '" in ' + Session.Name; Exit; end;
    Generation := Session.Generation;
    Result := True;
  finally FLock.Leave; end;
end;

function TPluginManager.Status(const Name: String): String;
var I: Integer; Canonical: String;
begin
  Result := 'Not loaded';
  Canonical := NormalizePluginName(Name);
  FLock.Enter;
  try
    for I := 0 to FItems.Count - 1 do
      if SameText(GetSession(I).Name, Canonical) then Exit(GetSession(I).StatusText);
  finally FLock.Leave; end;
end;

function TPluginManager.TryStatusSnapshot(Values: TStrings): Boolean;
var I: Integer;
begin
  Values.Clear;
  Result := FLock.TryEnter;
  if not Result then Exit;
  try
    for I := 0 to FItems.Count - 1 do
      Values.Values[GetSession(I).Name] := GetSession(I).StatusText;
  finally FLock.Leave; end;
end;

function TPluginManager.Diagnostics: String;
var I: Integer;
begin
  FLock.Enter;
  try
    Result := 'Plugin health' + LineEnding;
    for I := 0 to FItems.Count - 1 do
      Result := Result + GetSession(I).Name + ' | ' + GetSession(I).StatusText + LineEnding;
    Result := Result + LineEnding + 'Recent events' + LineEnding + FLog.Text;
  finally FLock.Leave; end;
end;

procedure TPluginManager.Restart(Index: Integer; Direct: Boolean);
begin
  FLock.Enter;
  try
    if GetSession(Index) <> nil then GetSession(Index).Restart(Direct);
  finally FLock.Leave; end;
end;

procedure TPluginManager.Shutdown;
var I: Integer; Deadline, Tick: QWord;
begin
  FLock.Enter;
  try
    Deadline := GetTickCount64 + 2500;
    for I := 0 to FItems.Count - 1 do
    begin
      Tick := GetTickCount64;
      if Tick < Deadline then GetSession(I).Close(Min(500, Deadline - Tick))
      else GetSession(I).Close(0);
    end;
  finally FLock.Leave; end;
end;

end.
