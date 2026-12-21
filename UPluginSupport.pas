unit UPluginSupport;

{$mode Delphi}

interface

uses Classes, SysUtils, UPluginHost;

type
  TSupportFileKind = (sfHost, sfConfig, sfBridge, sfRuntime, sfCLR, sfLegacy, sfModernHost, sfModernConfig);
  TSupportFile = record
    Kind: TSupportFileKind;
    Architecture, RelativePath, Status, Version, LoadStatus, Detail, ProbeDetail: String;
    Required, Valid, Is32: Boolean;
  end;
  TSupportFiles = array of TSupportFile;

function FileVersion(const Path: String): String;
function ScanPluginSupport(const Root: String): TSupportFiles;
procedure ApplySupportProbe(var Files: TSupportFiles; const Root: String;
  Target32Bit: Boolean; const Probe: TPluginSupportProbe);
function SupportReport(const Root: String; const Files: TSupportFiles): String;
function Supports64BitWorkers: Boolean;

implementation

uses Windows, LazFileUtils, LazUTF8, Registry, DOM, XMLRead, StrUtils;

const
  RuntimeNames: array[0..8] of String = ('msvcp140.dll', 'vcruntime140.dll',
    'concrt140.dll', 'msvcp140_1.dll', 'msvcp140_2.dll', 'msvcp140_atomic_wait.dll',
    'msvcp140_codecvt_ids.dll', 'vccorlib140.dll', 'vcruntime140_threads.dll');

function Supports64BitWorkers: Boolean;
var Wow64: BOOL;
begin
  Result := SizeOf(Pointer) = 8;
  if not Result then
  begin
    Wow64 := False;
    if IsWow64Process(GetCurrentProcess, @Wow64) then Result := Wow64;
  end;
end;

function FileVersion(const Path: String): String;
var WidePath: UnicodeString; Size, Dummy, InfoSize: DWORD;
    Buffer: Pointer; Info: PVSFixedFileInfo;
begin
  Result := 'Not provided';
  WidePath := UTF8Decode(Path);
  Size := GetFileVersionInfoSizeW(PWideChar(WidePath), Dummy);
  if Size = 0 then Exit;
  GetMem(Buffer, Size);
  try
    if GetFileVersionInfoW(PWideChar(WidePath), 0, Size, Buffer) and
      VerQueryValueW(Buffer, PWideChar(UnicodeString('\')), Pointer(Info), InfoSize) and
      Assigned(Info) and (InfoSize >= SizeOf(Info^)) and (Info^.dwSignature = $FEEF04BD) then
      // The version fields are unsigned DWORDs. HiWord's signed argument
      // can raise a range error when a valid version component exceeds 32767.
      Result := Format('%d.%d.%d.%d', [
        (Info^.dwFileVersionMS shr 16) and $FFFF,
        Info^.dwFileVersionMS and $FFFF,
        (Info^.dwFileVersionLS shr 16) and $FFFF,
        Info^.dwFileVersionLS and $FFFF]);
  finally FreeMem(Buffer); end;
end;

function OpenRead(const Path: String; out Handle: THandle): THandleStream;
begin
  Handle := CreateFileW(PWideChar(UTF8Decode(Path)), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil, OPEN_EXISTING,
    FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then RaiseLastOSError;
  try Result := THandleStream.Create(Handle);
  except CloseHandle(Handle); raise; end;
end;

procedure InspectConfig(const Path: String; out Detail: String);
var Document: TXMLDocument; RootNode, Startup, Runtime: TDOMNode;
    Handle: THandle; Stream: THandleStream;
begin
  Document := nil;
  Stream := OpenRead(Path, Handle);
  try
    // Keep diagnostic parsing bounded. A host configuration is a small XML file.
    if Stream.Size > 1048576 then raise Exception.Create('Unexpectedly large host configuration');
    ReadXMLFile(Document, Stream);
    RootNode := Document.DocumentElement;
    if (RootNode = nil) or (RootNode.NodeName <> 'configuration') then
      raise Exception.Create('Expected a configuration XML root');
    Startup := RootNode.FindNode('startup');
    if Startup = nil then raise Exception.Create('Missing .NET startup configuration');
    Runtime := Startup.FindNode('supportedRuntime');
    if (Runtime = nil) or (TDOMElement(Runtime).GetAttribute('version') <> 'v4.0') then
      raise Exception.Create('Expected supportedRuntime version v4.0');
    if not SameText(UTF8Encode(TDOMElement(Startup).GetAttribute('useLegacyV2RuntimeActivationPolicy')), 'true') then
      raise Exception.Create('Legacy CLR activation policy is absent');
    Detail := 'Valid XML; CLR v4.0 and legacy activation policy configured.';
  finally Document.Free; Stream.Free; CloseHandle(Handle); end;
end;

function FrameworkVersion: String;
var Reg: TRegistry; Release: Integer;
begin
  Result := 'Not reported';
  Reg := TRegistry.Create(KEY_READ or KEY_WOW64_32KEY);
  try
    Reg.RootKey := HKEY_LOCAL_MACHINE;
    if Reg.OpenKeyReadOnly('\SOFTWARE\Microsoft\NET Framework Setup\NDP\v4\Full') then
    begin
      if Reg.ValueExists('Version') then Result := Reg.ReadString('Version');
      if Reg.ValueExists('Release') then
      begin
        Release := Reg.ReadInteger('Release');
        Result := Result + ' (release ' + IntToStr(Release) + ')';
      end;
    end;
  except
    on E: Exception do Result := 'Registry unavailable';
  end;
  Reg.Free;
end;

function ScanPluginSupport(const Root: String): TSupportFiles;
var Arch: String; Is32: Boolean;
  procedure Add(Kind: TSupportFileKind; const RelativePath: String; Required, Dll: Boolean);
  var Item: TSupportFile; Path, ActualArch, ConfigDetail: String; ActualDll: Boolean; Bytes: Int64;
  begin
    Item := Default(TSupportFile);
    Item.Kind := Kind;
    Item.Architecture := Arch;
    Item.RelativePath := RelativePath;
    Item.Required := Required;
    Item.Is32 := Is32;
    Item.LoadStatus := 'Not tested';
    Path := IncludeTrailingPathDelimiter(Root) + RelativePath;
    Item.Detail := Path;
    if not Is32 and (Arch = 'x64') and not Supports64BitWorkers then
    begin
      Item.Required := False;
      Item.Status := 'Not applicable';
      Item.LoadStatus := '32-bit Windows';
    end
    else if Kind = sfCLR then
    begin
      Item.Version := FrameworkVersion;
      Item.Status := 'Runtime check';
      Item.Detail := 'Registry version: ' + Item.Version + LineEnding +
        'Test the host to verify actual CLR activation.';
    end
    else if not FileExistsUTF8(Path) then
    begin
      if Required then Item.Status := 'Missing'
      else if Kind = sfLegacy then Item.Status := 'Not needed'
      else Item.Status := 'Optional / absent';
      Item.Detail := Item.Detail + LineEnding + 'File absent.';
    end
    else
    try
      if Kind = sfModernConfig then
      begin
        Item.Valid := True;
        Item.Status := 'Present';
        Item.LoadStatus := 'Configuration';
      end
      else if Kind = sfConfig then
      begin
        InspectConfig(Path, ConfigDetail);
        Item.Detail := Item.Detail + LineEnding + ConfigDetail;
        Item.LoadStatus := 'Configuration';
        Item.Valid := True;
        Item.Status := 'Valid XML';
      end
      else
      begin
        InspectPluginPE(Path, ActualArch, ActualDll, Bytes);
        Item.Detail := Item.Detail + LineEnding + 'Size: ' + IntToStr(Bytes) + ' bytes';
        // Version metadata is independent of the structural health of a PE file.
        // A metadata read problem must not mark an otherwise valid file invalid.
        try
          Item.Version := FileVersion(Path);
        except
          on E: Exception do
          begin
            Item.Version := 'Unavailable';
            Item.Detail := Item.Detail + LineEnding + 'Version read: ' + E.Message;
          end;
        end;
        if Kind = sfLegacy then
        begin
          Item.Architecture := ActualArch;
          Item.Status := 'Legacy / unused';
          Item.LoadStatus := 'Previous builds';
          Item.Valid := True;
        end
        else if ActualArch <> Arch then
        begin
          Item.Status := 'Wrong architecture';
          Item.Detail := Item.Detail + LineEnding + 'Expected ' + Arch + ', found ' + ActualArch + '.';
        end
        else if ActualDll <> Dll then
        begin
          Item.Status := 'Wrong file type';
          Item.Detail := Item.Detail + LineEnding + 'Expected a ' + IfThen(Dll, 'DLL', 'host executable') + '.';
        end
        else
        begin Item.Valid := True; Item.Status := 'Present'; end;
      end;
    except
      on E: Exception do
      begin
        Item.Status := 'Invalid / unreadable';
        Item.Detail := Item.Detail + LineEnding + E.Message;
      end;
    end;
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Item;
  end;
  procedure AddArchitecture;
  var Host, Prefix: String; I: Integer;
  begin
    if Is32 then Host := 'PluginHost32.exe' else Host := 'PluginHost64.exe';
    Prefix := 'PluginBridge\' + Arch + '\';
    Add(sfHost, Host, True, False);
    Add(sfConfig, Host + '.config', True, False);
    Add(sfBridge, Prefix + 'DNBridge.dll', True, True);
    for I := Low(RuntimeNames) to High(RuntimeNames) do
      Add(sfRuntime, Prefix + RuntimeNames[I], I <= 1, True);
    if not Is32 then Add(sfRuntime, Prefix + 'vcruntime140_1.dll', False, True);
    Add(sfCLR, '.NET Framework CLR', False, False);
    Add(sfModernHost, Prefix + 'Modern\PluginHostModern.exe', False, False);
    Add(sfModernConfig, Prefix + 'Modern\PluginHostModern.dll', False, True);
    Add(sfModernConfig, Prefix + 'Modern\PluginHostModern.runtimeconfig.json', False, False);
    Add(sfModernConfig, Prefix + 'Modern\PluginHostModern.deps.json', False, False);
  end;
begin
  Result := nil;
  Is32 := False; Arch := 'x64'; AddArchitecture;
  Is32 := True; Arch := 'x86'; AddArchitecture;
  Arch := 'Legacy';
  Add(sfLegacy, 'LegacyLoader.exe', False, False);
  Add(sfLegacy, 'DNBridge.dll', False, True);
end;

procedure ApplySupportProbe(var Files: TSupportFiles; const Root: String;
  Target32Bit: Boolean; const Probe: TPluginSupportProbe);
var Modules: TStringList; I: Integer; LoadedPath, ExpectedPath: String;
begin
  Modules := TStringList.Create;
  try
    Modules.Text := Probe.Modules;
    for I := 0 to High(Files) do
    with Files[I] do
      if (Files[I].Is32 = Target32Bit) and (Kind <> sfLegacy) and (Status <> 'Not applicable') then
      begin
        ProbeDetail := '';
        case Kind of
          sfModernHost, sfModernConfig:
            begin
              if Probe.ModernOK then LoadStatus := 'Handshake passed'
              else LoadStatus := 'Unavailable';
              ProbeDetail := Probe.ModernDetail;
            end;
          sfHost:
            begin
              if Probe.HostOK then LoadStatus := 'Handshake passed' else LoadStatus := 'Failed';
              ProbeDetail := Probe.HostDetail;
            end;
          sfBridge, sfRuntime:
            begin
              LoadedPath := Modules.Values[ExtractFileName(RelativePath)];
              ExpectedPath := IncludeTrailingPathDelimiter(Root) + RelativePath;
              if LoadedPath <> '' then
              begin
                if SameText(LoadedPath, ExpectedPath) then LoadStatus := 'Loaded locally'
                else LoadStatus := 'Loaded elsewhere';
                ProbeDetail := 'Actually loaded: ' + LoadedPath;
              end
              else if not Probe.HostOK then LoadStatus := 'Not tested'
              else if not Probe.BridgeOK then
              begin LoadStatus := 'Not confirmed'; ProbeDetail := Probe.BridgeDetail; end
              else LoadStatus := 'Not loaded in test';
              if Kind = sfBridge then
              begin
                if Probe.HostOK and not Probe.BridgeOK then LoadStatus := 'Failed';
                ProbeDetail := ProbeDetail + LineEnding + Probe.BridgeDetail;
              end;
            end;
          sfCLR:
            begin
              if Probe.BridgeOK then LoadStatus := 'CLR initialized'
              else LoadStatus := 'Not confirmed';
              ProbeDetail := Probe.BridgeDetail;
              if Modules.Values['clr.dll'] <> '' then
                ProbeDetail := ProbeDetail + LineEnding + Modules.Values['clr.dll'];
            end;
        end;
      end;
  finally Modules.Free; end;
end;

function SupportReport(const Root: String; const Files: TSupportFiles): String;
var I: Integer;
begin
  Result := 'Plugin support files' + LineEnding + 'Installation: ' + Root + LineEnding +
    'File inspection checks PE headers and versions. Load results come from isolated test workers.' + LineEnding;
  for I := 0 to High(Files) do
    with Files[I] do
      Result := Result + LineEnding + Architecture + ' | ' + RelativePath + ' | ' + Status +
        ' | ' + Version + ' | ' + LoadStatus + LineEnding + Detail + LineEnding + ProbeDetail + LineEnding;
end;

end.
