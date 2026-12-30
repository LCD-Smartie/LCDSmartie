unit UPluginSettings;

{$mode Delphi}

interface

uses Classes, SysUtils, IniFiles, SyncObjs;

type
  TPluginSettingDefinition = record
    Key, Name, Kind, Description, DefaultValue: String;
    Required: Boolean;
    Choices: array of String;
  end;
  TPluginSettingDefinitions = array of TPluginSettingDefinition;

  TPluginSettingValue = record
    Key, Value: String;
  end;
  TPluginSettingValues = array of TPluginSettingValue;
  TPluginSettingsSave = procedure of object;

  // Each TConfig owns one store. Entries remain encoded in memory until a
  // plugin's schema requests the corresponding values.
  TPluginSettingsStore = class
  private
    FEntries: TStringList;
    FLock: TCriticalSection;
    function EntryPrefix(const PluginName: String): String;
  public
    constructor Create;
    destructor Destroy; override;
    procedure LoadFromIni(Ini: TCustomIniFile);
    procedure SaveToIni(Ini: TCustomIniFile);
    procedure ReadValues(const PluginName: String; const Definitions: TPluginSettingDefinitions;
      out Values: TPluginSettingValues; out Warning: String);
    function SavedCount(const PluginName: String; const Definitions: TPluginSettingDefinitions): Integer;
    function Snapshot(const PluginName: String): TStringList;
    function PrepareUpdate(const PluginName: String; const Definitions: TPluginSettingDefinitions;
      const Values: TPluginSettingValues): TStringList;
    procedure Replace(const PluginName: String; Entries: TStrings);
  end;

function ParsePluginSettings(const Text: String; out Definitions: TPluginSettingDefinitions): Boolean;
function DefaultPluginSettings(const Definitions: TPluginSettingDefinitions): TPluginSettingValues;
function ValidatePluginSettings(const Definitions: TPluginSettingDefinitions;
  const Values: TPluginSettingValues; out ErrorText: String): Boolean;
function PluginSettingsJSON(const Values: TPluginSettingValues): String;
function SafeConfigurationError(const Definitions: TPluginSettingDefinitions;
  const Reply: String): String;

implementation

uses Windows, Math, fpjson, jsonparser, LazUTF8, UPluginDescription;

const
  SectionName = 'Plugin Settings V2';
  MaxSettings = 32;
  MaxSettingBytes = 4096;
  ProtectUIForbidden = 1;

type
  TDataBlob = record
    Size: DWORD;
    Data: PByte;
  end;

function CryptProtectData(var DataIn: TDataBlob; Description: PWideChar;
  Entropy, Reserved, Prompt: Pointer; Flags: DWORD; var DataOut: TDataBlob): BOOL;
  stdcall; external 'crypt32.dll' name 'CryptProtectData';
function CryptUnprotectData(var DataIn: TDataBlob; Description, Entropy,
  Reserved, Prompt: Pointer; Flags: DWORD; var DataOut: TDataBlob): BOOL;
  stdcall; external 'crypt32.dll' name 'CryptUnprotectData';

function HexEncode(const Value: RawByteString): String;
var I: Integer;
const Digits: String = '0123456789ABCDEF';
begin
  SetLength(Result, Length(Value) * 2);
  for I := 1 to Length(Value) do
  begin
    Result[I * 2 - 1] := Digits[(Ord(Value[I]) shr 4) + 1];
    Result[I * 2] := Digits[(Ord(Value[I]) and 15) + 1];
  end;
end;

function HexDecode(const Text: String; out Value: RawByteString): Boolean;
var I, N: Integer;
begin
  Result := False;
  Value := '';
  if (Length(Text) mod 2 <> 0) or (Length(Text) > 32768) then Exit;
  SetLength(Value, Length(Text) div 2);
  for I := 1 to Length(Value) do
  begin
    if not (Text[I * 2 - 1] in ['0'..'9','A'..'F','a'..'f']) or
      not (Text[I * 2] in ['0'..'9','A'..'F','a'..'f']) or
      not TryStrToInt('$' + Copy(Text, 2 * I - 1, 2), N) then
    begin Value := ''; Exit; end;
    Value[I] := AnsiChar(N);
  end;
  Result := True;
end;

function ProtectValue(const Value: RawByteString): String;
var Input, Output: TDataBlob; Encoded: RawByteString;
begin
  if Value = '' then Exit('p:');
  Input.Size := Length(Value);
  Input.Data := PByte(PAnsiChar(Value));
  FillChar(Output, SizeOf(Output), 0);
  if not CryptProtectData(Input, 'LCD Smartie plugin setting', nil, nil, nil,
    ProtectUIForbidden, Output) then
    raise Exception.Create('Windows could not protect the password setting.');
  try
    SetString(Encoded, PAnsiChar(Output.Data), Output.Size);
    Result := 'p:' + HexEncode(Encoded);
  finally LocalFree(HLOCAL(Output.Data)); end;
end;

function DecodeStoredValue(const Stored: String; out Value: String): Boolean;
var Encoded: RawByteString; Input, Output: TDataBlob;
begin
  Value := '';
  Result := False;
  if Length(Stored) < 2 then Exit;
  if not HexDecode(Copy(Stored, 3, MaxInt), Encoded) then Exit;
  if Copy(Stored, 1, 2) = 'v:' then
  begin Value := Encoded; Exit(True); end;
  if Copy(Stored, 1, 2) <> 'p:' then Exit;
  if Encoded = '' then Exit(True);
  Input.Size := Length(Encoded);
  Input.Data := PByte(PAnsiChar(Encoded));
  FillChar(Output, SizeOf(Output), 0);
  if not CryptUnprotectData(Input, nil, nil, nil, nil, ProtectUIForbidden, Output) then Exit;
  try
    if Output.Size > MaxSettingBytes then Exit;
    SetString(Value, PAnsiChar(Output.Data), Output.Size);
    Result := True;
  finally
    if Assigned(Output.Data) then FillChar(Output.Data^, Output.Size, 0);
    LocalFree(HLOCAL(Output.Data));
  end;
end;

function FieldText(Obj: TJSONObject; const Key: String): String;
var Item: TJSONData;
begin
  Result := '';
  Item := Obj.Find(Key, jtString);
  if Assigned(Item) then Result := Item.AsString;
end;

function SingleLineValue(const Value: String): Boolean;
begin
  Result := (Length(Value) <= MaxSettingBytes) and (Pos(#0, Value) = 0) and
    (Pos(#10, Value) = 0) and (Pos(#13, Value) = 0);
end;

function ParsePluginSettings(const Text: String; out Definitions: TPluginSettingDefinitions): Boolean;
var Data, Items, Item, Choices, Choice, Required: TJSONData; Obj: TJSONObject;
    I, J, K: Integer; Def: TPluginSettingDefinition; Value: String;
begin
  Definitions := nil;
  Result := False;
  if not BoundedJSON(Text) then Exit;
  Data := nil;
  try
    try
      Data := GetJSON(Text, True);
      if Data.JSONType <> jtObject then Exit;
      Obj := TJSONObject(Data);
      Item := Obj.Find('api', jtNumber);
      if not Assigned(Item) or (Item.AsJSON <> '2') then Exit;
      Items := Obj.Find('settings', jtArray);
      if not Assigned(Items) or (Items.Count = 0) or (Items.Count > MaxSettings) then Exit;
      SetLength(Definitions, Items.Count);
      for I := 0 to Items.Count - 1 do
      begin
        Item := Items.Items[I];
        if Item.JSONType <> jtObject then Exit;
        Obj := TJSONObject(Item);
        Def := Default(TPluginSettingDefinition);
        Def.Key := FieldText(Obj, 'key');
        if not IsPluginFunctionAlias(Def.Key) then Exit;
        Def.Key := LowerCase(Def.Key);
        for J := 0 to I - 1 do
          if SameText(Definitions[J].Key, Def.Key) then Exit;
        Def.Name := UTF8Copy(FieldText(Obj, 'name'), 1, 100);
        if Def.Name = '' then Def.Name := Def.Key;
        Def.Kind := LowerCase(FieldText(Obj, 'type'));
        if Def.Kind = '' then Def.Kind := 'text';
        if (Def.Kind <> 'text') and (Def.Kind <> 'number') and (Def.Kind <> 'integer') and
           (Def.Kind <> 'boolean') and (Def.Kind <> 'choice') and (Def.Kind <> 'password') and
           (Def.Kind <> 'file') then Exit;
        Def.Description := UTF8Copy(FieldText(Obj, 'description'), 1, 1000);
        Def.DefaultValue := FieldText(Obj, 'default');
        if not SingleLineValue(Def.DefaultValue) then Exit;
        if (Def.Kind = 'boolean') and (Def.DefaultValue = '') then Def.DefaultValue := 'false';
        Required := Obj.Find('required', jtBoolean);
        Def.Required := Assigned(Required) and Required.AsBoolean;
        if Def.Kind = 'choice' then
        begin
          Choices := Obj.Find('choices', jtArray);
          if not Assigned(Choices) or (Choices.Count = 0) or (Choices.Count > 32) then Exit;
          for J := 0 to Choices.Count - 1 do
          begin
            Choice := Choices.Items[J];
            if Choice.JSONType <> jtString then Exit;
            Value := Choice.AsString;
            if not SingleLineValue(Value) then Exit;
            for K := 0 to High(Def.Choices) do
              if Def.Choices[K] = Value then Exit;
            SetLength(Def.Choices, Length(Def.Choices) + 1);
            Def.Choices[High(Def.Choices)] := Value;
          end;
        end;
        Definitions[I] := Def;
      end;
      Result := True;
    except Result := False; end;
  finally
    Data.Free;
    if not Result then Definitions := nil;
  end;
end;

function DefaultPluginSettings(const Definitions: TPluginSettingDefinitions): TPluginSettingValues;
var I: Integer;
begin
  Result := nil;
  SetLength(Result, Length(Definitions));
  for I := 0 to High(Definitions) do
  begin
    Result[I].Key := Definitions[I].Key;
    Result[I].Value := Definitions[I].DefaultValue;
  end;
end;

function ValidatePluginSettings(const Definitions: TPluginSettingDefinitions;
  const Values: TPluginSettingValues; out ErrorText: String): Boolean;
var I, J: Integer; Value: String; IntegerValue: Int64; Number: Double;
    Format: TFormatSettings; Found: Boolean;
begin
  Result := False;
  ErrorText := 'The plugin settings changed. Reopen Settings.';
  if Length(Definitions) <> Length(Values) then Exit;
  Format := DefaultFormatSettings;
  Format.DecimalSeparator := '.';
  Format.ThousandSeparator := #0;
  for I := 0 to High(Definitions) do
  begin
    if Definitions[I].Key <> Values[I].Key then Exit;
    Value := Values[I].Value;
    ErrorText := Definitions[I].Name + ': enter a valid value.';
    if not SingleLineValue(Value) then Exit;
    if Definitions[I].Required and (Trim(Value) = '') then
    begin ErrorText := Definitions[I].Name + ' is required.'; Exit; end;
    if (Value = '') and not Definitions[I].Required and (Definitions[I].Kind <> 'boolean') then Continue;
    if Definitions[I].Kind = 'integer' then
    begin if not TryStrToInt64(Value, IntegerValue) then Exit; end
    else if Definitions[I].Kind = 'number' then
    begin
      if not TryStrToFloat(Value, Number, Format) or IsNan(Number) or IsInfinite(Number) then Exit;
    end
    else if Definitions[I].Kind = 'boolean' then
    begin if (Value <> 'true') and (Value <> 'false') then Exit; end
    else if Definitions[I].Kind = 'choice' then
    begin
      Found := False;
      for J := 0 to High(Definitions[I].Choices) do
        if Definitions[I].Choices[J] = Value then begin Found := True; Break; end;
      if not Found then Exit;
    end;
  end;
  ErrorText := '';
  if Length(PluginSettingsJSON(Values)) >= 65536 then
  begin ErrorText := 'The plugin settings exceed the protocol capacity.'; Exit; end;
  Result := True;
end;

function PluginSettingsJSON(const Values: TPluginSettingValues): String;
var Obj: TJSONObject; I: Integer;
begin
  Obj := TJSONObject.Create;
  try
    for I := 0 to High(Values) do Obj.Add(Values[I].Key, Values[I].Value);
    Result := Obj.AsJSON;
  finally Obj.Free; end;
end;

function SafeConfigurationError(const Definitions: TPluginSettingDefinitions;
  const Reply: String): String;
var I: Integer;
begin
  // Do not display or log third-party exception text when any secret is sent.
  for I := 0 to High(Definitions) do
    if Definitions[I].Kind = 'password' then
      Exit('Plugin rejected its settings. Check the values and try again.');
  Result := UTF8Copy(StringReplace(StringReplace(Reply, #13, ' ', [rfReplaceAll]),
    #10, ' ', [rfReplaceAll]), 1, 300);
  if Trim(Result) = '' then Result := 'Plugin rejected its settings.';
end;

constructor TPluginSettingsStore.Create;
begin
  inherited Create;
  FLock := SyncObjs.TCriticalSection.Create;
  FEntries := TStringList.Create;
  FEntries.CaseSensitive := False;
end;

destructor TPluginSettingsStore.Destroy;
begin
  FEntries.Free;
  FLock.Free;
  inherited Destroy;
end;

function TPluginSettingsStore.EntryPrefix(const PluginName: String): String;
begin
  Result := HexEncode(UTF8LowerCase(PluginName)) + '.';
end;

procedure TPluginSettingsStore.LoadFromIni(Ini: TCustomIniFile);
begin
  FLock.Enter;
  try
    FEntries.Clear;
    Ini.ReadSectionValues(SectionName, FEntries);
  finally FLock.Leave; end;
end;

procedure TPluginSettingsStore.SaveToIni(Ini: TCustomIniFile);
var I: Integer;
begin
  FLock.Enter;
  try
    Ini.EraseSection(SectionName);
    for I := 0 to FEntries.Count - 1 do
      if FEntries.Names[I] <> '' then
        Ini.WriteString(SectionName, FEntries.Names[I], FEntries.ValueFromIndex[I]);
  finally FLock.Leave; end;
end;

procedure TPluginSettingsStore.ReadValues(const PluginName: String;
  const Definitions: TPluginSettingDefinitions; out Values: TPluginSettingValues; out Warning: String);
var Prefix, Stored, Value: String; I, J: Integer;
begin
  Values := DefaultPluginSettings(Definitions);
  Warning := '';
  Prefix := EntryPrefix(PluginName);
  FLock.Enter;
  try
    for I := 0 to High(Definitions) do
    begin
      J := FEntries.IndexOfName(Prefix + Definitions[I].Key);
      if J < 0 then Continue;
      Stored := FEntries.ValueFromIndex[J];
      if DecodeStoredValue(Stored, Value) then Values[I].Value := Value
      else
      begin
        Values[I].Value := '';
        Warning := 'A saved setting could not be restored. Re-enter it in Settings.';
      end;
    end;
  finally FLock.Leave; end;
end;

function TPluginSettingsStore.SavedCount(const PluginName: String;
  const Definitions: TPluginSettingDefinitions): Integer;
var Prefix: String; I: Integer;
begin
  Result := 0;
  Prefix := EntryPrefix(PluginName);
  FLock.Enter;
  try
    for I := 0 to High(Definitions) do
      if FEntries.IndexOfName(Prefix + Definitions[I].Key) >= 0 then Inc(Result);
  finally FLock.Leave; end;
end;

function TPluginSettingsStore.Snapshot(const PluginName: String): TStringList;
var I: Integer; Prefix: String;
begin
  Result := TStringList.Create;
  Prefix := EntryPrefix(PluginName);
  FLock.Enter;
  try
    for I := 0 to FEntries.Count - 1 do
      if SameText(Copy(FEntries.Names[I], 1, Length(Prefix)), Prefix) then Result.Add(FEntries[I]);
  finally FLock.Leave; end;
end;

function TPluginSettingsStore.PrepareUpdate(const PluginName: String;
  const Definitions: TPluginSettingDefinitions; const Values: TPluginSettingValues): TStringList;
var I: Integer; Prefix, Encoded: String;
begin
  Result := Snapshot(PluginName);
  Prefix := EntryPrefix(PluginName);
  try
    for I := 0 to High(Values) do
    begin
      if Definitions[I].Kind = 'password' then Encoded := ProtectValue(Values[I].Value)
      else Encoded := 'v:' + HexEncode(Values[I].Value);
      Result.Values[Prefix + Definitions[I].Key] := Encoded;
    end;
  except Result.Free; raise; end;
end;

procedure TPluginSettingsStore.Replace(const PluginName: String; Entries: TStrings);
var I: Integer; Prefix: String;
begin
  Prefix := EntryPrefix(PluginName);
  FLock.Enter;
  try
    for I := FEntries.Count - 1 downto 0 do
      if SameText(Copy(FEntries.Names[I], 1, Length(Prefix)), Prefix) then FEntries.Delete(I);
    FEntries.AddStrings(Entries);
  finally FLock.Leave; end;
end;

end.
