unit UExternalJson;

{$mode Delphi}

interface

uses Classes, SysUtils;

function JsonInputPath: String;
function JsonFeedbackPath: String;
function PollExternalJson: Boolean;
function JsonExternalValue(const Name: String; out Value: String): Boolean;
procedure ResetExternalJson;
function JsonInputStatus: String;
procedure JsonSetFeedback(const Name, Value: String);
procedure FlushJsonFeedback;
function ClearJsonInputs: Boolean;
procedure JsonExternalDiagnostics(Lines: TStrings);

implementation

uses Windows, SyncObjs, fpjson, jsonparser, LazUTF8;

const
  MaxJsonBytes = 1048576;
  MoveFileWriteThrough = $00000008;

var
  Cache, Feedback: TStringList;
  CacheLock: TCriticalSection;
  InputStatus, FeedbackStatus, LastFeedback, LastInputText, LastInputStatus: String;
  LastInputKnown, LastInputValid: Boolean;
  NextFeedbackRetry: QWord;

function JsonInputPath: String;
begin
  Result := ExtractFilePath(ExpandFileName(ParamStr(0))) + 'SmartieExternal.json';
end;

function JsonFeedbackPath: String;
begin
  Result := ExtractFilePath(ExpandFileName(ParamStr(0))) + 'SmartieExternal.feedback.json';
end;

function ReadFileText(const Path: String; out Text, Status: String): Boolean;
var Handle: THandle; Stream: THandleStream; Size: Int64; Error: DWORD;
begin
  Result := False;
  Text := '';
  if (Copy(Path, 1, 2) = #92#92) or
     (GetDriveTypeW(PWideChar(UTF8Decode(ExtractFileDrive(Path) + #92))) = DRIVE_REMOTE) then
  begin Status := 'JSON requires a local installation folder'; Exit; end;
  Handle := CreateFileW(PWideChar(UTF8Decode(Path)), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then
  begin
    Error := GetLastError;
    if Error = ERROR_FILE_NOT_FOUND then
    begin Status := 'Waiting for JSON input file'; Exit(True); end;
    Status := 'Cannot read file: ' + SysErrorMessage(Error);
    Exit;
  end;
  try
    try
      Stream := THandleStream.Create(Handle);
      try
        Size := Stream.Size;
        if (Size < 1) or (Size > MaxJsonBytes) then
          raise Exception.Create('JSON must be between 1 byte and 1 MiB');
        SetLength(Text, Size);
        Stream.ReadBuffer(Text[1], Size);
        if Stream.Size <> Size then raise Exception.Create('File changed during read');
      finally Stream.Free; end;
      if Copy(Text, 1, 3) = #$EF#$BB#$BF then Delete(Text, 1, 3);
      if Text = '' then raise Exception.Create('Empty JSON document');
      Status := 'Ready';
      Result := True;
    except on E: Exception do Status := E.Message; end;
  finally CloseHandle(Handle); end;
end;

procedure CheckJsonDepth(const Text: String);
var I, Depth: Integer; Quoted, Escaped: Boolean;
begin
  if FindInvalidUTF8Codepoint(PChar(Text), Length(Text)) >= 0 then
    raise Exception.Create('JSON must use UTF-8');
  Depth := 0;
  Quoted := False;
  Escaped := False;
  for I := 1 to Length(Text) do
    if Quoted then
    begin
      if Escaped then Escaped := False
      else if Text[I] = '\' then Escaped := True
      else if Text[I] = '"' then Quoted := False;
    end
    else case Text[I] of
      '"': Quoted := True;
      '{', '[': begin Inc(Depth); if Depth > 16 then raise Exception.Create('JSON nesting limit exceeded'); end;
      '}', ']': Dec(Depth);
    end;
end;

function ParseSnapshot(Values: TStringList; const Text: String; out Status: String): Boolean;
var Name, Value, SectionName: String; Data, Section, Entry: TJSONData;
    Root, Obj: TJSONObject; I, J, Index: Integer;
begin
  Values.Clear;
  Result := False;
  if Text = '' then Exit(True);
  Data := nil;
  try
    try
      CheckJsonDepth(Text);
      Data := GetJSON(Text, True);
      if not (Data is TJSONObject) then raise Exception.Create('Expected a JSON object');
      Root := TJSONObject(Data);
      for I := 0 to Root.Count - 1 do
      begin
        SectionName := Root.Names[I];
        Section := Root.Items[I];
        if not (Section is TJSONObject) then raise Exception.Create(SectionName + ' must be an object');
        Obj := TJSONObject(Section);
        for J := 0 to Obj.Count - 1 do
        begin
          Name := Obj.Names[J];
          Entry := Obj.Items[J];
          if SameText(SectionName, 'Lines') then
          begin
            if not TryStrToInt(Name, Index) or (Index < 1) or (Index > 32) then
              raise Exception.Create('Line number must be 1 through 32');
            Name := IntToStr(Index);
          end
          else if SameText(SectionName, 'Status') and SameText(Name, 'Command') then Name := 'Command'
          else if SameText(SectionName, 'Control') and SameText(Name, 'Screen') then Name := 'Screen'
          else if SameText(SectionName, 'Control') and SameText(Name, 'Theme') then Name := 'Theme'
          else raise Exception.Create('Unknown field: ' + SectionName + '.' + Name);
          if not (Entry.JSONType in [jtString, jtNumber, jtBoolean]) then
            raise Exception.Create('Expected text or a scalar value: ' + Name);
          if Entry.JSONType = jtBoolean then Value := IntToStr(Ord(Entry.AsBoolean))
          else Value := Entry.AsString;
          if Length(Value) > 65536 then raise Exception.Create('Value too long: ' + Name);
          if Values.IndexOfName(Name) >= 0 then raise Exception.Create('Duplicate field: ' + Name);
          Values.Add(Name + #1 + Value);
        end;
        if not SameText(SectionName, 'Lines') and not SameText(SectionName, 'Status') and
           not SameText(SectionName, 'Control') then raise Exception.Create('Unknown section: ' + SectionName);
      end;
      Result := True;
      Status := 'Ready - valid JSON';
    except on E: Exception do Status := 'Invalid JSON: ' + E.Message; end;
  finally Data.Free; end;
end;

function PollExternalJson: Boolean;
var Values: TStringList; Status, Text: String;
begin
  Result := ReadFileText(JsonInputPath, Text, Status);
  if not Result then
  begin
    CacheLock.Enter;
    try InputStatus := Status; finally CacheLock.Leave; end;
    LastInputKnown := False;
    Exit;
  end;
  if LastInputKnown and (Text = LastInputText) and (Status = LastInputStatus) then Exit(LastInputValid);
  LastInputKnown := True;
  LastInputText := Text;
  LastInputStatus := Status;
  Values := TStringList.Create;
  Values.NameValueSeparator := #1;
  try
    Result := ParseSnapshot(Values, Text, Status);
    LastInputValid := Result;
    CacheLock.Enter;
    try
      InputStatus := Status;
      if Result then Cache.Assign(Values);
    finally CacheLock.Leave; end;
  finally Values.Free; end;
end;

function JsonExternalValue(const Name: String; out Value: String): Boolean;
var Index: Integer;
begin
  CacheLock.Enter;
  try
    Index := Cache.IndexOfName(Name);
    Result := Index >= 0;
    if Result then Value := Cache.ValueFromIndex[Index] else Value := '';
  finally CacheLock.Leave; end;
end;

procedure ResetExternalJson;
begin
  CacheLock.Enter;
  try Cache.Clear; InputStatus := 'Disabled'; finally CacheLock.Leave; end;
  LastInputKnown := False;
  LastInputText := '';
end;

function JsonInputStatus: String;
begin
  CacheLock.Enter;
  try Result := InputStatus; finally CacheLock.Leave; end;
end;

function AtomicWrite(const Path, Text: String; out Error: String): Boolean;
var ID: TGUID; Temp: String; Handle: THandle; Stream: THandleStream; Moved: Boolean;
begin
  Result := False;
  Error := '';
  if (Copy(Path, 1, 2) = #92#92) or
     (GetDriveTypeW(PWideChar(UTF8Decode(ExtractFileDrive(Path) + #92))) = DRIVE_REMOTE) then
  begin Error := 'JSON requires a local installation folder'; Exit; end;
  CreateGUID(ID);
  Temp := Path + '.' + GUIDToString(ID) + '.tmp';
  Handle := CreateFileW(PWideChar(UTF8Decode(Temp)), GENERIC_WRITE, 0, nil,
    CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then
  begin Error := SysErrorMessage(GetLastError); Exit; end;
  Moved := False;
  try
    try
      Stream := THandleStream.Create(Handle);
      try
        if Text <> '' then Stream.WriteBuffer(Text[1], Length(Text));
        if not FlushFileBuffers(Handle) then RaiseLastOSError;
      finally Stream.Free; end;
      CloseHandle(Handle);
      Handle := INVALID_HANDLE_VALUE;
      Moved := MoveFileExW(PWideChar(UTF8Decode(Temp)), PWideChar(UTF8Decode(Path)),
        MOVEFILE_REPLACE_EXISTING or MoveFileWriteThrough);
      if not Moved then RaiseLastOSError;
      Result := True;
    except on E: Exception do Error := E.Message; end;
  finally
    if Handle <> INVALID_HANDLE_VALUE then CloseHandle(Handle);
    if not Moved then DeleteFileW(PWideChar(UTF8Decode(Temp)));
  end;
end;

procedure JsonSetFeedback(const Name, Value: String);
begin
  Feedback.Values[Name] := Value;
end;

procedure FlushJsonFeedback;
var Obj: TJSONObject; I: Integer; Text, Error: String;
begin
  Obj := TJSONObject.Create;
  try
    for I := 0 to Feedback.Count - 1 do Obj.Add(Feedback.Names[I], Feedback.ValueFromIndex[I]);
    Text := Obj.FormatJSON;
    if (Text = LastFeedback) and FileExists(JsonFeedbackPath) then Exit;
    if GetTickCount64 < NextFeedbackRetry then Exit;
    if AtomicWrite(JsonFeedbackPath, Text, Error) then
    begin
      LastFeedback := Text;
      FeedbackStatus := 'Feedback file updated';
      NextFeedbackRetry := 0;
    end
    else
    begin
      FeedbackStatus := 'Cannot write feedback: ' + Error;
      NextFeedbackRetry := GetTickCount64 + 2000;
    end;
  finally Obj.Free; end;
end;

function ClearJsonInputs: Boolean;
var Error: String;
begin
  Result := AtomicWrite(JsonInputPath, '{"Lines":{},"Status":{"Command":0},"Control":{"Screen":"","Theme":0}}', Error);
  if not Result then InputStatus := 'Cannot clear input: ' + Error;
end;

procedure JsonExternalDiagnostics(Lines: TStrings);
var Values: TStringList; Status, Text, RuntimeValue: String; I, Index: Integer;
  function ValueOf(const Name, Default: String): String;
  begin
    Index := Values.IndexOfName(Name);
    if Index < 0 then Result := Default else Result := Values.ValueFromIndex[Index];
  end;
begin
  Values := TStringList.Create;
  Values.NameValueSeparator := #1;
  try
    if not ReadFileText(JsonInputPath, Text, Status) or not ParseSnapshot(Values, Text, Status) then
    begin
      CacheLock.Enter;
      try Values.Assign(Cache); finally CacheLock.Leave; end;
      Status := Status + ' (showing last valid values)';
    end;
    Lines.BeginUpdate;
    try
      Lines.Clear;
      Lines.Add('Input file: ' + JsonInputPath);
      Lines.Add('Input status: ' + Status);
      Lines.Add('Runtime cache status: ' + JsonInputStatus);
      Lines.Add('Feedback file: ' + JsonFeedbackPath);
      Lines.Add('Feedback status: ' + FeedbackStatus);
      Lines.Add('');
      for I := 1 to 32 do
      begin
        Lines.Add(Format('Direct %d: %s', [I, ValueOf(IntToStr(I), '')]));
        if JsonExternalValue(IntToStr(I), RuntimeValue) then
        begin
          if RuntimeValue <> ValueOf(IntToStr(I), '') then
            Lines.Add('  Runtime: ' + RuntimeValue);
        end
        else if Values.IndexOfName(IntToStr(I)) >= 0 then
          Lines.Add('  Runtime: not loaded');
      end;
      Lines.Add('');
      Lines.Add('Action trigger: ' + ValueOf('Command', '0'));
      Lines.Add('Screen command: ' + ValueOf('Screen', ''));
      Lines.Add('Theme command: ' + ValueOf('Theme', '0'));
      Lines.Add('');
      Lines.Add('Feedback');
      for I := 0 to Feedback.Count - 1 do Lines.Add(Feedback.Names[I] + ': ' + Feedback.ValueFromIndex[I]);
    finally Lines.EndUpdate; end;
  finally Values.Free; end;
end;

initialization
  CacheLock := TCriticalSection.Create;
  Cache := TStringList.Create;
  Cache.NameValueSeparator := #1;
  Feedback := TStringList.Create;
  Feedback.NameValueSeparator := #1;
  InputStatus := 'Disabled';
  FeedbackStatus := 'No feedback written';

finalization
  Feedback.Free;
  Cache.Free;
  CacheLock.Free;

end.
