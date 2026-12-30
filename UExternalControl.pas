unit UExternalControl;

{$mode Delphi}

interface

uses Classes, SysUtils;

const
  ExternalRoot = 'Software\VB and VBA Program Settings\LCDSmartieDirect\';

function ExternalRead(const Section, Name, Default: String): String;
function ExternalWrite(const Section, Name, Value: String): Boolean;
procedure PublishExternalApplication(const Version: String; Running: Boolean);
function ClearExternalRegistryThemeIfMatches(Expected: Integer): Boolean;
function ClearExternalInputs: Boolean;
procedure ExternalDiagnostics(Lines: TStrings);
function ParseExternalScreens(const Text: String; var Changes: array of ShortInt): Boolean;

implementation

uses Windows, Registry, UExternalJson;

function ExternalRead(const Section, Name, Default: String): String;
var R: TRegistry;
begin
  Result := Default;
  R := TRegistry.Create(KEY_READ);
  try
    try
      R.RootKey := HKEY_CURRENT_USER;
      if R.OpenKeyReadOnly(ExternalRoot + Section) and R.ValueExists(Name) then
      begin
        if R.GetDataSize(Name) > 65536 then Exit;
        if R.GetDataType(Name) = rdInteger then Result := IntToStr(R.ReadInteger(Name))
        else if R.GetDataType(Name) = rdString then Result := R.ReadString(Name);
      end;
    except end;
  finally R.Free; end;
end;

function ExternalWrite(const Section, Name, Value: String): Boolean;
var R: TRegistry;
begin
  Result := False;
  R := TRegistry.Create(KEY_WRITE);
  try
    try
      R.RootKey := HKEY_CURRENT_USER;
      if R.OpenKey(ExternalRoot + Section, True) then
      begin
        R.WriteString(Name, Value);
        Result := True;
      end;
    except end;
  finally R.Free; end;
end;

procedure PublishExternalApplication(const Version: String; Running: Boolean);
begin
  if Running then
  begin
    ExternalWrite('Application', 'Executable', ExpandFileName(ParamStr(0)));
    ExternalWrite('Application', 'Folder', ExtractFileDir(ExpandFileName(ParamStr(0))));
    ExternalWrite('Application', 'Version', Version);
    ExternalWrite('Application', 'JsonInput', JsonInputPath);
    ExternalWrite('Application', 'JsonFeedback', JsonFeedbackPath);
    ExternalWrite('Application', 'PID', IntToStr(GetCurrentProcessId));
    ExternalWrite('Application', 'Running', '1');
  end
  else if ExternalRead('Application', 'PID', '') = IntToStr(GetCurrentProcessId) then
    ExternalWrite('Application', 'Running', '0');
end;

function ClearExternalRegistryThemeIfMatches(Expected: Integer): Boolean;
var R: TRegistry; Current: Integer; Text: String;
begin
  Result := False;
  R := TRegistry.Create(KEY_READ or KEY_WRITE);
  try
    try
      R.RootKey := HKEY_CURRENT_USER;
      if not R.OpenKey(ExternalRoot + 'Control', False) or not R.ValueExists('Theme') then Exit;
      if R.GetDataType('Theme') = rdInteger then Current := R.ReadInteger('Theme')
      else
      begin
        Text := R.ReadString('Theme');
        if not TryStrToInt(Text, Current) then Exit;
      end;
      // Do not remove a different request that arrived since the held theme was selected.
      if Current = Expected then Result := R.DeleteValue('Theme');
    except end;
  finally R.Free; end;
end;

function ClearExternalInputs: Boolean;
var I: Integer;
begin
  Result := True;
  for I := 1 to 32 do
    if not ExternalWrite('Lines', IntToStr(I), '') then Result := False;
  if not ExternalWrite('Status', 'Command', '0') then Result := False;
  if not ExternalWrite('Status', 'GeneralCommand', '0') then Result := False;
  if not ExternalWrite('Control', 'Screen', '') then Result := False;
  if not ExternalWrite('Control', 'Theme', '0') then Result := False;
end;

procedure ExternalDiagnostics(Lines: TStrings);
var I: Integer;
begin
  Lines.BeginUpdate;
  try
    Lines.Clear;
    Lines.Add('Incoming values');
    for I := 1 to 32 do Lines.Add(Format('Direct %d: %s', [I, ExternalRead('Lines', IntToStr(I), '')]));
    Lines.Add('');
    Lines.Add('Action trigger: ' + ExternalRead('Status', 'Command', '0'));
    Lines.Add('Screen command: ' + ExternalRead('Control', 'Screen', ''));
    Lines.Add('Theme command: ' + ExternalRead('Control', 'Theme', '0'));
    Lines.Add('');
    Lines.Add('Last command: ' + ExternalRead('Feedback', 'LastCommand', ''));
    Lines.Add('Feedback: ' + ExternalRead('Feedback', 'Result', ''));
    Lines.Add('Values last read: ' + ExternalRead('Feedback', 'ValuesRead', ''));
    Lines.Add('Screen result: ' + ExternalRead('Feedback', 'ScreenResult', ''));
    Lines.Add('Theme result: ' + ExternalRead('Feedback', 'ThemeResult', ''));
    Lines.Add('Active screen: ' + ExternalRead('Feedback', 'Screen', ''));
    Lines.Add('Active theme: ' + ExternalRead('Feedback', 'Theme', ''));
    Lines.Add('Executable: ' + ExternalRead('Application', 'Executable', ''));
    Lines.Add('Folder: ' + ExternalRead('Application', 'Folder', ''));
    Lines.Add('JSON input: ' + ExternalRead('Application', 'JsonInput', ''));
    Lines.Add('JSON feedback: ' + ExternalRead('Application', 'JsonFeedback', ''));
  finally Lines.EndUpdate; end;
end;

function ParseExternalScreens(const Text: String; var Changes: array of ShortInt): Boolean;
var Parts: TStringList; Part, RangeText: String; I, J, A, B, P: Integer; Enable: ShortInt;
begin
  Result := False;
  for I := 0 to High(Changes) do Changes[I] := 0;
  if Trim(Text) = '' then Exit(True);
  Parts := TStringList.Create;
  try
    Parts.StrictDelimiter := True;
    Parts.Delimiter := ',';
    Parts.DelimitedText := Text;
    for I := 0 to Parts.Count - 1 do
    begin
      Part := Trim(Parts[I]);
      if Length(Part) < 2 then Exit;
      if Part[1] = '+' then Enable := 1
      else if Part[1] = '-' then Enable := -1
      else Exit;
      RangeText := Copy(Part, 2, MaxInt);
      P := Pos('-', RangeText);
      if P = 0 then
      begin
        if not TryStrToInt(RangeText, A) then Exit;
        B := A;
      end
      else
        if not TryStrToInt(Copy(RangeText, 1, P - 1), A) or
           not TryStrToInt(Copy(RangeText, P + 1, MaxInt), B) then Exit;
      if (A < 1) or (B < A) or (B > Length(Changes)) then Exit;
      for J := A to B do Changes[J - 1] := Enable;
    end;
    Result := True;
  finally Parts.Free; end;
end;

end.
