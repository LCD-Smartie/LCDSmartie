unit UUtils;

interface

uses
  SysUtils, SyncObjs, Classes;

var
  localeFormat : TFormatSettings;

const
  maxArgs = 10;
  ticksperseconde = 1000;
  ticksperminute = ticksperseconde * 60;
  ticksperhour = ticksperminute * 60;
  ticksperdag = ticksperhour * 24;
  ticksperweek = ticksperdag * 7;
  tickspermonth: Int64 = Int64(ticksperdag) * 30;
  ticksperyear: Int64 = Int64(ticksperdag) * 30 * 12;


type
  EExiting = Class(Exception);

type
  TThreadMethod = procedure of object;
  {$M+}
  TMyThread = class(TTHREAD)
  private
    method: TThreadMethod;

  published

    procedure Execute; override;
  public
    exited: TEvent;
    property Terminated;
    constructor Create(myMethod: TThreadMethod);
    destructor Destroy;  override;
  end;
   {$M-}
Function CenterText(const sLine: String; iWidth: Integer): String;
//procedure AddPluginsToPath;
procedure CreateShortcut(const sName, FileName,Args: string; uninstall: Boolean = False);
procedure SetupSchedulerAutoStart(const sName, FileName,Args: string; asAdmin: Boolean; uninstall: Boolean = False);
function IsAdministrator: Boolean;
function errMsg(uError: Cardinal): String;
function decodeArgs(const str: String; const funcName: String; maxargs: Cardinal; var
    args: Array of String; var prefix: String; var postfix: String; var
    numArgs: Cardinal): Boolean;
function StrToIntN(const sStr: String; iStart: Integer; iSize: Integer): Integer;
function StrToFloatN(const sStr: String; iStart: Integer; iSize: Integer): double;

function CleanString(str: String): String;
function FileToString(sFilename: String): String;
function stripspaces(FString: String): String;
procedure RequiredParameters(uiArgs: Cardinal; uiMinArgs: Cardinal; uiMaxArgs: Cardinal = 0);
function stripHtml(str: String): String;
function PrintException(Ex: String): String;
function CacheScreenException(const Ex: String): String;
function RenderCachedScreenValue(const Value: String): String;
function IsPluginDiagnostic(const Value: String): Boolean;
function BeginScreenErrorEvaluation: Boolean;
procedure CheckScreenEvaluation(const Value: String; const Command: String = '');
procedure EndScreenErrorEvaluation(var Value: String; KeepEscapes: Boolean = False);
procedure RestoreScreenErrorLiterals(var Value: String);
function EscapeScreenLiterals(const Value: String): String;
procedure SetPreviewExceptionOptions(Option: Integer; const Text: String);
procedure ClearPreviewExceptionOptions;
procedure BeginActionDiagnosticCapture;
function EndActionDiagnosticCapture: String;

implementation

uses
  Windows, Registry, ShlObj, ActiveX, ComObj, Forms, StrUtils, UConfig;

constructor TMyThread.Create(myMethod: TThreadMethod);
begin
  method := myMethod;
  exited := TEvent.Create(nil, true, false, '');
  inherited Create(true);   // Create suspended.
end;

destructor TMyThread.Destroy;
begin
  exited.Free();
  inherited;
end;

procedure TMyThread.Execute;
begin
  method();
  exited.SetEvent();
end;

function StrToIntN(const sStr: String; iStart: Integer; iSize: Integer): Integer;
var
  num: Integer;
  i: Integer;
begin
  num := 0;
  if (iStart < 1) or (iStart > Length(sStr)) or (iSize < 1) or
     (iSize > Length(sStr) - iStart + 1) then
    raise EConvertError.Create('Invalid number');
  // skip space space
  while (iSize > 0) and (sStr[iStart] = ' ') do
  begin
    iStart := iStart + 1;
    iSize := iSize - 1;
  end;

  if (iSize <= 0) then
    raise Exception.Create('invalid number');

  for i := iStart to iStart+iSize-1 do
  begin
    if (sStr[i] < '0') or (sStr[i] > '9') then
      raise Exception.Create('invalid number: ' + MidStr(sStr,iStart,iSize));
    if num > (MaxInt - (Ord(sStr[i]) - Ord('0'))) div 10 then
      raise EConvertError.Create('Number out of range');
    num := num * 10 + (Ord(sStr[i]) - Ord('0'));
  end;
  Result := num;
end;

function StrToFloatN(const sStr: String; iStart: Integer; iSize: Integer): double;
var
  iDecPoint: Integer;
begin
  iDecPoint := PosEx('.', sStr, iStart);

  if (iDecPoint = 0) or (iDecPoint > iStart+iSize) then
    Result := StrToIntN(sStr, iStart, iSize)
  else
    Result := StrToIntN(sStr, iStart, iDecPoint-iStart)
      + StrToIntN(sStr, iDecPoint+1, (iStart+iSize)-(iDecPoint+1)) /
      (10.0 * ((iStart+iSize)-(iDecPoint+1)));

end;

function errMsg(uError: Cardinal): String;
var
  psError: pointer;
  sError: String;
begin
  if (uError <> 0) then
  begin
    if (FormatMessage( FORMAT_MESSAGE_ALLOCATE_BUFFER or FORMAT_MESSAGE_FROM_SYSTEM,
      nil, uError, 0, @psError, 0, nil ) = 0) then psError := nil;

    if (psError <> nil) then
    begin
      sError := '#' + IntToStr(uError) + ': ' + PChar(psError);
      LocalFree(Cardinal(psError));
    end
    else
      sError := '#' + IntToStr(uError);
    Result := sError;
  end
  else
    Result := '#0'; // don't put "operation completed successfully!" It's too confusing!
end;



// Takes a string like: 'C:$Bar(20,30,10) jterlktjer(fsdfs)sfsdf(sdf)'
// with funcName '$Bar'
// and returns true(found) and numArgs=3 and an array with: '20', '30', '10'
// postfix=' jterlktjer(fsdfs)sfsdf(sdf)'
// prefix='C:'
// Return false if any args contain $variables allowing for another run at resolveVariables
function decodeArgs(const str: String; const funcName: String; maxargs: Cardinal;
  var args: Array of String; var prefix: String; var postfix: String; var
  numArgs: Cardinal): Boolean;
var
  posParen, posFuncStart, posArgsStart, posArgsEnd: Integer;
  posTemp, argStart, uiLevel, iStrLen, ArgIndex: Integer;
  capacity: Cardinal;
begin
  Result := true;
  numArgs := 0;
  iStrLen := Length(str);

  // Match only the complete function name followed by an opening bracket.
  posFuncStart := 0;
  repeat
    posFuncStart := PosEx(funcName, str, posFuncStart+1);
    posParen := posFuncStart + Length(funcName);
    if (posFuncStart > 0) and (posParen <= iStrLen) and
       (str[posParen] = '(') then Break;
  until posFuncStart = 0;

  if posFuncStart <> 0 then
  begin
    CheckScreenEvaluation(str, funcName);
    for ArgIndex := Low(args) to High(args) do
      args[ArgIndex] := '';
    capacity := maxargs;
    if capacity > Cardinal(Length(args)) then capacity := Length(args);
    posArgsStart := posParen + 1;
    prefix := Copy(str, 1, posFuncStart - 1);
    postfix := '';

    // Find the matching closing bracket before splitting arguments.
    posTemp := posArgsStart;
    uiLevel := 1;
    while (uiLevel > 0) and (posTemp <= iStrLen) do
    begin
      case str[posTemp] of
        '(': Inc(uiLevel);
        ')': Dec(uiLevel);
      end;
      Inc(posTemp);
    end;
    if uiLevel <> 0 then Exit(True);

    posArgsEnd := posTemp - 1;
    postfix := Copy(str, posTemp, MaxInt);
    // Empty parentheses contain zero arguments. Never scan the outer bracket.
    if (posArgsStart = posArgsEnd) or (capacity = 0) then Exit(True);

    argStart := posArgsStart;
    uiLevel := 0;
    for posTemp := posArgsStart to posArgsEnd - 1 do
    begin
      case str[posTemp] of
        '(': Inc(uiLevel);
        ')': Dec(uiLevel);
        ',': if uiLevel = 0 then
          begin
            args[numArgs] := Copy(str, argStart, posTemp - argStart);
            Inc(numArgs);
            if numArgs = capacity then Exit(True);
            argStart := posTemp + 1;
          end;
      end;
    end;
    // Also retains a deliberately empty final argument after a comma.
    args[numArgs] := Copy(str, argStart, posArgsEnd - argStart);
    Inc(numArgs);
  end
  else Result := false;

end;


// ** This code was posted on http://www.experts-exchange.com by 'inthe'
// ** which was based on code by 'madshi'.
procedure CreateShortcut(const sName, FileName,Args: string; uninstall: Boolean = False);
var
  LPUnknown : IUnknown;
  pShlLnk : IShellLink;
  pszFileName : IPersistFile;
  Dir : string;
  FullPath : WideString;
  R : TRegistry;
begin
  LPUnknown := CreateComObject(CLSID_ShellLink);
  pShlLnk := LPUnknown as IShellLink;
  pszFileName := LPUnknown as IPersistFile;
  pShlLnk.SetPath(PChar(FileName));
  pShlLnk.SetArguments(PChar(Args));
  pShlLnk.SetDescription(PChar('Automatically created by LCD Smartie'));
  pShlLnk.SetWorkingDirectory(PChar(ExtractFilePath(FileName)));

  R := TRegistry.Create(KEY_READ);
  R.RootKey := HKEY_CURRENT_USER;
  R.OpenKeyReadOnly('Software\MicroSoft\Windows\CurrentVersion\Explorer\Shell Folders\');
  try
    Dir := R.ReadString('Startup');
    if Dir <> '' then
    begin
      FullPath := Dir + '\'+sName+'.lnk';
      if uninstall then
        SysUtils.DeleteFile(FullPath)
      else
        pszFileName.Save(PWChar(FullPath), False);
    end;
  finally
    R.Free;
  end;
end;

procedure SetupSchedulerAutoStart(const sName, FileName, Args: string; asAdmin: Boolean; uninstall: Boolean = False);
var
  service,rootfolder,taskdefinition,reginfo,principal,settings,triggers,
  trigger,action_:Olevariant;
begin
  if not uninstall then
  begin
    service:=CreateOleObject('Schedule.Service');
    service.connect;
    rootfolder:=service.GetFolder(Olevariant('\'));
    taskdefinition:=service.NewTask(0);
    reginfo:=taskdefinition.RegistrationInfo;
    reginfo.Description:='LCDSmartieAutoStart';
    reginfo.Author:='LCDSmartie';
    principal:=taskdefinition.Principal;
    principal.LogonType:=3; // TASK_LOGON_INTERACTIVE_TOKEN

    if (asAdmin) then
      principal.RunLevel := 1; // TASK_RUNLEVEL_HIGHEST

    settings:=taskdefinition.Settings;
    settings.Enabled:=true;
    settings.StartWhenAvailable:=true;
    settings.Hidden:=False;
    settings.RunOnlyIfIdle:=False;
    settings.DisallowStartIfOnBatteries := False;
    settings.StopIfGoingOnBatteries := False;
    settings.ExecutionTimeLimit:=olevariant('PT0S'); // infinite execution time
    triggers:=taskdefinition.Triggers;
    trigger:=triggers.Create(9); // TASK_TRIGGER_LOGON
    trigger.Id:=olevariant(sName);
    trigger.Enabled:=true;
    action_:=taskdefinition.Actions.Create(0);
    action_.Path:=olevariant(FileName);
    action_.Arguments := olevariant(Args);
    action_.WorkingDirectory := olevariant(PChar(ExtractFilePath(FileName)));
    rootfolder.RegisterTaskDefinition(olevariant(sName), taskdefinition, 6, NULL, NULL, 3);
  end
  else
  begin
    service:=CreateOleObject('Schedule.Service');
    service.connect;
    rootfolder:=service.GetFolder(Olevariant('\'));
    try
      rootfolder.DeleteTask(Olevariant(sName), 0)
    except
      on E: Exception do; // catch this
    end;
  end;
end;

// Function to check for adminstrator privileges
function CheckTokenMembership(TokenHandle: THANDLE; SidToCheck: Pointer; var IsMember: BOOL): BOOL; stdcall; external advapi32 name 'CheckTokenMembership';

function IsAdministrator: Boolean;
var
  psidAdmin: Pointer;
  B: BOOL;
const
  SECURITY_NT_AUTHORITY: TSidIdentifierAuthority = (Value: (0, 0, 0, 0, 0, 5));
  SECURITY_BUILTIN_DOMAIN_RID  = $00000020;
  DOMAIN_ALIAS_RID_ADMINS      = $00000220;
  {%H-}SE_GROUP_USE_FOR_DENY_ONLY  = $00000010;
begin
  psidAdmin := nil;
  try
    Win32Check(AllocateAndInitializeSid(SECURITY_NT_AUTHORITY, 2,
      SECURITY_BUILTIN_DOMAIN_RID, DOMAIN_ALIAS_RID_ADMINS, 0, 0, 0, 0, 0, 0,
      psidAdmin));

    if CheckTokenMembership(0, psidAdmin, B{%H-}) then
      Result := B
    else
      Result := False;
  finally
    if psidAdmin <> nil then
      FreeSid(psidAdmin);
  end;
end;

{ // not sure this is neccesary. plus it excepts when not admin 
procedure AddPluginsToPath;
var
  Reg: TRegistry;
  sName: String;
begin
  try
    Reg := TRegistry.Create;

    sName := 'Software\Microsoft\Windows\CurrentVersion\App Paths\' +
      extractfilename(application.exename);

    try
      Reg.RootKey := HKEY_LOCAL_MACHINE;
      if Reg.OpenKey(sName, true) then
      begin
        Reg.WriteString('Path',
          extractfilepath(application.exename)+'plugins');
        Reg.CloseKey;
      end;
    finally
      Reg.Free;
    end;
  except
  end;
end;
}

Function CenterText(const sLine: String; iWidth: Integer): String;
var
  sSpace: String;
begin
  if (length(sLine) < iWidth) then
  begin
    sSpace := DupeString(' ', iWidth - length(sLine) );
    Insert(sLine, sSpace, (Length(sSpace) div 2)+1);

    result := sSpace;
  end
  else
    result := sLine;
end;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////          U T I L I T Y        F U N C T I O N  S                      ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////


// Remove $'s from the string - this is used when an exception
// message is inserted into the parsed string. This avoids
// any chance of infinite recursion.
function CleanString(str: String): String;
begin
  Result := StringReplace(str, '$', '', [rfReplaceAll]);
end;

function FileToString(sFilename: String): String;
var
  sl: TStringList;
begin
  sl := TStringList.Create;
  try
    try
      sl.LoadFromFile(sFilename);
      Result := sl.Text;
    except
      on E: Exception do Result := '[Exception: ' + E.Message + ']';
    end;
  finally
    sl.Free;
  end;
end;

function stripspaces(FString: String): String;
begin
  FString := StringReplace(FString, chr(10), '', [rfReplaceAll]);
  FString := StringReplace(FString, chr(13), '', [rfReplaceAll]);
  FString := StringReplace(FString, chr(9), ' ', [rfReplaceAll]);

  while copy(fString, 1, 1) = ' ' do
  begin
    fString := copy(fString, 2, length(fString));
  end;
  while copy(fString, length(fString), 1) = ' ' do
  begin
    fString := copy(fString, 1, length(fString)-1);
  end;

  result := fString;
end;


function stripHtml(str: String): String;
var
  posTag, posTagEnd: Cardinal;
begin
  //LMB: this is not the best place to add this, but I have to make it work quickly:
  str := StringReplace(str,'&deg;',#176{'�'},[rfIgnoreCase,rfReplaceAll]);
  //LMB: <br> may be used as a separator, so instead of discarding, replace with space
  str := StringReplace(str,'<br>',#32{space},[rfReplaceAll]);

  repeat
    posTag := pos('<', str);
    if (posTag <> 0) then
    begin
      posTagEnd := posEx('>', str, posTag + 1);
      if posTagEnd = 0 then Break;
      Delete(str, posTag, posTagEnd-posTag + 1);
    end;

  until (posTag = 0);

  result := str;
end;

procedure RequiredParameters(uiArgs: Cardinal; uiMinArgs: Cardinal; uiMaxArgs: Cardinal = 0);
begin
  if (uiArgs < uiMinArgs) then
    raise Exception.Create('Too few parameters');
  if (uiArgs > uiMaxArgs) then
    raise Exception.Create('Too many parameters');
end;

const
  CachedExceptionPrefix = #0 + 'LCDSmartieException:';
  LiteralErrorDollar = #30 + 'LCDSmartieDollar' + #31;

threadvar
  ScreenErrorDepth: Integer;
  ScreenEvaluationSteps: Integer;
  ScreenEvaluationStarted: QWord;
  LastEvaluationInput, LastEvaluationCommand: array[1..32] of String;
  PreviewExceptionOverride: Boolean;
  PreviewExceptionOption: Integer;
  PreviewExceptionText: String;
  CaptureActionDiagnostic: Boolean;
  ActionDiagnostic: String;

function BeginScreenErrorEvaluation: Boolean;
begin
  Result := ScreenErrorDepth < 32;
  if not Result then Exit;
  if ScreenErrorDepth = 0 then
  begin
    ScreenEvaluationSteps := 0;
    ScreenEvaluationStarted := GetTickCount64;
  end;
  Inc(ScreenErrorDepth);
end;

procedure CheckScreenEvaluation(const Value: String; const Command: String);
begin
  if ScreenErrorDepth = 0 then Exit;
  if Length(Value) > 1048576 then
    raise Exception.Create('Evaluation text exceeds 1 MiB');
  if GetTickCount64 - ScreenEvaluationStarted >= 10000 then
    raise Exception.Create('Evaluation time limit exceeded');
  if Command = '' then Exit;
  Inc(ScreenEvaluationSteps);
  if ScreenEvaluationSteps > 1024 then
    raise Exception.Create('Evaluation command limit exceeded');
  if (LastEvaluationCommand[ScreenErrorDepth] = Command) and
     (LastEvaluationInput[ScreenErrorDepth] = Value) then
    raise Exception.Create('Repeated command made no progress: ' + Command);
  LastEvaluationCommand[ScreenErrorDepth] := Command;
  LastEvaluationInput[ScreenErrorDepth] := Value;
end;

function EscapeScreenLiterals(const Value: String): String;
begin
  Result := StringReplace(Value, '$', LiteralErrorDollar, [rfReplaceAll]);
end;

procedure RestoreScreenErrorLiterals(var Value: String);
begin
  Value := StringReplace(Value, LiteralErrorDollar, '$', [rfReplaceAll]);
end;

procedure EndScreenErrorEvaluation(var Value: String; KeepEscapes: Boolean);
begin
  LastEvaluationInput[ScreenErrorDepth] := '';
  LastEvaluationCommand[ScreenErrorDepth] := '';
  Dec(ScreenErrorDepth);
  if (ScreenErrorDepth = 0) and not KeepEscapes then RestoreScreenErrorLiterals(Value);
end;

procedure SetPreviewExceptionOptions(Option: Integer; const Text: String);
begin
  PreviewExceptionOption := Option;
  PreviewExceptionText := Text;
  PreviewExceptionOverride := True;
end;

procedure ClearPreviewExceptionOptions;
begin
  PreviewExceptionOverride := False;
  PreviewExceptionText := '';
end;

procedure BeginActionDiagnosticCapture;
begin
  CaptureActionDiagnostic := True;
  ActionDiagnostic := '';
end;

function EndActionDiagnosticCapture: String;
begin
  Result := ActionDiagnostic;
  CaptureActionDiagnostic := False;
  ActionDiagnostic := '';
end;

function CacheScreenException(const Ex: String): String;
begin
  Result := CachedExceptionPrefix + Ex;
end;

function RenderCachedScreenValue(const Value: String): String;
begin
  if Copy(Value, 1, Length(CachedExceptionPrefix)) = CachedExceptionPrefix then
    Result := PrintException(Copy(Value, Length(CachedExceptionPrefix) + 1, MaxInt))
  else
    Result := Value;
end;

function IsPluginDiagnostic(const Value: String): Boolean;
var
  Text: String;
begin
  Text := LowerCase(Trim(Value));
  Result := (Pos('[dll:', Text) = 1) or
    (Pos('[exception:', Text) = 1) or
    (Pos('[error:', Text) = 1) or
    (Pos('[error]', Text) = 1) or
    (Pos('exception:', Text) = 1) or
    (Pos('error:', Text) = 1) or
    (Text = 'error') or
    (Text = 'exception') or
    (Pos('plugin had exception:', Text) = 1) or
    (Pos('wmpblog.dll exception:', Text) = 1) or
    (Pos('theatertek.dll exception:', Text) = 1) or
    (Pos('legacy plugin ', Text) = 1) or
    ((Pos('id: ', Text) = 1) and (Pos(' legacy plugin ', Text) > 0) and
      ((Pos(' had an exception ', Text) > 0) or (Pos(' not found', Text) > 0))) or
    (Pos('loadlibrary failed', Text) = 1) or
    (Pos('could not load library', Text) = 1) or
    (Pos('could not load dll', Text) = 1) or
    (Pos('failed to load library', Text) = 1) or
    (Pos('failed to load dll', Text) = 1) or
    (Pos('error loading library', Text) = 1) or
    (Pos('error loading dll', Text) = 1) or
    (Pos('missing library', Text) = 1) or
    (Pos('missing dll', Text) = 1) or
    (Text = 'library not found') or
    (Text = 'dll not found') or
    (Text = 'plugin not found') or
    (Text = 'speedfan not running') or
    (Text = '[bignum: invalid line number]') or
    (Text = '[menu: missing =]');
end;

function PrintException(Ex: String): String;
var
  Option: Integer;
  Replacement: String;
begin
  if CaptureActionDiagnostic and (ActionDiagnostic = '') then ActionDiagnostic := Ex;
  if PreviewExceptionOverride then
  begin
    Option := PreviewExceptionOption;
    Replacement := PreviewExceptionText;
  end
  else
  begin
    Option := config.ExceptionOption;
    Replacement := config.ExceptionText;
  end;
  case Option of
    1: Result := Replacement;
    2: Result := '';
  else
    Result := Ex;
  end;
  // Diagnostics and replacement text are literal, not executable LCD commands.
  if ScreenErrorDepth > 0 then
    Result := StringReplace(Result, '$', LiteralErrorDollar, [rfReplaceAll]);
end;

begin
  GetLocaleFormatSettings(LOCALE_SYSTEM_DEFAULT, localeFormat);
end.
