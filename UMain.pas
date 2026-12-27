unit UMain;

{$MODE Delphi}

{******************************************************************************
 *
 *  LCD Smartie - LCD control software.
 *  Copyright (C) 2000-2003  BassieP
 *
 *  This program is free software; you can redistribute it and/or
 *  modify it under the terms of the GNU General Public License
 *  as published by the Free Software Foundation; either version 2
 *  of the License, or (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program; if not, write to the Free Software
 *  Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA  02111-1307, USA.
 *
 *  $Source: /root/lcdsmartie-cvsbackup/lcdsmartie/UMain.pas,v $
 *  $Revision: 1.93 $ $Date: 2011/06/04 16:48:30 $
 *****************************************************************************}

interface

uses
  Menus, Graphics, WinampCtrl, ExtCtrls, Controls, Buttons, Classes, Forms,
  USetup, UConfig, ULCD, UData, UActionRules, lcdline, ULCDPreview, UExceptionLogger, IdComponent,
  IdCustomTCPServer, IdTCPServer, IdContext, IdSSL, IdSSLOpenSSL, SysUtils,
  IdGlobal, IdIOHandler, IdIOHandlerStack, IdSSLOpenSSLHeaders, Windows, math,
  URLThread, stdctrls, LazFileUtils, dateutils, ComCtrls, ImgList, SHA1, UDirectControl, UExternalControl, UExternalJson, fpjson, URemoteDisplay;

  { TLCDSmartieDisplayForm }
type
  TGlyphChanges = array[1..8] of Boolean;
  TActionLogEntry = record
    Text, TimeText, RuleText, EventText, DetailText, CommandText: String;
    TextColor: TColor;
  end;
  TActionLogHistory = array[0..499] of TActionLogEntry;

  TActionURLThread = class(TThread)
  protected
    URLThread: TURLThread;
    procedure Execute; override;
  public
    Url: String;
    MaxFreq: Cardinal;
    PostParms: TStringList;
  end;

type
  PObject = ^TObject;

  TOnScreenLineWrapper = class
  private
    fOwner : PObject;
    fCaption : string;
    fTrueLCD : boolean;
    procedure SetVisible(Value : boolean);
    procedure SetCaption(Value : string);
    procedure SetLineColor(Value : TColor);
    procedure SetFontColor(Value : TColor);
  protected
    property Visible : boolean write SetVisible;
    property Caption : string read fCaption write SetCaption;
    property LineColor : TColor write SetLineColor;
    property FontColor : TColor write SetFontColor;
  public
    constructor Create(AOwner : PObject; TrueLCD : boolean);
    destructor Destroy; override;
  end;

  TLCDSmartieDisplayForm = class(TForm)
    ExceptionLogger1: TExceptionLogger;
    ControlMenuItem: TMenuItem;
    CreditsMenuItem: TMenuItem;
    ToggleActionLogMenuItem: TMenuItem;
    SavePositionMenuItem: TMenuItem;
    N1: TMenuItem;
    NextScreenTimer: TTimer;
    ScrollFlashTimer: TTimer;
    TrayIcon1: TTrayIcon;
    WinampCtrl1: TWinampCtrl;
    // These are only used by us:
    PopupMenu1: TPopupMenu;
    ShowWindow1: TMenuItem;
    Close1: TMenuItem;
    LogoImage: TImage;
    Configure1: TMenuItem;
    BacklightOn1: TMenuItem;
    Commands1: TMenuItem;
    Freeze1: TMenuItem;
    NextTheme1: TMenuItem;
    LastTheme1: TMenuItem;
    N2: TMenuItem;
    NextScreenImage: TImage;
    PreviousImage: TImage;
    BarLeftImage: TImage;
    BarRightImage: TImage;
    BarMiddleImage: TImage;
    SetupImage: TImage;
    HideImage: TImage;
    ScreenNumberPanel: TPanel;
    TransitionTimer: TTimer;
    ActionsTimer: TTimer;
    LeftManualScrollTimer: TTimer;
    RightManualScrollTimer: TTimer;
    TimerRefresh: TTimer;
    IdServerIOHandlerSSLOpenSSL1: TIdServerIOHandlerSSLOpenSSL;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure ReloadSkinMenuItemClick(Sender: TObject);
    procedure SavePositionClick(Sender: TObject);
    procedure ShowActionLogMenuItemClick(Sender: TObject);
    procedure ShowWindow1Click(Sender: TObject);
    procedure Close1Click(Sender: TObject);
    procedure LogoImageClick(Sender: TObject);
    procedure HideButtonClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure BacklightOn1Click(Sender: TObject);
    procedure TimerRefreshTimer(Sender: TObject);
    procedure ActionsTimerTimer(Sender: TObject);
    procedure LeftManualScrollTimerTimer(Sender: TObject);
    procedure RightManualScrollTimerTimer(Sender: TObject);
    procedure NextScreenTimerTimer(Sender: TObject);
    procedure Credits1Click(Sender: TObject);
    procedure NextTheme1Click(Sender: TObject);
    procedure LastTheme1Click(Sender: TObject);
    procedure LogoImageDblClick(Sender: TObject);
    procedure Freeze1Click(Sender: TObject);
    procedure FormKeyPress(Sender: TObject; var Key: Char);
    procedure PreviousImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure PreviousImageMouseDown(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure SetupImageMouseDown(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure SetupImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure HideImageMouseDown(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure HideImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure LineRightScrollImageMouseDown(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure LineRightScrollImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure LineLeftScrollImageMouseDown(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure LineLeftScrollImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure NextScreenImageMouseDown(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure NextScreenImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
      TShiftState; X, Y: Integer);
    procedure PreviousImageClick(Sender: TObject);
    procedure NextScreenImageClick(Sender: TObject);
    procedure TransitionTimerTimer(Sender: TObject);
    procedure ScrollFlashTimerTimer(Sender: TObject);
    procedure SetupButtonClick(Sender: TObject);
    procedure PopupMenu1Popup(Sender: TObject);
    procedure LoadSkin;
    procedure LoadColors;
    procedure ServerConnect(AContext: TIdContext);
    procedure ServerExecute(AContext: TIdContext);
    procedure ServerDisconnect(AContext: TIdContext);
    procedure ActionLogClear(Sender: TObject);
  private
    FClosing: Boolean;
    FReinitializingLCD: Boolean;
    FMainScale: Integer;
    FMainLCDRenderer: TLCDDotRenderer;
    FDisplayedGlyphs: TGlyphBank;
    FDisplayReplayCount: Integer;
    FDisplayReplayAt: QWord;
    FLastDisplayFrameError: String;
    FRemoteNeedsFrame: LongInt;
    FRemoteLastHeight: Integer;
    FMirror: TRemoteDisplay;
    FMirrorShowing, FMirrorSavedBacklight: Boolean;
    FDirectPipe: TDirectPipe;
    FDirectRegistry: TDirectRegistryControl;
    FDirectRegistryLease, FDirectRegistryCommand: String;
    FExternalScreenLast, FExternalThemeLast, FExternalFeedback, FExternalValuesLast: array[Boolean] of String;
    FExternalThemeHeld, FExternalPreviousTheme: Integer;
    FExternalSuppressedTheme: array[Boolean] of Integer;
    FExternalReadScreens, FExternalReadThemes: array[Boolean] of Boolean;
    FExternalThemeJson, FJsonPreviouslyEnabled: Boolean;
    FDirectTimer: TTimer;
    FDirectSettingsToken, FDirectLastStatus, FDirectLease: String;
    FDirectReplies: TStringList;
    FDirectLegacyAt, FDirectExpires: QWord;
    FDirectActionSerial: Cardinal;
    FDirectTemporary, FDirectHold, FDirectOverlay, FDirectPermanentHold, FDirectProcessing, FDirectDeferredSettings: Boolean;
    FDirectReturnScreen, FDirectReturnTheme, FDirectReturnInterval: Integer;
    FDirectReturnFrozen, FDirectReturnTimer: Boolean;
    FDirectLines: TScreenText;
    LineRightScrollImages: Array[1..MaxLines] of TImage;
    LineLCDPanels: Array[1..MaxLines] of TLCDLineFrame;
    xLinePanels: Array[1..Maxlines] of TPanel;
    LineLeftScrollImages: Array[1..MaxLines] of TImage;
    ScreenLCD: Array[1..MaxLines] of TOnScreenLineWrapper;
    parsedLine: TScreenText;
    scrollPos: Array[1..MaxLines] of Integer;
    Oldline: Array[1..MaxLines] of String;
    Newline: Array[1..MaxLines] of String;
    LastLineLCD: array [1..MaxLines] of string;
    tmpline: TScreenText;
    GuessArray: Array[1..MaxLines, 1..MaxCols] of Boolean;
    canflash: Boolean;
    bSavedEmulateLCD: boolean;
    iSavedHeight, iSavedWidth: Integer;
    iSavedColorMode: Integer;
    didAction: Array [1..MaxActions] of Boolean;
    FActionsEvaluating: Boolean;
    FActionSignatures, FActionDiagnostics: array[1..MaxActions] of String;
    FActionLastFired: array[1..MaxActions] of TDateTime;
    FActionLogHistory: TActionLogHistory;
    FActionLogStart, FActionLogCount, FActionLogVisible: Integer;
    file1: String;
    line2scroll: Integer;
    forgroundcoloroff, forgroundcoloron, backgroundcoloroff,
      backgroundcoloron: Integer;
    Gotnewlines: Boolean;
    TransStart: Cardinal;
    TransitionTemp, TransitionTemp2 : TTransitionStyle;
    TransCycle, TempTransitionTimerInterval : Integer;
    activetheme: Integer; canscroll: Boolean;
    GPO: Array [1..8] of Boolean;
    customChars: TGlyphBank;
    customCharsChanged: TGlyphChanges;
    doesGPOflash: Boolean;
    GPOflash, whatGPO: Integer;
    flash: Integer;
    ResetContrast: Boolean;
    flashdelay: Cardinal;

    frozen: Boolean;
    NumberOfScreensToShift: Integer;
    iLastRandomTranCycle: Integer;
    ConfigFileName: String;
    ExplicitConfig: Boolean;
    BackupEligible: Boolean;
    FRestoreRestartPath: String;
    RestartAsAdmin: boolean;
    IdTCPServer1: TIdTCPServer;
    scrollT: TDateTime;
    procedure DirectTick(Sender: TObject);
    procedure PollExternalControl(IsJson: Boolean);
    procedure ReleaseExternalTheme(Restore: Boolean);
    procedure UpdateExternalThemeCaption;
    procedure HandleRegistryDirect(const CommandText: String);
    function DirectReply(const ID, Status, Detail: String): String;
    function HandleDirectRequest(const Text: String): String;
    procedure BeginDirectTemporary(const ID: String; Duration: QWord);
    procedure EndDirectTemporary(Redraw: Boolean);
    procedure RememberDirectReply(const ID, Reply: String);
    procedure StopDirectControl;
    procedure DirectSelectScreen(Screen, Theme: Integer; Hold: Boolean);
    function DirectFrameStatus: String;
    procedure ExecuteDirectAction(const Command: String; Number, Duration: Integer);
    function DoGuess(line: Integer): Integer;
    procedure freeze();
    procedure DoGPO(const ftemp1, ftemp2: Integer);
    function scroll(const scrollvar: String;const line, speed: Integer): String;
    procedure scrollLine(line: Byte; direction: Integer);
    procedure DoTransitions;
    function EscapeAmp(const sStr: string):String;
    function UnescapeAmp(const sStr: string): String;
    function SendCustomChars: Boolean;
    procedure ScheduleDisplayReplay(Attempts: Integer; Delay: QWord);
    procedure FinishDisplayFrame;
    procedure ForceDisplayFrame;
    procedure WriteLCDRow(Row: Integer; const Text: String);
    procedure SendRemoteRow(Row: Integer; const Text: String);
    procedure FlushRemoteDisplay;
    procedure BeginDisplayShutdown;
    function RenderMirror: Boolean;
    procedure ReleaseMirrorDisplay;
    procedure ProcessAction(bDoAction: Boolean; sAction: String; ActionIndex: integer);
    procedure LogActionEvent(Rule: Integer; const EventText, DetailText, CommandText: String; TextColor: TColor);
    function ActionLogMatches(const Entry: TActionLogEntry): Boolean;
    procedure AppendActionLogLine(const Entry: TActionLogEntry);
    procedure UpdateActionLogCount;
    procedure ActionLogFilterChanged(Sender: TObject);
    procedure ActionLogClearFilter(Sender: TObject);
    procedure ActionLogSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure ActionLogDrawSubItem(Sender: TCustomListView; Item: TListItem; SubItem: Integer;
      State: TCustomDrawState; var DefaultDraw: Boolean);
    procedure ActionLogFollowChanged(Sender: TObject);
    procedure SetAppliedActionEnabled(Index: Integer; Enabled: Boolean);
    procedure LoadScrollArrow(Target: TImage; const BaseName: String; Row: Integer; UseSkin: Boolean);
    function SkinBitmapExists(const BaseName: String): Boolean;
    function TryLoadSkinBitmap(Target: TImage; const BaseName: String): Boolean;
    function LoadSkinAsset(Target: TImage; const BaseName: String; UseSkin: Boolean = True): Boolean;
    procedure AssignSkinPicture(Target: TImage; Source: TPicture; NativeScale: Integer);
    procedure UpdateDisplayCaption;
    procedure UpdateSkinTitleBar;
    procedure InitLCD();
    procedure FiniLCD(WriteShutdownMessage : boolean);
    procedure ResizeHeight;
    procedure ResizeWidth;
    function ProcessCommandLineParams: Boolean;
    procedure AssignOnscreenDisplay(TrueLCD : boolean);
    procedure OnEndSession(Sender:Tobject);
    procedure LineLCDPanelsOnClick(Sender: Tobject);
  public
    Backlight: boolean;
    doesflash: Boolean;
    lcd: TLCD;
    Data: TData;
    PrevWndProc: WNDPROC;
    activeScreen : Integer;
    OurVersMaj : integer;
    OurVersMin : integer;
    OurVersRel : integer;
    OurVersBuild : integer;
    ShowWindowFlag: Boolean;
    DisplayError: boolean;
    StartTime: TDATETIME;
    sSkinDir: string;
    ActionLogForm: TForm;
    ActionLogList: TListView;
    ActionLogDetails: TMemo;
    ActionLogEventFilter: TComboBox;
    ActionLogFollow: TCheckBox;
    ActionLogClearButton, ActionLogFilterClearButton: TButton;
    ActionLogFilter: TEdit;
    ActionLogCountLabel: TLabel;
    CurrentScreen: integer;
    CContext: TIdContext;
    procedure GetPreviewSkinColors(out Foreground, Background: TColor);
    procedure hidelog(Sender: TObject; var CanClose: Boolean);
    procedure SetOnscreenBacklight();
    procedure backlit(iOn: Integer = -1);
    procedure DoFullDisplayDraw;
    procedure RefreshAppliedScreen;
    procedure ApplyMirrorSettings;
    procedure RenewMirrorCode;
    function MirrorStatus: TJSONObject;
    procedure UpdateMainWindowLayout(UseSavedPosition: Boolean = False);
    procedure UpdateTimersState(InSetupState : boolean);
    procedure ChangeScreen(scr: Integer);
    procedure RespectManualScreenTheme(Screen: Integer);
    procedure ResetScrollPositions;
    procedure SetupAutoStart(CleanupOther: Boolean = False);
    procedure ReInitLCD();
    procedure ReconcileActionOrder(const PreviousRules: TActionRuleArray);
    procedure EnableActionLogDuringSetup;
    procedure RestoreActiveConfig(const Source: String);
    procedure MarkConfigApplied;
    destructor Destroy; override;
    procedure ApplyDirectSettings;
    function DirectEndpoint: String;
    function DirectStatusText: String;
    function DirectTestRequest(const Text: String): String;
    procedure customchar(fline: String);
    //function ProcessTimer(AWnd: HWND; AMsg: UINT; AIDEvent: UINT_PTR; ATicks: DWORD): uint;
    property ShowTrueLCD : boolean write AssignOnscreenDisplay;
  end;

  function ConfigBackupDirectory(const FileName: String): String;
  procedure ListConfigBackups(const BackupDir: String; Files: TStringList);
  function ValidConfigBackup(const FileName: String; out ErrorText: String): Boolean;
  procedure BackUpConfig(const FileName: String; Manual: Boolean = False);
  function GetFmtFileVersion(const FileName: String = '';  const Fmt: String = '%d.%d.%d.%d'): String;
var
  LCDSmartieDisplayForm: TLCDSmartieDisplayForm;
  SetupForm : tsetupform;
  bTerminating: Boolean = false;
implementation
{$IFNDEF STANDALONESETUP}
{$R *.lfm}
{$ENDIF}
uses UInterfaceStyle,
  Dialogs, ShellAPI, mmsystem, StrUtils,
  UCredits, ULCD_DLL, UUtils, lazutf8, jsonparser,
  InterfaceBase, Win32Int, ComObj, UWindowPlacement, UNetworkAdapters, Types;

// power broadcast message handler
// lazarus only supports passing certain messages so we have to implement our own handler
function WndCallback(Ahwnd: HWND; uMsg: UINT; wParam: WParam; lParam: LParam):LRESULT; stdcall;
const
  WM_POWERBROADCAST = $218;
  PBT_APMSUSPEND = 4;
  PBT_APMSTANDBY = 5;
  PBT_APMRESUMECRITICAL = 6;
  PBT_APMRESUMESUSPEND = 7;
  PBT_APMRESUMESTANDBY = 8;
  PBT_APMRESUMEAUTOMATIC = $012;
begin
  if (uMsg = WM_POWERBROADCAST) and not bTerminating then
  begin
    if (wParam = PBT_APMRESUMEAUTOMATIC) or
       (wParam = PBT_APMRESUMECRITICAL) or
       (wParam = PBT_APMRESUMESTANDBY) or
       (wParam = PBT_APMRESUMESUSPEND)
    then
      LCDSmartieDisplayForm.ReInitLCD()

    else if (wParam = PBT_APMSUSPEND) or
            (wParam = PBT_APMSTANDBY)
    then
    begin
      LCDSmartieDisplayForm.FiniLCD(true);
      LCDSmartieDisplayForm.Lcd := TLCD.Create(); // replace with a dummy driver.
    end;
    result := 0;
  end
  else
    result:= CallWindowProc(LCDSmartieDisplayForm.PrevWndProc,Ahwnd,uMsg,WParam,LParam); // pass on all other messages
end;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      O N   S C R E E N   D I S P L A Y                                ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

constructor TOnScreenLineWrapper.Create(AOwner : PObject; TrueLCD : boolean);
begin
  fCaption := '';
  fOwner := AOwner;
  fTrueLCD := TrueLCD;
end;

destructor TOnScreenLineWrapper.Destroy;
begin
  inherited;
end;

procedure TOnScreenLineWrapper.SetVisible(Value : boolean);
begin
  if fTrueLCD then (fOwner^ as TLCDLineFrame).Visible := Value
  else (fOwner^ as TPanel).Visible := Value;
end;

procedure TOnScreenLineWrapper.SetCaption(Value : string);
begin
  fCaption := Value;
  if fTrueLCD then begin
    (fOwner^ as TLCDLineFrame).Caption := Value
  end else
    (fOwner^ as TPanel).Caption := Value;
end;

procedure TOnScreenLineWrapper.SetLineColor(Value : TColor);
begin
  if fTrueLCD then
    (fOwner^ as TLCDLineFrame).LineColor := Value
  else
    (fOwner^ as TPanel).Color := Value;
end;

procedure TOnScreenLineWrapper.SetFontColor(Value : TColor);
begin
  if fTrueLCD then
    (fOwner^ as TLCDLineFrame).FontColor := Value
  else
    (fOwner^ as TPanel).Font.Color := Value;
end;

procedure TLCDSmartieDisplayForm.OnEndSession(Sender: Tobject);
begin
  close;
end;

procedure TLCDSmartieDisplayForm.LineLCDPanelsOnClick(Sender: Tobject);
begin
  backlit();
end;

procedure TLCDSmartieDisplayForm.AssignOnscreenDisplay(TrueLCD : boolean);
var
  Loop : byte;
begin
  if assigned(ScreenLCD[1]) and (ScreenLCD[1].fTrueLCD = TrueLCD) then exit;

  for Loop := 1 to MaxLines do begin
    if assigned(ScreenLCD[Loop]) then begin
      ScreenLCD[Loop].Visible := false;
      ScreenLCD[Loop].Free;
    end;

    if TrueLCD then
    begin
      LineLCDPanels[loop].OnLineClicked := LineLCDPanelsOnClick; // so we can click on the virtual display for lights out
      ScreenLCD[loop] := TOnScreenLineWrapper.Create(@LineLCDPanels[loop],TrueLCD);
    end
    else
    begin
      xLinePanels[loop].OnClick := LineLCDPanelsOnClick;
      ScreenLCD[loop] := TOnScreenLineWrapper.Create(@xLinePanels[loop],False);
    end;
    ScreenLCD[loop].visible := config.height > loop - 1;
  end;

  SetOnscreenBacklight;
end;

function OriginalStartupArguments: UnicodeString;
var
  Command: PWideChar;
begin
  Command := GetCommandLineW;
  if Command^ = '"' then
  begin
    Inc(Command);
    while (Command^ <> #0) and (Command^ <> '"') do
      Inc(Command);
    if Command^ = '"' then
      Inc(Command);
  end
  else
    while Command^ > ' ' do
      Inc(Command);
  Result := Command;
end;

function ConfigFileIsMissing(const FileName: String): Boolean;
begin
  if GetFileAttributes(PChar(FileName)) <> DWORD($FFFFFFFF) then
    Exit(False);
  Result := GetLastError = ERROR_FILE_NOT_FOUND;
end;

function ConfigBackupDirectory(const FileName: String): String;
begin
  Result := ExtractFilePath(Application.ExeName) + 'backup\' +
    SHA1Print(SHA1String(AnsiLowerCase(ExpandFileName(FileName))));
end;

procedure ListConfigBackups(const BackupDir: String; Files: TStringList);
var
  Search: TSearchRec;
begin
  if FindFirst(BackupDir + '*.ini', faAnyFile, Search) = 0 then
  try
    repeat
      if (Search.Attr and faDirectory) = 0 then
        Files.Add(Search.Name);
    until FindNext(Search) <> 0;
  finally
    SysUtils.FindClose(Search);
  end;

  Files.Sort;
end;

function ValidConfigBackup(const FileName: String; out ErrorText: String): Boolean;
var Candidate: TConfig;
begin
  Candidate := TConfig.Create(FileName);
  try
    Result := Candidate.Load;
    ErrorText := Candidate.LoadError;
  finally Candidate.Free; end;
end;

function LatestValidConfigBackup(const BackupDir: String): String;
var
  Files: TStringList;
  Candidate: TConfig;
  I: Integer;
begin
  Result := '';
  Files := TStringList.Create;
  try
    ListConfigBackups(BackupDir, Files);
    for I := Files.Count - 1 downto 0 do
    begin
      Candidate := TConfig.Create(BackupDir + Files[I]);
      try
        if Candidate.Load then
          Exit(Candidate.FileName);
      finally
        Candidate.Free;
      end;
    end;
  finally
    Files.Free;
  end;
end;

procedure RestoreConfigFile(const Source, Destination: String; PreserveSuffix: String = '.damaged-');
var
  TempBuffer: array[0..MAX_PATH] of Char;
  TempName, DamagedName: String;
  BackupID: TGUID;
  Candidate: TConfig;
  MoveFlags: DWORD;
begin
  if Windows.GetTempFileName(PChar(ExtractFileDir(Destination)), 'lcd', 0,
    TempBuffer) = 0 then
    RaiseLastOSError;
  TempName := StrPas(TempBuffer);
  try
    if not CopyFile(PChar(Source), PChar(TempName), False) then
      RaiseLastOSError;

    Candidate := TConfig.Create(TempName);
    try
      if not Candidate.Load then
        raise EInOutError.Create('The selected backup could not be loaded.' +
          LineEnding + Candidate.LoadError);
    finally
      Candidate.Free;
    end;

    MoveFlags := ConfigMoveWriteThrough;
    if not ConfigFileIsMissing(Destination) then
    begin
      if CreateGUID(BackupID) <> 0 then
        raise EInOutError.Create('Could not allocate a name for the damaged configuration.');
      DamagedName := Destination + PreserveSuffix + GUIDToString(BackupID);
      if not CopyFile(PChar(Destination), PChar(DamagedName), True) then
        RaiseLastOSError;
      MoveFlags := MoveFlags or MOVEFILE_REPLACE_EXISTING;
    end;
    if not MoveFileEx(PChar(TempName), PChar(Destination), MoveFlags) then
      RaiseLastOSError;
  finally
    SysUtils.DeleteFile(TempName);
  end;
end;

function RecoverConfig(Target: TConfig): Boolean;
var
  BackupDir, Source, Prompt: String;
  Choice: TModalResult;
  Picker: TOpenDialog;
begin
  Result := False;
  BackupDir := IncludeTrailingPathDelimiter(ConfigBackupDirectory(Target.FileName));
  Source := LatestValidConfigBackup(BackupDir);
  Prompt := 'Could not load configuration:' + LineEnding + Target.FileName +
    LineEnding + LineEnding + Target.LoadError + LineEnding + LineEnding +
    'An existing file will be kept beside the restored profile with a .damaged suffix.' +
    LineEnding + LineEnding;
  if Source <> '' then
    Choice := QuestionDlg('Recover LCD Smartie configuration',
      Prompt + 'Recommended backup (newest valid for this profile):' + LineEnding + Source,
      mtWarning, [mrYes, '&Restore recommended backup', mrRetry, '&Choose backup...',
        mrCancel, 'IsDefault', 'IsCancel'], 0)
  else
    Choice := QuestionDlg('Recover LCD Smartie configuration',
      Prompt + 'No valid backup for this exact path was found. You can choose an older backup manually.',
      mtWarning, [mrRetry, '&Choose backup...', mrCancel, 'IsDefault', 'IsCancel'], 0);

  if Choice = mrRetry then
  begin
    Picker := TOpenDialog.Create(nil);
    try
      Picker.Title := 'Choose a backup for ' + ExtractFileName(Target.FileName);
      Picker.Filter := 'INI backups|*.ini|All files|*.*';
      Picker.Options := Picker.Options + [ofFileMustExist, ofNoChangeDir];
      if DirectoryExists(BackupDir) then
        Picker.InitialDir := BackupDir
      else
        Picker.InitialDir := ExtractFilePath(Application.ExeName) + 'backup';
      if not Picker.Execute then
        Exit;
      Source := Picker.FileName;
    finally
      Picker.Free;
    end;
    if QuestionDlg('Restore selected backup',
      'Restore ' + Source + LineEnding + 'to ' + Target.FileName + '?',
      mtWarning, [mrYes, '&Restore', mrCancel, 'IsDefault', 'IsCancel'], 0) <> mrYes then
      Exit;
  end
  else if Choice <> mrYes then
    Exit;

  try
    RestoreConfigFile(Source, Target.FileName);
    Result := Target.Load;
    if not Result then
      raise EInOutError.Create(Target.LoadError);
  except
    on E: Exception do
      ShowMessage('Could not restore configuration:' + LineEnding + Target.FileName +
        LineEnding + LineEnding + E.Message);
  end;
end;

procedure BackUpConfig(const FileName: String; Manual: Boolean);
var
  BackupDir, Destination, TempName, ErrorText, Kind: String;
  BackupID: TGUID;
  Files: TStringList;
  I: Integer;
begin
  BackupDir := IncludeTrailingPathDelimiter(ConfigBackupDirectory(FileName));
  if not ForceDirectories(BackupDir) then
    raise EInOutError.Create('Could not create ' + BackupDir);

  if CreateGUID(BackupID) <> 0 then
    raise EInOutError.Create('Could not allocate a configuration backup name.');
  if Manual then Kind := '_manual_' else Kind := '_';
  Destination := BackupDir + FormatDateTime('yyyymmdd"-"hhnnss"-"zzz',
    LocalTimeToUniversal(Now)) + Kind + GUIDToString(BackupID) + '.ini';
  TempName := Destination + '.tmp';
  try
    if not CopyFile(PChar(FileName), PChar(TempName), True) then
      RaiseLastOSError;
    if not ValidConfigBackup(TempName, ErrorText) then
      raise EInOutError.Create('Cannot back up an invalid configuration: ' + ErrorText);
    if not MoveFileEx(PChar(TempName), PChar(Destination), ConfigMoveWriteThrough) then
      RaiseLastOSError;
  finally
    SysUtils.DeleteFile(TempName);
  end;

  if Manual then Exit;
  Files := TStringList.Create;
  try
    ListConfigBackups(BackupDir, Files);
    for I := Files.Count - 1 downto 0 do
      if Pos('_manual_', Files[I]) > 0 then Files.Delete(I);
    while Files.Count > 10 do
    begin
      if not SysUtils.DeleteFile(BackupDir + Files[0]) then
        Break;
      Files.Delete(0);
    end;
  finally
    Files.Free;
  end;
end;

function RunAsAdmin(const Handle: Hwnd; const Path, Params: UnicodeString): Boolean;
var
  sei: TShellExecuteInfoW;
begin
  FillChar(sei, SizeOf(sei), 0);
  sei.cbSize := SizeOf(sei);
  sei.Wnd := Handle;
  sei.fMask := SEE_MASK_FLAG_DDEWAIT;
  sei.lpVerb := 'runas';
  sei.lpFile := PWideChar(Path);
  sei.lpParameters := PWideChar(Params);
  sei.nShow := SW_SHOWNORMAL;
  Result := ShellExecuteExW(@sei);
end;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      M A I N      F O R M     E V E N T S                             ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

procedure TLCDSmartieDisplayForm.hidelog(Sender: TObject; var CanClose: Boolean);
begin
  CaptureWindowBounds(ActionLogForm, config.ActionLogLeft, config.ActionLogTop,
    config.ActionLogWidth, config.ActionLogHeight);
  ActionLogForm.Hide;
  CanClose := False;
end;

procedure TLCDSmartieDisplayForm.FormCreate(Sender: TObject);
var
  loop: byte;
  LogToolbar, LogFooterControls, LogFilterBar, LogFilterControls, LogBody, LogDetailPanel: TPanel;
  LogStatusImages: TImageList;
  StatusIcon: Graphics.TBitmap;
  LogHelp, LogFilterLabel: TLabel;
  procedure AddStatusIcon(AColor: TColor);
  begin
    StatusIcon.Canvas.Brush.Color := clFuchsia;
    StatusIcon.Canvas.FillRect(0, 0, StatusIcon.Width, StatusIcon.Height);
    StatusIcon.Canvas.Brush.Color := AColor;
    StatusIcon.Canvas.Pen.Color := AColor;
    StatusIcon.Canvas.Ellipse(4, 7, 12, 15);
    LogStatusImages.AddMasked(StatusIcon, clFuchsia);
  end;
  procedure AddLogColumn(const Title: String; AWidth: Integer);
  begin
    with ActionLogList.Columns.Add do
    begin
      Caption := Title;
      Width := AWidth;
    end;
  end;
begin
  StartTime := now;
  // this to fix/work around a problem with lazarus and exceptions not being dealt with properly in DLLs
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);

  DisplayError := false;
  application.OnEndSession := OnEndSession; // lazarus has support for this message
  PrevWndProc:= Windows.WNDPROC(SetWindowLongPtr(Self.Handle,GWL_WNDPROC,PtrInt(@WndCallback))); // message handler

  // keep all ssl related stuff in a sub dir
  IdOpenSSLSetLibPath('.\openssl\');

  // construct virtual display
  // Every LCD row shares the same cached dot renderer and palette.
  FMainLCDRenderer := TLCDDotRenderer.Create(Self);
    for Loop := 1 to MaxLines do begin

      LineRightScrollImages[loop] := TImage.Create(nil);
      LineRightScrollImages[loop].Parent := LCDSmartieDisplayForm;
      LineRightScrollImages[loop].Left := 16;
      LineRightScrollImages[loop].Height := 16;
      LineRightScrollImages[loop].Hint := 'Scroll line right.';
      LineRightScrollImages[loop].Top := 16 * (loop - 1);
      LineRightScrollImages[loop].Width := 16;
      LineRightScrollImages[loop].OnMouseDown := LineRightScrollImageMouseDown;
      LineRightScrollImages[loop].OnMouseUp := LineRightScrollImageMouseUp;
      LineRightScrollImages[loop].ParentShowHint := False;
      LineRightScrollImages[loop].ShowHint := True;
      LineRightScrollImages[loop].Name := 'ScrollR' + inttostr(loop); // this is parsed by LineScrollImageMouseDown
      LineRightScrollImages[loop].Visible := false;

      LineLCDPanels[loop] := TLCDLineFrame.Create(nil);
      LineLCDPanels[loop].Parent := LCDSmartieDisplayForm;
      LineLCDPanels[loop].Renderer := FMainLCDRenderer;
      LineLCDPanels[loop].Left := 32;
      LineLCDPanels[loop].Top := 16 * (loop - 1);
      LineLCDPanels[loop].Height := 16;
      LineLCDPanels[loop].Hint := 'Virtual display.';
      LineLCDPanels[loop].DoubleBuffered := True;
      LineLCDPanels[loop].ShowHint := True;
      LineLCDPanels[loop].Visible := false;

      xLinePanels[loop] := TPanel.Create(nil);
      xLinePanels[loop].Parent := LCDSmartieDisplayForm;
      xLinePanels[loop].Left := 32;
      xLinePanels[loop].Top := 16 * (loop - 1);
      xLinePanels[loop].Height := 16;
      xLinePanels[loop].Visible := false;
      xLinePanels[loop].BorderStyle := bsNone;
      xLinePanels[loop].Hint := 'Virtual display.';
      xLinePanels[loop].Alignment := taLeftJustify;
      xLinePanels[loop].BevelOuter := bvNone;
      xLinePanels[loop].Color := clNone;
      xLinePanels[loop].DoubleBuffered := True;
      xLinePanels[loop].Font.CharSet := 4;
      xLinePanels[loop].Font.Color := clWindowText;
      xLinePanels[loop].Font.Height := -14;
      xLinePanels[loop].Font.Name := 'Modern';
      xLinePanels[loop].Font.Pitch := fpFixed;
      xLinePanels[loop].ParentColor := False;
      xLinePanels[loop].ParentDoubleBuffered := False;
      xLinePanels[loop].ParentFont := False;
      xLinePanels[loop].ParentShowHint := False;
      xLinePanels[loop].ShowHint := True;
      xLinePanels[loop].Visible := false;

      LineLeftScrollImages[loop] := TImage.Create(nil);
      LineLeftScrollImages[loop].Parent := LCDSmartieDisplayForm;
      LineLeftScrollImages[loop].Left := 16;
      LineLeftScrollImages[loop].Height := 16;
      LineLeftScrollImages[loop].Hint := 'Scroll line left.';
      LineLeftScrollImages[loop].Top := 16 * (loop - 1);
      LineLeftScrollImages[loop].Width := 16;
      LineLeftScrollImages[loop].OnMouseDown := LineLeftScrollImageMouseDown;
      LineLeftScrollImages[loop].OnMouseUp := LineLeftScrollImageMouseUp;
      LineLeftScrollImages[loop].ParentShowHint := False;
      LineLeftScrollImages[loop].ShowHint := True;
      LineLeftScrollImages[loop].Name := 'ScrollL' + inttostr(loop); // this is parsed by LineScrollImageMouseDown
      LineLeftScrollImages[loop].Visible := false;;
    end;

  fillchar(ScreenLCD,sizeof(ScreenLCD),$00);
  Randomize;

  SetCurrentDir(extractfilepath(application.exename));
  CreateDirectory('cache', nil);
  CreateDirectory('plugins', nil);
  CreateDirectory('displays', nil);

  if DirectoryExists('skins') then
    sSkinDir := 'skins\'
  else if DirectoryExists('images') then
    sSkinDir := 'images\'
  else
    sSkinDir := 'skins\';

  //AddPluginsToPath();  // I don't think we need to do this for this program

  ConfigFileName := 'config.ini';
  if not ProcessCommandLineParams then
  begin
    ShowMessage('The -config option requires a file path. Quote paths containing spaces.');
    Application.Terminate;
    Exit;
  end;
  ConfigFileName := ExpandFileName(ConfigFileName);

  config := TConfig.Create(ConfigFileName);
  BackupEligible := config.load();
  if not BackupEligible then
  begin
    if not ConfigFileIsMissing(ConfigFileName) or
      DirectoryExists(ConfigBackupDirectory(ConfigFileName)) then
    begin
      BackupEligible := RecoverConfig(config);
      if not BackupEligible then
      begin
        FreeAndNil(config);
        Application.Terminate;
        Exit;
      end;
    end;
  end;

  if not IsAdministrator and (RestartAsAdmin or
    (BackupEligible and config.bStartAsAdmin)) then
  begin
    if not RunAsAdmin(0, Application.ExeName, OriginalStartupArguments) then
      ShowMessage('LCD Smartie could not restart as administrator.');
    FreeAndNil(config);
    Application.Terminate;
    Exit;
  end;

  if not BackupEligible then
  begin
    try
      config.CreateDefaults;
    except
      on E: Exception do
      begin
        ShowMessage('Could not create ' + ConfigFileName + LineEnding + E.Message);
        FreeAndNil(config);
        Application.Terminate;
        Exit;
      end;
    end;
    if not ExplicitConfig then
      ShowMessage('Default configuration created:' + LineEnding + ConfigFileName);
  end;

  try
    if InitializeNetworkBindings(config) then
      config.Save;
  except
    on E: Exception do
      OutputDebugString(PChar('Network adapter mapping: ' + E.Message));
  end;

  ActionLogForm := TForm.Create(nil);
  ActionLogForm.Name := 'ActionsLog';
  ActionLogForm.Caption := 'Action log';
  ActionLogForm.Width := 1080;
  ActionLogForm.Height := 480;
  ActionLogForm.Constraints.MinWidth := 740;
  ActionLogForm.Constraints.MinHeight := 320;
  LogFilterBar := TPanel.Create(ActionLogForm);
  LogFilterBar.Parent := ActionLogForm;
  LogFilterBar.Align := alTop;
  LogFilterBar.Height := 46;
  LogFilterBar.BevelOuter := bvNone;
  LogFilterBar.BorderWidth := 8;
  LogFilterLabel := TLabel.Create(ActionLogForm);
  LogFilterLabel.Parent := LogFilterBar;
  LogFilterLabel.Align := alLeft;
  LogFilterLabel.Layout := tlCenter;
  LogFilterLabel.Caption := 'Search';
  LogFilterLabel.BorderSpacing.Right := 8;

  LogFilterControls := TPanel.Create(LogFilterBar);
  LogFilterControls.Parent := LogFilterBar;
  LogFilterControls.Align := alRight;
  LogFilterControls.Width := 226;
  LogFilterControls.BevelOuter := bvNone;
  ActionLogFilterClearButton := TButton.Create(ActionLogForm);
  ActionLogFilterClearButton.Parent := LogFilterControls;
  ActionLogFilterClearButton.Align := alRight;
  ActionLogFilterClearButton.Width := 88;
  ActionLogFilterClearButton.Caption := 'Clear filters';
  ActionLogFilterClearButton.OnClick := ActionLogClearFilter;
  ActionLogEventFilter := TComboBox.Create(ActionLogForm);
  ActionLogEventFilter.Parent := LogFilterControls;
  ActionLogEventFilter.Style := csDropDownList;
  ActionLogEventFilter.Align := alClient;
  ActionLogEventFilter.Width := 130;
  ActionLogEventFilter.BorderSpacing.Right := 8;
  ActionLogEventFilter.Items.AddStrings(['All events', 'Triggered', 'Released', 'Reset', 'Errors', 'Dispatched']);
  ActionLogEventFilter.ItemIndex := 0;
  ActionLogEventFilter.Hint := 'Limit the log to a particular event type.';
  ActionLogEventFilter.ShowHint := True;
  ActionLogEventFilter.OnChange := ActionLogFilterChanged;
  ActionLogFilter := TEdit.Create(ActionLogForm);
  ActionLogFilter.Name := 'ActionLogFilter';
  ActionLogFilter.Text := '';
  ActionLogFilter.Parent := LogFilterBar;
  ActionLogFilter.Align := alClient;
  ActionLogFilter.BorderSpacing.Right := 8;
  ActionLogFilter.TextHint := 'Rule 1, command, value, or event text';
  ActionLogFilter.Hint := 'Search retained entries. Rule numbers match exactly. Combine a rule number with event text.';
  ActionLogFilter.ShowHint := True;
  ActionLogFilter.OnChange := ActionLogFilterChanged;

  LogToolbar := TPanel.Create(ActionLogForm);
  LogToolbar.Parent := ActionLogForm;
  LogToolbar.Align := alBottom;
  LogToolbar.Height := 42;
  LogToolbar.BevelOuter := bvNone;
  LogToolbar.BorderWidth := 8;
  LogFooterControls := TPanel.Create(LogToolbar);
  LogFooterControls.Parent := LogToolbar;
  LogFooterControls.Align := alRight;
  LogFooterControls.Width := 216;
  LogFooterControls.BevelOuter := bvNone;
  ActionLogClearButton := TButton.Create(ActionLogForm);
  ActionLogClearButton.Parent := LogFooterControls;
  ActionLogClearButton.Align := alRight;
  ActionLogClearButton.Width := 88;
  ActionLogClearButton.Caption := 'Clear log';
  ActionLogClearButton.Hint := 'Clear the entire retained history, including entries hidden by the filter.';
  ActionLogClearButton.ShowHint := True;
  ActionLogClearButton.OnClick := ActionLogClear;
  ActionLogFollow := TCheckBox.Create(ActionLogForm);
  ActionLogFollow.Parent := LogFooterControls;
  ActionLogFollow.Align := alClient;
  ActionLogFollow.BorderSpacing.Right := 12;
  ActionLogFollow.Caption := 'Follow latest';
  ActionLogFollow.Checked := True;
  ActionLogFollow.Hint := 'Automatically scroll to new matching events.';
  ActionLogFollow.ShowHint := True;
  ActionLogFollow.OnChange := ActionLogFollowChanged;
  ActionLogCountLabel := TLabel.Create(ActionLogForm);
  ActionLogCountLabel.Parent := LogToolbar;
  ActionLogCountLabel.Align := alLeft;
  ActionLogCountLabel.Layout := tlCenter;
  ActionLogCountLabel.Caption := 'Showing 0 / 0';

  LogBody := TPanel.Create(ActionLogForm);
  LogBody.Parent := ActionLogForm;
  LogBody.Align := alClient;
  LogBody.BevelOuter := bvNone;
  LogBody.BorderWidth := 8;
  LogDetailPanel := TPanel.Create(LogBody);
  LogDetailPanel.Parent := LogBody;
  LogDetailPanel.Align := alBottom;
  LogDetailPanel.Height := 92;
  LogDetailPanel.BevelOuter := bvNone;
  LogDetailPanel.BorderSpacing.Top := 8;
  LogHelp := TLabel.Create(LogDetailPanel);
  LogHelp.Parent := LogDetailPanel;
  LogHelp.Align := alTop;
  LogHelp.Caption := 'Event details (select a row to inspect or copy)';
  LogHelp.Font.Style := [fsBold];
  LogHelp.Font.Color := UiAccentText;
  LogHelp.BorderSpacing.Bottom := 4;
  ActionLogDetails := TMemo.Create(LogDetailPanel);
  ActionLogDetails.Parent := LogDetailPanel;
  ActionLogDetails.Align := alClient;
  ActionLogDetails.ReadOnly := True;
  ActionLogDetails.ScrollBars := ssAutoVertical;
  ActionLogDetails.WordWrap := True;

  ActionLogList := TListView.Create(LogBody);
  ActionLogList.Parent := LogBody;
  ActionLogList.Align := alClient;
  ActionLogList.ViewStyle := vsReport;
  ActionLogList.ReadOnly := True;
  ActionLogList.RowSelect := True;
  ActionLogList.HideSelection := False;
  ActionLogList.SortType := stNone;
  ActionLogList.OnSelectItem := ActionLogSelectItem;
  ActionLogList.OnCustomDrawSubItem := ActionLogDrawSubItem;
  LogStatusImages := TImageList.Create(ActionLogForm);
  LogStatusImages.Width := 16;
  LogStatusImages.Height := 22;
  StatusIcon := Graphics.TBitmap.Create;
  try
    StatusIcon.SetSize(LogStatusImages.Width, LogStatusImages.Height);
    AddStatusIcon(UiLedActive);
    AddStatusIcon(UiLedWaiting);
    AddStatusIcon(UiLedIdle);
    AddStatusIcon(UiLedError);
  finally
    StatusIcon.Free;
  end;
  ActionLogList.SmallImages := LogStatusImages;
  AddLogColumn('Date / time', 200);
  AddLogColumn('Rule', 58);
  AddLogColumn('Event', 128);
  AddLogColumn('Condition / details', 370);
  AddLogColumn('Command', 175);
  ActionLogForm.OnCloseQuery := hidelog;
  StyleNativeSections(ActionLogForm);

  while (pos('\', config.sSkinPath) > 0) do
    config.sSkinPath := copy(config.sSkinPath, pos('\', config.sSkinPath) + 1 , 255);

  if (config.alwaysOnTop) then
    FormStyle := fsSystemStayOnTop
  else
    FormStyle := fsNormal;

  UpdateDisplayCaption;
  ShowTrueLCD := Config.EmulateLCD;

  UpdateMainWindowLayout(True);
  LCDSmartieDisplayForm.color := $00BFBFBF;
  NumberOfScreensToShift := 1;
  LoadColors;

  // delete/create startup shortcut as required.
  SetupAutoStart();

  Data := TData.Create();
  Data.StartDataThreads;

  LCDSmartieDisplayForm.WinampCtrl1.WinampLocation := config.winampLocation;
  file1 := config.distLog;

  Backlight := true;
  SetOnscreenBacklight();

  InitLCD();

  ChangeScreen(1);
  ApplyDirectSettings;

  UpdateMainWindowLayout(True);
  RestoreWindowBounds(ActionLogForm, Self, config.ActionLogLeft, config.ActionLogTop,
    config.ActionLogWidth, config.ActionLogHeight);

  LCDSmartieDisplayForm.Visible:=true;
  if (config.bHideOnStartup) or not (ShowWindowFlag)  then
    ShowWindow1Click(Sender);

  ApplyMirrorSettings;

// start sender server
  if config.EnableRemoteSend then
  begin
    try
      IdTCPServer1 := TIdTCPServer.Create;
      if config.RemoteSendUseSSL then
      begin
        if not FileExists(ExtractFilePath(ParamStr(0))+'openssl\cert.pem') or
          not FileExists(ExtractFilePath(ParamStr(0))+'openssl\key.pem') then
          raise Exception.Create('Legacy SSL certificate or key is missing');
        IdServerIOHandlerSSLOpenSSL1.SSLOptions.CertFile := ExtractFilePath(ParamStr(0))+'openssl\cert.pem';
        IdServerIOHandlerSSLOpenSSL1.SSLOptions.KeyFile := ExtractFilePath(ParamStr(0))+'openssl\key.pem';
        IdServerIOHandlerSSLOpenSSL1.SSLOptions.VerifyMode := [];
        IdServerIOHandlerSSLOpenSSL1.SSLOptions.VerifyDepth  := 0;
        IdServerIOHandlerSSLOpenSSL1.SSLOptions.SSLVersions := [sslvTLSv1_2];
        IdTCPServer1.IOHandler := IdServerIOHandlerSSLOpenSSL1;
      end;

      IdTCPServer1.DefaultPort := strtoint(config.RemoteSendPort);
      if not (config.RemoteSendBindIP = '0.0.0.0') and
       not (config.RemoteSendBindIP = '') then
      IdTCPServer1.Bindings.Add.IP := config.RemoteSendBindIP;

      IdTCPServer1.Bindings.Add.Port := strtoint(config.RemoteSendPort);
      IdTCPServer1.OnConnect := ServerConnect;
      IdTCPServer1.OnExecute := ServerExecute;
      IdTCPServer1.OnDisconnect := ServerDisconnect;
      IdTCPServer1.Active := True;
    except
      on E : Exception do
      begin
        FreeAndNil(IdTCPServer1);
        ShowMessage('Legacy Remote Display:'+#13#10+E.Message);
      end;
    end;
  end;

end;

procedure TLCDSmartieDisplayForm.ActionLogClear(Sender: TObject);
begin
  FActionLogHistory := Default(TActionLogHistory);
  FActionLogStart := 0;
  FActionLogCount := 0;
  FActionLogVisible := 0;
  ActionLogList.Items.Clear;
  ActionLogDetails.Clear;
  UpdateActionLogCount;
end;

procedure TLCDSmartieDisplayForm.ActionLogClearFilter(Sender: TObject);
begin
  ActionLogEventFilter.ItemIndex := 0;
  ActionLogFilter.Text := '';
  ActionLogFilterChanged(Sender);
end;

function TLCDSmartieDisplayForm.ActionLogMatches(const Entry: TActionLogEntry): Boolean;
var Query, Haystack, Rest, RuleText: String; RuleNumber, Separator: Integer;
begin
  case ActionLogEventFilter.ItemIndex of
    1: if Entry.EventText <> 'Triggered' then Exit(False);
    2: if Entry.EventText <> 'Released' then Exit(False);
    3: if Entry.EventText <> 'Reset' then Exit(False);
    4: if Entry.TextColor <> clRed then Exit(False);
    5: if Entry.EventText <> 'Command dispatched' then Exit(False);
  end;
  Query := LowerCase(Trim(ActionLogFilter.Text));
  if Query = '' then Exit(True);
  Haystack := LowerCase(Entry.Text);
  if Pos('rule ', Query) = 1 then
  begin
    Rest := Trim(Copy(Query, 6, MaxInt));
    Separator := Pos(' ', Rest);
    if Separator = 0 then RuleText := Rest
    else RuleText := Copy(Rest, 1, Separator - 1);
    if TryStrToInt(RuleText, RuleNumber) and (RuleNumber > 0) then
    begin
      if Separator = 0 then Rest := '' else Rest := Trim(Copy(Rest, Separator + 1, MaxInt));
      Exit((Pos(' | rule ' + IntToStr(RuleNumber) + ' | ', Haystack) > 0) and
        ((Rest = '') or (Pos(Rest, Haystack) > 0)));
    end;
  end;
  Result := Pos(Query, Haystack) > 0;
end;

procedure TLCDSmartieDisplayForm.AppendActionLogLine(const Entry: TActionLogEntry);
var Item: TListItem;
begin
  Item := ActionLogList.Items.Add;
  Item.Caption := Entry.TimeText;
  Item.SubItems.Add(Entry.RuleText);
  Item.SubItems.Add(Entry.EventText);
  Item.SubItems.Add(Entry.DetailText);
  Item.SubItems.Add(Entry.CommandText);
  Item.Data := Pointer(PtrInt(Entry.TextColor));
  case Entry.TextColor of
    clGreen: Item.ImageIndex := 0;
    clNavy: Item.ImageIndex := 1;
    clGrayText: Item.ImageIndex := 2;
    clRed: Item.ImageIndex := 3;
  end;
  Inc(FActionLogVisible);
end;

procedure TLCDSmartieDisplayForm.ActionLogSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
begin
  if not Selected then
  begin
    if ActionLogList.Selected = nil then ActionLogDetails.Clear;
    Exit;
  end;
  if Item.SubItems.Count < 4 then Exit;
  ActionLogDetails.Text := Item.Caption + '  |  ' + Item.SubItems[0] + '  |  ' + Item.SubItems[1] + LineEnding +
    Item.SubItems[2] + LineEnding + Item.SubItems[3];
end;

procedure TLCDSmartieDisplayForm.ActionLogDrawSubItem(Sender: TCustomListView; Item: TListItem;
  SubItem: Integer; State: TCustomDrawState; var DefaultDraw: Boolean);
begin
  if cdsSelected in State then Exit;
  Sender.Canvas.Font.Color := clWindowText;
  Sender.Canvas.Font.Style := [];
  if SubItem = 2 then
  begin
    case TColor(PtrInt(Item.Data)) of
      clGreen: Sender.Canvas.Font.Color := UiSuccessText;
      clNavy: Sender.Canvas.Font.Color := UiAccentText;
      clRed: Sender.Canvas.Font.Color := UiErrorText;
    else Sender.Canvas.Font.Color := clGrayText;
    end;
    Sender.Canvas.Font.Style := [fsBold];
  end;
end;

procedure TLCDSmartieDisplayForm.ActionLogFollowChanged(Sender: TObject);
begin
  if Assigned(ActionLogList) and ActionLogForm.Visible and ActionLogFollow.Checked and
    (ActionLogList.Items.Count > 0) then
    ActionLogList.Items[ActionLogList.Items.Count - 1].MakeVisible(False);
end;

procedure TLCDSmartieDisplayForm.UpdateActionLogCount;
begin
  if Assigned(ActionLogCountLabel) then
    ActionLogCountLabel.Caption := Format('Showing %d / %d', [FActionLogVisible, FActionLogCount]);
end;

procedure TLCDSmartieDisplayForm.ActionLogFilterChanged(Sender: TObject);
var Offset, Index: Integer;
begin
  if not Assigned(ActionLogList) then Exit;
  ActionLogList.Items.BeginUpdate;
  try
    ActionLogList.Items.Clear;
    ActionLogDetails.Clear;
    FActionLogVisible := 0;
    for Offset := 0 to FActionLogCount - 1 do
    begin
      Index := (FActionLogStart + Offset) mod Length(FActionLogHistory);
      if ActionLogMatches(FActionLogHistory[Index]) then
        AppendActionLogLine(FActionLogHistory[Index]);
    end;
  finally
    ActionLogList.Items.EndUpdate;
  end;
  UpdateActionLogCount;
  ActionLogFollowChanged(Sender);
end;

procedure TLCDSmartieDisplayForm.AssignSkinPicture(Target: TImage; Source: TPicture; NativeScale: Integer);
var Bitmap: Graphics.TBitmap;
begin
  if not Assigned(Source.Graphic) or Source.Graphic.Empty then
    raise EInvalidGraphic.Create('Empty skin bitmap');
  if (FMainScale = 2) and (NativeScale = 1) then
  begin
    Bitmap := Graphics.TBitmap.Create;
    try
      Bitmap.SetSize(Source.Width * 2, Source.Height * 2);
      Windows.SetStretchBltMode(Bitmap.Canvas.Handle, COLORONCOLOR);
      if not Windows.StretchBlt(Bitmap.Canvas.Handle, 0, 0, Bitmap.Width, Bitmap.Height,
        Source.Bitmap.Canvas.Handle, 0, 0, Source.Width, Source.Height, SRCCOPY) then
        raise EInvalidGraphic.Create('Could not scale skin bitmap');
      Target.Picture.Assign(Bitmap);
    finally
      Bitmap.Free;
    end;
  end
  else Target.Picture.Assign(Source);
  Target.Stretch := True;
  Target.Proportional := False;
end;

function TLCDSmartieDisplayForm.SkinBitmapExists(const BaseName: String): Boolean;
var Path: String;
begin
  Path := ExtractFilePath(Application.ExeName) + sSkinDir + config.sSkinPath + '\' + BaseName;
  Result := ((FMainScale = 2) and FileExists(Path + '@2x.bmp')) or FileExists(Path + '.bmp');
end;

function TLCDSmartieDisplayForm.TryLoadSkinBitmap(Target: TImage; const BaseName: String): Boolean;
var Path: String; Picture: TPicture;
  function TryFile(const FileName: String; NativeScale: Integer): Boolean;
  begin
    Result := False;
    if not FileExists(FileName) then Exit;
    try
      Picture.LoadFromFile(FileName);
      AssignSkinPicture(Target, Picture, NativeScale);
      Result := True;
    except
      on E: Exception do OutputDebugString(PChar('Skin bitmap: ' + FileName + ': ' + E.Message));
    end;
  end;
begin
  Path := ExtractFilePath(Application.ExeName) + sSkinDir + config.sSkinPath + '\' + BaseName;
  Picture := TPicture.Create;
  try
    if (FMainScale = 2) and TryFile(Path + '@2x.bmp', 2) then Exit(True);
    Result := TryFile(Path + '.bmp', 1);
  finally
    Picture.Free;
  end;
end;

function TLCDSmartieDisplayForm.LoadSkinAsset(Target: TImage; const BaseName: String; UseSkin: Boolean): Boolean;
var Picture: TPicture;
begin
  if UseSkin and TryLoadSkinBitmap(Target, BaseName) then Exit(True);
  Result := False;
  Picture := TPicture.Create;
  try
    try
      Picture.LoadFromResourceName(HInstance, BaseName);
      AssignSkinPicture(Target, Picture, 1);
    except
      // Even if a resource is damaged, retain the clickable control and show a placeholder.
      Target.Picture.Bitmap.SetSize(Max(1, Target.Width), Max(1, Target.Height));
      Target.Picture.Bitmap.Canvas.Brush.Color := clBtnFace;
      Target.Picture.Bitmap.Canvas.FillRect(Types.Rect(0, 0, Target.Width, Target.Height));
      Target.Picture.Bitmap.Canvas.TextOut(2, 2, '?');
      Target.Stretch := True;
    end;
  finally
    Picture.Free;
  end;
end;

procedure TLCDSmartieDisplayForm.LoadScrollArrow(Target: TImage; const BaseName: String;
  Row: Integer; UseSkin: Boolean);
const LegacySkinRows = 8;
var PatternRows, PatternRow: Integer;
  function TrySkinArrow(Number: Integer): Boolean;
  begin
    Result := TryLoadSkinBitmap(Target, BaseName + IntToStr(Number));
  end;
begin
  if UseSkin then
  begin
    if TrySkinArrow(Row) then Exit;
    PatternRows := 0;
    while (PatternRows < LegacySkinRows) and SkinBitmapExists(BaseName + IntToStr(PatternRows + 1)) do
      Inc(PatternRows);
    if (PatternRows > 0) and TrySkinArrow((Row - 1) mod PatternRows + 1) then Exit;
  end;
  PatternRow := (Row - 1) mod LegacySkinRows + 1;
  LoadSkinAsset(Target, BaseName + IntToStr(PatternRow), False);
end;

procedure TLCDSmartieDisplayForm.UpdateSkinTitleBar;
const
  DwmDarkMode = 20;
  DwmDarkModeLegacy = 19;
  DwmCaptionColor = 35;
  DwmTextColor = 36;
  DwmDefaultColor = DWORD($FFFFFFFF);
  LoadLibrarySearchSystem32 = $00000800;
type
  TDwmSetWindowAttribute = function(Wnd: HWND; Attribute: DWORD;
    Value: Pointer; ValueSize: DWORD): HRESULT; stdcall;
var
  Dwm: HMODULE;
  SetAttribute: TDwmSetWindowAttribute;
  Bitmap: Graphics.TBitmap;
  X, Y, Count, Brightness: Integer;
  Pixel, CaptionColor, TextColor: DWORD;
  Dark: BOOL;
  Contrast: THighContrast;
begin
  if not HandleAllocated then Exit;
  Dark := False;
  // Sample the frame artwork, independent of the LCD backlight or text color.
  try
    Bitmap := BarMiddleImage.Picture.Bitmap;
    Count := 0;
    Brightness := 0;
    if (Bitmap.Width > 0) and (Bitmap.Height > 0) then
      for Y := 0 to 4 do
        for X := 0 to 4 do
        begin
          Pixel := Windows.GetPixel(Bitmap.Canvas.Handle,
            X * (Bitmap.Width - 1) div 4, Y * (Bitmap.Height - 1) div 4);
          if Pixel = DWORD($FFFFFFFF) then Continue;
          Inc(Count);
          Inc(Brightness, 299 * GetRValue(Pixel) + 587 * GetGValue(Pixel) + 114 * GetBValue(Pixel));
        end;
    if Count > 0 then Dark := Brightness < Count * 128000;
  except
    Dark := False;
  end;
  FillChar(Contrast, SizeOf(Contrast), 0);
  Contrast.cbSize := SizeOf(Contrast);
  if SystemParametersInfo(SPI_GETHIGHCONTRAST, SizeOf(Contrast), @Contrast, 0) and
     ((Contrast.dwFlags and HCF_HIGHCONTRASTON) <> 0) then Dark := False;

  Dwm := LoadLibraryEx('dwmapi.dll', 0, LoadLibrarySearchSystem32);
  if Dwm = 0 then Exit;
  try
    SetAttribute := TDwmSetWindowAttribute(GetProcAddress(Dwm, 'DwmSetWindowAttribute'));
    if not Assigned(SetAttribute) then Exit;
    // Older Windows 10 builds used attribute 19; unsupported attributes are harmless.
    if SetAttribute(Handle, DwmDarkMode, @Dark, SizeOf(Dark)) < 0 then
      SetAttribute(Handle, DwmDarkModeLegacy, @Dark, SizeOf(Dark));
    // Windows 11 can explicitly match a dark skin, including in system light mode.
    CaptionColor := DwmDefaultColor;
    TextColor := DwmDefaultColor;
    if Dark then
    begin
      CaptionColor := RGB(32, 32, 32);
      TextColor := RGB(240, 240, 240);
    end;
    SetAttribute(Handle, DwmCaptionColor, @CaptionColor, SizeOf(CaptionColor));
    SetAttribute(Handle, DwmTextColor, @TextColor, SizeOf(TextColor));
    RedrawWindow(Handle, nil, 0, RDW_INVALIDATE or RDW_FRAME);
  finally
    FreeLibrary(Dwm);
  end;
end;

procedure TLCDSmartieDisplayForm.LoadSkin;
var SkinPath, IconPath: String; Row: Integer; AllAssets: Boolean;
begin
  SkinPath := ExtractFilePath(Application.ExeName) + sSkinDir + config.sSkinPath + '\';
  AllAssets := LoadSkinAsset(LogoImage, 'logo');
  for Row := 1 to MaxLines do
  begin
    LoadScrollArrow(LineRightScrollImages[Row], 'small_arrow_left_up', Row, True);
    LoadScrollArrow(LineLeftScrollImages[Row], 'small_arrow_right_up', Row, True);
  end;
  AllAssets := LoadSkinAsset(NextScreenImage, 'big_arrow_right_up') and AllAssets;
  AllAssets := LoadSkinAsset(PreviousImage, 'big_arrow_left_up') and AllAssets;
  AllAssets := LoadSkinAsset(BarLeftImage, 'bar_left') and AllAssets;
  AllAssets := LoadSkinAsset(BarRightImage, 'bar_right') and AllAssets;
  AllAssets := LoadSkinAsset(BarMiddleImage, 'bar_middle') and AllAssets;
  AllAssets := LoadSkinAsset(SetupImage, 'setup_up') and AllAssets;
  AllAssets := LoadSkinAsset(HideImage, 'hide_up') and AllAssets;
  UpdateSkinTitleBar;
  if config.sTrayIcon = 'default for this skin' then IconPath := SkinPath + 'smartie.ico'
  else IconPath := ExtractFilePath(Application.ExeName) + sSkinDir + config.sTrayIcon;
  try
    TrayIcon1.Icon.LoadFromFile(IconPath);
    Application.Icon.LoadFromFile(IconPath);
  except
    on E: Exception do
    begin
      TrayIcon1.Icon.Assign(Application.Icon);
      OutputDebugString(PChar('Skin icon fallback: ' + E.Message));
    end;
  end;
  if not AllAssets and not config.SkinError then
    ShowMessage('Some images in skin ' + config.sSkinPath + ' are unavailable. Embedded images are being used for those controls.');
  config.SkinError := not AllAssets;
end;

procedure TLCDSmartieDisplayForm.LoadColors;
var Palette: TStringList; Values: array[0..5] of Integer; I: Integer; FileName: String;
begin
  Values[0] := $7F0000;
  Values[1] := $FFFFFF;
  Values[2] := $000000;
  Values[3] := $FFFFFF;
  Values[4] := $000000;
  Values[5] := $CECECE;
  FileName := ExtractFilePath(Application.ExeName) + sSkinDir + config.sSkinPath + '\colors.cfg';
  Palette := TStringList.Create;
  try
    try
      Palette.LoadFromFile(FileName);
      if Palette.Count < 6 then raise EConvertError.Create('Incomplete palette');
      for I := 0 to 5 do StrToInt('$00' + Copy(Palette[I], 1, 6));
      for I := 0 to 5 do Values[I] := StrToInt('$00' + Copy(Palette[I], 1, 6));
    except
      on E: Exception do OutputDebugString(PChar('Skin color fallback: ' + FileName + ': ' + E.Message));
    end;
  finally
    Palette.Free;
  end;
  ScreenNumberPanel.Color := Values[0];
  ScreenNumberPanel.Font.Color := Values[1];
  forgroundcoloron := Values[2];
  backgroundcoloron := Values[3];
  forgroundcoloroff := Values[4];
  backgroundcoloroff := Values[5];
  SetOnscreenBacklight;
end;

function TLCDSmartieDisplayForm.ProcessCommandLineParams: Boolean;
var
  I: integer;
  parameter: String;
begin
  Result := False;
  ShowWindowFlag := True;
  i := 1;
  while (i <= ParamCount) do
  begin
    parameter := LowerCase(ParamStr(i));

    if (parameter = '-hide') then
      ShowWindowFlag := False;

    if (parameter = '-totalhide') then
      ShowWindowFlag := False;

    if (parameter = '-config') then
    begin
      Inc(i);
      ConfigFileName := ParamStr(i);
      if (Trim(ConfigFileName) = '') or
        (IndexText(ConfigFileName, ['-hide', '-totalhide', '-admin', '-config']) >= 0) then
        Exit;
      ExplicitConfig := True;
    end;

    if not IsAdministrator then
      if (parameter = '-admin') then
        RestartAsAdmin := true;

    Inc(i);
  end;
  Result := True;
end;

destructor TLCDSmartieDisplayForm.Destroy;
begin
  FreeAndNil(FMirror);
  StopDirectControl;
  inherited Destroy;
end;

procedure TLCDSmartieDisplayForm.ApplyDirectSettings;
var Name, Token: String;
begin
  if not Assigned(config) or bTerminating then Exit;
  if FDirectProcessing then begin FDirectDeferredSettings := True; Exit; end;
  if FDirectTimer = nil then
  begin
    FDirectTimer := TTimer.Create(Self);
    FDirectTimer.Enabled := False;
    FDirectTimer.Interval := 25;
    FDirectTimer.OnTimer := DirectTick;
    FDirectReplies := TStringList.Create;
    FDirectReplies.NameValueSeparator := #1;
    FDirectReplies.CaseSensitive := True;
  end;
  PublishExternalApplication(GetFmtFileVersion(), True);
  config.DirectLegacy := config.DirectEnabled;
  if (FExternalThemeHeld > 0) and
     ((FExternalThemeJson and (not config.JsonEnabled or not config.JsonThemes)) or
      (not FExternalThemeJson and (not config.DirectEnabled or not config.ExternalThemes))) then ReleaseExternalTheme(True);
  if not config.DirectEnabled or not config.ExternalScreens then FExternalReadScreens[False] := False;
  if not config.DirectEnabled or not config.ExternalThemes then FExternalReadThemes[False] := False;
  if not config.JsonEnabled or not config.JsonScreens then FExternalReadScreens[True] := False;
  if not config.JsonEnabled or not config.JsonThemes then FExternalReadThemes[True] := False;
  if not config.JsonEnabled then ResetExternalJson;
  FDirectLastStatus := 'External control disabled';
  if config.DirectEnabled then
  begin
    FDirectLastStatus := 'Ready for external application data';
    PollLegacyDirect;
  end;
  if config.JsonEnabled then
  begin
    // Prime the same runtime cache that screen evaluation uses before Apply redraws.
    PollExternalJson;
    JsonSetFeedback('InputStatus', JsonInputStatus);
  end;
  FDirectLegacyAt := 0;
  FDirectTimer.Enabled := config.DirectEnabled or config.JsonEnabled or FDirectTemporary;
  ExternalWrite('Feedback', 'Enabled', IntToStr(Ord(config.DirectEnabled)));
  ExternalWrite('Feedback', 'AllowScreens', IntToStr(Ord(config.DirectEnabled and config.ExternalScreens)));
  ExternalWrite('Feedback', 'AllowThemes', IntToStr(Ord(config.DirectEnabled and config.ExternalThemes)));
  if not config.DirectEnabled or not config.ExternalScreens then ExternalWrite('Feedback', 'ScreenResult', 'Disabled by configuration');
  if not config.DirectEnabled or not config.ExternalThemes then
  begin
    ExternalWrite('Feedback', 'ThemeResult', 'Disabled by configuration');
    ExternalWrite('Feedback', 'ExternalTheme', '0');
  end;
  if config.JsonEnabled or FJsonPreviouslyEnabled or FileExistsUTF8(JsonFeedbackPath) then
  begin
    JsonSetFeedback('Enabled', IntToStr(Ord(config.JsonEnabled)));
    JsonSetFeedback('Running', '1');
    JsonSetFeedback('PID', IntToStr(GetCurrentProcessId));
    JsonSetFeedback('Profile', ExtractFileName(config.FileName));
    JsonSetFeedback('AllowScreens', IntToStr(Ord(config.JsonEnabled and config.JsonScreens)));
    JsonSetFeedback('AllowThemes', IntToStr(Ord(config.JsonEnabled and config.JsonThemes)));
    if not config.JsonEnabled or not config.JsonScreens then JsonSetFeedback('ScreenResult', 'Disabled by configuration');
    if not config.JsonEnabled or not config.JsonThemes then
    begin
      JsonSetFeedback('ThemeResult', 'Disabled by configuration');
      JsonSetFeedback('ExternalTheme', '0');
    end;
    FlushJsonFeedback;
  end;
  FJsonPreviouslyEnabled := config.JsonEnabled;
  FExternalFeedback[False] := '';
  FExternalFeedback[True] := '';
  FExternalValuesLast[False] := '';
  FExternalValuesLast[True] := '';

end;

procedure TLCDSmartieDisplayForm.StopDirectControl;
begin
  if Assigned(FDirectTimer) then FDirectTimer.Enabled := False;
  FreeAndNil(FDirectPipe);
  FreeAndNil(FDirectRegistry);
  FreeAndNil(FDirectReplies);
  if FJsonPreviouslyEnabled then
  begin
    JsonSetFeedback('Running', '0');
    JsonSetFeedback('ExternalTheme', '0');
    FlushJsonFeedback;
  end;
  PublishExternalApplication(GetFmtFileVersion(), False);
end;

function TLCDSmartieDisplayForm.DirectEndpoint: String;
begin
  if Assigned(FDirectPipe) then Result := FDirectPipe.PipeName else Result := '';
end;

function TLCDSmartieDisplayForm.DirectStatusText: String;
begin
  Result := FDirectLastStatus;
  if Assigned(config) and config.DirectLegacy then Result := Result + ' | Legacy registry active';
  if FDirectTemporary then Result := Result + ' | Temporary control active';
end;

function TLCDSmartieDisplayForm.DirectReply(const ID, Status, Detail: String): String;
var Obj: TJSONObject; Remaining: QWord; Frame, RawFrame: TJSONArray; Row, Cell: Integer; DisplayText, HexText: String;
begin
  Obj := TJSONObject.Create;
  try
    Obj.Add('version', DirectProtocolVersion);
    Obj.Add('id', ID);
    Obj.Add('status', Status);
    if Detail <> '' then Obj.Add('detail', Detail);
    Obj.Add('screen', activeScreen);
    Obj.Add('theme', activetheme + 1);
    Obj.Add('rows', config.height);
    Obj.Add('columns', config.width);
    Obj.Add('renderedScreen', CurrentScreen);
    if (Status = 'ok') or (Status = 'rendered') or (Status = 'frameSent') or (Status = 'returned') then
    begin
      Frame := TJSONArray.Create;
      RawFrame := TJSONArray.Create;
      for Row := 1 to config.height do
      begin
        DisplayText := tmpline[Row];
        UTF8FixBroken(DisplayText, '?');
        Frame.Add(DisplayText);
        HexText := '';
        for Cell := 1 to Length(tmpline[Row]) do HexText := HexText + IntToHex(Ord(tmpline[Row][Cell]), 2);
        RawFrame.Add(HexText);
      end;
      Obj.Add('displayedLines', Frame);
      Obj.Add('displayedBytesHex', RawFrame);
    end;
    Obj.Add('temporary', FDirectTemporary);
    Obj.Add('held', FDirectHold or FDirectPermanentHold);
    if FDirectTemporary then
    begin
      Obj.Add('leaseId', FDirectLease);
      Remaining := 0;
      if FDirectExpires > GetTickCount64 then Remaining := FDirectExpires - GetTickCount64;
      Obj.Add('remainingMs', Int64(Remaining));
      Obj.Add('indefinite', FDirectExpires = 0);
    end;
    Result := Obj.AsJSON;
  finally Obj.Free; end;
end;

procedure TLCDSmartieDisplayForm.RememberDirectReply(const ID, Reply: String);
var Index: Integer;
begin
  if (ID = '') or not Assigned(FDirectReplies) then Exit;
  Index := FDirectReplies.IndexOfName(ID);
  if Index >= 0 then FDirectReplies.ValueFromIndex[Index] := Reply
  else
  begin
    if FDirectReplies.Count >= 128 then FDirectReplies.Delete(0);
    FDirectReplies.Add(ID + #1 + Reply);
  end;
end;

procedure TLCDSmartieDisplayForm.BeginDirectTemporary(const ID: String; Duration: QWord);
begin
  if not FDirectTemporary then
  begin
    FDirectReturnScreen := activeScreen;
    FDirectReturnTheme := activetheme;
    FDirectReturnInterval := NextScreenTimer.Interval;
    FDirectReturnTimer := NextScreenTimer.Enabled or (Assigned(SetupForm) and not frozen and
      not config.screen[activeScreen].settings.bSticky);
    if (FDirectReturnInterval = 0) and FDirectReturnTimer then
      FDirectReturnInterval := config.screen[activeScreen].settings.showTime * 1000;
    FDirectReturnFrozen := frozen;
  end
  else if FDirectLease <> ID then
  begin
    RememberDirectReply(FDirectLease, DirectReply(FDirectLease, 'superseded', 'Replaced by another temporary request'));
    if FDirectRegistryLease = FDirectLease then
    begin
      if Assigned(FDirectRegistry) then
        try FDirectRegistry.Acknowledge(FDirectRegistryCommand, 'superseded', 'Replaced by another request', activeScreen, activetheme + 1); except end;
      FDirectRegistryLease := '';
      FDirectRegistryCommand := '';
    end;
  end;
  FDirectTemporary := True;
  if Assigned(FDirectTimer) then FDirectTimer.Enabled := True;
  FDirectLease := ID;
  FDirectExpires := 0;
  if Duration > 0 then FDirectExpires := GetTickCount64 + Duration;
end;

procedure TLCDSmartieDisplayForm.EndDirectTemporary(Redraw: Boolean);
var Lease: String;
begin
  if not FDirectTemporary then Exit;
  Lease := FDirectLease;
  FDirectTemporary := False;
  FDirectHold := False;
  FDirectOverlay := False;
  FDirectExpires := 0;
  FDirectLease := '';
  FDirectLines := Default(TScreenText);
  activetheme := FDirectReturnTheme;
  frozen := FDirectReturnFrozen;
  if (FDirectReturnScreen >= 1) and (FDirectReturnScreen <= MaxScreens) then ChangeScreen(FDirectReturnScreen);
  NextScreenTimer.Interval := Max(0, FDirectReturnInterval);
  NextScreenTimer.Enabled := FDirectReturnTimer and not frozen and not Assigned(SetupForm);
  if frozen then Freeze1.Caption := 'Unfreeze' else Freeze1.Caption := 'Freeze';
  if config.width >= 40 then
    ScreenNumberPanel.Caption := Format('Theme: %d Screen: %d', [activetheme + 1, activeScreen])
  else ScreenNumberPanel.Caption := Format('%d | %d', [activetheme + 1, activeScreen]);
  if Redraw then
  begin
    RefreshAppliedScreen;
    RememberDirectReply(Lease, DirectReply(Lease, 'returned', 'Previous screen and theme restored'));
  end
  else RememberDirectReply(Lease, DirectReply(Lease, 'superseded', 'Temporary control ended by navigation'));
  if Lease = FDirectRegistryLease then
  begin
    if Assigned(FDirectRegistry) then
      try
        if Redraw then FDirectRegistry.Acknowledge(FDirectRegistryCommand, 'returned', 'Normal display restored', activeScreen, activetheme + 1)
        else FDirectRegistry.Acknowledge(FDirectRegistryCommand, 'superseded', 'Display changed', activeScreen, activetheme + 1);
      except end;
    FDirectRegistryLease := '';
    FDirectRegistryCommand := '';
  end;
  FDirectLastStatus := 'Temporary control returned to previous display';
end;

procedure TLCDSmartieDisplayForm.DirectSelectScreen(Screen, Theme: Integer; Hold: Boolean);
begin
  activetheme := Theme - 1;
  ChangeScreen(Screen);
  if config.width >= 40 then
    ScreenNumberPanel.Caption := Format('Theme: %d Screen: %d', [activetheme + 1, activeScreen])
  else ScreenNumberPanel.Caption := Format('%d | %d', [activetheme + 1, activeScreen]);
  if Hold then NextScreenTimer.Enabled := False
  else if not frozen and not Assigned(SetupForm) then NextScreenTimer.Enabled := True;
  RefreshAppliedScreen;
end;

function TLCDSmartieDisplayForm.DirectFrameStatus: String;
begin
  if not Assigned(Lcd) or FReinitializingLCD or bTerminating then Exit('applied');
  if DisplayError or (FLastDisplayFrameError <> '') then Exit('displayError');
  if Lcd is TLCD_DLL then Result := 'frameSent' else Result := 'rendered';
end;

function TLCDSmartieDisplayForm.HandleDirectRequest(const Text: String): String;
var Obj: TJSONObject; Value, Values: TJSONData; ValuesObject: TJSONObject;
    ID, Command, Target, Status, Detail: String; I, Screen, Theme, Index: Integer;
    Duration: Int64; Hold, Redraw, IsTemporary: Boolean; Lines: TScreenText;
  function ReadInt(const Key: String; DefaultValue: Int64): Int64;
  var Field: TJSONData;
  begin
    Field := Obj.Find(Key);
    if Field = nil then Exit(DefaultValue);
    if (Field.JSONType <> jtNumber) or not TryStrToInt64(Field.AsString, Result) then
      raise Exception.Create('Invalid integer: ' + Key);
  end;
  function ReadText(const Key: String; const DefaultValue: String = ''): String;
  var Field: TJSONData;
  begin
    Field := Obj.Find(Key);
    if Field = nil then Exit(DefaultValue);
    if Field.JSONType <> jtString then raise Exception.Create('Invalid text: ' + Key);
    Result := Field.AsString;
  end;
  function ReadBool(const Key: String): Boolean;
  var Field: TJSONData;
  begin
    Field := Obj.Find(Key);
    if Field = nil then Exit(False);
    if Field.JSONType <> jtBoolean then raise Exception.Create('Invalid boolean: ' + Key);
    Result := Field.AsBoolean;
  end;
  function FindThemeScreen(Number: Integer): Integer;
  var Row: Integer;
  begin
    for Row := 1 to MaxScreens do
      if config.screen[Row].settings.enabled and (config.screen[Row].settings.theme = Number - 1) then Exit(Row);
    raise Exception.Create('Theme has no enabled screens');
  end;
begin
  ID := '';
  Obj := nil;
  try
    try
      Obj := ParseDirectRequest(Text);
      if ReadInt('version', 1) <> DirectProtocolVersion then raise Exception.Create('Unsupported protocol version');
      ID := ReadText('id');
      if (Length(ID) > 128) or (Pos(#1, ID) > 0) or (Pos(#0, ID) > 0) then raise Exception.Create('Invalid request ID');
      Command := LowerCase(ReadText('command'));
      if Command = 'status' then Exit(DirectReply(ID, 'ok', DirectStatusText));
      if Command = 'getvalue' then
      begin
        Target := ReadText('name');
        if Target = '' then raise Exception.Create('Value name required');
        Exit(DirectReply(ID, 'ok', DirectValue(Target, config.DirectLegacy or config.DirectEnabled)));
      end;
      if Command = 'query' then
      begin
        Target := ReadText('requestId');
        Index := FDirectReplies.IndexOfName(Target);
        if Index < 0 then Exit(DirectReply(ID, 'unknown', 'Request ID is not in this instance history'));
        Exit(FDirectReplies.ValueFromIndex[Index]);
      end;
      if ID = '' then raise Exception.Create('Request ID is required');
      Index := FDirectReplies.IndexOfName(ID);
      if Index >= 0 then Exit(FDirectReplies.ValueFromIndex[Index]);
      Values := Obj.Find('values');
      ValuesObject := nil;
      if Assigned(Values) then
      begin
        if not (Values is TJSONObject) then raise Exception.Create('values must be an object');
        ValuesObject := TJSONObject(Values);
        ValidateDirectValues(ValuesObject);
      end;
      Status := 'applied'; Detail := ''; Redraw := False;
      Screen := activeScreen; Theme := activetheme + 1;
      IsTemporary := (Command = 'showscreen') or (Command = 'showtheme') or (Command = 'showmessage');
      Hold := (Command = 'showscreen') or (Command = 'showmessage');
      if Command = 'gotoscreen' then Hold := ReadBool('hold');
      Duration := 0;
      if IsTemporary then
      begin
        if Assigned(Obj.Find('durationMs')) then Duration := ReadInt('durationMs', 0)
        else
        begin
          Duration := ReadInt('duration', 10);
          if (Duration < 0) or (Duration > 86400) then raise Exception.Create('Duration must be 0..86400 seconds');
          Duration := Duration * 1000;
        end;
        if (Duration < 0) or (Duration > 86400000) then raise Exception.Create('Duration exceeds 24 hours');
      end;
      if (Command = 'gotoscreen') or (Command = 'showscreen') then
      begin
        if (ReadInt('screen', 0) < 1) or (ReadInt('screen', 0) > MaxScreens) then raise Exception.Create('Screen out of range');
        Screen := ReadInt('screen', 0);
        Theme := config.screen[Screen].settings.theme + 1;
        if (Theme < 1) or (Theme > MaxThemes) then raise Exception.Create('Screen theme out of range');
      end
      else if (Command = 'gototheme') or (Command = 'showtheme') then
      begin
        if (ReadInt('theme', 0) < 1) or (ReadInt('theme', 0) > MaxThemes) then raise Exception.Create('Theme out of range');
        Theme := ReadInt('theme', 0);
        Screen := FindThemeScreen(Theme);
      end
      else if Command = 'showmessage' then
      begin
        Lines := Default(TScreenText);
        Value := Obj.Find('lines');
        if not (Value is TJSONArray) then raise Exception.Create('lines must be an array');
        if (Value.Count < 1) or (Value.Count > config.height) then raise Exception.Create('Line count exceeds active LCD rows');
        for I := 0 to Value.Count - 1 do
        begin
          if Value.Items[I].JSONType <> jtString then raise Exception.Create('Display lines must be text');
          Target := Value.Items[I].AsString;
          if (Length(Target) > 4096) or (Pos(#0, Target) > 0) then raise Exception.Create('Display line exceeds text limits');
          Lines[I + 1] := StringReplace(StringReplace(Target, #13, ' ', [rfReplaceAll]), #10, ' ', [rfReplaceAll]);
        end;
      end
      else if Command = 'release' then
      begin
        Target := ReadText('leaseId');
        if (Target <> '') and ((not FDirectTemporary) or (Target <> FDirectLease)) then
          raise Exception.Create('Lease is no longer active');
      end
      else if not ((Command = 'setvalues') or (Command = 'clearvalues')) then
        raise Exception.Create('Unknown Direct command');
      // All input is validated before any data or navigation is changed.
      if Command = 'clearvalues' then ClearDirectValues;
      SetDirectValues(ValuesObject);
      if IsTemporary then
      begin
        BeginDirectTemporary(ID, Duration);
        FDirectHold := Hold;
        FDirectOverlay := Command = 'showmessage';
        if FDirectOverlay then FDirectLines := Lines;
        frozen := False;
        DirectSelectScreen(Screen, Theme, Hold);
        if Duration > 0 then FDirectExpires := GetTickCount64 + QWord(Duration);
        Status := DirectFrameStatus;
      end
      else if (Command = 'gotoscreen') or (Command = 'gototheme') then
      begin
        if FDirectTemporary then EndDirectTemporary(False);
        FDirectPermanentHold := Hold;
        frozen := Hold;
        if frozen then Freeze1.Caption := 'Unfreeze' else Freeze1.Caption := 'Freeze';
        DirectSelectScreen(Screen, Theme, Hold);
        Status := DirectFrameStatus;
      end
      else if Command = 'release' then
      begin
        if FDirectTemporary then EndDirectTemporary(True)
        else if FDirectPermanentHold then
        begin FDirectPermanentHold := False; frozen := False; UpdateTimersState(Assigned(SetupForm)); end;
        Status := 'returned';
      end
      else
      begin
        Status := 'stored';
        if not FDirectOverlay then
          for I := 1 to config.height do
            if Pos('$Direct(', config.screen[activeScreen].line[I].text) > 0 then Redraw := True;
        if Redraw then begin RefreshAppliedScreen; Status := DirectFrameStatus; end;
      end;
      if Status = 'displayError' then
      begin
        Detail := FLastDisplayFrameError;
        if Detail = '' then Detail := 'Display driver unavailable or reported an error';
      end;
      Result := DirectReply(ID, Status, Detail);
      RememberDirectReply(ID, Result);
      FDirectLastStatus := Command + ': ' + Status;
    except on E: Exception do
    begin
      Result := DirectReply(ID, 'rejected', E.Message);
      FDirectLastStatus := 'Rejected: ' + E.Message;
      if (Length(ID) <= 128) and (Pos(#1, ID) = 0) and (Pos(#0, ID) = 0) then RememberDirectReply(ID, Result);
    end; end;
  finally Obj.Free; end;
end;

function TLCDSmartieDisplayForm.DirectTestRequest(const Text: String): String;
begin
  if not Assigned(FDirectReplies) then ApplyDirectSettings;
  if FDirectProcessing then Exit(DirectReply('', 'busy', 'A Direct command is already being processed'));
  FDirectProcessing := True;
  try Result := HandleDirectRequest(Text); finally FDirectProcessing := False; end;
end;

procedure TLCDSmartieDisplayForm.ExecuteDirectAction(const Command: String; Number, Duration: Integer);
var Request, Response: TJSONObject; Parsed: TJSONData; Reply: String;
begin
  Inc(FDirectActionSerial);
  Request := TJSONObject.Create;
  try
    Request.Add('id', 'action-' + IntToStr(GetTickCount64) + '-' + IntToStr(FDirectActionSerial));
    Request.Add('command', Command);
    if Command = 'ShowScreen' then Request.Add('screen', Number);
    if Command = 'ShowTheme' then Request.Add('theme', Number);
    if Command <> 'Release' then Request.Add('duration', Duration);
    Reply := DirectTestRequest(Request.AsJSON);
  finally Request.Free; end;
  Parsed := GetJSON(Reply);
  try
    if Parsed is TJSONObject then
    begin
      Response := TJSONObject(Parsed);
      if Response.Get('status', '') = 'rejected' then raise Exception.Create(Response.Get('detail', 'Direct action rejected'));
    end;
  finally Parsed.Free; end;
end;

procedure TLCDSmartieDisplayForm.HandleRegistryDirect(const CommandText: String);
var Text, Name, Prefix, Postfix, Reply, Status, Detail: String;
    Args: array[0..9] of String; Count: Cardinal; Target, Seconds, I: Integer;
    Request, Response, Values: TJSONObject; Lines: TJSONArray; Parsed: TJSONData;
begin
  Status := 'rejected';
  Detail := '';
  Request := TJSONObject.Create;
  try
    try
      Text := Trim(CommandText);
      Name := LowerCase(Text);
      if Pos('(', Name) > 0 then Name := Copy(Name, 1, Pos('(', Name) - 1);
      Count := 0;
      if Pos('(', Text) > 0 then
      begin
        if not DecodeArgs(LowerCase(Text), Name, MaxArgs, Args, Prefix, Postfix, Count) or
           (Trim(Prefix) <> '') or (Trim(Postfix) <> '') or (Text[Length(Text)] <> ')') then
          raise Exception.Create('Invalid command syntax');
      end;
      Inc(FDirectActionSerial);
      Request.Add('id', 'registry-' + IntToStr(GetTickCount64) + '-' + IntToStr(FDirectActionSerial));
      if (Name = 'showmessage') or (Name = 'show') then
      begin
        if Count > 1 then raise Exception.Create('ShowMessage(seconds)');
        Seconds := 10;
        if Count = 1 then Seconds := StrToInt(Args[0]);
        Request.Add('command', 'ShowMessage');
        Request.Add('duration', Seconds);
        Lines := TJSONArray.Create;
        for I := 1 to config.height do Lines.Add(RegistryDirectLine(I));
        Request.Add('lines', Lines);
      end
      else if (Name = 'showscreen') or (Name = 'showtheme') or (Name = 'gotoscreen') or (Name = 'gototheme') then
      begin
        if (Count < 1) or (Count > 2) then raise Exception.Create('Specify a screen or theme number');
        Target := StrToInt(Args[0]);
        if Name = 'showscreen' then Request.Add('command', 'ShowScreen')
        else if Name = 'showtheme' then Request.Add('command', 'ShowTheme')
        else if Name = 'gotoscreen' then Request.Add('command', 'GotoScreen')
        else Request.Add('command', 'GotoTheme');
        if (Name = 'showscreen') or (Name = 'gotoscreen') then Request.Add('screen', Target)
        else Request.Add('theme', Target);
        if (Name = 'showscreen') or (Name = 'showtheme') then
        begin
          Seconds := 10;
          if Count = 2 then Seconds := StrToInt(Args[1]);
          Request.Add('duration', Seconds);
        end
        else
        begin
          if Count <> 1 then raise Exception.Create('Permanent navigation takes one number');
          if Name = 'gotoscreen' then Request.Add('hold', True);
        end;
      end
      else if (Name = 'return') or (Name = 'release') or (Name = 'returntoprevious') then
      begin
        if Count <> 0 then raise Exception.Create('Return takes no arguments');
        Request.Add('command', 'Release');
      end
      else if Name = 'update' then
      begin
        if Count <> 0 then raise Exception.Create('Update takes no arguments');
        Request.Add('command', 'SetValues');
        Values := TJSONObject.Create;
        for I := 1 to MaxLines do Values.Add(IntToStr(I), RegistryDirectLine(I));
        Request.Add('values', Values);
      end
      else raise Exception.Create('Use Update, ShowMessage(seconds), ShowScreen(number,seconds), ShowTheme(number,seconds), GotoScreen(number), GotoTheme(number) or Return.');
      Reply := HandleDirectRequest(Request.AsJSON);
      if FDirectTemporary and (FDirectLease = Request.Get('id', '')) then
      begin
        FDirectRegistryLease := FDirectLease;
        FDirectRegistryCommand := CommandText;
      end;
      Parsed := GetJSON(Reply);
      try
        if Parsed is TJSONObject then
        begin
          Response := TJSONObject(Parsed);
          Status := Response.Get('status', 'rejected');
          Detail := Response.Get('detail', '');
        end;
      finally Parsed.Free; end;
    except on E: Exception do Detail := E.Message; end;
    if Assigned(FDirectRegistry) then FDirectRegistry.Acknowledge(CommandText, Status, Detail, activeScreen, activetheme + 1);
  finally Request.Free; end;
end;

procedure TLCDSmartieDisplayForm.UpdateExternalThemeCaption;
begin
  if FExternalThemeHeld > 0 then
  begin
    if config.width < 40 then
    begin
      ScreenNumberPanel.Width := Min(88 * Max(1, FMainScale), Max(33 * Max(1, FMainScale), HideImage.Left - SetupImage.Left - SetupImage.Width - 8));
      ScreenNumberPanel.Left := (ClientWidth - ScreenNumberPanel.Width) div 2;
    end;
    ScreenNumberPanel.Caption := Format('%d (ext) | %d', [activetheme + 1, activeScreen]);
    ScreenNumberPanel.Hint := 'Current theme (externally selected) and screen number';
    ScreenNumberPanel.ShowHint := True;
  end
  else
  begin
    ScreenNumberPanel.Hint := 'Current theme and screen';
    if config.width < 40 then
    begin
      ScreenNumberPanel.Width := 33 * Max(1, FMainScale);
      ScreenNumberPanel.Left := ((87 * config.width) div 20) * Max(1, FMainScale);
    end;
    if config.width >= 40 then
      ScreenNumberPanel.Caption := Format('Theme: %d Screen: %d', [activetheme + 1, activeScreen])
    else ScreenNumberPanel.Caption := Format('%d | %d', [activetheme + 1, activeScreen]);
  end;
end;

procedure TLCDSmartieDisplayForm.ReleaseExternalTheme(Restore: Boolean);
var I, HeldTheme: Integer; WasJson: Boolean;
begin
  if FExternalThemeHeld = 0 then Exit;
  HeldTheme := FExternalThemeHeld;
  WasJson := FExternalThemeJson;
  FExternalThemeHeld := 0;
  if Restore then
  begin
    activetheme := FExternalPreviousTheme;
    for I := 1 to MaxScreens do
      if config.screen[I].settings.enabled and (config.screen[I].settings.theme = activetheme) then
      begin ChangeScreen(I); Break; end;
  end
  else
  begin
    // A user-selected theme remains in control until a different request or explicit zero arrives.
    FExternalSuppressedTheme[WasJson] := HeldTheme;
    if WasJson then
    begin
      JsonSetFeedback('ThemeResult', 'Released by manual selection');
      JsonSetFeedback('ExternalTheme', '0');
    end
    else
    begin
      ClearExternalRegistryThemeIfMatches(HeldTheme);
      ExternalWrite('Feedback', 'ThemeResult', 'Released by manual selection');
      ExternalWrite('Feedback', 'ExternalTheme', '0');
    end;
  end;
  UpdateExternalThemeCaption;
end;

procedure TLCDSmartieDisplayForm.RespectManualScreenTheme(Screen: Integer);
var Theme: Integer;
begin
  if (FExternalThemeHeld = 0) or (Screen < 1) or (Screen > MaxScreens) then Exit;
  Theme := config.screen[Screen].settings.theme;
  if (Theme < 0) or (Theme >= MaxThemes) or (Theme = FExternalThemeHeld - 1) then Exit;
  ReleaseExternalTheme(False);
  activetheme := Theme;
  UpdateExternalThemeCaption;
end;

procedure TLCDSmartieDisplayForm.PollExternalControl(IsJson: Boolean);
var ScreenText, ThemeText, ThemeRaw, Feedback, State, Values, V: String;
    Changes: array[1..MaxScreens] of ShortInt;
    I, Theme, Target: Integer; Changed, AllowScreens, AllowThemes, Persist: Boolean;
  procedure Respond(const Name, Value: String);
  begin
    if IsJson then JsonSetFeedback(Name, Value)
    else ExternalWrite('Feedback', Name, Value);
  end;
  function ReadValue(const Name, Default: String): String;
  begin
    if IsJson then
    begin
      if not JsonExternalValue(Name, Result) then Result := Default;
    end
    else
    begin
      if Name = 'Screen' then Result := ExternalRead('Control', 'Screen', Default)
      else if Name = 'Theme' then Result := ExternalRead('Control', 'Theme', Default)
      else Result := DirectValue(Name, True);
    end;
  end;
begin
  if IsJson then
  begin
    AllowScreens := config.JsonScreens;
    AllowThemes := config.JsonThemes;
    Persist := config.JsonPersist;
  end
  else
  begin
    AllowScreens := config.ExternalScreens;
    AllowThemes := config.ExternalThemes;
    Persist := config.ExternalPersist;
  end;
  ScreenText := ReadValue('Screen', '');
  ThemeRaw := ReadValue('Theme', '');
  ThemeText := ThemeRaw;
  if ThemeText = '' then ThemeText := '0';
  Values := '';
  for I := 1 to 32 do
  begin
    V := ReadValue(IntToStr(I), '');
    Values := Values + IntToStr(Length(V)) + ':' + V;
  end;
  V := ReadValue('Command', '0');
  Values := Values + ':' + V;
  if Values <> FExternalValuesLast[IsJson] then
  begin
    FExternalValuesLast[IsJson] := Values;
    Respond('ValuesRead', FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now));
  end;
  if (FExternalThemeHeld > 0) and (activetheme <> FExternalThemeHeld - 1) then
    ReleaseExternalTheme(False);
  if AllowScreens and (not FExternalReadScreens[IsJson] or (ScreenText <> FExternalScreenLast[IsJson])) then
  begin
    FExternalReadScreens[IsJson] := True;
    FExternalScreenLast[IsJson] := ScreenText;
    if ParseExternalScreens(ScreenText, Changes) then
    begin
      Changed := False;
      for I := 1 to MaxScreens do if Changes[I] <> 0 then
      begin
        if Persist then
          config.ExternalScreenOverride[I] := False
        else
        begin
          if not config.ExternalScreenOverride[I] or
             (config.screen[I].settings.enabled <> config.ExternalScreenApplied[I]) then
            config.ExternalScreenOriginal[I] := config.screen[I].settings.enabled;
          config.ExternalScreenOverride[I] := True;
          config.ExternalScreenApplied[I] := Changes[I] > 0;
        end;
        config.screen[I].settings.enabled := Changes[I] > 0;
        Changed := True;
      end;
      if Changed and Persist then config.save;
      if ScreenText <> '' then State := 'Accepted' else State := 'Idle';
    end
    else State := 'Rejected: use +5, -5 or +10-20';
    Respond('ScreenResult', State);
    if ScreenText <> '' then
    begin
      Respond('LastCommand', 'Screen ' + ScreenText);
      Respond('Result', State);
    end;
  end;
  if AllowThemes and (FExternalSuppressedTheme[IsJson] > 0) then
  begin
    if TryStrToInt(ThemeRaw, Theme) and (Theme >= 0) and (Theme <= MaxThemes) then
    begin
      if Theme = FExternalSuppressedTheme[IsJson] then
      begin
        if not FExternalReadThemes[IsJson] or (FExternalThemeLast[IsJson] <> ThemeText) then
        begin
          Respond('ThemeResult', 'Manual override - waiting for a different theme');
          Respond('ExternalTheme', '0');
        end;
        FExternalReadThemes[IsJson] := True;
        FExternalThemeLast[IsJson] := ThemeText;
      end
      else
      begin
        FExternalSuppressedTheme[IsJson] := 0;
        // An explicit zero can rearm the original theme even if the missing
        // registry value had already been observed as zero.
        FExternalReadThemes[IsJson] := False;
      end;
    end
    else if ThemeRaw = '' then
    begin
      FExternalReadThemes[IsJson] := True;
      FExternalThemeLast[IsJson] := ThemeText;
    end;
  end;
  if AllowThemes and (not FExternalReadThemes[IsJson] or (ThemeText <> FExternalThemeLast[IsJson])) then
  begin
    FExternalReadThemes[IsJson] := True;
    FExternalThemeLast[IsJson] := ThemeText;
    if not TryStrToInt(ThemeText, Theme) or (Theme < 0) or (Theme > MaxThemes) then
      State := 'Rejected: invalid theme number'
    else if Theme = 0 then
    begin
      if (FExternalThemeHeld > 0) and (FExternalThemeJson = IsJson) then ReleaseExternalTheme(True);
      State := 'Released';
    end
    else
    begin
      Target := 0;
      for I := 1 to MaxScreens do
        if config.screen[I].settings.enabled and (config.screen[I].settings.theme = Theme - 1) then
        begin Target := I; Break; end;
      if Target = 0 then State := 'Rejected: theme has no enabled screens'
      else
      begin
        if FExternalThemeHeld = 0 then FExternalPreviousTheme := activetheme;
        FExternalThemeHeld := Theme;
        FExternalThemeJson := IsJson;
        activetheme := Theme - 1;
        ChangeScreen(Target);
        UpdateExternalThemeCaption;
        RefreshAppliedScreen;
        State := 'Accepted';
      end;
    end;
    Respond('ThemeResult', State);
    Respond('LastCommand', 'Theme ' + ThemeText);
    Respond('Result', State);
  end;
  Feedback := Format('%d|%d|%d|%d|%d|%d', [activeScreen, activetheme + 1, FExternalThemeHeld, Ord(AllowScreens), Ord(AllowThemes), Ord(FExternalThemeJson)]);
  if Feedback <> FExternalFeedback[IsJson] then
  begin
    FExternalFeedback[IsJson] := Feedback;
    Respond('Screen', IntToStr(activeScreen));
    Respond('Theme', IntToStr(activetheme + 1));
    if FExternalThemeJson = IsJson then Respond('ExternalTheme', IntToStr(FExternalThemeHeld))
    else Respond('ExternalTheme', '0');
    Respond('AllowScreens', IntToStr(Ord(AllowScreens)));
    Respond('AllowThemes', IntToStr(Ord(AllowThemes)));
  end;
end;

procedure TLCDSmartieDisplayForm.DirectTick(Sender: TObject);
var Packet: TDirectPacket; Reference: IInterface; NowTick: QWord; Reply, RegistryCommand: String;
begin
  if FDirectProcessing or bTerminating or not Assigned(config) or not Assigned(Data) then Exit;
  FDirectProcessing := True;
  try
  NowTick := GetTickCount64;
  if (config.DirectEnabled or config.JsonEnabled) and (NowTick >= FDirectLegacyAt) then
  begin
    FDirectLegacyAt := NowTick + 200;
    try
      if config.DirectEnabled then
      begin
        PollLegacyDirect;
        PollExternalControl(False);
      end;
    except on E: Exception do FDirectLastStatus := 'Registry external control: ' + E.Message; end;
    try
      if config.JsonEnabled then
      begin
        if PollExternalJson then PollExternalControl(True)
        else
        begin
          JsonSetFeedback('Screen', IntToStr(activeScreen));
          JsonSetFeedback('Theme', IntToStr(activetheme + 1));
          if FExternalThemeJson then JsonSetFeedback('ExternalTheme', IntToStr(FExternalThemeHeld))
          else JsonSetFeedback('ExternalTheme', '0');
        end;
        JsonSetFeedback('InputStatus', JsonInputStatus);
        FlushJsonFeedback;
      end;
    except on E: Exception do FDirectLastStatus := 'JSON external control: ' + E.Message; end;
  end;
  if FDirectTemporary and (FDirectExpires <> 0) and (NowTick >= FDirectExpires) then EndDirectTemporary(True);
  if Assigned(FDirectPipe) and FDirectPipe.TakeRequest(Packet, Reference) then
  begin
    Reply := HandleDirectRequest(Packet.Text);
    if Assigned(FDirectPipe) then FDirectPipe.Complete(Packet, Reply);
  end;
  finally
    FDirectProcessing := False;
    if FDirectDeferredSettings then
    begin FDirectDeferredSettings := False; ApplyDirectSettings; end;
    if Assigned(FDirectTimer) and Assigned(config) and not Assigned(FDirectPipe) and not Assigned(FDirectRegistry) and not config.DirectLegacy and not config.JsonEnabled and not FDirectTemporary then
      FDirectTimer.Enabled := False;
  end;
end;

procedure TLCDSmartieDisplayForm.BeginDisplayShutdown;
begin
  if bTerminating then Exit;
  bTerminating := True;
  StopDirectControl;
  timerRefresh.Enabled := False;
  ActionsTimer.Enabled := False;
  LeftManualScrollTimer.Enabled := False;
  RightManualScrollTimer.Enabled := False;
  NextScreenTimer.Enabled := False;
  ScrollFlashTimer.Enabled := False;
  TransitionTimer.Enabled := False;
  // Stop receiving before the local shutdown sequence.
  if Assigned(FMirror) and (config.MirrorRole = 2) then FMirror.Stop;
  // Render the last frame while data providers and display connections still exist.
  FiniLCD(True);
  FreeAndNil(FMirror);
end;

procedure TLCDSmartieDisplayForm.MarkConfigApplied;
begin
  BackupEligible := True;
end;

procedure TLCDSmartieDisplayForm.RestoreActiveConfig(const Source: String);
var ErrorText, Target: String;
begin
  if FRestoreRestartPath <> '' then Exit;
  Target := config.FileName;
  if SameText(ExpandFileName(Source), ExpandFileName(Target)) then
    raise EInOutError.Create('Select a backup rather than the active INI.');
  if not ValidConfigBackup(Source, ErrorText) then
    raise EInOutError.Create('Invalid backup: ' + ErrorText);
  // Keep the previous saved profile in the backup manager as well as a raw copy.
  if ValidConfigBackup(Target, ErrorText) then BackUpConfig(Target, True);
  RestoreConfigFile(Source, Target, '.before-restore-');
  FRestoreRestartPath := Target;
  if Assigned(SetupForm) then SetupForm.ModalResult := mrCancel
  else Close;
end;

procedure TLCDSmartieDisplayForm.FormClose(Sender: TObject; var Action: TCloseAction);
var RestartArgs: UnicodeString;
begin
  if FClosing then
  begin
    Action := caNone;
    Exit;
  end;

  FClosing := True;
  try
    // Setup can still be modal when Windows initiates shutdown. Keep its configuration
    // and data alive until ShowModal returns and Setup has captured its window bounds.
    if Assigned(SetupForm) then
    begin
      Action := caNone;
      SetupForm.ModalResult := mrCancel;
      BeginDisplayShutdown;
      Exit;
    end;

    BeginDisplayShutdown;
    if Assigned(IdTCPServer1) then
    begin
      try
        IdTCPServer1.Active := False;
      finally
        FreeAndNil(IdTCPServer1);
        CContext := nil;
      end;
    end;

    if Assigned(config) and Assigned(ActionLogForm) and not DisplayError and
       (FRestoreRestartPath = '') then
    begin
      CaptureWindowBounds(ActionLogForm, config.ActionLogLeft, config.ActionLogTop,
        config.ActionLogWidth, config.ActionLogHeight);
      CaptureWindowPosition(Self, config.MainFormPosLeft, config.MainFormPosTop);
      try
        config.save;
        if BackupEligible and config.AutoConfigBackup then
          BackUpConfig(config.filename);
      except
        on E: Exception do
          ShowMessage('Could not save or back up ' + config.filename + LineEnding + E.Message);
      end;
    end;

    while Assigned(Data) do
    begin
      if Data.CanExit() then
      begin
        Data.free;
        Data := nil;
      end;
    end;

    while Assigned(config) do
    begin
      config.free;
      config := nil;
    end;
    if FRestoreRestartPath <> '' then
    begin
      // The display, server and data providers have been shut down before restarting.
      RestartArgs := OriginalStartupArguments + ' -config "' + UTF8Decode(FRestoreRestartPath) + '"';
      FRestoreRestartPath := '';
      if PtrInt(ShellExecuteW(0, nil, PWideChar(UTF8Decode(Application.ExeName)),
        PWideChar(RestartArgs), nil, SW_SHOWNORMAL)) <= 32 then
        ShowMessage('Configuration restored. Please restart LCD Smartie using the same profile.');
    end;
  finally
    FClosing := False;
  end;
end;

procedure TLCDSmartieDisplayForm.FormShow(Sender: TObject);
begin
  if assigned(config) then
  begin
    if config.Snapping then
    begin
      SnapOptions.SnapFormTarget := true;
      SnapOptions.SnapToForms := true;
      SnapOptions.SnapToMonitor := true;
    end
    else
    begin
      SnapOptions.SnapFormTarget := false;
      SnapOptions.SnapToForms := false;
      SnapOptions.SnapToMonitor := false;
    end;

    // restore window position from config
    UpdateMainWindowLayout(True);
    UpdateSkinTitleBar;
    timerRefresh.Interval := 1; // make it short in case minimized has been selected.
    //TrayIcon1.ShowIcon:=true;
  end;
end;

procedure TLCDSmartieDisplayForm.ReloadSkinMenuItemClick(Sender: TObject);
begin
  LoadSkin;
end;

procedure TLCDSmartieDisplayForm.SavePositionClick(Sender: TObject);
begin
  CaptureWindowBounds(ActionLogForm, config.ActionLogLeft, config.ActionLogTop,
    config.ActionLogWidth, config.ActionLogHeight);
  CaptureWindowPosition(Self, config.MainFormPosLeft, config.MainFormPosTop);
  config.save;
end;

procedure TLCDSmartieDisplayForm.EnableActionLogDuringSetup;
begin
  // Setup is modal, but the action monitor is an intentionally interactive companion window.
  if Assigned(SetupForm) and Assigned(ActionLogForm) and ActionLogForm.HandleAllocated then
    Windows.EnableWindow(ActionLogForm.Handle, True);
end;

procedure TLCDSmartieDisplayForm.ShowActionLogMenuItemClick(Sender: TObject);
begin
  if ActionLogForm.Visible then
  begin
    CaptureWindowBounds(ActionLogForm, config.ActionLogLeft, config.ActionLogTop,
      config.ActionLogWidth, config.ActionLogHeight);
    ActionLogForm.Hide;
  end
  else
  begin
    RestoreWindowBounds(ActionLogForm, Self, config.ActionLogLeft, config.ActionLogTop,
      config.ActionLogWidth, config.ActionLogHeight);
    ActionLogForm.Show;
    EnableActionLogDuringSetup;
    ActionLogFollowChanged(nil);
  end;
end;


procedure TLCDSmartieDisplayForm.FormKeyPress(Sender: TObject; var Key: Char);
begin
  if upcase(key)='Z' then winampctrl1.Previous;
  if upcase(key)='X' then winampctrl1.Play;
  if upcase(key)='C' then winampctrl1.Pause;
  if upcase(key)='V' then winampctrl1.Stop;
  if upcase(key)='B' then winampctrl1.Next;
  if upcase(key)='N' then backlit();
  if upcase(key)='M' then freeze();
  if upcase(key)='K' then
  begin
    ReleaseExternalTheme(False);
    activetheme := activetheme-1;
    if activetheme=-1 then activetheme := 9;
    frozen := true;
    freeze();
  end;
  if upcase(key)='L' then
  begin
    ReleaseExternalTheme(False);
    activetheme := activetheme + 1;
    if activetheme = 10 then activetheme := 0;
    frozen := true;
    freeze();
  end;
  if upcase(key)=',' then
    begin
      NumberOfScreensToShift := -1;
      frozen := true;
      freeze();
    end;
  if upcase(key)='.' then
    begin
      NumberOfScreensToShift := 1;
      frozen := true;
      freeze();
    end;

  if (upcase(key)='?') or (upcase(key)='/') then
  begin
    Data.RefreshDataThreads;
  end;
end;

procedure TLCDSmartieDisplayForm.ResizeHeight;
var Row, LCDHeight: Integer;
begin
  LCDHeight := config.height * 16;
  for Row := 1 to MaxLines do
  begin
    LineLCDPanels[Row].Top := (Row - 1) * 16 * FMainScale;
    LineLCDPanels[Row].Height := 16 * FMainScale;
    xLinePanels[Row].Top := LineLCDPanels[Row].Top;
    xLinePanels[Row].Height := LineLCDPanels[Row].Height;
    LineRightScrollImages[Row].Top := LineLCDPanels[Row].Top;
    LineLeftScrollImages[Row].Top := LineLCDPanels[Row].Top;
    ScreenLCD[Row].Visible := Row <= config.height;
    LineRightScrollImages[Row].Visible := Row <= config.height;
    LineLeftScrollImages[Row].Visible := Row <= config.height;
  end;
  SetupImage.Top := (LCDHeight + 5) * FMainScale;
  BarLeftImage.Top := LCDHeight * FMainScale;
  BarMiddleImage.Top := BarLeftImage.Top;
  BarRightImage.Top := BarLeftImage.Top;
  LogoImage.Top := BarLeftImage.Top;
  ScreenNumberPanel.Top := (LCDHeight + 8) * FMainScale;
  HideImage.Top := SetupImage.Top;
  ClientHeight := (LCDHeight + 27) * FMainScale;
  NextScreenImage.Height := LCDHeight * FMainScale;
  PreviousImage.Height := NextScreenImage.Height;
  NextScreenImage.Stretch := True;
  PreviousImage.Stretch := True;
end;

procedure TLCDSmartieDisplayForm.ResizeWidth;
var Row, Columns, LogicalWidth, Scale: Integer;
begin
  Scale := FMainScale;
  Columns := Max(20, config.width);
  // Logical 1x coordinates; the right edge is the end of the last arrow.
  LogicalWidth := 64 + 8 * Columns;
  ClientWidth := LogicalWidth * Scale;
  PreviousImage.SetBounds(0, 0, 16 * Scale, PreviousImage.Height);
  NextScreenImage.SetBounds((LogicalWidth - 16) * Scale, 0, 16 * Scale, NextScreenImage.Height);
  BarLeftImage.SetBounds(0, BarLeftImage.Top, 93 * Scale, 27 * Scale);
  BarMiddleImage.SetBounds(88 * Scale, BarMiddleImage.Top, (LogicalWidth - 164) * Scale, 27 * Scale);
  BarRightImage.SetBounds((LogicalWidth - 118) * Scale, BarRightImage.Top, 90 * Scale, 27 * Scale);
  LogoImage.SetBounds((LogicalWidth - 28) * Scale, LogoImage.Top, 28 * Scale, 27 * Scale);
  SetupImage.SetBounds(10 * Scale, SetupImage.Top, 34 * Scale, 16 * Scale);
  HideImage.SetBounds((LogicalWidth - 61) * Scale, HideImage.Top, 34 * Scale, 16 * Scale);
  for Row := 1 to MaxLines do
  begin
    LineRightScrollImages[Row].SetBounds(16 * Scale, LineRightScrollImages[Row].Top, 16 * Scale, 16 * Scale);
    LineLeftScrollImages[Row].SetBounds((LogicalWidth - 32) * Scale, LineLeftScrollImages[Row].Top, 16 * Scale, 16 * Scale);
    LineLCDPanels[Row].DisplayScale := Scale;
    LineLCDPanels[Row].LineWidth := config.width;
    LineLCDPanels[Row].Width := 8 * Columns * Scale;
    LineLCDPanels[Row].Left := 32 * Scale;
    xLinePanels[Row].Left := 32 * Scale;
    xLinePanels[Row].Width := 8 * Columns * Scale;
    xLinePanels[Row].Font.Height := -14 * Scale;
  end;
  ScreenNumberPanel.Height := 17 * Scale;
  ScreenNumberPanel.Font.Height := -11 * Scale;
  if config.width >= 40 then
  begin
    ScreenNumberPanel.Left := ((LogicalWidth - 130) div 2) * Scale;
    ScreenNumberPanel.Width := 130 * Scale;
    ScreenNumberPanel.Caption := 'Theme: ' + IntToStr(activetheme + 1) + ' Screen: ' + IntToStr(activeScreen);
  end
  else
  begin
    ScreenNumberPanel.Left := ((87 * Columns) div 20) * Scale;
    ScreenNumberPanel.Width := 33 * Scale;
    ScreenNumberPanel.Caption := IntToStr(activetheme + 1) + ' | ' + IntToStr(activeScreen);
  end;
  UpdateExternalThemeCaption;
end;

procedure TLCDSmartieDisplayForm.UpdateMainWindowLayout(UseSavedPosition: Boolean);
var Target: TMonitor; WorkArea, Outer, Client: TRect; X, Y, BorderWidth, BorderHeight,
    LogicalWidth, LogicalHeight, NewScale: Integer; ScaleChanged, LayoutChanged: Boolean;
begin
  if not Assigned(config) or not Assigned(ScreenLCD[1]) then Exit;
  if (WindowState = wsMinimized) and not UseSavedPosition then Exit;
  X := Left;
  Y := Top;
  if UseSavedPosition then
  begin
    X := config.MainFormPosLeft;
    Y := config.MainFormPosTop;
    Target := Forms.Screen.MonitorFromPoint(Types.Point(X, Y), mdNull);
    if not Assigned(Target) then Target := Forms.Screen.PrimaryMonitor;
    WindowState := wsNormal;
  end
  else Target := Monitor;
  if not Assigned(Target) then Target := Forms.Screen.PrimaryMonitor;
  if not Assigned(Target) then Exit;
  WorkArea := Target.WorkareaRect;
  BorderWidth := 0;
  BorderHeight := 0;
  if Windows.GetWindowRect(Handle, Outer) and Windows.GetClientRect(Handle, Client) then
  begin
    BorderWidth := Max(0, Outer.Right - Outer.Left - Client.Right + Client.Left);
    BorderHeight := Max(0, Outer.Bottom - Outer.Top - Client.Bottom + Client.Top);
  end;
  LogicalWidth := 64 + 8 * Max(20, config.width);
  LogicalHeight := 16 * config.height + 27;
  NewScale := 1;
  if config.DoubleMainWindowSize and
    (LogicalWidth * 2 + BorderWidth <= WorkArea.Right - WorkArea.Left) and
    (LogicalHeight * 2 + BorderHeight <= WorkArea.Bottom - WorkArea.Top) then NewScale := 2;
  ScaleChanged := FMainScale <> NewScale;
  LayoutChanged := ScaleChanged or (iSavedWidth <> config.width) or
    (iSavedHeight <> config.height) or (bSavedEmulateLCD <> config.EmulateLCD);
  if LayoutChanged then
  begin
    FMainScale := NewScale;
    iSavedWidth := config.width;
    iSavedHeight := config.height;
    bSavedEmulateLCD := config.EmulateLCD;
    AssignOnscreenDisplay(config.EmulateLCD);
    DisableAlign;
    try
      ResizeWidth;
      ResizeHeight;
    finally
      EnableAlign;
    end;
    if ScaleChanged then LoadSkin;
  end;
  if LayoutChanged or UseSavedPosition then
  begin
    X := EnsureRange(X, WorkArea.Left, Max(WorkArea.Left, WorkArea.Right - ClientWidth - BorderWidth));
    Y := EnsureRange(Y, WorkArea.Top, Max(WorkArea.Top, WorkArea.Bottom - ClientHeight - BorderHeight));
    Left := X;
    Top := Y;
  end;
end;

procedure TLCDSmartieDisplayForm.PopupMenu1Popup(Sender: TObject);
begin
  if Visible then
    ShowWindow1.caption := 'Hide'
  else
    ShowWindow1.caption := 'Show';
end;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      T I M E R      E V E N T S                                       ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

procedure TLCDSmartieDisplayForm.TransitionTimerTimer(Sender: TObject);
begin
  TransitionTimer.Enabled := false;
end;

procedure TLCDSmartieDisplayForm.ScrollFlashTimerTimer(Sender: TObject);
begin
  ScrollFlashTimer.Interval := 0;
  ScrollFlashTimer.Interval := config.scrollPeriod;
  canscroll := true;
  Inc(flashdelay);
  if ((not doesflash) and (flashdelay >= 2)) or
    (doesflash and (flashdelay >= 1)) then
  begin
    flashdelay := 0;
    canflash := true;
  end;
end;

procedure TLCDSmartieDisplayForm.ReconcileActionOrder(const PreviousRules: TActionRuleArray);
var
  OldSignature, OldDiagnostic, NewSignature: array[1..MaxActions] of String;
  OldDid, Used: array[1..MaxActions] of Boolean;
  OldFired: array[1..MaxActions] of TDateTime;
  Match: array[1..MaxActions] of Integer;
  I, J: Integer;
begin
  for I := 1 to MaxActions do
  begin
    OldSignature[I] := FActionSignatures[I];
    OldDiagnostic[I] := FActionDiagnostics[I];
    OldDid[I] := didAction[I];
    OldFired[I] := FActionLastFired[I];
  end;
  FillChar(Used, SizeOf(Used), 0);
  FillChar(Match, SizeOf(Match), 0);
  // Prefer unchanged positions, then match moved rules one-to-one (including duplicates).
  for I := 1 to config.totalactions do
  begin
    NewSignature[I] := ActionSignature(config.actionsArray[I, 1], config.actionsArray[I, 2],
      config.actionsArray[I, 3], config.actionsArray[I, 4], config.actionsArray[I, 6]);
    if (NewSignature[I] = OldSignature[I]) and
      SameText(PreviousRules[I, 5], config.actionsArray[I, 5]) then
    begin
      Match[I] := I;
      Used[I] := True;
    end;
  end;
  for I := 1 to config.totalactions do
    if Match[I] = 0 then
      for J := 1 to MaxActions do
        if not Used[J] and (OldSignature[J] = NewSignature[I]) and
          SameText(PreviousRules[J, 5], config.actionsArray[I, 5]) then
        begin
          Match[I] := J;
          Used[J] := True;
          Break;
        end;
  // An intentional enable/disable edit still retains the previous condition state.
  for I := 1 to config.totalactions do
    if Match[I] = 0 then
      for J := 1 to MaxActions do
        if not Used[J] and (OldSignature[J] = NewSignature[I]) then
        begin
          Match[I] := J;
          Used[J] := True;
          Break;
        end;
  for I := 1 to MaxActions do
  begin
    J := Match[I];
    FActionSignatures[I] := NewSignature[I];
    if J > 0 then
    begin
      didAction[I] := OldDid[J];
      FActionDiagnostics[I] := OldDiagnostic[J];
      FActionLastFired[I] := OldFired[J];
    end
    else
    begin
      didAction[I] := False;
      FActionDiagnostics[I] := '';
      FActionLastFired[I] := 0;
    end;
  end;
end;

procedure TLCDSmartieDisplayForm.ActionsTimerTimer(Sender: TObject);
var
  Counter: Integer;
  Key: Char;
  Signature, Command, Description, Value, Diagnostic: String;
  RunActions: Boolean;
  Results: TActionEvaluations;
begin
  if FActionsEvaluating or bTerminating or FMirrorShowing or not Assigned(config) or not Assigned(Data) then Exit;
  FActionsEvaluating := True;
  try
    ActionsTimer.Interval := Max(150, config.ActionsTimer);
    if Assigned(Lcd) and Lcd.ReadKey(Key) then
    begin
      UpdateSetupForm(Key);
      Data.cLastKeyPressed := Key;
    end;
    RunActions := not Assigned(SetupForm) or SetupForm.RunActionsWhileOpen.Checked;
    if RunActions then
    begin
      for Counter := 1 to config.totalactions do
      begin
        Signature := ActionSignature(config.actionsArray[Counter, 1], config.actionsArray[Counter, 2],
          config.actionsArray[Counter, 3], config.actionsArray[Counter, 4], config.actionsArray[Counter, 6]);
        if FActionSignatures[Counter] <> Signature then
        begin
          FActionSignatures[Counter] := Signature;
          FActionDiagnostics[Counter] := '';
          FActionLastFired[Counter] := 0;
          didAction[Counter] := False;
        end;
        Results[Counter].Signature := Signature;
        Results[Counter].LastFired := FActionLastFired[Counter];
        if SameText(config.actionsArray[Counter, 5], 'False') then Continue;
        Data.EvaluateActionValue(config.actionsArray[Counter, 1], False, Value, Diagnostic);
        if Diagnostic <> '' then
        begin
          Results[Counter].Evaluated := True;
          Results[Counter].Value := Value;
          Results[Counter].Error := Diagnostic;
        end
        else CompareActionValues(Value, config.actionsArray[Counter, 3],
          config.actionsArray[Counter, 2], config.actionsArray[Counter, 6], Results[Counter]);
      end;
      Data.NewScreen(False);
      for Counter := 1 to config.totalactions do
      begin
        // Another action may just have disabled this rule.
        if SameText(config.actionsArray[Counter, 5], 'False') then
        begin
          Results[Counter].Error := '';
          Results[Counter].Matched := False;
        end;
        if Results[Counter].Error <> '' then
        begin
          if FActionDiagnostics[Counter] <> Results[Counter].Error then
            LogActionEvent(Counter, 'Evaluation error', config.actionsArray[Counter, 1] + ': ' + Results[Counter].Error, '', clRed);
          FActionDiagnostics[Counter] := Results[Counter].Error;
          // Failed value retrieval must not trigger or release an already active output.
          Continue;
        end;
        FActionDiagnostics[Counter] := '';
        if Results[Counter].Matched <> didAction[Counter] then
        begin
          Command := config.actionsArray[Counter, 4];
          if SameText(config.actionsArray[Counter, 5], 'False') then Description := 'Rule disabled'
          else Description := Format('%s: actual "%s" %s target "%s" (%s)',
            [config.actionsArray[Counter, 1], Results[Counter].Value,
             ActionOperator(config.actionsArray[Counter, 2]), config.actionsArray[Counter, 3],
             Results[Counter].ModeUsed]);
          try
            if Results[Counter].Matched then
            begin
              ProcessAction(True, Command, Counter);
              FActionLastFired[Counter] := Now;
              Results[Counter].LastFired := FActionLastFired[Counter];
              LogActionEvent(Counter, 'Triggered', Description, Command, clGreen);
            end
            else if ActionHasRelease(Command) then
            begin
              ProcessAction(False, Command, Counter);
              LogActionEvent(Counter, 'Released', Description, Command, clNavy);
            end
            else LogActionEvent(Counter, 'Reset', Description + ' - ready to trigger again', '', clGrayText);
          except
            on E: Exception do
              LogActionEvent(Counter, 'Command error', E.Message, Command, clRed);
          end;
          didAction[Counter] := Results[Counter].Matched;
        end;
        // A hardware button is a pulse, so consecutive presses can trigger the same rule.
        if Pos('MObutton', config.actionsArray[Counter, 1]) <> 0 then didAction[Counter] := False;
      end;
      for Counter := config.totalactions + 1 to MaxActions do
      begin
        didAction[Counter] := False;
        FActionSignatures[Counter] := '';
        FActionDiagnostics[Counter] := '';
        FActionLastFired[Counter] := 0;
      end;
    end;
    if Assigned(SetupForm) then SetupForm.RefreshActionMonitor(Results, RunActions);
    Data.cLastKeyPressed := #0;
  finally
    FActionsEvaluating := False;
  end;
end;

// For scrolling right when a line scroll button is pressed.
procedure TLCDSmartieDisplayForm.LeftManualScrollTimerTimer(Sender: TObject);
begin
  scrollLine(line2scroll, 1);
end;

// For scrolling left when a line scroll button is pressed.
procedure TLCDSmartieDisplayForm.RightManualScrollTimerTimer(Sender: TObject);
begin
  scrollLine(line2scroll, -1);
end;

procedure TLCDSmartieDisplayForm.NextScreenTimerTimer(Sender: TObject);
//NEXT SCREEN!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
var
  ScreenCount, TotalScreenCount: Integer;
  ascreen: TScreen;
  tmpscreen: Integer;
  FindAnotherScreen : boolean;

begin
  if FMirrorShowing or (FDirectTemporary and FDirectHold) then Exit;
  tmpScreen := activeScreen;
  TotalScreenCount := 0;
  ScreenCount := 0;
  FindAnotherScreen := true;
  while FindAnotherScreen do begin
    inc(TotalScreenCount);
    inc(ScreenCount);
    if (config.randomScreens) and (TotalScreenCount < 500) then
    begin
      tmpScreen := round(random(MaxScreens) + 1);
      if tmpScreen > MaxScreens then tmpScreen := MaxScreens;
      if tmpScreen < 1 then tmpScreen := 1;
    end
    else
    begin
      tmpScreen := tmpScreen + NumberOfScreensToShift;
      if tmpScreen > MaxScreens then tmpScreen := 1;
      if tmpScreen < 1 then tmpScreen := MaxScreens;
    end;

    if ScreenCount > (MaxScreens+2) then
    begin
      if FExternalThemeHeld > 0 then Exit;
      activetheme := activetheme + 1;
      ScreenCount := 0;
    end;
    if (((TotalScreenCount > (MaxScreens+2)*(MaxThemes+1)) and (not config.randomScreens)) or ((TotalScreenCount> 1000) and
      (config.randomScreens))) then
    begin

      // It seems that we are in a endless loop because no screen is able to be
      // displayed.  Force screen 1 to be displayed.
      TotalScreenCount := 0;

      if (config.DirectEnabled and config.ExternalScreens) or (config.JsonEnabled and config.JsonScreens) then Exit;
      config.screen[1].settings.enabled := True;

      tmpScreen := 1;
      activetheme := 0;
    end;

    ascreen := config.screen[tmpScreen];
    FindAnotherScreen := false;
    if (ascreen.settings.theme <> activetheme) then FindAnotherScreen := true;
    if (not ascreen.settings.enabled) then FindAnotherScreen := true;
  end;

  NumberOfScreensToShift := 1;

  if (activeScreen <> tmpScreen) then
  begin
    ChangeScreen(tmpScreen); // changes activeScreen
    TransitionTimer.Enabled := True;
  end;
end;

procedure TLCDSmartieDisplayForm.TimerRefreshTimer(Sender: TObject);
var
  counter, h, loop: Integer;
  line: String;
  scrolldone, RemoteFrame, RowChanged, FrameWritten: Boolean;
  PreviousGlyphs: TGlyphBank;
  Sources: TGlyphSources;
  PreviousChanges: TGlyphChanges;
begin
  timerRefresh.Interval := 0;
  timerRefresh.Interval := config.refreshRate;
  if not Assigned(Lcd) or FReinitializingLCD or bTerminating then Exit;
  UpdateMainWindowLayout;
  if not TransitionTimer.Enabled then CurrentScreen := activeScreen;
  Lcd.BeginFrame;
  FrameWritten := False;
  if (FDisplayReplayCount > 0) and (GetTickCount64 >= FDisplayReplayAt) and
    not TransitionTimer.Enabled then
  begin
    ForceDisplayFrame;
    Dec(FDisplayReplayCount);
    if FDisplayReplayCount > 0 then FDisplayReplayAt := GetTickCount64 + (4 - FDisplayReplayCount) * 250;
  end;
  if Assigned(FMirror) then
  begin
    FMirror.Poll;
    if config.MirrorRole = 2 then
    begin
      if RenderMirror then Exit;
    end
    else ReleaseMirrorDisplay;
  end;

  if ((gotnewlines = false) OR (TransitionTimer.enabled = false))then
  begin
    PreviousGlyphs := customChars;
    PreviousChanges := customCharsChanged;
    config.ResolveScreenGlyphs(activeScreen, customChars, Sources);

    if iSavedColorMode <> config.colorOption then
    begin
      iSavedColorMode := config.colorOption;
      SetOnscreenBacklight();
    end;

    if (canflash) then
    begin
      canflash := false;
      doesflash := not doesflash;
      if (flash > 0) then
      begin
        flash := flash -1;
        backlit()
      end;
    end;

    Data.ScreenStart();
    Data.BeginStyledBarFrame(Sources);
    try
      for counter := 1 to config.height do
        if FDirectOverlay then parsedLine[counter] := Copy(FDirectLines[counter], 1, config.width)
        else parsedLine[counter] := Data.change(config.screen[activeScreen].line[counter].text, counter, true);
      if not FDirectOverlay then Data.FinishStyledBarFrame(parsedLine, config.height, customChars);
      for counter := 1 to config.height do
      begin
        if not FDirectOverlay and config.screen[activeScreen].line[counter].center then
          parsedLine[counter] := CenterText(parsedLine[counter], config.width);
        newline[counter] := parsedLine[counter];
      end;
    finally
      Data.EndStyledBarFrame;
    end;

    // Inline commands have now been applied. Send only final changes.
    for loop := 1 to 8 do
      customCharsChanged[loop] := PreviousChanges[loop] or
        not CompareMem(@PreviousGlyphs[loop], @customChars[loop], SizeOf(customChars[loop]));
    if (not TransitionTimer.enabled) then FrameWritten := SendCustomChars();
    Data.ScreenEnd();

    for h := 1 to config.height - 1 do
    begin
      if not FDirectOverlay and config.screen[activeScreen].line[h].contNextLine then
      begin
        newline[h + 1] := copy(newline[h], 1 + config.width, length(newline[h]));
        parsedLine[h + 1] := copy(parsedLine[h], 1 + config.width, length(parsedLine[h]));
      end;
    end;
    gotnewlines := true;
  end;

  if TransitionTimer.Enabled = false then
  begin
    if (ResetContrast) then
    begin
      // A contrast fade "transition" has just happened so reset the contrast
      // just in case we failed to get the expected number of cycles (due to
      // high cpu loads etc).
      ResetContrast := False;
      Lcd.setContrast(config.DLL_contrast);
    end;

    if (canscroll) then
    begin
      canscroll := false;
      doesGPOflash := not doesGPOflash;
      if (GPOflash > 0) then
      begin
        GPOflash := GPOflash -1;
        DoGPO(whatGPO, 2)
      end;
    end;
    scrolldone := false;
    // calculate scroll positions
    for counter := 1 to config.height do
    begin
      if FDirectOverlay then ScreenLCD[counter].Caption := EscapeAmp(Copy(parsedLine[counter], 1, config.width))
      else if (not config.screen[activeScreen].line[counter].noscroll) then
      begin
        if MilliSecondsBetween(now, scrollT) >= config.scrollPeriod then
        begin
          ScreenLCD[counter].Caption := EscapeAmp(scroll(parsedLine[counter], counter, 1));
          scrolldone := true;
        end
        else
          ScreenLCD[counter].Caption := EscapeAmp(scroll(parsedLine[counter], counter, 0))
      end
      else
        if (scrollPos[counter]>1) then // maintain manual scroll postion
        begin
            ScreenLCD[counter].Caption := EscapeAmp(scroll(parsedLine[counter], counter, 0))
        end
        else
        begin
            ScreenLCD[counter].Caption := EscapeAmp(copy(parsedLine[counter], 1, config.width));
        end;
    end;

    if scrolldone then
      scrollT := now;
  end
  else
  begin          // TransitionTimer.Enabled = true
    DoTransitions();
    for h := 1 to config.height do LastLineLCD[h] := ''; // force display update while doing transition
  end;

  RemoteFrame := InterlockedExchange(FRemoteNeedsFrame, 0) <> 0;
  for h := 1 to config.height do
  begin
    tmpline[h] := ScreenLCD[h].Caption;
    tmpline[h] := Copy(UnescapeAmp(tmpline[h]) + StringOfChar(' ', config.width), 1, config.width);
    RowChanged := tmpline[h] <> LastLineLCD[h];
    if RowChanged then
    begin
      LastLineLCD[h] := tmpline[h];
      WriteLCDRow(h, tmpline[h]);
      FrameWritten := True;
    end;
    if RowChanged or RemoteFrame then SendRemoteRow(h, tmpline[h]);
  end;
  if FrameWritten then FinishDisplayFrame;
  // Clear removed rows on a connected receiver after reducing display height.
  for h := config.height + 1 to FRemoteLastHeight do SendRemoteRow(h, '');
  FRemoteLastHeight := config.height;
  if Assigned(FMirror) and (config.MirrorRole = 1) then
    FMirror.Publish(tmpline, FDisplayedGlyphs, config.width, config.height, activetheme + 1, CurrentScreen, Backlight);
end;

procedure TLCDSmartieDisplayForm.ApplyMirrorSettings;
begin
  if not Assigned(config) or bTerminating then Exit;
  if not Assigned(FMirror) then FMirror := TRemoteDisplay.Create;
  if config.MirrorRole <> 2 then ReleaseMirrorDisplay;
  FMirror.Configure(config.MirrorRole, config.MirrorPort, config.MirrorName,
    config.MirrorPairCode, config.FileName, config.MirrorLocalOnly);
end;

procedure TLCDSmartieDisplayForm.RenewMirrorCode;
begin
  if Assigned(config) and (config.MirrorRole = 1) and Assigned(FMirror) then
    FMirror.RenewCode;
end;

function TLCDSmartieDisplayForm.MirrorStatus: TJSONObject;
var Frame: TRemoteFrame;
begin
  if Assigned(FMirror) then
  begin
    Result := FMirror.Status;
    if (config.MirrorRole = 2) and FMirror.Receive(Frame) then
    begin
      Result.Add('Width', Frame.Width);
      Result.Add('Height', Frame.Height);
    end;
  end
  else
  begin
    Result := TJSONObject.Create;
    Result.Add('State', 'Disabled');
  end;
end;

procedure TLCDSmartieDisplayForm.ReleaseMirrorDisplay;
begin
  if not FMirrorShowing then Exit;
  FMirrorShowing := False;
  if Assigned(Lcd) then backlit(Ord(FMirrorSavedBacklight));
  UpdateExternalThemeCaption;
  ForceDisplayFrame;
end;

function TLCDSmartieDisplayForm.RenderMirror: Boolean;
var Frame: TRemoteFrame; Connected, Changed: Boolean;
    Row, Col, Slot: Integer; Text: String; S: TJSONObject;
begin
  Connected := FMirror.Receive(Frame);
  if not Connected and config.MirrorFallback then
  begin
    ReleaseMirrorDisplay;
    Exit(False);
  end;
  if not FMirrorShowing then
  begin
    FMirrorSavedBacklight := Backlight;
    FMirrorShowing := True;
    TransitionTimer.Enabled := False;
    ForceDisplayFrame;
  end;
  Lcd.BeginFrame;
  Changed := False;
  if Connected then
  begin
    customChars := Frame.Glyphs;
    for Slot := 1 to 8 do
      customCharsChanged[Slot] := customCharsChanged[Slot] or
        not CompareMem(@FDisplayedGlyphs[Slot], @Frame.Glyphs[Slot], SizeOf(TCustomArray));
    Changed := SendCustomChars;
    if Backlight <> (Frame.Backlight <> 0) then
    begin
      backlit(Frame.Backlight);
      Changed := True;
    end;
    ScreenNumberPanel.Caption := Format('R %d | %d', [Frame.Theme, Frame.Screen]);
  end
  else ScreenNumberPanel.Caption := 'Remote';
  for Row := 1 to config.height do
  begin
    Text := StringOfChar(' ', config.width);
    if Connected and (Row <= Frame.Height) then
    begin
      for Col := 1 to Min(config.width, Frame.Width) do Text[Col] := Chr(Frame.Rows[Row, Col]);
    end
    else if not Connected and (Row = 1) then
    begin
      S := FMirror.Status;
      try
        Text := Copy('Remote: ' + S.Get('State', 'Waiting') + Text, 1, config.width);
      finally S.Free; end;
    end;
    ScreenLCD[Row].Caption := EscapeAmp(Text);
    tmpline[Row] := Text;
    if LastLineLCD[Row] <> Text then
    begin
      WriteLCDRow(Row, Text);
      LastLineLCD[Row] := Text;
      Changed := True;
    end;
  end;
  if Changed then FinishDisplayFrame;
  Result := True;
end;

procedure TLCDSmartieDisplayForm.UpdateTimersState(InSetupState : boolean);
begin
  if not InSetupState then
  begin    // We're not in setup
    // don't change timer states if we're waiting for a HD44780 to start.
    if not frozen and not (FDirectTemporary and FDirectHold) then
    begin
      NextScreenTimer.enabled := true; // next screen
    end;
  end
  else
  begin    // We're in Setup
    LeftManualScrollTimer.enabled := false;     // left manual scroll
    RightManualScrollTimer.enabled := false;     // right manual scroll
    NextScreenTimer.enabled := false;     // next screen
    TransitionTimer.enabled := false; // "transitions"
  end;


  ActionsTimer.enabled := true;  // actions
  ScrollFlashTimer.enabled := true; // scroll/flash
  timerRefresh.enabled := true;  // update lcd and data
end;


///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////       B U T T O N  /  M E N U       H A N D L E R S                   ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

procedure TLCDSmartieDisplayForm.Close1Click(Sender: TObject);
begin
  Close;
end;

// ShowMenu/Minimize has been selected from the tray/popup menu
procedure TLCDSmartieDisplayForm.ShowWindow1Click(Sender: TObject);
begin
  if LCDSmartieDisplayForm.Visible then
  begin // hide
    CaptureWindowPosition(Self, config.MainFormPosLeft, config.MainFormPosTop);
    if not DisplayError then
      config.save;
    LCDSmartieDisplayForm.Visible:=false;
    WindowState := wsNormal;
  end
  else
  begin // show
    UpdateMainWindowLayout(True);
    LCDSmartieDisplayForm.Visible := True;
  end;
end;

// The LCD Smartie logo has been clicked - raise popup menu
procedure TLCDSmartieDisplayForm.LogoImageClick(Sender: TObject);
begin
  popupmenu1.Popup(LCDSmartieDisplayForm.left + LogoImage.left + round(LogoImage.width/2), LCDSmartieDisplayForm.top
    + LogoImage.top + round(LogoImage.height));
end;

procedure TLCDSmartieDisplayForm.SetupButtonClick(Sender: TObject);
begin
  UpdateTimersState(true); // turns off required timers as setup form is visible.
  if not Visible then
    LCDSmartieDisplayForm.Visible:=true;
  LCDSmartieDisplayForm.NextScreenTimer.interval := 0; //freeze screen change timer
  SetupForm := TSetupForm.Create(self);
  try
    SetupForm.ShowModal;
  finally
    FreeAndNil(SetupForm);
  end;

  if bTerminating or (FRestoreRestartPath <> '') then
  begin
    Close;
    Exit;
  end;

  if config.Snapping then
  begin
    SnapOptions.SnapFormTarget := true;
    SnapOptions.SnapToForms := true;
    SnapOptions.SnapToMonitor := true;
  end
  else
  begin
    SnapOptions.SnapFormTarget := false;
    SnapOptions.SnapToForms := false;
    SnapOptions.SnapToMonitor := false;
  end;

  if (config.alwaysOnTop) then
    FormStyle := fsSystemStayOnTop
  else
    FormStyle := fsNormal;

  UpdateTimersState(false);
    if (not config.screen[activeScreen].settings.bSticky) then
      LCDSmartieDisplayForm.NextScreenTimer.interval := config.screen[activeScreen].settings.showTime*1000;
  UpdateDisplayCaption;
end;

procedure TLCDSmartieDisplayForm.HideButtonClick(Sender: TObject);
begin
  ShowWindow1Click(Sender);
end;

procedure TLCDSmartieDisplayForm.PreviousImageClick(Sender: TObject);
begin
  if FDirectTemporary then EndDirectTemporary(False);
  FDirectPermanentHold := False;
  NumberOfScreensToShift := -1;
  frozen := true;
  freeze();
end;

procedure TLCDSmartieDisplayForm.NextScreenImageClick(Sender: TObject);
begin
  if FDirectTemporary then EndDirectTemporary(False);
  FDirectPermanentHold := False;
  NumberOfScreensToShift := 1;
  frozen := true;
  freeze();
end;

procedure TLCDSmartieDisplayForm.BacklightOn1Click(Sender: TObject);
begin
  backlit();
end;

procedure TLCDSmartieDisplayForm.Credits1Click(Sender: TObject);
begin
  DoCreditsForm(Self);
end;

procedure TLCDSmartieDisplayForm.LogoImageDblClick(Sender: TObject);
begin
  DoCreditsForm(Self);
end;

procedure TLCDSmartieDisplayForm.NextTheme1Click(Sender: TObject);
begin
  ReleaseExternalTheme(False);
  if FDirectTemporary then EndDirectTemporary(False);
  FDirectPermanentHold := False;
  activetheme := activetheme + 1;
  if activetheme = MaxThemes then activetheme := 0;
  frozen := true;
  freeze();
end;

procedure TLCDSmartieDisplayForm.LastTheme1Click(Sender: TObject);
begin
  ReleaseExternalTheme(False);
  if FDirectTemporary then EndDirectTemporary(False);
  FDirectPermanentHold := False;
  activetheme := activetheme-1;
  if activetheme=-1 then activetheme := MaxThemes-1;
  frozen := true;
  freeze();
end;

procedure TLCDSmartieDisplayForm.Freeze1Click(Sender: TObject);
begin
  if FDirectTemporary then EndDirectTemporary(False);
  FDirectPermanentHold := False;
  freeze();
end;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////    M O U S E    D O W N / U P    E V E N T    H A N D L E R S         ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

procedure TLCDSmartieDisplayForm.LineRightScrollImageMouseDown(Sender: TObject; Button: TMouseButton; Shift:
  TShiftState; X, Y: Integer);
var
  Image: TImage;
  thisLine: integer;
begin
  Image := Sender As TImage;
  thisLine := strtoInt(copy(Image.Name, 8));
  LoadScrollArrow(LineRightScrollImages[thisLine], 'small_arrow_left_down', thisLine, True);
  line2scroll := thisLine;
  RightManualScrollTimer.enabled := true;
  timerRefresh.enabled := false;
end;

procedure TLCDSmartieDisplayForm.LineRightScrollImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
  TShiftState; X, Y: Integer);
var
  Image: TImage;
  thisLine: integer;
begin
  Image := Sender As TImage;
  thisLine := strtoInt(copy(Image.Name, 8));
  LoadScrollArrow(LineRightScrollImages[thisLine], 'small_arrow_left_up', thisLine, True);
  RightManualScrollTimer.enabled := false;
  timerRefresh.enabled := true;
end;

procedure TLCDSmartieDisplayForm.LineLeftScrollImageMouseDown(Sender: TObject; Button: TMouseButton; Shift:
  TShiftState; X, Y: Integer);
var
  Image: TImage;
  thisLine: integer;
begin
  Image := Sender As TImage;
  thisLine := strtoInt(copy(Image.Name, 8));
  LoadScrollArrow(LineLeftScrollImages[thisLine], 'small_arrow_right_down', thisLine, True);
  line2scroll := thisLine;
  LeftManualScrollTimer.enabled := true;
  timerRefresh.enabled := false;
end;

procedure TLCDSmartieDisplayForm.LineLeftScrollImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
  TShiftState; X, Y: Integer);
var
  Image: TImage;
  thisLine: integer;
begin
  Image := Sender As TImage;
  thisLine := strtoInt(copy(Image.Name, 8));
  LoadScrollArrow(LineLeftScrollImages[thisLine], 'small_arrow_right_up', thisLine, True);
  LeftManualScrollTimer.enabled := false;
  timerRefresh.enabled := true;
end;

procedure TLCDSmartieDisplayForm.PreviousImageMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  LoadSkinAsset(PreviousImage, 'big_arrow_left_down');
end;

procedure TLCDSmartieDisplayForm.PreviousImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
  TShiftState; X, Y: Integer);
begin
  LoadSkinAsset(PreviousImage, 'big_arrow_left_up');
end;

procedure TLCDSmartieDisplayForm.SetupImageMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  LoadSkinAsset(SetupImage, 'setup_down');
end;

procedure TLCDSmartieDisplayForm.SetupImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
  TShiftState; X, Y: Integer);
begin
  LoadSkinAsset(SetupImage, 'setup_up');
end;

procedure TLCDSmartieDisplayForm.HideImageMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  LoadSkinAsset(HideImage, 'hide_down');
end;

procedure TLCDSmartieDisplayForm.HideImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
  TShiftState; X, Y: Integer);
begin
  LoadSkinAsset(HideImage, 'hide_up');
end;

procedure TLCDSmartieDisplayForm.NextScreenImageMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  LoadSkinAsset(NextScreenImage, 'big_arrow_right_down');
end;

procedure TLCDSmartieDisplayForm.NextScreenImageMouseUp(Sender: TObject; Button: TMouseButton; Shift:
  TShiftState; X, Y: Integer);
begin
  LoadSkinAsset(NextScreenImage, 'big_arrow_right_up');
end;


///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      L C D    I N I T I A L I Z A T I O N     P R O C E D U R E S     ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

procedure TLCDSmartieDisplayForm.UpdateDisplayCaption;
begin
  if not DisplayError then
  begin
    if Config.MainFormCaption = '' then
      Caption := 'LCD Smartie ' + GetFmtFileVersion()
    else
      Caption := Config.MainFormCaption;
    if config.AppendConfigName then
      Caption := Caption + ' ' + ExtractFileNameWithoutExt(ExtractFileName(config.filename));
  end;
  TrayIcon1.Hint := Caption;
end;

procedure TLCDSmartieDisplayForm.InitLCD();
var
  i: Integer;
begin
  // Sync the display to our current view of the custom chars.
  for i:= 1 to 8 do
    customCharsChanged[i] := true;

  // start connectivity
  try
    if not (config.DisplayDLLName = '') then
    begin
      if config.OneBySixteenFixup then
        Lcd := TLCD_DLL.CreateDLL(trunc(config.width / 2), config.height * 2,config.DisplayDLLName,config.DisplayDLLParameters)
      else
        Lcd := TLCD_DLL.CreateDLL(config.width,config.height,config.DisplayDLLName,config.DisplayDLLParameters);

    end
    else
      Lcd := TLCD.Create();
    DisplayError := false;
  except
    on E: Exception do
    begin
      // can we move this elsewhere to save an annoying popup?
      //showmessage('Failed to open device: ' + E.Message);
      LCDSmartieDisplayForm.Caption := E.Message; // yes, put it on the title bar
      DisplayError := true;
      Lcd := TLCD.Create();
    end;
  end;

  UpdateDisplayCaption;
  Lcd.setContrast(config.DLL_contrast);
  Lcd.setBrightness(config.DLL_brightness);

  DoFullDisplayDraw();
  FDisplayReplayCount := 0;
  FLastDisplayFrameError := '';
  if not DisplayError and (Lcd is TLCD_DLL) then ScheduleDisplayReplay(3, 250);
  UpdateTimersState(assigned(SetupForm));
end;

procedure TLCDSmartieDisplayForm.WriteLCDRow(Row: Integer; const Text: String);
var
  HalfWidth: Integer;
begin
  if not Assigned(Lcd) then Exit;
  Lcd.SetPosition(1, Row);
  if config.OneBySixteenFixup then
  begin
    HalfWidth := config.Width div 2;
    Lcd.Write(Copy(Text, 1, HalfWidth));
    Lcd.SetPosition(1, Row + 1);
    Lcd.Write(Copy(Text, HalfWidth + 1, HalfWidth));
  end
  else
    Lcd.Write(Text);
end;

procedure TLCDSmartieDisplayForm.SendRemoteRow(Row: Integer; const Text: String);
var
  ContextList: TList;
  Context: TIdContext;
begin
  if not Assigned(IdTCPServer1) then Exit;
  ContextList := IdTCPServer1.Contexts.LockList;
  try
    Context := CContext;
    if Assigned(Context) and (ContextList.IndexOf(Context) >= 0) then
    try
      Context.Connection.IOHandler.Write(Chr(Row) + Chr(Length(Text)) + Text);
    except
      on E: Exception do
        OutputDebugString(PChar('Remote display write: ' + E.Message));
    end;
  finally
    IdTCPServer1.Contexts.UnlockList;
  end;
end;

procedure TLCDSmartieDisplayForm.FlushRemoteDisplay;
var
  ContextList: TList;
  Context: TIdContext;
begin
  if not Assigned(IdTCPServer1) then Exit;
  ContextList := IdTCPServer1.Contexts.LockList;
  try
    Context := CContext;
    if Assigned(Context) and (ContextList.IndexOf(Context) >= 0) then
    try
      if Context.Connection.IOHandler.WriteBufferingActive then
        Context.Connection.IOHandler.WriteBufferFlush;
    except
      on E: Exception do
        OutputDebugString(PChar('Remote display flush: ' + E.Message));
    end;
  finally
    IdTCPServer1.Contexts.UnlockList;
  end;
end;

procedure TLCDSmartieDisplayForm.FiniLCD(WriteShutdownMessage: Boolean);
const
  ShutdownSettleTime = 250;
var
  Row, Slot: Integer;
  Text: TScreenText;
  Sources: TGlyphSources;
  BaseGlyphs, PreviousGlyphs: TGlyphBank;
  BlankRow: String;

  procedure SendShutdownRow(ARow: Integer; const AText: String);
  begin
    try
      WriteLCDRow(ARow, AText);
    except
      on E: Exception do
        OutputDebugString(PChar('LCD shutdown row: ' + E.Message));
    end;
    SendRemoteRow(ARow, AText);
    Sleep(20);
  end;

begin
  FDisplayReplayCount := 0;
  timerRefresh.Enabled := False;
  ActionsTimer.Enabled := False;
  NextScreenTimer.Enabled := False;
  TransitionTimer.Enabled := False;
  LeftManualScrollTimer.Enabled := False;
  RightManualScrollTimer.Enabled := False;
  ScrollFlashTimer.Enabled := False;
  try
    if not WriteShutdownMessage and Assigned(Lcd) then Lcd.Flush;
    if WriteShutdownMessage and Assigned(config) and
      (Assigned(Lcd) or Assigned(IdTCPServer1)) then
    begin
      // Evaluate all commands before sending chars and text to the display.
      doesflash := False;
      PreviousGlyphs := customChars;
      Sources := Default(TGlyphSources);
      if (activeScreen >= 1) and (activeScreen <= MaxScreens) then
        config.ResolveScreenGlyphs(activeScreen, BaseGlyphs, Sources);
      if Assigned(Data) then Data.BeginStyledBarFrame(Sources);
      try
        for Row := 1 to config.Height do
        begin
          Text[Row] := config.ShutdownMessage[Row];
          if Assigned(Data) then Text[Row] := Data.change(Text[Row], Row);
        end;
        if Assigned(Data) then Data.FinishStyledBarFrame(Text, config.Height, customChars);
      finally
        if Assigned(Data) then Data.EndStyledBarFrame;
      end;
      for Slot := 1 to 8 do
        customCharsChanged[Slot] := customCharsChanged[Slot] or
          not CompareMem(@PreviousGlyphs[Slot], @customChars[Slot], SizeOf(TCustomArray));
      for Row := 1 to config.Height do
        Text[Row] := Copy(Text[Row] + StringOfChar(' ', config.Width), 1, config.Width);

      if config.ShutdownClearDisplay then
      begin
        // Every driver supports the existing row-writing protocol.
        BlankRow := StringOfChar(' ', config.Width);
        for Row := 1 to config.Height do
          SendShutdownRow(Row, BlankRow);
        if Assigned(Lcd) then Lcd.Flush;
        FlushRemoteDisplay;
        Sleep(ShutdownSettleTime);
      end;

      if Assigned(Lcd) then
      try
        SendCustomChars;
      except
        on E: Exception do
          OutputDebugString(PChar('LCD shutdown chars: ' + E.Message));
      end;
      for Row := 1 to config.Height do
        SendShutdownRow(Row, Text[Row]);

      if Assigned(Lcd) then
        Lcd.Flush;
      FlushRemoteDisplay;
      if Assigned(FMirror) and (config.MirrorRole = 1) then
        FMirror.Publish(Text, customChars, config.width, config.height, activetheme + 1, activeScreen, Backlight);
      // Older drivers have no drain export. Allow queued serial, USB and TCP writes to settle.
      Sleep(ShutdownSettleTime);

      if config.ShutdownBacklightOff and Assigned(Lcd) then
      begin
        Lcd.SetBacklight(False);
        Lcd.Flush;
        Sleep(20);
      end;
    end;
  except
    on E: Exception do
      OutputDebugString(PChar('LCD shutdown: ' + E.Message));
  end;
  try
    FreeAndNil(Lcd);
  except
    on E: Exception do
      OutputDebugString(PChar('LCD driver close: ' + E.Message));
  end;
end;

procedure TLCDSmartieDisplayForm.ReInitLCD();
begin
  if FReinitializingLCD or bTerminating then Exit;
  FReinitializingLCD := True;
  try
    FiniLCD(False);
    InitLCD();
  finally
    FReinitializingLCD := False;
  end;
end;


///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      L C D    D I S P L A Y     G L O B A L   P R O C E D U R E S     ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

procedure TLCDSmartieDisplayForm.customchar(fline: String);
var
  Slot, Row: Integer;
  Glyph: UConfig.TCustomArray;
begin
  if not TryParseCustomGlyphRows(fline, Slot, Glyph) then Exit;
  for Row := Low(Glyph) to High(Glyph) do
    if Glyph[Row] <> customChars[Slot, Row] then
    begin
      customChars[Slot] := Glyph;
      customCharsChanged[Slot] := True;
      Exit;
    end;
end;

function TLCDSmartieDisplayForm.SendCustomChars: Boolean;
var
  i, Row: Integer;
begin
  Result := False;
  for i:= 1 to 8 do
  begin
    if (customCharsChanged[i]) then
    begin
      Lcd.customChar(i, customChars[i]);
      Result := True;
      customCharsChanged[i] := false;
      FDisplayedGlyphs[i] := customChars[i];
    end;
  end;
  if Result then
    for Row := 1 to MaxLines do LineLCDPanels[Row].SetGlyphs(FDisplayedGlyphs);
end;


procedure TLCDSmartieDisplayForm.DoGPO(const ftemp1, ftemp2: Integer);
begin
  if ftemp1 < 9 then
  begin
    if ftemp2 = 0 then
    begin
      Lcd.setGPO(ftemp1, false);
      GPO[ftemp1] := false;
    end;
    if ftemp2 = 1 then
    begin
      Lcd.setGPO(ftemp1, true);
      GPO[ftemp1] := true;
    end;
    if ftemp2 = 2 then
    begin
      if (GPO[ftemp1]) then
      begin
        Lcd.setGPO(ftemp1, false);
        GPO[ftemp1] := false;
      end
      else
      begin
        Lcd.setGPO(ftemp1, true);
        GPO[ftemp1] := true;
      end;
    end;
  end;
end;

type
  PActionText = ^String;

procedure ProcessTimer(AWnd: HWND; AMsg: UINT; AIDEvent: UINT_PTR; ATicks: DWORD); stdcall;
var
  Text: PActionText;
begin
  if not bTerminating and Assigned(SetupForm) and not SetupForm.RunActionsWhileOpen.Checked then
  begin
    SetTimer(AWnd, AIDEvent, 250, @ProcessTimer);
    Exit;
  end;
  KillTimer(AWnd, AIDEvent);
  Text := PActionText(AIDEvent);
  try
    if not bTerminating then
    try
      LCDSmartieDisplayForm.ProcessAction(True, Text^, 0);
    except
      on E: Exception do LCDSmartieDisplayForm.LogActionEvent(0, 'Delayed command error', E.Message, Text^, clRed);
    end;
  finally
    Dispose(Text);
  end;
end;

procedure TActionURLThread.Execute;
begin
  try
    URLThread := TURLThread.Create(1);
    try
      URLThread.getUrl(Url, MaxFreq, PostParms);
    except
    end;
  finally
    URLThread.Free;
  end;
end;

procedure TLCDSmartieDisplayForm.LogActionEvent(Rule: Integer; const EventText, DetailText, CommandText: String; TextColor: TColor);
var Index: Integer; Entry: TActionLogEntry;
  function SingleLine(const Value: String): String;
  begin
    Result := StringReplace(StringReplace(Value, #13, ' ', [rfReplaceAll]), #10, ' ', [rfReplaceAll]);
  end;
begin
  if not Assigned(ActionLogList) then Exit;
  Entry.TimeText := FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now);
  if Rule > 0 then Entry.RuleText := 'Rule ' + IntToStr(Rule)
  else Entry.RuleText := '-';
  Entry.EventText := EventText;
  Entry.DetailText := SingleLine(DetailText);
  Entry.CommandText := SingleLine(CommandText);
  Entry.Text := Entry.TimeText + ' | ' + Entry.RuleText + ' | ' + Entry.EventText +
    ' | ' + Entry.DetailText + ' | ' + Entry.CommandText;
  Entry.TextColor := TextColor;
  if FActionLogCount = Length(FActionLogHistory) then
  begin
    if ActionLogMatches(FActionLogHistory[FActionLogStart]) then
    begin
      if ActionLogList.Items.Count > 0 then
      begin
        if ActionLogList.Items[0].Selected then ActionLogDetails.Clear;
        ActionLogList.Items.Delete(0);
      end;
      Dec(FActionLogVisible);
    end;
    FActionLogStart := (FActionLogStart + 1) mod Length(FActionLogHistory);
    Dec(FActionLogCount);
  end;
  Index := (FActionLogStart + FActionLogCount) mod Length(FActionLogHistory);
  FActionLogHistory[Index] := Entry;
  Inc(FActionLogCount);
  if ActionLogMatches(Entry) then
  begin
    AppendActionLogLine(Entry);
    ActionLogFollowChanged(nil);
  end;
  UpdateActionLogCount;
end;

procedure TLCDSmartieDisplayForm.SetAppliedActionEnabled(Index: Integer; Enabled: Boolean);
var Previous, Current: String;
begin
  if (Index < 1) or (Index > config.totalactions) then
    raise ERangeError.Create('Action number out of range.');
  Previous := config.actionsArray[Index, 5];
  if Enabled then Current := 'True' else Current := 'False';
  config.actionsArray[Index, 5] := Current;
  if Assigned(SetupForm) then SetupForm.SyncAppliedActionEnabled(Index, Previous, Current);
end;

procedure TLCDSmartieDisplayForm.ProcessAction(bDoAction: Boolean; sAction: String; ActionIndex: integer);
const
  APPCOMMAND_VOLUME_UP = $A0000;
  APPCOMMAND_VOLUME_DOWN = $90000;
  APPCOMMAND_VOLUME_MUTE = $80000;
var
  temp1, temp2: String;
  postStrings: TStringList;
  iTemp: Integer;
  args: Array [0..98] of String;
  prefix, postfix: String;
  numArgs: Cardinal;
  sSecondAction: String;
  uiPlugin: Cardinal;
  p: PActionText;
  u: uint_ptr;
  ActionURLThread: TActionURLThread;
begin
  if (ActionIndex = 0) and bDoAction then
    LogActionEvent(0, 'Command dispatched', '', sAction, clGreen);

  // do these first and clear the string to prevent the embedded action from being run now
  if (bDoAction) then
  begin
    while decodeArgs(sAction, 'ActionAfterSecs', 2, args, prefix, postfix, numargs) do
    begin
      RequiredParameters(numargs, 2, 2);
      if not TryStrToInt(args[1], iTemp) or (iTemp < 0) or (iTemp > High(Integer) div 1000) then
        raise EConvertError.Create('Invalid action delay.');
      sAction := '';
      New(p);
      p^ := args[0];
      u := UIntPtr(p);
      if SetTimer(Self.Handle, u, Max(1, iTemp * 1000), @ProcessTimer) = 0 then
      begin
        Dispose(p);
        raise EInOutError.Create('Could not schedule delayed action.');
      end;
    end;

    while decodeArgs(sAction, 'ActionAndDisable', 2, args, prefix, postfix, numargs) do
    begin
      sAction := '';
      RequiredParameters(numargs, 1, 1);
      ProcessAction(bDoAction, args[0], 0);
      if ActionIndex > 0 then SetAppliedActionEnabled(ActionIndex, False);
    end;

    while decodeArgs(sAction, 'EnableAction', 2, args, prefix, postfix, numargs) do
    begin
      sAction := '';
      RequiredParameters(numargs, 2, 2);
      SetAppliedActionEnabled(StrToInt(args[0]), StrToInt(args[1]) <> 0);
    end;
  end;

  // Handle actions have do something when they are activated and de-activated.

  if (pos('GPO(', sAction) <> 0) then
  begin
    temp1 := copy(sAction, pos('(', sAction) + 1,
      pos(',', sAction)-pos('(', sAction)-1);
    temp2 := copy(sAction, pos(',', sAction) + 1,
      pos(')', sAction)-pos(',', sAction)-1);

    if (temp2 = '1') or (temp2 = '0') then
    begin
      if (not bDoAction) then
      begin
        // invert setting
        if temp2='1' then temp2 := '0'
        else temp2 := '1';
      end;

      try
        DoGPO(StrToInt(temp1), StrToInt(temp2));
      except
        on EConvertError do begin {ignore} end;
        else raise;
      end;
    end;
  end;

  if (pos('EnableScreen(', sAction) <> 0) then
  begin
    try
      iTemp := StrToInt(copy(sAction, pos('EnableScreen(', sAction) + 13,
        pos(')', sAction)-pos('EnableScreen(', sAction)-13));
      if (iTemp >= 1) and (iTemp <= MaxScreens) then
      begin
        if bDoAction then
        begin
          config.ExternalScreenOverride[iTemp] := False;
          config.Screen[iTemp].settings.Enabled := bDoAction;
        end;
      end;
    except
      on EConvertError do begin {ignore} end;
      else raise;
    end;
  end;

  if (pos('DisableScreen(', sAction) <> 0) then
  begin
    try
      iTemp := StrToInt(copy(sAction, pos('DisableScreen(', sAction) + 14,
        pos(')', sAction)-pos('DisableScreen(', sAction)-14));
      if (iTemp >= 1) and (iTemp <= MaxScreens) then
      begin
        config.Screen[iTemp].settings.Enabled := not bDoAction;
      end;
    except
      on EConvertError do begin {ignore} end;
      else raise;
    end;
  end;


  // Handle actions that only do something when activated.
  if (bDoAction) then
  begin
    if (pos('Backlight(', sAction) <> 0) then
    begin
      temp1 := copy(sAction, pos('(', sAction) + 1, 1);

      if (temp1 = '0') or (temp1 = '1') then
      begin
        iTemp := 1;
        if temp1 = '0' then iTemp := 0;

        if (not bDoAction) then
          iTemp := 1 - iTemp;

        backlit(iTemp);
      end;
    end;

    while decodeArgs(sAction, '$dll', maxArgs, args, prefix, postfix, numargs) do
    begin
      if (numargs = 4) then
      begin
        try
          uiPlugin := data.FindPlugin(args[0]);
          sSecondAction := data.CallPluginToken(uiPlugin, args[1], args[2], args[3]);
          if IsPluginDiagnostic(sSecondAction) then raise Exception.Create(sSecondAction);
          ProcessAction(True, sSecondAction, 0);
        except
          on EConvertError do begin {ignore} end;
          else raise;
        end;
      end;
      sAction := prefix + postfix;
    end;

    temp1 := sAction;
    while decodeArgs(temp1, 'ChangeColor', 3, args, prefix, postfix, numargs) do
    begin
      temp1 := '';
      data.change('$Color('+args[0]+','+args[1]+','+args[2]+')');
    end;

    if DecodeArgs(sAction, 'ShowScreen', MaxArgs, args, prefix, postfix, numArgs) then
    begin
      RequiredParameters(numArgs, 2, 2);
      ExecuteDirectAction('ShowScreen', StrToInt(args[0]), StrToInt(args[1]));
      sAction := prefix + postfix;
    end;
    if DecodeArgs(sAction, 'ShowTheme', MaxArgs, args, prefix, postfix, numArgs) then
    begin
      RequiredParameters(numArgs, 2, 2);
      ExecuteDirectAction('ShowTheme', StrToInt(args[0]), StrToInt(args[1]));
      sAction := prefix + postfix;
    end;
    if DecodeArgs(sAction, 'ReturnToPrevious', MaxArgs, args, prefix, postfix, numArgs) then
    begin
      RequiredParameters(numArgs, 0, 0);
      ExecuteDirectAction('Release', 0, 0);
      sAction := prefix + postfix;
    end;

    if not FDirectTemporary and (FExternalThemeHeld = 0) and (Pos('NextTheme', sAction) <> 0) then
    begin
      activetheme := activetheme + 1;
      if activetheme = MaxThemes then activetheme := 0;
      frozen := true;
      freeze();
    end;

    if not FDirectTemporary and (FExternalThemeHeld = 0) and (pos('LastTheme', sAction) <> 0) then
    begin
      activetheme := activetheme-1;
      if activetheme=-1 then activetheme := MaxThemes-1;
      frozen := true;
      freeze();
    end;

    if not FDirectTemporary and (pos('NextScreen', sAction) <> 0) then
    begin
      NumberOfScreensToShift := 1;
      frozen := true;
      freeze();
    end;

    if not FDirectTemporary and (pos('LastScreen', sAction) <> 0) then
    begin
      NumberOfScreensToShift := -1;
      frozen := true;
      freeze();
    end;

    if not FDirectTemporary and (FExternalThemeHeld = 0) and (pos('GotoTheme(', sAction) <> 0) then
    begin
      try
        iTemp := StrToInt(copy(sAction, pos('GotoTheme(', sAction) + 10,
          pos(')', sAction)-pos('GotoTheme(', sAction)-10))-1;
        if (iTemp >= 0) and (iTemp < MaxThemes) then
          activetheme := iTemp;
      except
        on EConvertError do begin {ignore} end;
        else raise;
      end;
    end;

    if not FDirectTemporary and (pos('GotoScreen(', sAction) <> 0) then
    begin
      try
        iTemp := StrToInt(copy(sAction, pos('GotoScreen(', sAction) + 11,
          pos(')', sAction)-pos('GotoScreen(', sAction)-11));
        if (iTemp >= 1) and (iTemp <= MaxScreens) then
          ChangeScreen(iTemp);
      except
        on EConvertError do begin {ignore} end;
        else raise;
      end;
    end;

    if not FDirectTemporary and (pos('FreezeScreen', sAction) <> 0) then
    begin
      if not frozen then freeze();
    end;

    if not FDirectTemporary and (pos('UnfreezeScreen', sAction) <> 0) then
    begin
      if frozen then freeze();
    end;

    if not FDirectTemporary and (pos('ToggleFreeze', sAction) <> 0) then
    begin
      freeze();
    end;

    if pos('RefreshAll', sAction) <> 0 then
    begin
      Data.RefreshDataThreads;
    end;

    if pos('BacklightToggle', sAction) <> 0 then
    begin
      backlit();
    end;

    if pos('BacklightFlash(', sAction) <> 0 then
    begin
      temp1 := copy(sAction, pos('(', sAction) + 1, pos(')', sAction)
            - pos('(', sAction)-1);
      try
        flash := StrToInt(temp1)*2;
      except
        on EConvertError do begin {ignore} end;
        else raise;
      end;
    end;

    if pos('Wave[', sAction) <> 0 then
    begin
      temp1 := copy(sAction, pos('Wave[', sAction) + 5, pos(']', sAction)
         - pos('Wave[', sAction)-5);
      playsound(Pchar(temp1), 0, SND_FILENAME);
    end;

    if pos('Exec[', sAction) <> 0 then
    begin
      temp1 := copy(sAction, pos('Exec[', sAction) + 5, pos(']', sAction)
         - pos('Exec[', sAction)-5);
      shellexecute(0, 'open', PChar(temp1), '', '', SW_SHOW);
    end;

    temp1 := sAction;
    while decodeArgs(temp1, 'HTTPReq', 1, args, prefix, postfix, numargs) do
    begin
      temp1 := '';
      ActionURLThread := TActionURLThread.Create(true);
      ActionURLThread.FreeOnTerminate := True;
      ActionURLThread.Url := args[0];
      ActionURLThread.MaxFreq := 0;
      ActionURLThread.Start;
    end;

    temp1 := sAction;
    while decodeArgs(temp1, 'HTTPPost', 99, args, prefix, postfix, numargs) do
    begin
      temp1 := '';
      postStrings := TStringList.Create;

      for iTemp := 1 to Integer(numargs) - 1 do
        postStrings.Add(args[iTemp]);

      ActionURLThread := TActionURLThread.Create(true);
      ActionURLThread.FreeOnTerminate := True;
      ActionURLThread.Url := args[0];
      ActionURLThread.MaxFreq := 0;
      ActionURLThread.PostParms := postStrings;
      ActionURLThread.Start;
    end;

    if (pos('Winamp', sAction) <> 0) then
    begin
      if pos('WinampNext', sAction) <> 0 then
        Winampctrl1.Next;

      if pos('WinampLast', sAction) <> 0 then
        Winampctrl1.Previous;

      if pos('WinampPlay', sAction) <> 0 then
        Winampctrl1.Play;

      if pos('WinampStop', sAction) <> 0 then
        Winampctrl1.Stop;

      if pos('WinampPause', sAction) <> 0 then
        Winampctrl1.Pause;

      if pos('WinampShuffle', sAction) <> 0 then
        Winampctrl1.ToggleShufflE;

      if pos('WinampVolumeDown', sAction) <> 0 then
      begin
        WinampCtrl1.VolumeDown;
        WinampCtrl1.VolumeDown;
        WinampCtrl1.VolumeDown;
        WinampCtrl1.VolumeDown;
        WinampCtrl1.VolumeDown;
      end;

      if pos('WinampVolumeUp', sAction) <> 0 then
      begin
        WinampCtrl1.VolumeUp;
        WinampCtrl1.VolumeUp;
        WinampCtrl1.VolumeUp;
        WinampCtrl1.VolumeUp;
        WinampCtrl1.VolumeUp;
      end;
    end;

    if (pos('GPOFlash(', sAction) <> 0) then
    begin
      try
        whatGPO := StrToInt(copy(sAction, pos('(', sAction) + 1,
          pos(',', sAction)-pos('(', sAction)-1));
        temp2 := copy(sAction, pos(',', sAction) + 1,
          pos(')', sAction)-pos(',', sAction)-1);
        GPOflash := StrToInt(temp2)*2;
      except
        on EConvertError do begin {ignore} end;
        else raise;
      end;
    end;

    if pos('GPOToggle(', sAction) <> 0 then
    begin
      try
        temp1 := copy(sAction, pos('(', sAction) + 1, pos(')', sAction)
           - pos('(', sAction)-1);
        DoGPO(StrToInt(temp1), 2)
      except
        on EConvertError do begin {ignore} end;
        else raise;
      end;
    end;

    if pos('SystemVolumeDown', sAction) <> 0 then
    begin
      SendMessage(Self.Handle, WM_APPCOMMAND, Self.Handle, APPCOMMAND_VOLUME_DOWN);
    end;

    if pos('SystemVolumeMute', sAction) <> 0 then
    begin
      SendMessage(Self.Handle, WM_APPCOMMAND, Self.Handle, APPCOMMAND_VOLUME_MUTE);
    end;

    if pos('SystemVolumeUp', sAction) <> 0 then
    begin
      SendMessage(Self.Handle, WM_APPCOMMAND, Self.Handle, APPCOMMAND_VOLUME_UP);
    end;

    if pos('Fan(', sAction) <> 0 then
    begin
      try
        temp1 := copy(sAction, pos('(', sAction) + 1, pos(',', sAction)
            - pos('(', sAction)-1);
        temp2 := copy(sAction, pos(',', sAction) + 1, pos(')', sAction)
            - pos(',', sAction)-1);

        Lcd.setFan(StrToInt(temp1), StrToInt(temp2));
      except
        on EConvertError do begin {ignore} end;
        else raise;
      end;
    end;
  end;
end;

// sets Backlight - toggles if no parameter given
procedure TLCDSmartieDisplayForm.backlit(iOn: Integer = -1);
begin
  if (iOn = -1) then
    Backlight := not Backlight
  else
    Backlight := boolean(iOn);

  Lcd.setbacklight(Backlight);

  if not Backlight then
    BacklightOn1.Caption := '&Backlight On'
  else
    BacklightOn1.Caption := '&Backlight Off';
  LCDSmartieDisplayForm.SetOnscreenBacklight();
end;


///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////  S C R E E N    D I S P L A Y     G L O B A L   P R O C E D U R E S   ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
procedure TLCDSmartieDisplayForm.DoFullDisplayDraw;
var
  x: Integer;
begin

  // Wipe the our view of the display - this will cause a full redraw.
  for x := 1 to config.height do
  begin
    LastLineLCD[x] := '';
  end;
end;

procedure TLCDSmartieDisplayForm.ScheduleDisplayReplay(Attempts: Integer; Delay: QWord);
var DueAt: QWord;
begin
  DueAt := GetTickCount64 + Delay;
  if (FDisplayReplayCount = 0) or (DueAt < FDisplayReplayAt) then FDisplayReplayAt := DueAt;
  FDisplayReplayCount := Max(FDisplayReplayCount, Attempts);
end;

procedure TLCDSmartieDisplayForm.ForceDisplayFrame;
var Slot: Integer;
begin
  DoFullDisplayDraw;
  for Slot := 1 to 8 do customCharsChanged[Slot] := True;
end;

procedure TLCDSmartieDisplayForm.FinishDisplayFrame;
begin
  if not Assigned(Lcd) then Exit;
  Lcd.Flush;
  if Lcd.FrameError <> '' then
  begin
    if FLastDisplayFrameError <> Lcd.FrameError then
      OutputDebugString(PChar('Display driver frame failed: ' + Lcd.FrameError));
    FLastDisplayFrameError := Lcd.FrameError;
    ScheduleDisplayReplay(1, 500);
  end
  else if FLastDisplayFrameError <> '' then
  begin
    OutputDebugString(PChar('Display driver frame callbacks recovered'));
    FLastDisplayFrameError := '';
  end;
end;

procedure TLCDSmartieDisplayForm.RefreshAppliedScreen;
begin
  if bTerminating or FReinitializingLCD or not Assigned(Data) or not Assigned(Lcd) then Exit;
  if (activeScreen < 1) or (activeScreen > MaxScreens) then Exit;
  // Cancel any unfinished transition and render the applied screen in place.
  TransitionTimer.Enabled := False;
  gotnewlines := False;
  CurrentScreen := activeScreen;
  TransitionTemp2 := config.screen[activeScreen].settings.TransitionStyle;
  TempTransitionTimerInterval := config.screen[activeScreen].settings.TransitionTime * 100;
  if (not config.screen[activeScreen].settings.enabled) or (TransitionTemp2 = UConfig.tsNone) then
    TempTransitionTimerInterval := 1;
  ResetScrollPositions;
  ForceDisplayFrame;
  if Lcd is TLCD_DLL then ScheduleDisplayReplay(1, 250);
  TimerRefreshTimer(nil);
end;

procedure TLCDSmartieDisplayForm.ResetScrollPositions;
var
  y: Integer;
begin
  for y := 1 to MaxLines do
  begin
    scrollPos[y] := 1; // Reset scroll postion.
  end;
end;

function TLCDSmartieDisplayForm.scroll(const scrollvar: String; const line, speed: Integer):
  String;
var
  scrolltext: String;
  len: Integer;
begin
  if length(scrollvar) > config.width then
  begin
    scrollPos[line] := scrollPos[line] + speed;
    if (scrollPos[line]<1) then scrollPos[line] := length(scrollvar);
    if (scrollPos[line]>length(scrollvar)) then scrollPos[line] := 1;

    len := length(scrollvar)-scrollPos[line] + 1;
    if (len > config.width) then len := config.width;
    scrolltext := copy(scrollvar, scrollPos[line], len);

    if length(scrolltext) < config.width then
    begin
      scrolltext := scrolltext + copy(scrollvar, 1,
        config.width-length(scrolltext));
    end;
    result := scrolltext;
  end
  else result := scrollvar;
end;

procedure TLCDSmartieDisplayForm.freeze();
begin
  if frozen = false then
  begin
    frozen := true;
    NextScreenTimer.enabled := false;
    Freeze1.Caption := 'Unfreeze';
    LCDSmartieDisplayForm.caption := LCDSmartieDisplayForm.caption + ' - frozen'
  end
  else
  begin
    frozen := false;
    NextScreenTimer.enabled := true;
    NextScreenTimer.interval := 0;
    NextScreenTimer.interval := 5;
    Freeze1.Caption := 'Freeze';
    if pos('frozen', LCDSmartieDisplayForm.caption) <> 0 then LCDSmartieDisplayForm.caption :=
      copy(LCDSmartieDisplayForm.caption, 1, length(LCDSmartieDisplayForm.caption)-length(' - frozen'));
  end;
end;

// Only used when line scroll button is pressed.
procedure TLCDSmartieDisplayForm.scrollLine(line: Byte; direction: Integer);
var
  tmpline: Array [1..MaxLines] of String;
begin

  if FMirrorShowing then Exit;
  tmpline[line] := copy (scroll(parsedLine[line], line, direction)
    + '                                                                                                    ', 1, config.width);
  ScreenLCD[line].caption := EscapeAmp(tmpline[line]);
  Lcd.BeginFrame;
  WriteLCDRow(line, tmpline[line]);
  FinishDisplayFrame;
  SendRemoteRow(line, tmpline[line]);
end;

procedure TLCDSmartieDisplayForm.GetPreviewSkinColors(out Foreground, Background: TColor);
begin
  Foreground := ForgroundColorOn;
  Background := BackgroundColorOn;
end;

procedure TLCDSmartieDisplayForm.SetOnscreenBacklight;
var
  ScreenColor,FontColor : TColor;
  Loop : byte;
begin
  ScreenColor := clWhite;
  FontColor := clBlack;
  if Backlight then begin // Backlight is on
    case (config.colorOption) of
      0  : begin
        ScreenColor := $0001FFA8;
        FontColor := clBlack;
      end;
      1  : begin
        ScreenColor := $00FDF103;
        FontColor := clBlack;
      end;
      2  : begin
        ScreenColor := clYellow;
        FontColor := clBlack;
      end;
      3  : begin
        ScreenColor := clWhite;
        FontColor := clBlack;
      end;
      4  : begin
        ScreenColor := $00FFCE00;
        FontColor := clWhite;
      end;
      5  : begin
        ScreenColor := BackgroundColorOn;
        FontColor := ForgroundColorOn;
      end;
    end; // case
  end else begin // Backlight is off
    case (config.colorOption) of
      0  : begin
        ScreenColor := clGreen;
        FontColor := clBlack;
      end;
      1  : begin
        ScreenColor := $00C00000;
        FontColor := clWhite;
      end;
      2  : begin
        ScreenColor := clOlive;
        FontColor := clBlack;
      end;
      3  : begin
        ScreenColor := clSilver;
        FontColor := clBlack;
      end;
      4  : begin
        ScreenColor := BackgroundColorOff;
        FontColor := ForgroundColorOff;
      end;
      5  : begin
        ScreenColor := BackgroundColorOff;
        FontColor := ForgroundColorOff;
      end;
    end; // case
  end; // not background on

  LCDSmartieDisplayForm.Color := ScreenColor;
  for Loop := 1 to MaxLines do begin
    ScreenLCD[Loop].LineColor := ScreenColor;
    ScreenLCD[Loop].FontColor := FontColor;
  end;
end;



///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////        S C R E E N     C H A N G E      P R O C E D U R E S           ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

procedure TLCDSmartieDisplayForm.ChangeScreen(scr: Integer);
var
  y: Integer;
  ascreen: TScreenSettings;
begin
  if TempTransitionTimerInterval <> 0 then
  begin
    TransitionTimer.Interval := 0;
    TransitionTimer.Interval := TempTransitionTimerInterval;
  end;
  NextScreenTimer.Interval := 0; // reset timer

  if (not config.screen[scr].settings.bSticky) then
    NextScreenTimer.Interval := config.screen[scr].settings.showTime*1000 + TempTransitionTimerInterval;

  if (activeScreen = scr) then
    Exit;

  activeScreen := scr;
  ascreen := config.screen[activeScreen].settings;

  for y := 1 to MaxLines do
  begin
    oldline[y] := UnescapeAmp(ScreenLCD[y].Caption);
  end;

  ResetScrollPositions();

  gotnewlines := false;
  TransStart := GetTickCount();
  TransCycle := 0;
  iLastRandomTranCycle := 0;

  FillChar(GuessArray, SizeOf(GuessArray), 0);

  TempTransitionTimerInterval := ascreen.TransitionTime*100;

  TransitionTemp := TransitionTemp2;
  TransitionTemp2 := ascreen.TransitionStyle;

  if not ascreen.enabled then TransitionTemp2 := UConfig.tsNone;
  if TransitionTemp2 = UConfig.tsNone then TempTransitionTimerInterval := 1;

  if (config.width >= 40) then
    ScreenNumberPanel.Caption := 'Theme: ' + IntToStr(activetheme + 1) + ' Screen: ' +
      IntToStr(activeScreen)
  else
    ScreenNumberPanel.Caption := IntToStr(activetheme + 1) + ' | ' + IntToStr(activeScreen);

  UpdateExternalThemeCaption;
  data.NewScreen(True);

end;

function TLCDSmartieDisplayForm.DoGuess(line: Integer): Integer;
var
  GoodGuess: Boolean;
  x: Integer;
  loopcount: Integer;

begin
  GoodGuess := false;
  x := 0;
  loopcount := 0;

  while not GoodGuess do begin
    Inc(loopcount);
    x := round(random(config.width) + 1);
    if GuessArray[line, x] = false then begin
      GoodGuess := true;
    end else if (loopcount > config.width*2) then begin
      // it's taking too long - use first unset element
      x := 0;
      repeat
        Inc(x);
        if (GuessArray[line, x] = false) then GoodGuess := true;
      until (x >= config.width) or (GoodGuess);
      if (not GoodGuess) then
      begin
      // all the elements are set - use 1 (arb.)
        x := 1;
        GoodGuess := true;
      end;
    end;
  end;
  GuessArray[line, x] := true;
  result := x;
end;

procedure TLCDSmartieDisplayForm.DoTransitions;
var
  GuessRegister: Array[1..MaxLines] of String;
  tempstr: String;
  line: Integer;
  maxTransCycles: Integer;
  Guess: Integer;
  x: Integer;
  iContrast: Integer;
  now: Cardinal;

begin
  // Changing screen - do any transitions required.
  //TransCycle := TransCycle + 1;

  now := GetTickCount();
  if (now < TransStart) then
    TransCycle := (now + (MAXDWORD-TransStart)) div timerRefresh.Interval
  else
    TransCycle := (now-TransStart) div timerRefresh.Interval;

  maxTransCycles := TransitionTimer.Interval div timerRefresh.Interval;

  if (TransCycle > maxTransCycles) or (maxTransCycles = 0) then
  begin
    CurrentScreen := activeScreen;
    Exit;

  end;

  if (TransCycle >= maxTransCycles / 2) then
  begin
    CurrentScreen := activeScreen;
    SendCustomChars();
  end;

  for x := 1 to config.height do begin
    oldline[x] := copy(oldline[x] +
      '                                                                                                               ', 1, config.width);
    newline[x] := copy(newline[x] +
      '                                                                                                               ', 1, config.width);
  end;

  case TransitionTemp of

    tsLeftRight  : begin  //left-->right

      for x := 1 to config.height do
      begin
        tempstr := copy(newline[x] + '|' + oldline[x], round((config.width-2)-TransCycle*((config.width+2)/maxTransCycles)), config.width);
        ScreenLCD[x].Caption := EscapeAmp(tempstr);
      end;
    end;

    tsRightLeft : begin  //right-->left

      for x := 1 to config.height do
      begin
        tempstr := copy(oldline[x] + '|' + newline[x],
          round(TransCycle*((config.width + 2)/maxTransCycles)),
          config.width);
        ScreenLCD[x].Caption := EscapeAmp(tempstr);
      end;
    end;

    tsTopBottom : begin //top-->bottom

      line := round(TransCycle*(config.height/maxTransCycles)) + 1;
      for x := 1 to line-1 do
      begin
        ScreenLCD[x].Caption := EscapeAmp(newline[config.height-(line-1)+ x]);
      end;

      if (line <= config.height) then
        ScreenLCD[line].Caption :=
          copy('---------------------------------------------------------------------------------------------------', 1, config.width);

      for x := line + 1 to config.height do
      begin
        ScreenLCD[x].Caption := EscapeAmp(oldline[x-(line + 1) + 1]);
      end;
    end;

    tsBottomTop : begin  //bottom-->top

      line := round(TransCycle*(config.height/maxTransCycles)) + 1;
      for x := 1 to config.height-line do
      begin
        ScreenLCD[x].Caption := EscapeAmp(oldline[x + line-1]);
      end;

      if (config.height-line + 1 > 0) then
        ScreenLCD[config.height-line + 1].Caption :=
          copy('---------------------------------------------------------------------------------------------------', 1, config.width);

      for x := config.height-line + 2 to config.height do
      begin
        ScreenLCD[x].Caption :=
          EscapeAmp(newline[x-(config.height-line + 2) + 1]);
      end;
    end;

    tsRandomChars : begin //random blocks

      for x := 1 to config.height do
      begin
        GuessRegister[x] := copy(UnescapeAmp(ScreenLCD[x].caption) +
          '                                                                                                   ', 1, config.width);
      end;

      for x := iLastRandomTranCycle to
        round((config.width/maxTransCycles)*TransCycle)-1 do
      begin
        for line := 1 to config.height do
        begin
          Guess := DoGuess(line);
          GuessRegister[line] := copy(GuessRegister[line], 1, Guess-1) +
            copy(newline[line], Guess, 1) + copy(GuessRegister[line], Guess +
            1, config.width-Guess);
        end;
      end;
      iLastRandomTranCycle := round((config.width/maxTransCycles)*TransCycle);
      for x := 1 to config.height do
      begin
        ScreenLCD[x].caption := EscapeAmp(GuessRegister[x]);
      end;
    end;

    tsFade : begin
      if (maxTransCycles >= 2) then begin  //contrast fade
  // The fade is a two step process, so we need at least two cycles.

  // We only fade down to iMinFadeContrast; because many LCDs displays will be
  // blank long before we reach 0. (One user reported that their display was
  // blank at a contrast of 40).

  // For the first half of the cycles - lower the contrast

        if (TransCycle <= maxTransCycles/2) then
        begin

          x := config.DLL_contrast;

          iContrast := round(x-(TransCycle*(x-config.xiMinFadeContrast)
            / (MaxTransCycles/2)));


          if iContrast < config.xiMinFadeContrast then
            iContrast := config.xiMinFadeContrast
          else
            if iContrast > x then iContrast := x;
          Lcd.setContrast(iContrast);
        end
        else
        begin
    // raise the contrast over the second half
          CurrentScreen := activeScreen;
          for x := 1 to MaxLines do
          begin
            ScreenLCD[x].Caption := EscapeAmp(newline[x]);
          end;

          x := config.DLL_contrast;

          iContrast := round((TransCycle-(MaxTransCycles/2))
            * (x-config.xiMinFadeContrast)/(MaxTransCycles/2))
            + config.xiMinFadeContrast;

          if iContrast > x then iContrast := x
          else
            if iContrast < config.xiMinFadeContrast then
              iContrast := config.xiMinFadeContrast;
          Lcd.setContrast(iContrast);
        end;
        ResetContrast := True;// Just to be sure the contrast is back to correct levels.
      end;
    end;
  end; // case
end;


///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////        M I S C E L L A N E O U S        P R O C E D U R E S           ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

function TLCDSmartieDisplayForm.EscapeAmp(const sStr: string): String;
begin
  Result := StringReplace(sStr, '&', '&&', [rfReplaceAll])
end;

function TLCDSmartieDisplayForm.UnescapeAmp(const sStr: string): String;
begin
  Result := StringReplace(sStr, '&&', '&', [rfReplaceAll])
end;

procedure TLCDSmartieDisplayForm.SetupAutoStart(CleanupOther: Boolean);
var
  sParameters: String;
  sShortCutName: String;
  bDelete: Boolean;
begin
  sParameters := '';
  sShortCutName := 'LCD Smartie';

  if (config.bAutoStartHide) then
    sParameters := sParameters + '-hide ';

  if (config.bStartAsAdmin) then
    sParameters := sParameters + '-admin ';

  sParameters := sParameters + '-config ' + '"' + config.filename + '"';
  sShortCutName := sShortCutName + ' ' + ExtractFileNameWithoutExt(extractfilename(config.filename));

  bDelete := not (config.bAutoStart or config.bAutoStartHide);

  try
    if not config.bUseTaskScheduler then
    begin
      CreateShortcut(sShortCutName, Application.ExeName, sParameters, bDelete);
      // Remove the other launch mechanism when we have permission to do so.
      if CleanupOther and IsAdministrator then
        SetupSchedulerAutoStart(sShortCutName, Application.ExeName, sParameters, config.bStartAsAdmin, True);
    end
    else if IsAdministrator then
    begin
      SetupSchedulerAutoStart(sShortCutName, Application.ExeName, sParameters, config.bStartAsAdmin, bDelete);
      if CleanupOther then CreateShortcut(sShortCutName, Application.ExeName, sParameters, True);
    end;
  except
    on E: Exception do
      OutputDebugString(PChar('Automatic startup: ' + E.Message));
  end;
end;

/// <summary>
///   This function reads the file resource of "FileName" and returns
///   the version number as formatted text.</summary>
/// <example>
///   Sto_GetFmtFileVersion() = '4.13.128.0'
///   Sto_GetFmtFileVersion('', '%.2d-%.2d-%.2d') = '04-13-128'
/// </example>
/// <remarks>If "Fmt" is invalid, the function may raise an
///   EConvertError exception.</remarks>
/// <param name="FileName">Full path to exe or dll. If an empty
///   string is passed, the function uses the filename of the
///   running exe or dll.</param>
/// <param name="Fmt">Format string, you can use at most four integer
///   values.</param>
/// <returns>Formatted version number of file, '' if no version
///   resource found.</returns>
function GetFmtFileVersion(const FileName: String = '';
  const Fmt: String = '%d.%d.%d.%d'): String;
var
  sFileName: String;
  iBufferSize: DWORD;
  iDummy: DWORD;
  pBuffer: Pointer;
  pFileInfo: Pointer;
  iVer: array[1..4] of Word;
begin
  // set default value
  Result := '';
  // get filename of exe/dll if no filename is specified
  sFileName := FileName;
  if (sFileName = '') then
  begin
    // prepare buffer for path and terminating #0
    SetLength(sFileName, MAX_PATH + 1);
    SetLength(sFileName,
      GetModuleFileName(hInstance, PChar(sFileName), MAX_PATH + 1));
  end;
  // get size of version info (0 if no version info exists)
  iBufferSize := GetFileVersionInfoSize(PChar(sFileName), iDummy);
  if (iBufferSize > 0) then
  begin
    GetMem(pBuffer, iBufferSize);
    try
    // get fixed file info (language independent)
    GetFileVersionInfo(PChar(sFileName), 0, iBufferSize, pBuffer);
    VerQueryValue(pBuffer, '\', pFileInfo, iDummy);
    // read version blocks
    iVer[1] := HiWord(PVSFixedFileInfo(pFileInfo)^.dwFileVersionMS);
    iVer[2] := LoWord(PVSFixedFileInfo(pFileInfo)^.dwFileVersionMS);
    iVer[3] := HiWord(PVSFixedFileInfo(pFileInfo)^.dwFileVersionLS);
    iVer[4] := LoWord(PVSFixedFileInfo(pFileInfo)^.dwFileVersionLS);

    LCDSmartieDisplayForm.OurVersMaj := iVer[1];
    LCDSmartieDisplayForm.OurVersMin := iVer[2];
    LCDSmartieDisplayForm.OurVersRel := iVer[3];
    LCDSmartieDisplayForm.OurVersBuild := iVer[4];

    finally
      FreeMem(pBuffer);
    end;
    // format result string
    Result := Format(Fmt, [iVer[1], iVer[2], iVer[3], iVer[4]]);
  end;
end;


procedure TLCDSmartieDisplayForm.ServerConnect(AContext: TIdContext);
begin
  if (AContext.Connection.IOHandler is TIdSSLIOHandlerSocketBase) then
      TIdSSLIOHandlerSocketBase(AContext.Connection.IOHandler).PassThrough := false;
  AContext.Connection.IOHandler.ReadTimeout := 5000;
  if ( AContext.Connection.IOHandler.ReadLn = config.RemoteSendPassword) then
  begin
    AContext.Connection.IOHandler.DefStringEncoding := IndyTextEncoding_ASCII;
    AContext.Connection.IOHandler.DefAnsiEncoding := IndyTextEncoding_ASCII;
    CContext := AContext;
    InterlockedExchange(FRemoteNeedsFrame, 1);
  end
  else AContext.Connection.Disconnect;
end;

procedure TLCDSmartieDisplayForm.ServerExecute(AContext: TIdContext);
begin
  sleep(1); // slow down execution
end;

procedure TLCDSmartieDisplayForm.ServerDisconnect(AContext: TIdContext);
begin
  if CContext = AContext then CContext := nil;
end;

end.
