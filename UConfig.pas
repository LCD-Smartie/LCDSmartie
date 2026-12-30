unit UConfig;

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
 *  $Source: /root/lcdsmartie-cvsbackup/lcdsmartie/UConfig.pas,v $
 *  $Revision: 1.54 $ $Date: 2011/06/04 16:48:30 $
 *****************************************************************************}

interface

Uses  Windows, SysUtils, Classes, comctrls, Graphics, SyncObjs, UPluginSettings;

const
  ConfigMoveWriteThrough = $00000008; // MOVEFILE_WRITE_THROUGH
  sMyConfigFileFormatVersion = '1.0';
  sMyScreenTextSyntaxVersion = '1.0';

  MaxScreens = 99;
  MaxLines = 32;
  MaxCols = 100;
  MaxThemes = 99;
  MaxActions = 99;
  MaxScreenSizes = 13;
  MaxEmailAccounts = 99;
  MaxBoincAccounts = 20;
  MaxPerfCounters = 50;
  MaxSavedCustoms = 32;
  MaxNetworkAdapterNumber = 999;
  MaxNetworkAddressNumber = 999;
  LegacyNetworkAdapterCount = 99;
  DefaultGlobalGlyphs: array[1..8] of String = (
    '$CustomChar(1,12,18,18,12,0,0,0,0)',
    '$CustomChar(2,31,31,31,31,31,31,31,31)',
    '$CustomChar(3,16,16,16,16,16,16,31,16)',
    '$CustomChar(4,28,28,28,28,28,28,28,28)', '', '', '', '');

type
  TScreenSize = record
    SizeName : string[6];
    YSize : byte;
    XSize : byte;
  end;

const
  ScreenSizes : array[1..MaxScreenSizes] of TScreenSize = (
    (SizeName : '1x10'; YSize : 1; XSize : 10),
    (SizeName : '1x16'; YSize : 1; XSize : 16),
    (SizeName : '1x20'; YSize : 1; XSize : 20),
    (SizeName : '1x24'; YSize : 1; XSize : 24),
    (SizeName : '1x40'; YSize : 1; XSize : 40),
    (SizeName : '2x16'; YSize : 2; XSize : 16),
    (SizeName : '2x20'; YSize : 2; XSize : 20),
    (SizeName : '2x24'; YSize : 2; XSize : 24),
    (SizeName : '2x40'; YSize : 2; XSize : 40),
    (SizeName : '4x16'; YSize : 4; XSize : 16),
    (SizeName : '4x20'; YSize : 4; XSize : 20),
    (SizeName : '4x40'; YSize : 4; XSize : 40),
    (SizeName : 'Custom'; YSize : 0; XSize : 0));


const
  BaudRates: array [0..14] of Cardinal =(CBR_110, CBR_300, CBR_600, CBR_1200, CBR_2400,
    CBR_4800, CBR_9600, CBR_14400, CBR_19200, CBR_38400, CBR_56000, CBR_57600,
    CBR_115200, CBR_128000, CBR_256000);

type
  TTransitionStyle = (tsNone,tsLeftRight,tsRightLeft,tsTopBottom,tsBottomTop,tsRandomChars,tsFade);

  TScreenType = (xxNone,xxHD,xxMO,xxCF,xxHD2,xxTestDriver,xxIR,xxDLL);

  TCustomArray = array[0..7] of byte;
  TGlyphBank = array[1..8] of TCustomArray;
  TGlyphSource = (gsEmpty, gsGlobal, gsScreen);
  TGlyphSources = array[1..8] of TGlyphSource;

  TScreenSettings = Record
    enabled: Boolean;
    theme: Integer;
    TransitionStyle : TTransitionStyle;
    TransitionTime : Integer;
    showTime: Integer;
    bSticky: Boolean;
  end;

  TScreenLine = Record
    text: String;
    noscroll: Boolean;
    contNextLine: Boolean;
    center: Boolean;
    settings: TScreenSettings;
  end;

  TScreenText = array[1..MaxLines] of String;
  TActionRuleArray = array[1..MaxActions, 1..6] of String;

  TScreen = Record
    Name: String;
    line: array [1..MaxLines] of TScreenLine;
    settings: TScreenSettings;
    CustomCharacters: Array[1..8] of string;
  end;

  TPopAccount = Record
    server: String;
    user: String;
    pword: String;
    port_ssl: String;
  end;

  TBoincAccount = Record
    server: String;
    user: String;
    password: String;
  end;

  TTestDriverSettings = Record
    iStopBits: Integer;  // 1 or 2
    iParity: Integer; // 0 = none, 1 = odd, 2 = even
    sInit: String;
    sFini: String;
    sGotoLine1, sGotoLine2, sGotoLine3, sGotoLine4: String;
    sCharMap: String;
  end;

type
  TPerfSettings = record
    PerfObject: string;
    Counter: string;
    Instance: string;
    Format: integer;
    Scaling: integer;
    AliasName: string;
    Conversion, Rounding: integer;
  end;
  TPerfSettingsArray = array[1..MaxPerfCounters] of TPerfSettings;

  TRSSList = record
    Names: TStringList;
    Addresses: TStringList;
  end;

  TNetworkAddressMode = (namFixed, namDHCPv4, namDHCPv6);
  TNetworkAddressSlot = record
    Address: String;
    Mode: TNetworkAddressMode;
  end;
  TNetworkAddressBindings = array of TNetworkAddressSlot;

  TNetworkAdapterBinding = record
    AdapterGuid: String;
    LastName: String;
    AddressBindingsInitialized: Boolean;
    AddressSlots: TNetworkAddressBindings;
    PreferredAddress: Integer;
  end;
  TNetworkAdapterBindings = array[0..MaxNetworkAdapterNumber] of TNetworkAdapterBinding;

  TScreenFilter = record
    Status, Content, Theme: Integer;
    NameQuery: String;
  end;

  TConfig = class(TObject)
  private
    fScreenSize: Integer;
    P_width: Integer;
    P_height: Integer;
    uiActionsLoaded: Cardinal;
    sFileName: String;
    fLoadError: String;
    FNetworkBindings: TNetworkAdapterBindings;
    FNetworkBindingsInitialized: Boolean;
    FNetworkBindingsLock: TCriticalSection;
    FPerfSettingsLock: TCriticalSection;
    FPluginSettings: TPluginSettingsStore;
    function loadINI(UseDefaults: Boolean): Boolean;
    procedure saveINI(ReplaceExisting: Boolean);
    procedure SetScreenSize(con: Integer);
  public
    Custom_width: integer;
    Custom_Height: integer;
    AppendConfigName: boolean;
    MainFormCaption: string;
    MainFormPosTop: integer;
    MainFormPosLeft: integer;
    SettingsFormPosTop: integer;
    SettingsFormPosLeft: integer;
    SettingsFormPosHeight: integer;
    SettingsFormPosWidth: integer;
    EditFormPosTop: integer;
    EditFormPosLeft: integer;
    EditFormPosHeight: integer;
    EditFormPosWidth: integer;
    CCharFormTop: integer;
    CCharFormLeft: integer;
    CreditsFormLeft, CreditsFormTop: Integer;
    CopyFilesFormLeft, CopyFilesFormTop: Integer;
    DemoColorsFormLeft, DemoColorsFormTop: Integer;
    ShowLegacyLoader: boolean;
    DirectPluginNames: String;

    sSkinPath: String;
    sTrayIcon: String;
    LastTabIndex: Integer; // last config tab index
    LastMainTabIndex: Integer;
    LastMainTabName: String;
    ScreenFilter: TScreenFilter;
    ThemeNames: array[1..MaxThemes] of String;
    AutoConfigBackup: Boolean;
    localeFormat: TFormatSettings;
    bHideOnStartup: Boolean;
    bAutoStart, bAutoStartHide, bStartAsAdmin, bUseTaskScheduler: Boolean;
    testDriver: TTestDriverSettings;
    isUsbPalm: Boolean;
    gameServer: Array[1..MaxScreens, 1..MaxLines] of String;
    boincAccount: Array [1..maxBoincAccounts] of TBoincAccount;
    pop: Array [1..MaxEmailAccounts] of TPopAccount;
    comPort: Integer;
    baudrate: Integer;
    refreshRate: Integer;
    bootDriverDelay: Integer;
    emailPeriod: Integer;
    dllPeriod: Integer;
    scrollPeriod: Integer;
    colorOption: Integer;
    alwaysOnTop: Boolean;
    httpProxy: String;
    httpProxyPort: Integer;
    randomScreens: Boolean;
    gameRefresh: Integer;
    foldUserid: String;
    foldEnabled: Boolean;
    checkUpdates: Boolean;
    distLog: String;
    screen: Array[1..MaxScreens] of Tscreen;
    ShutdownMessage: Array[1..MaxLines] of string;
    ShutdownBacklightOff, ShutdownClearDisplay: Boolean;
    winampLocation: String;
    boincEnabled: Boolean;
    actionsArray: TActionRuleArray;
    totalactions: Integer;
    // screen settings
    xScreenType : TScreenType;
    xiMinFadeContrast: Integer;  // can only set this in config file?
    // these apply to LPT displays
    xparallelPort: Integer;
    xbHDAltAddressing: Boolean;
    xbHDKS0073Addressing: Boolean;
    xiHDTimingMultiplier: Integer;
    // these apply to Matrix displays
    xcontrast: Integer;
    xbrightness: Integer;
    xmx3Usb: Boolean;
    // these apply to Crystal Fontz displays
    xCF_contrast: Integer;
    xCF_brightness: Integer;
    xiCF_cgrom: Integer;
    // these apply to IRTrans displays
    xIR_brightness: Integer;
    xremotehost : string;
    // these apply to DLL Plugin displays
    DisplayDLLName : string;
    DisplayDLLParameters : string;
    DriverParameters: TStringList;
    DLL_Contrast: integer;
    DLL_Brightness: integer;

    SkinError: boolean;
    EmulateLCD : boolean;
    DoubleMainWindowSize: Boolean;
    EnableRemoteSend: boolean;
    MirrorRole, MirrorPort: Integer;
    MirrorName, MirrorPairCode: String;
    MirrorLocalOnly, MirrorFallback: Boolean;
    DirectEnabled, DirectLegacy, DirectDefault: Boolean;
    DirectInstanceName: String;
    ExternalScreens, ExternalThemes, ExternalPersist: Boolean;
    JsonEnabled, JsonScreens, JsonThemes, JsonPersist: Boolean;
    ExternalScreenOverride, ExternalScreenOriginal, ExternalScreenApplied: array[1..MaxScreens] of Boolean;
    RemoteSendBindIP: string;
    RemoteSendPort: string;
    RemoteSendPassword: string;
    RemoteSendUseSSL: boolean;
    ActionsTimer: integer;
    PerfSettings: TPerfSettingsArray;
    RSSList: TRSSList;
    GlobalCustomCharacters: array[1..8] of String;
    SavedCustomChars: Array[0..MaxSavedCustoms -1] of TCustomArray;
    ActionIndexCol: integer;
    ActionIfCol: integer;
    ActionVariableCol: integer;
    ActionIsCol: integer;
    ActionValueCol: integer;
    ActionThenCol: integer;
    ActionActionCol: integer;
    ActionEnabledCol: integer;
    ActionLiveValueCol, ActionCompareCol, ActionStateCol: Integer;
    ActionLogTop: integer;
    ActionLogLeft: integer;
    ActionLogHeight: integer;
    ActionLogWidth: integer;

    // Show tabs
    ShowNetStats: Boolean;
    ShowMisc: Boolean;
    ShowLCDFeatures: Boolean;
    ShowPlugins: Boolean;
    ShowCharEditor: Boolean;
    ShowPerf: Boolean;
    ShowSysinfo: Boolean;
    ShowWinamp: Boolean;
    ShowRSS: Boolean;
    ShowGameStats: Boolean;
    ShowBOINC: Boolean;
    ShowFoldingAtHome: Boolean;
    ShowEmail: Boolean;
    // tabs position
    TabsPosition: TTabPosition;
    OneBySixteenFixup: Boolean;
    Snapping: Boolean;
    ExceptionOption: integer;
    ExceptionText: string;
    // plugin demos colors
    demoColA: TColor;
    demoColB: TColor;
    demoColC: TColor;
    demoColD: TColor;
    demoColE: TColor;
    demoColF: TColor;

    procedure ResolveScreenGlyphs(Screen: Integer; out Glyphs: TGlyphBank;
      out Sources: TGlyphSources);
    procedure ResolveGlyphsForScreen(const ScreenData: TScreen; out Glyphs: TGlyphBank;
      out Sources: TGlyphSources);
    function load: Boolean;
    procedure CreateDefaults;
    procedure save;
    property LoadError: String read fLoadError;
    property ScreenSize: Integer read fScreenSize write SetScreenSize;
    property width: Integer read P_width;
    property height: Integer read P_height;
    property filename: String read sFileName write sFileName;
    property PluginSettings: TPluginSettingsStore read FPluginSettings;
    constructor Create(filename: String);
    destructor Destroy; override;
    procedure GetNetworkBindings(out Bindings: TNetworkAdapterBindings; out Initialized: Boolean);
    procedure SetNetworkBindings(const Bindings: TNetworkAdapterBindings; Initialized: Boolean);
    function GetNetworkBinding(Number: Integer): TNetworkAdapterBinding;
    function ThemeName(Number: Integer): String;
    procedure GetPerfSettings(out Settings: TPerfSettingsArray);
    procedure SetPerfSetting(Index: Integer; const Setting: TPerfSettings);
  end;

function PerfAliasError(const AliasName: String; const Settings: TPerfSettingsArray; Slot: Integer): String;
procedure RememberDriverParameters(Parameters: TStrings; const DriverName, Value: String);

function TryParseCustomGlyphRows(const Arguments: String; out Slot: Integer;
  out Glyph: TCustomArray): Boolean;
function TryParseCustomGlyphDefinition(const Definition: String; out Slot: Integer;
  out Glyph: TCustomArray): Boolean;

var
  Config: TConfig;

implementation

uses Forms, INIFiles, StrUtils, Types, Math, UWindowPlacement;

function PerfAliasError(const AliasName: String; const Settings: TPerfSettingsArray; Slot: Integer): String;
var I: Integer;
begin
  Result := '';
  if AliasName = '' then Exit;
  if (Length(AliasName) > 32) or not (AliasName[1] in ['A'..'Z', 'a'..'z', '_']) then
    Exit('Use up to 32 letters, digits or underscores, starting with a letter or underscore.');
  for I := 2 to Length(AliasName) do
    if not (AliasName[I] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) then
      Exit('Use only letters, digits or underscores in an alias.');
  for I := 1 to High(Settings) do
    if (I <> Slot) and SameText(Settings[I].AliasName, AliasName) then
      Exit('Alias already belongs to slot ' + IntToStr(I) + '.');
end;

procedure RememberDriverParameters(Parameters: TStrings; const DriverName, Value: String);
var Index: Integer;
begin
  if DriverName = '' then Exit;
  Index := Parameters.IndexOfName(DriverName);
  if Index < 0 then Parameters.Add(DriverName + '=' + Value)
  else Parameters[Index] := DriverName + '=' + Value;
end;

function TryParseCustomGlyphRows(const Arguments: String; out Slot: Integer;
  out Glyph: TCustomArray): Boolean;
var
  Parts: TStringDynArray;
  Row, Value: Integer;
begin
  Result := False;
  Parts := SplitString(Arguments, ',');
  if (Length(Parts) <> Length(Glyph) + 1) or
    not TryStrToInt(Trim(Parts[0]), Slot) or (Slot < 1) or (Slot > 8) then
    Exit;
  for Row := Low(Glyph) to High(Glyph) do
  begin
    if not TryStrToInt(Trim(Parts[Row + 1]), Value) or (Value < 0) or (Value > 255) then
      Exit;
    Glyph[Row] := Value;
  end;
  Result := True;
end;

function TryParseCustomGlyphDefinition(const Definition: String; out Slot: Integer;
  out Glyph: TCustomArray): Boolean;
const
  Prefix = '$CustomChar(';
var
  First, Last: Integer;
begin
  Result := False;
  First := Pos(Prefix, Definition);
  if First = 0 then Exit;
  Inc(First, Length(Prefix));
  Last := PosEx(')', Definition, First);
  if Last > First then
    Result := TryParseCustomGlyphRows(Copy(Definition, First, Last - First), Slot, Glyph);
end;

procedure TConfig.ResolveScreenGlyphs(Screen: Integer; out Glyphs: TGlyphBank;
  out Sources: TGlyphSources);
begin
  ResolveGlyphsForScreen(Self.screen[Screen], Glyphs, Sources);
end;

procedure TConfig.ResolveGlyphsForScreen(const ScreenData: TScreen;
  out Glyphs: TGlyphBank; out Sources: TGlyphSources);
var
  Row, Slot: Integer;
  Glyph: TCustomArray;
begin
  Glyphs := Default(TGlyphBank);
  Sources := Default(TGlyphSources);
  for Row := 1 to 8 do
    if TryParseCustomGlyphDefinition(GlobalCustomCharacters[Row], Slot, Glyph) then
    begin
      Glyphs[Slot] := Glyph;
      Sources[Slot] := gsGlobal;
    end;
  for Row := 1 to 8 do
    if TryParseCustomGlyphDefinition(ScreenData.CustomCharacters[Row], Slot, Glyph) then
    begin
      Glyphs[Slot] := Glyph;
      Sources[Slot] := gsScreen;
    end;
end;

constructor TConfig.Create(filename: String);
begin
  inherited Create;
  FNetworkBindingsLock := TCriticalSection.Create;
  FPerfSettingsLock := TCriticalSection.Create;
  FPluginSettings := TPluginSettingsStore.Create;
  DriverParameters := TStringList.Create;
  sFileName := ExpandFileName(filename);
  xiMinFadeContrast := 0;
  try
    GetLocaleFormatSettings(LOCALE_SYSTEM_DEFAULT, localeFormat);
  except
    raise ;
  end;
  RSSList.Names := TStringList.Create;
  RSSList.Addresses := TStringList.Create;
end;

destructor TConfig.Destroy;
begin
  DriverParameters.Free;
  FNetworkBindingsLock.Free;
  FPerfSettingsLock.Free;
  FPluginSettings.Free;
  RSSList.Names.Free;
  RSSList.Addresses.Free;
  inherited Destroy;
end;

procedure TConfig.GetNetworkBindings(out Bindings: TNetworkAdapterBindings;
  out Initialized: Boolean);
begin
  FNetworkBindingsLock.Enter;
  try
    Bindings := FNetworkBindings;
    Initialized := FNetworkBindingsInitialized;
  finally
    FNetworkBindingsLock.Leave;
  end;
end;

procedure TConfig.SetNetworkBindings(const Bindings: TNetworkAdapterBindings;
  Initialized: Boolean);
begin
  FNetworkBindingsLock.Enter;
  try
    FNetworkBindings := Bindings;
    FNetworkBindingsInitialized := Initialized;
  finally
    FNetworkBindingsLock.Leave;
  end;
end;

function TConfig.GetNetworkBinding(Number: Integer): TNetworkAdapterBinding;
begin
  if (Number < Low(FNetworkBindings)) or (Number > High(FNetworkBindings)) then
    raise ERangeError.Create('Network adapter number out of range');
  FNetworkBindingsLock.Enter;
  try
    Result := FNetworkBindings[Number];
  finally
    FNetworkBindingsLock.Leave;
  end;
end;

function TConfig.ThemeName(Number: Integer): String;
begin
  Result := '';
  if (Number >= 1) and (Number <= MaxThemes) then Result := ThemeNames[Number];
end;

procedure TConfig.GetPerfSettings(out Settings: TPerfSettingsArray);
begin
  FPerfSettingsLock.Enter;
  try
    Settings := PerfSettings;
  finally
    FPerfSettingsLock.Leave;
  end;
end;

procedure TConfig.SetPerfSetting(Index: Integer; const Setting: TPerfSettings);
begin
  if (Index < 1) or (Index > MaxPerfCounters) then Exit;
  FPerfSettingsLock.Enter;
  try
    if PerfAliasError(Setting.AliasName, PerfSettings, Index) <> '' then
      raise Exception.Create(PerfAliasError(Setting.AliasName, PerfSettings, Index));
    PerfSettings[Index] := Setting;
  finally
    FPerfSettingsLock.Leave;
  end;
end;

procedure TConfig.SetScreenSize(con: Integer);
begin
  Custom_width := EnsureRange(Custom_width, 1, MaxCols);
  Custom_height := EnsureRange(Custom_height, 1, MaxLines);
  fScreenSize := EnsureRange(con, 1, MaxScreenSizes);
  if ScreenSizes[fScreenSize].XSize >0 then
    P_width := ScreenSizes[fScreenSize].XSize
  else
    P_width := Custom_width;

  if ScreenSizes[fScreenSize].YSize >0 then
    P_height := ScreenSizes[fScreenSize].YSize
  else
    P_height := Custom_height;
end;

function TConfig.load: Boolean;
begin
  fLoadError := '';
  try
    if not FileExists(sFileName) then
      raise EInOutError.Create('The configuration file could not be found or accessed.');
    Result := loadINI(False);
  except
    on E: Exception do
    begin
      fLoadError := E.Message;
      Result := False;
    end;
  end;
end;

procedure TConfig.CreateDefaults;
begin
  loadINI(True);
  saveINI(False);
end;

procedure TConfig.save;
begin
  saveINI(True);
end;

function TConfig.loadINI(UseDefaults: Boolean): Boolean;
var
  initfile: TINIFile;
  ActionsCount, MailCount, ScreenCount, LineCount, boincAccountsCount, i, j: Integer;
  sScreen, sLine, sPOPAccount, sGameLine, s: String;
  iTemp: Integer;
  CCharSplit: Array of String;
  AddressCount, AddressNumber: Integer;
  AddressKey, AddressMode: String;
  AdapterBindings: TNetworkAdapterBindings;
  BindingsInitialized: Boolean;
begin
  // TIniFile strips quotes as expected by existing LCD Smartie configurations.
  if UseDefaults then
    initfile := TIniFile.Create('')
  else
    initfile := TIniFile.Create(sFileName);
  try
    if not UseDefaults then
    begin
      if initfile.ValueExists('Versions', 'ConfigFileFormat') then
      begin
        if not (initfile.ValueExists('General Settings', 'Size') and
                initfile.SectionExists('Communication Settings') and
                initfile.SectionExists('Screen 01')) then
          raise EInOutError.Create('The LCD Smartie configuration is incomplete.');
      end
      else if not (initfile.ValueExists('General Settings', 'Size') or
                   initfile.ValueExists('Communication Settings', 'DisplayDLLName') or
                   initfile.ValueExists('Screen 01', 'Enabled') or
                   initfile.ValueExists('Screen 01', 'Text01')) then
        raise EInOutError.Create('No LCD Smartie settings were found.');
    end;
  BindingsInitialized := initfile.ReadBool('Network Adapters', 'Initialized', False);
  AdapterBindings := Default(TNetworkAdapterBindings);
  for i := Low(AdapterBindings) to High(AdapterBindings) do
  begin
    AdapterBindings[i].AdapterGuid := initfile.ReadString('Network Adapters', 'GUID' + IntToStr(i), '');
    AdapterBindings[i].LastName := initfile.ReadString('Network Adapters', 'Name' + IntToStr(i), '');
    if AdapterBindings[i].AdapterGuid <> '' then
    begin
      BindingsInitialized := True;
      AddressKey := IntToStr(i);
      if SameText(AdapterBindings[i].AdapterGuid,
        initfile.ReadString('Network Adapter Addresses', 'GUID' + AddressKey, '')) then
      begin
        AdapterBindings[i].AddressBindingsInitialized :=
          initfile.ReadBool('Network Adapter Addresses', 'Initialized' + AddressKey, False);
        AddressCount := initfile.ReadInteger('Network Adapter Addresses', 'Count' + AddressKey, 0);
        if (AddressCount < 0) or (AddressCount > MaxNetworkAddressNumber) then AddressCount := 0;
        SetLength(AdapterBindings[i].AddressSlots, AddressCount);
        for AddressNumber := 1 to AddressCount do
        begin
          AdapterBindings[i].AddressSlots[AddressNumber - 1].Address :=
            initfile.ReadString('Network Adapter Addresses',
              'IP' + AddressKey + '_' + IntToStr(AddressNumber), '');
          AddressMode := initfile.ReadString('Network Adapter Addresses',
            'Mode' + AddressKey + '_' + IntToStr(AddressNumber), '');
          if SameText(AddressMode, 'DHCPv4') then
            AdapterBindings[i].AddressSlots[AddressNumber - 1].Mode := namDHCPv4
          else if SameText(AddressMode, 'DHCPv6') then
            AdapterBindings[i].AddressSlots[AddressNumber - 1].Mode := namDHCPv6;
        end;
        AdapterBindings[i].PreferredAddress :=
          initfile.ReadInteger('Network Adapter Addresses', 'Preferred' + AddressKey, 0);
        if (AdapterBindings[i].PreferredAddress < 0) or
          (AdapterBindings[i].PreferredAddress > MaxNetworkAddressNumber) then
          AdapterBindings[i].PreferredAddress := 0;
      end;
    end;
  end;
  SetNetworkBindings(AdapterBindings, BindingsInitialized);
  AppendConfigName := initfile.readbool('General Settings', 'AppendConfigName', false);
  MainFormCaption := initfile.ReadString('General Settings', 'MainFormCaption', '');
  MainFormPosTop := initfile.ReadInteger('General Settings', 'MainFormPosTop', 200);
  MainFormPosLeft := initfile.ReadInteger('General Settings', 'MainFormPosLeft', 200);
  SettingsFormPosTop := initfile.ReadInteger('General Settings', 'SettingsFormPosTop', 500);
  SettingsFormPosLeft := initfile.ReadInteger('General Settings', 'SettingsFormPosLeft', 500);
  SettingsFormPosHeight := initfile.ReadInteger('General Settings', 'SettingsFormPosHeight', 650);
  SettingsFormPosWidth := initfile.ReadInteger('General Settings', 'SettingsFormPosWidth', 1480);
  if initfile.ReadInteger('General Settings', 'SetupNameLayoutVersion', 0) = 0 then
    SettingsFormPosWidth := Max(1480, SettingsFormPosWidth);
  EditFormPosTop := initfile.ReadInteger('General Settings', 'EditFormPosTop', 600);
  EditFormPosLeft := initfile.ReadInteger('General Settings', 'EditFormPosLeft', 600);
  EditFormPosHeight := initfile.ReadInteger('General Settings', 'EditFormPosHeight', 177);
  EditFormPosWidth := initfile.ReadInteger('General Settings', 'EditFormPosWidth', 366);

  sSkinPath := initfile.ReadString('General Settings', 'SkinPath', 'default');
  //sSkinPath := IncludeTrailingPathDelimiter(sSkinPath);

  sTrayIcon := initfile.ReadString('General Settings', 'TrayIcon', 'default for this skin');


  LastTabIndex := initfile.ReadInteger('General Settings', 'LastTab', 0);
  LastMainTabIndex := initfile.ReadInteger('General Settings', 'LastMainTab', 0);
  LastMainTabName := initfile.ReadString('General Settings', 'LastMainTabName', '');
  ScreenFilter.Status := EnsureRange(initfile.ReadInteger('Screen Filter', 'Status', 0), 0, 2);
  ScreenFilter.Content := EnsureRange(initfile.ReadInteger('Screen Filter', 'Content', 0), 0, 2);
  ScreenFilter.Theme := EnsureRange(initfile.ReadInteger('Screen Filter', 'Theme', 0), 0, MaxThemes);
  ScreenFilter.NameQuery := initfile.ReadString('Screen Filter', 'Name', '');
  for iTemp := 1 to MaxThemes do
    ThemeNames[iTemp] := initfile.ReadString('Theme Names', Format('Theme%.2d', [iTemp]), '');
  AutoConfigBackup := initfile.ReadBool('General Settings', 'AutoConfigBackup', True);

  baudrate := initfile.ReadInteger('Communication Settings', 'Baudrate', 8);
  comPort := initfile.ReadInteger('Communication Settings', 'COMPort', 1);

  iTemp := initfile.ReadInteger('Communication Settings', 'USBPalm', -1);
  if (iTemp <> -1) then
  begin
    isUsbPalm := (iTemp > 0);
  end
  else
  begin
    // If they were using a previous version then this value was used for USB Palms
    isUsbPalm :=
      (initfile.ReadString('Communication Settings', 'USBPalmDevice', '') <> '');
  end;

  xparallelPort := initfile.ReadInteger('Communication Settings',
    'ParallelPort', 888);

  xmx3Usb := initFile.ReadBool('Communication Settings', 'MX3USB', false);

  xbHDAltAddressing := initFile.ReadBool('Communication Settings',
   'HDAlternativeAddressing', false);
  xbHDKS0073Addressing := initFile.ReadBool('Communication Settings',
   'HDKS0073Addressing', false);
  xiHDTimingMultiplier := initFile.ReadInteger('Communication Settings',
   'HDTimingMultiplier', 1);

  refreshRate := Max(1, initfile.ReadInteger('General Settings', 'RefreshRate', 75));
  winampLocation := initfile.ReadString('General Settings', 'WinAmpLocation',
    'C:\Program Files\Winamp\winamp.exe');

  bootDriverDelay := initfile.ReadInteger('General Settings',
    'BootDriverDelay', 3);

  boincEnabled := initfile.ReadBool('General Settings', 'boincEnabled', false);

  for ScreenCount := 1 to MaxScreens do
  begin
    sScreen := 'Screen ' + Format('%.2u', [ScreenCount], localeFormat);
    screen[ScreenCount].Name := initFile.ReadString(sScreen, 'Name', '');
    ExternalScreenOverride[ScreenCount] := False;
    screen[ScreenCount].settings.enabled  := initFile.ReadBool(sScreen, 'Enabled', false);
    screen[ScreenCount].settings.theme := EnsureRange(initFile.ReadInteger(sScreen, 'Theme', 1), 1, MaxThemes)-1;
    screen[ScreenCount].settings.showTime := EnsureRange(initFile.ReadInteger(sScreen, 'ShowTime', 10), 1, High(Integer) div 1000);
    screen[ScreenCount].settings.bSticky := initFile.ReadBool(sScreen, 'Sticky', false);

    // Prefer current keys, with the old Interaction names as a fallback.
    iTemp := initFile.ReadInteger(sScreen, 'InteractionTime', 20);
    screen[ScreenCount].settings.TransitionTime := EnsureRange(
      initFile.ReadInteger(sScreen, 'TransitionTime', iTemp), 1, High(Integer) div 100);
    iTemp := initFile.ReadInteger(sScreen, 'Interaction', 1);
    iTemp := initFile.ReadInteger(sScreen, 'TransitionStyle', iTemp);
    if not (iTemp in [Ord(Low(TTransitionStyle))..Ord(High(TTransitionStyle))]) then iTemp := Ord(tsNone);
    screen[ScreenCount].settings.TransitionStyle := TTransitionStyle(iTemp);

    for LineCount := 1 to MaxLines do
    begin
      sLine := Format('%.2u', [LineCount], localeFormat);
      screen[ScreenCount].line[LineCount].text := initFile.ReadString(sScreen, 'Text' + sLine, '');
      screen[ScreenCount].line[LineCount].noscroll := initFile.ReadBool(sScreen, 'NoScroll' + sLine,
        true);
      screen[ScreenCount].line[LineCount].contNextLine := initFile.ReadBool(sScreen,
        'ContinueNextLine' + sLine, false);
      screen[ScreenCount].line[LineCount].center := initFile.ReadBool(sScreen, 'Center' + sLine,
        false);
    end;
    for i := 1 to 8 do
      screen[ScreenCount].CustomCharacters[i] := initFile.ReadString(sScreen, 'CustomCharacters' + inttostr(i), '');
  end;

  distLog := initfile.ReadString('General Settings', 'DistLog', 'C:\repllog.txt');
  emailPeriod := EnsureRange(initfile.ReadInteger('General Settings', 'EmailPeriod', 10), 1, High(Integer) div 60000);
  dllPeriod := Max(1, initfile.ReadInteger('General Settings', 'DLLPeriod', 250));
  scrollPeriod := Max(1, initfile.ReadInteger('General Settings', 'ScrollPeriod', 200));

  alwaysOnTop := initFile.ReadBool('General Settings', 'AlwaysOnTop', false);

  httpProxy := initFile.ReadString('Communication Settings', 'HTTPProxy', '');
  httpProxyPort := initFile.ReadInteger('Communication Settings',
    'HTTPProxyPort', 8080);
  xremotehost := initFile.ReadString('Communication Settings', 'RemoteHost', 'localhost');
  DisplayDLLName := initFile.ReadString('Communication Settings', 'DisplayDLLName', '');
  DisplayDLLParameters := initFile.ReadString('Communication Settings', 'DisplayDLLParameters', 'COM1,9600,8,N,1');
  DriverParameters.Clear;
  initFile.ReadSectionValues('Display Driver Parameters', DriverParameters);
  if DisplayDLLName <> '' then
    RememberDriverParameters(DriverParameters, DisplayDLLName, DisplayDLLParameters);


  xScreenType := TScreenType(EnsureRange(initFile.ReadInteger('General Settings', 'LCDType', 0), Ord(Low(TScreenType)), Ord(High(TScreenType))));

  // Readonly settings - not set at all.
{
  if (ScreenType = stTestDriver) then
  begin
    testDriver.iStopBits := initFile.ReadInteger('Test Driver', 'StopBits', 1);
    testDriver.iParity := initFile.ReadInteger('Test Driver', 'Parity', 0);
    testDriver.sInit := initFile.ReadString('Test Driver', 'Init', '');
    testDriver.sFini := initFile.ReadString('Test Driver', 'Fini', '');
    testDriver.sGotoLine1 := initFile.ReadString('Test Driver', 'GotoLine1', '');
    testDriver.sGotoLine2 := initFile.ReadString('Test Driver', 'GotoLine2', '');
    testDriver.sGotoLine3 := initFile.ReadString('Test Driver', 'GotoLine3', '');
    testDriver.sGotoLine4 := initFile.ReadString('Test Driver', 'GotoLine4', '');
    testDriver.sCharMap := initFile.ReadString('Test Driver', 'CharMap', '');
  end;
}
  // keep the next two lines before SetScreenSize()
  Custom_width := initFile.ReadInteger('General Settings', 'CustomWidth', 10);
  Custom_height := initFile.ReadInteger('General Settings', 'CustomHeight', 5);
  s := initfile.ReadString('General Settings', 'Size', '11');
  if not TryStrToInt(s, iTemp) or (iTemp < 1) or (iTemp > MaxScreenSizes) then
    raise EInOutError.Create('Invalid LCD size in the configuration.');
  SetScreenSize(iTemp);

  xcontrast := initFile.ReadInteger('General Settings', 'Contrast', 88);
  xbrightness := initFile.ReadInteger('General Settings', 'Brightness', 26);

  xCF_contrast := initFile.ReadInteger('General Settings', 'CFContrast', 66);
  xCF_brightness := initFile.ReadInteger('General Settings', 'CFBrightness',
    61);
  xiCF_cgrom := initFile.ReadInteger('General Settings', 'CFCGRomVersion', 2);
  xiMinFadeContrast := initFile.ReadInteger('General Settings', 'MinFadeContrast',
    0);

  xIR_brightness := initFile.ReadInteger('General Settings', 'IRBrightness', 3);

  DLL_contrast := EnsureRange(initFile.ReadInteger('General Settings', 'DLLContrast', 127), 0, 255);
  DLL_brightness := EnsureRange(initFile.ReadInteger('General Settings', 'DLLBrightness',127), 0, 255);

  randomScreens := initFile.ReadBool('General Settings', 'RandomScreens',
    false);

  foldUserid := initFile.ReadString('General Settings', 'FoldUserid',
    '1437');
  foldEnabled := initFile.ReadBool('General Settings', 'FoldEnabled',
    false);
  gameRefresh := EnsureRange(initFile.ReadInteger('General Settings', 'GameRefresh', 1), 1, High(Integer) div 60000);

  checkUpdates := initFile.ReadBool('General Settings', 'CheckUpdates', true);

  colorOption := EnsureRange(initFile.ReadInteger('General Settings', 'ColorOption', 4), 0, 5);

  ShutdownBacklightOff := initFile.ReadBool('General Settings', 'ShutdownBacklightOff', True);
  ShutdownClearDisplay := initFile.ReadBool('General Settings', 'ShutdownClearDisplay', False);
  bHideOnStartup := initFile.ReadBool('General Settings', 'HideOnStartup', false);
  bAutoStart := initFile.ReadBool('General Settings', 'AutoStart', false);
  bAutoStartHide := initFile.ReadBool('General Settings', 'AutoStartHidden', false);
  bStartAsAdmin :=  initFile.ReadBool('General Settings', 'StartAsAdmin', false);
  bUseTaskScheduler :=  initFile.ReadBool('General Settings', 'AutoStartUseTaskScheduler', false);


  EmulateLCD := initFile.ReadBool('General Settings', 'EmulateLCD', false);
  DoubleMainWindowSize := initFile.ReadBool('General Settings', 'DoubleMainWindowSize', False);

  for LineCount := 1 to MaxLines do
  begin
    ShutdownMessage[LineCount] := initFile.ReadString('General Settings' , 'ShutdownLine' + IntToStr(LineCount) , '');
  end;


  // Pop accounts + ssl
  for MailCount := 1 to MaxEmailAccounts do
  begin
    sPOPAccount := Format('%.2u', [MailCount], localeFormat);
    pop[MailCount].server := initFile.ReadString('POP Accounts', 'Server' +
      sPOPAccount, '');
    pop[MailCount].user := initFile.ReadString('POP Accounts', 'User' + sPOPAccount,
      '');
    pop[MailCount].pword := initFile.ReadString('POP Accounts', 'Password' +
      sPOPAccount, '');
    pop[MailCount].port_ssl := initFile.ReadString('POP Accounts', 'Port_ssl' +
      sPOPAccount, '');
  end;


  // Load Game server list.
  for ScreenCount := 1 to MaxScreens do
  begin
    for LineCount := 1 to MaxLines do
    begin
      sGameLine := 'GameServer' + Format('%.2u', [ScreenCount], localeFormat) + '-'
        + Format('%.2u', [LineCount], localeFormat);
      gameServer[ScreenCount, LineCount] := initfile.ReadString('Game Servers', sGameLine, '');
    end;
  end;

  for boincAccountsCount := 1 to maxBoincAccounts do
  begin
    boincAccount[boincAccountsCount].server := initfile.ReadString('Boinc Servers', 'Server'+Format('%.2u', [boincAccountsCount], localeFormat), '');
    boincAccount[boincAccountsCount].user := initfile.ReadString('Boinc Servers', 'User'+Format('%.2u', [boincAccountsCount], localeFormat), '');
    boincAccount[boincAccountsCount].password := initfile.ReadString('Boinc Servers', 'Password'+Format('%.2u', [boincAccountsCount], localeFormat), '');
  end;

  // Load Actions
  ActionIndexCol := initFile.ReadInteger('Actions', 'ActionIndexCol', 20);
  ActionIfCol := initFile.ReadInteger('Actions', 'ActionIfCol', 20);
  ActionVariableCol := initFile.ReadInteger('Actions', 'ActionVariableCol', 205);
  ActionIsCol := initFile.ReadInteger('Actions', 'ActionIsCol', 40);
  ActionValueCol := initFile.ReadInteger('Actions', 'ActionValueCol', 46);
  ActionThenCol := initFile.ReadInteger('Actions', 'ActionThenCol', 36);
  ActionActionCol := initFile.ReadInteger('Actions', 'ActionActionCol', 165);
  ActionEnabledCol := initFile.ReadInteger('Actions', 'ActionEnabledCol', 60);
  ActionLiveValueCol := initFile.ReadInteger('Actions', 'ActionLiveValueCol', 100);
  ActionCompareCol := initFile.ReadInteger('Actions', 'ActionCompareCol', 74);
  ActionStateCol := initFile.ReadInteger('Actions', 'ActionStateCol', 120);

  totalactions := 0;
  actionsArray := Default(TActionRuleArray);
  for ActionsCount := 1 to MaxActions do
  begin
    s := 'Action' + Format('%.2u', [ActionsCount], localeFormat);
    actionsArray[ActionsCount, 1] := initfile.ReadString('Actions', s + 'Variable', '');
    if actionsArray[ActionsCount, 1] = '' then Break;
    actionsArray[ActionsCount, 2] := initfile.ReadString('Actions', s + 'Condition', '0');
    actionsArray[ActionsCount, 3] := initfile.ReadString('Actions', s + 'ConditionValue', '');
    actionsArray[ActionsCount, 4] := initfile.ReadString('Actions', s + 'Action', '');
    actionsArray[ActionsCount, 5] := initfile.ReadString('Actions', s + 'Enabled', 'True');
    actionsArray[ActionsCount, 6] := initfile.ReadString('Actions', s + 'CompareMode', 'Auto');
    totalactions := ActionsCount;
  end;
  uiActionsLoaded := totalactions;

  // remote screen
  EnableRemoteSend := initFile.ReadBool('General Settings', 'EnableRemoteSend', false);
  MirrorRole := EnsureRange(initFile.ReadInteger('Remote Display', 'Role', 0), 0, 2);
  MirrorPort := EnsureRange(initFile.ReadInteger('Remote Display', 'Port', 6089), 1, 65535);
  MirrorName := initFile.ReadString('Remote Display', 'Name', GetEnvironmentVariable('COMPUTERNAME'));
  MirrorLocalOnly := initFile.ReadBool('Remote Display', 'LocalOnly', False);
  MirrorFallback := initFile.ReadBool('Remote Display', 'FallbackToLocal', False);
  DirectEnabled := initFile.ReadBool('External Application Control', 'Enabled', False);
  DirectLegacy := DirectEnabled;
  ExternalScreens := initFile.ReadBool('External Application Control', 'AllowScreens', False);
  ExternalThemes := initFile.ReadBool('External Application Control', 'AllowThemes', False);
  ExternalPersist := initFile.ReadBool('External Application Control', 'SaveScreens', False);
  JsonEnabled := initFile.ReadBool('External Application JSON', 'Enabled', False);
  JsonScreens := initFile.ReadBool('External Application JSON', 'AllowScreens', False);
  JsonThemes := initFile.ReadBool('External Application JSON', 'AllowThemes', False);
  JsonPersist := initFile.ReadBool('External Application JSON', 'SaveScreens', False);
  DirectDefault := initFile.ReadBool('Direct Control', 'DefaultTarget', True);
  DirectInstanceName := initFile.ReadString('Direct Control', 'InstanceName', '');
  RemoteSendBindIP := initFile.ReadString('General Settings', 'RemoteSendBindIP', '0.0.0.0');
  RemoteSendPort := initFile.ReadString('General Settings', 'RemoteSendPort', '6088');
  RemoteSendPassword := initFile.ReadString('General Settings', 'RemoteSendPassword', 'password1234');
  RemoteSendUseSSL := initFile.ReadBool('General Settings', 'RemoteSendUseSSL', false);
  ActionsTimer := Max(150, initFile.ReadInteger('General Settings', 'ActionsTimer', 250));

  for i := 1 to MaxPerfCounters do
  begin
    PerfSettings[i].PerfObject := initfile.ReadString('PerfSettings', 'PerfObject'+Format('%.2u', [i], localeFormat), '');
    PerfSettings[i].Counter := initfile.ReadString('PerfSettings', 'Counter'+Format('%.2u', [i], localeFormat), '');
    PerfSettings[i].Instance := initfile.ReadString('PerfSettings', 'Instance'+Format('%.2u', [i], localeFormat), '');
    PerfSettings[i].Format := initfile.ReadInteger('PerfSettings', 'Format'+Format('%.2u', [i], localeFormat), 0);
    PerfSettings[i].Scaling := initfile.ReadInteger('PerfSettings', 'Scaling'+Format('%.2u', [i], localeFormat), 0);
    PerfSettings[i].AliasName := Trim(initfile.ReadString('PerfSettings', 'Alias'+Format('%.2u', [i], localeFormat), ''));
    PerfSettings[i].Conversion := EnsureRange(initfile.ReadInteger('PerfSettings', 'Conversion'+Format('%.2u', [i], localeFormat), 0), 0, 10);
    PerfSettings[i].Rounding := EnsureRange(initfile.ReadInteger('PerfSettings', 'Rounding'+Format('%.2u', [i], localeFormat), 0), 0, 7);
  end;
  // Resolve malformed or duplicate aliases in manually edited INIs in slot order.
  for i := MaxPerfCounters downto 1 do
  begin
    if (PerfSettings[i].PerfObject = '') or (PerfSettings[i].Counter = '') or
      (PerfAliasError(PerfSettings[i].AliasName, PerfSettings, i) <> '') then
      PerfSettings[i].AliasName := '';
  end;

  RSSList.Names.Clear;
  RSSList.Addresses.Clear;
  initfile.ReadSection('RSS', RSSList.Names);

  if RSSList.Names.Count = 0 then
  begin
    RSSList.Names.Add('BBC World News');
    RSSList.Names.Add('BBC UK News');
    RSSList.Names.Add('Tweakers.net headlines (Dutch)');
    RSSList.Names.Add('The Register headlines');
    RSSList.Names.Add('Slashdot');
    RSSList.Names.Add('Wired News');
    RSSList.Names.Add('Latest LCD Smartie News');
    RSSList.Names.Add('Latest PalmOrb News');
    RSSList.Names.Add('BBC News business');
    RSSList.Names.Add('The Washington Post business');
    RSSList.Names.Add('Yahoo! entertainment');
    RSSList.Names.Add('New York Times health');
    RSSList.Names.Add('New York Times sports');
    RSSList.Names.Add('Volkskrant economie (Dutch)');
    RSSList.Names.Add('3voor12 (Dutch)');
    RSSList.Names.Add('Algemeen Dagblad (Dutch)');

    RSSList.Addresses.Add('https://news.bbc.co.uk/rss/newsonline_uk_edition/world/rss091.xml');
    RSSList.Addresses.Add('https://news.bbc.co.uk/rss/newsonline_uk_edition/uk/rss091.xml');
    RSSList.Addresses.Add('https://feeds.feedburner.com/tweakers/mixed');
    RSSList.Addresses.Add('https://www.theregister.com/headlines.rss');
    RSSList.Addresses.Add('http://rss.slashdot.org/Slashdot/slashdot');
    RSSList.Addresses.Add('https://www.wired.com/feed/rss');
    RSSList.Addresses.Add('https://sourceforge.net/p/lcdsmartie/news/feed');
    RSSList.Addresses.Add('https://sourceforge.net/p/palmorb/news/feed');
    RSSList.Addresses.Add('https://news.bbc.co.uk/rss/newsonline_world_edition/business/rss091.xml');
    RSSList.Addresses.Add('https://www.washingtonpost.com/wp-srv/business/rssheadlines.xml');
    RSSList.Addresses.Add('https://news.yahoo.com/rss/entertainment');
    RSSList.Addresses.Add('https://www.nytimes.com/services/xml/rss/nyt/Health.xml');
    RSSList.Addresses.Add('https://rss.nytimes.com/services/xml/rss/nyt/Sports.xml');
    RSSList.Addresses.Add('https://www.volkskrant.nl/economie/rss.xml');
    RSSList.Addresses.Add('https://rs.vpro.nl/v3/api/feeds/3voor12/section/3voor12%20Landelijk');
    RSSList.Addresses.Add('https://www.ad.nl/home/rss.xml');
  end
  else
  for i := 0 to RSSList.Names.Count - 1 do
    RSSList.Addresses.Add(initfile.ReadString('RSS', RSSList.Names[i], ''));

  for i := 1 to 8 do
    GlobalCustomCharacters[i] := initfile.ReadString('Global Custom Characters',
      'Slot' + IntToStr(i), DefaultGlobalGlyphs[i]);

  for i := 0 to MaxSavedCustoms -1 do
  begin
    s := initfile.ReadString('Saved Custom Characters', inttostr(i), '0 0 0 0 0 0 0 0');
    CCharSplit := SplitString(s, ' ');
    SavedCustomChars[i] := Default(TCustomArray);
    for j := 0 to Min(7, High(CCharSplit)) do
      if TryStrToInt(CCharSplit[j], iTemp) then
        SavedCustomChars[i][j] := EnsureRange(iTemp, 0, 31);
  end;

  SkinError := initFile.ReadBool('General Settings', 'SkinError', false);

  ShowNetStats := initfile.ReadBool('General Settings', 'ShowNetStats', True);
  ShowMisc := initfile.ReadBool('General Settings', 'ShowMisc', True);
  ShowLCDFeatures := initfile.ReadBool('General Settings', 'ShowLCDFeatures', True);
  ShowPlugins := initfile.ReadBool('General Settings', 'ShowPlugins', True);
  ShowCharEditor := initfile.ReadBool('General Settings', 'ShowCharEditor', True);
  ShowPerf := initfile.ReadBool('General Settings', 'ShowPerf', True);
  ShowSysinfo := initfile.ReadBool('General Settings', 'ShowSysinfo', True);
  ShowWinamp := initfile.ReadBool('General Settings', 'ShowWinamp', True);
  ShowRSS := initfile.ReadBool('General Settings', 'ShowRSS', True);
  ShowGameStats := initfile.ReadBool('General Settings', 'ShowGameStats', True);
  ShowBOINC := initfile.ReadBool('General Settings', 'ShowBOINC', True);
  ShowFoldingAtHome := initfile.ReadBool('General Settings', 'ShowFoldingAtHome', True);
  ShowEmail := initfile.ReadBool('General Settings', 'ShowEmail', True);

  TabsPosition := TTabPosition(EnsureRange(initfile.ReadInteger('General Settings', 'TabsPosition', 3), Ord(Low(TTabPosition)), Ord(High(TTabPosition))));

  ActionLogTop := initfile.ReadInteger('General Settings', 'ActionLogTop', UnsetWindowPosition);
  ActionLogLeft := initfile.ReadInteger('General Settings', 'ActionLogLeft', UnsetWindowPosition);
  ActionLogHeight := initfile.ReadInteger('General Settings', 'ActionLogHeight', 480);
  ActionLogWidth := initfile.ReadInteger('General Settings', 'ActionLogWidth', 1080);

  CCharFormTop := initfile.ReadInteger('General Settings', 'CCharFormTop', UnsetWindowPosition);
  CCharFormLeft := initfile.ReadInteger('General Settings', 'CCharFormLeft', UnsetWindowPosition);
  if not initfile.ReadBool('Window Positions', 'GlyphPositionSaved', False) and
    (CCharFormTop = 0) and (CCharFormLeft = 0) then
    CCharFormLeft := UnsetWindowPosition;
  CreditsFormLeft := initfile.ReadInteger('Window Positions', 'CreditsLeft', UnsetWindowPosition);
  CreditsFormTop := initfile.ReadInteger('Window Positions', 'CreditsTop', UnsetWindowPosition);
  CopyFilesFormLeft := initfile.ReadInteger('Window Positions', 'CopyFilesLeft', UnsetWindowPosition);
  CopyFilesFormTop := initfile.ReadInteger('Window Positions', 'CopyFilesTop', UnsetWindowPosition);
  DemoColorsFormLeft := initfile.ReadInteger('Window Positions', 'DemoColorsLeft', UnsetWindowPosition);
  DemoColorsFormTop := initfile.ReadInteger('Window Positions', 'DemoColorsTop', UnsetWindowPosition);

  OneBySixteenFixup := initfile.ReadBool('General Settings', 'OneBySixteenFixup', False);
  ShowLegacyLoader := initfile.ReadBool('General Settings', 'ShowLegacyLoader', False);
  Snapping := initfile.ReadBool('General Settings', 'Snapping', False);
  ExceptionOption := EnsureRange(initfile.ReadInteger('General Settings', 'ExceptionOption', 0), 0, 2);
  ExceptionText := initFile.ReadString('General Settings', 'ExceptionText', 'ExExEx');

  demoColA := StringToColor(initfile.ReadString('Plugin Demo Colors', 'demoColA', '$002B9AAE'));
  demoColB := StringToColor(initfile.ReadString('Plugin Demo Colors', 'demoColB', '$00F5872C'));
  demoColC := StringToColor(initfile.ReadString('Plugin Demo Colors', 'demoColC', '$001FC727'));
  demoColD := StringToColor(initfile.ReadString('Plugin Demo Colors', 'demoColD', '$004A4AFF'));
  demoColE := StringToColor(initfile.ReadString('Plugin Demo Colors', 'demoColE', '$005ED6DF'));
  demoColF := StringToColor(initfile.ReadString('Plugin Demo Colors', 'demoColF', '$00C2F8C2'));

  FPluginSettings.LoadFromIni(initfile);
  Result := True;
  finally
    initfile.Free;
  end;
end;


// save configuration
procedure TConfig.saveINI(ReplaceExisting: Boolean);
var
  initfile : TMemINIFile;
  sScreen, sLine, sPOPAccount, sGameLine, tempStr: String;
  ActionsCount, MailCount, ScreenCount, LineCount, boincAccountsCount, i: Integer;
  sPrefix, TempName: String;
  TempBuffer: array[0..MAX_PATH] of WideChar;
  WideDir, WideTemp, WideTarget: UnicodeString;
  MoveFlags: DWORD;
  AddressNumber: Integer;
  AddressKey: String;
  AdapterBindings: TNetworkAdapterBindings;
  BindingsInitialized: Boolean;
begin
  initfile := TMemIniFile.Create(sFileName);
  TempName := '';
  try

  GetNetworkBindings(AdapterBindings, BindingsInitialized);
  initfile.EraseSection('Network Adapters');
  initfile.EraseSection('Network Adapter Addresses');
  if BindingsInitialized then
  begin
    initfile.WriteBool('Network Adapters', 'Initialized', True);
    for i := Low(AdapterBindings) to High(AdapterBindings) do
      if AdapterBindings[i].AdapterGuid <> '' then
      begin
        initfile.WriteString('Network Adapters', 'GUID' + IntToStr(i), AdapterBindings[i].AdapterGuid);
        initfile.WriteString('Network Adapters', 'Name' + IntToStr(i), AdapterBindings[i].LastName);
        if AdapterBindings[i].AddressBindingsInitialized then
        begin
          AddressKey := IntToStr(i);
          initfile.WriteString('Network Adapter Addresses', 'GUID' + AddressKey, AdapterBindings[i].AdapterGuid);
          initfile.WriteBool('Network Adapter Addresses', 'Initialized' + AddressKey, True);
          initfile.WriteInteger('Network Adapter Addresses', 'Preferred' + AddressKey, AdapterBindings[i].PreferredAddress);
          initfile.WriteInteger('Network Adapter Addresses', 'Count' + AddressKey, Length(AdapterBindings[i].AddressSlots));
          for AddressNumber := 1 to Length(AdapterBindings[i].AddressSlots) do
            case AdapterBindings[i].AddressSlots[AddressNumber - 1].Mode of
              namFixed:
                if AdapterBindings[i].AddressSlots[AddressNumber - 1].Address <> '' then
                  initfile.WriteString('Network Adapter Addresses', 'IP' + AddressKey + '_' +
                    IntToStr(AddressNumber), AdapterBindings[i].AddressSlots[AddressNumber - 1].Address);
              namDHCPv4:
                initfile.WriteString('Network Adapter Addresses', 'Mode' + AddressKey + '_' +
                  IntToStr(AddressNumber), 'DHCPv4');
              namDHCPv6:
                initfile.WriteString('Network Adapter Addresses', 'Mode' + AddressKey + '_' +
                  IntToStr(AddressNumber), 'DHCPv6');
            end;
        end;
      end;
  end;

  initfile.WriteString('Versions', 'ConfigFileFormat',
    sMyConfigFileFormatVersion);
  initfile.WriteString('Versions', 'ScreenTextSyntax',
    sMyScreenTextSyntaxVersion);
  initfile.WriteBool('General Settings', 'AppendConfigName', AppendConfigName);
  initfile.WriteString('General Settings', 'MainFormCaption', MainFormCaption);

  initfile.WriteInteger('General Settings', 'MainFormPosTop', MainFormPosTop);
  initfile.WriteInteger('General Settings', 'MainFormPosLeft', MainFormPosLeft);
  initfile.WriteInteger('General Settings', 'SettingsFormPosTop', SettingsFormPosTop);
  initfile.WriteInteger('General Settings', 'SettingsFormPosLeft', SettingsFormPosLeft);
  initfile.WriteInteger('General Settings', 'EditFormPosTop', EditFormPosTop);
  initfile.WriteInteger('General Settings', 'EditFormPosLeft', EditFormPosLeft);

  initfile.WriteInteger('General Settings', 'SettingsFormPosHeight', SettingsFormPosHeight);
  initfile.WriteInteger('General Settings', 'SettingsFormPosWidth', SettingsFormPosWidth);
  initfile.WriteInteger('General Settings', 'SetupNameLayoutVersion', 1);

  initfile.WriteInteger('General Settings', 'EditFormPosHeight', EditFormPosHeight);
  initfile.WriteInteger('General Settings', 'EditFormPosWidth', EditFormPosWidth);

  initfile.WriteString('General Settings', 'SkinPath', sSkinPath);
  initfile.WriteInteger('General Settings', 'LastTab', LastTabIndex);
  initfile.WriteInteger('General Settings', 'LastMainTab', LastMainTabIndex);
  initfile.WriteString('General Settings', 'LastMainTabName', LastMainTabName);
  initfile.WriteInteger('Screen Filter', 'Status', ScreenFilter.Status);
  initfile.WriteInteger('Screen Filter', 'Content', ScreenFilter.Content);
  initfile.WriteInteger('Screen Filter', 'Theme', ScreenFilter.Theme);
  initfile.WriteString('Screen Filter', 'Name', ScreenFilter.NameQuery);
  for ScreenCount := 1 to MaxThemes do
    if ThemeNames[ScreenCount] <> '' then
      initfile.WriteString('Theme Names', Format('Theme%.2d', [ScreenCount]), ThemeNames[ScreenCount])
    else initfile.DeleteKey('Theme Names', Format('Theme%.2d', [ScreenCount]));
  initfile.WriteBool('General Settings', 'AutoConfigBackup', AutoConfigBackup);
  initfile.WriteString('General Settings', 'TrayIcon', sTrayIcon);

  initfile.WriteInteger('Communication Settings', 'Baudrate', baudrate);
  initfile.WriteInteger('Communication Settings', 'COMPort', comPort);

  initfile.WriteBool('Communication Settings', 'USBPalm', isUsbPalm);

  initfile.WriteInteger('Communication Settings', 'ParallelPort',
    xparallelPort);

  initFile.WriteBool('Communication Settings', 'HDAlternativeAddressing',
    xbHDAltAddressing);
  initFile.WriteBool('Communication Settings', 'HDKS0073Addressing',
    xbHDKS0073Addressing);
  initfile.WriteInteger('Communication Settings', 'HDTimingMultiplier',
    xiHDTimingMultiplier);

  initFile.WriteBool('Communication Settings', 'MX3USB', xmx3Usb);

  initfile.WriteInteger('General Settings', 'RefreshRate', refreshRate);
  initfile.WriteString('General Settings', 'WinAmpLocation', winampLocation);

  initfile.WriteInteger('General Settings', 'BootDriverDelay',
    bootDriverDelay);

  initfile.WriteBool('General Settings', 'boincEnabled', boincEnabled);

  for ScreenCount := 1 to MaxScreens do
  begin
    sScreen := 'Screen ' + Format('%.2u', [ScreenCount], localeFormat);
    if screen[ScreenCount].Name <> '' then initfile.WriteString(sScreen, 'Name', screen[ScreenCount].Name)
    else initfile.DeleteKey(sScreen, 'Name');
    if ExternalScreenOverride[ScreenCount] and
       (screen[ScreenCount].settings.enabled = ExternalScreenApplied[ScreenCount]) then
      initfile.WriteBool(sScreen, 'Enabled', ExternalScreenOriginal[ScreenCount])
    else initfile.WriteBool(sScreen, 'Enabled', screen[ScreenCount].settings.enabled);
    initFile.WriteInteger(sScreen, 'Theme', screen[ScreenCount].settings.theme + 1);
    initFile.WriteInteger(sScreen, 'ShowTime', screen[ScreenCount].settings.showTime);
    initfile.WriteBool(sScreen, 'Sticky', screen[ScreenCount].settings.bSticky);

    initFile.WriteInteger(sScreen, 'InteractionTime', screen[ScreenCount].settings.TransitionTime); // compatibilty to be removed in later version
    initFile.WriteInteger(sScreen, 'TransitionTime', screen[ScreenCount].settings.TransitionTime);

    initFile.WriteInteger(sScreen, 'Interaction', ord(screen[ScreenCount].settings.TransitionStyle));  // compatibilty to be removed in later version
    initFile.WriteInteger(sScreen, 'TransitionStyle', ord(screen[ScreenCount].settings.TransitionStyle));

    for LineCount := 1 to MaxLines do
    begin
      sLine := Format('%.2u', [LineCount], localeFormat);
      // try to remove newlines that may occur in the screen text
      tempStr := StringReplace(screen[ScreenCount].line[LineCount].text, #10, '', [rfReplaceAll]);
      tempStr := StringReplace(tempStr, #13, '', [rfReplaceAll]);
      initFile.WriteString(sScreen, 'Text' + sLine, '"' + tempStr + '"');
    end;

    for LineCount := 1 to MaxLines do
    begin
      sLine := Format('%.2u', [LineCount], localeFormat);
      initFile.WriteBool(sScreen, 'NoScroll' + sLine, screen[ScreenCount].line[LineCount].noscroll);
    end;

    for LineCount := 1 to MaxLines do
    begin
      sLine := Format('%.2u', [LineCount], localeFormat);
      initFile.WriteBool(sScreen, 'ContinueNextLine' + sLine, screen[ScreenCount].line[LineCount].contNextLine);
    end;

    for LineCount := 1 to MaxLines do
    begin
      sLine := Format('%.2u', [LineCount], localeFormat);
      initFile.WriteBool(sScreen, 'Center' + sLine, screen[ScreenCount].line[LineCount].center);
    end;

    for i := 1 to 8 do
      initFile.WriteString(sScreen, 'CustomCharacters' + inttostr(i), screen[ScreenCount].CustomCharacters[i]);
  end;

  initfile.WriteString('General Settings', 'DistLog', distLog);
  initfile.WriteInteger('General Settings', 'EmailPeriod', emailPeriod);
  initfile.WriteInteger('General Settings', 'DLLPeriod', dllPeriod);
  initfile.WriteInteger('General Settings', 'ScrollPeriod', scrollPeriod);

  initFile.WriteBool('General Settings', 'AlwaysOnTop', alwaysOnTop);

  initFile.WriteString('Communication Settings', 'HTTPProxy', httpProxy);
  initFile.WriteInteger('Communication Settings', 'HTTPProxyPort',
    httpProxyPort);
  initFile.WriteString('Communication Settings', 'RemoteHost', xremotehost);
  initFile.WriteString('Communication Settings', 'DisplayDLLName', DisplayDLLName);
  initFile.WriteString('Communication Settings', 'DisplayDLLParameters', DisplayDLLParameters);
  if DisplayDLLName <> '' then
    RememberDriverParameters(DriverParameters, DisplayDLLName, DisplayDLLParameters);
  initFile.EraseSection('Display Driver Parameters');
  for i := 0 to DriverParameters.Count - 1 do
    initFile.WriteString('Display Driver Parameters', DriverParameters.Names[i], DriverParameters.ValueFromIndex[i]);

  initFile.WriteInteger('General Settings', 'LCDType', ord(xScreenType));
  initFile.WriteInteger('General Settings', 'Size', ScreenSize);
  initFile.WriteInteger('General Settings', 'CustomHeight', Custom_Height);
  initFile.WriteInteger('General Settings', 'CustomWidth', Custom_width);

  initFile.WriteInteger('General Settings', 'Contrast', xcontrast);
  initFile.WriteInteger('General Settings', 'Brightness', xbrightness);

  initFile.WriteInteger('General Settings', 'CFContrast', xCF_contrast);
  initFile.WriteInteger('General Settings', 'CFBrightness', xCF_brightness);
  initFile.WriteInteger('General Settings', 'CFCGRomVersion', xiCF_cgrom);
  initFile.WriteInteger('General Settings', 'MinFadeContrast', xiMinFadeContrast);

  initFile.WriteInteger('General Settings', 'IRBrightness', xIR_brightness);

  initFile.WriteInteger('General Settings', 'DLLContrast', DLL_contrast);
  initFile.WriteInteger('General Settings', 'DLLBrightness', DLL_brightness);

  initFile.WriteBool('General Settings', 'RandomScreens', randomScreens);

  initFile.WriteString('General Settings', 'FoldUserid', foldUserid);
  initFile.WriteBool('General Settings', 'FoldEnabled', foldEnabled);
  initFile.WriteInteger('General Settings', 'GameRefresh', gameRefresh);

  initFile.WriteBool('General Settings', 'CheckUpdates', checkUpdates);

  initFile.WriteInteger('General Settings', 'ColorOption', colorOption);
  initFile.WriteBool('General Settings', 'ShutdownBacklightOff', ShutdownBacklightOff);
  initFile.WriteBool('General Settings', 'ShutdownClearDisplay', ShutdownClearDisplay);
  initFile.WriteBool('General Settings', 'HideOnStartup', bHideOnStartup);
  initFile.WriteBool('General Settings', 'AutoStart', bAutoStart);
  initFile.WriteBool('General Settings', 'AutoStartHidden', bAutoStartHide);
  initFile.WriteBool('General Settings', 'StartAsAdmin', bStartAsAdmin);
  initFile.WriteBool('General Settings', 'AutoStartUseTaskScheduler', bUseTaskScheduler);

  initFile.WriteBool('General Settings', 'EmulateLCD', EmulateLCD);
  initFile.WriteBool('General Settings', 'DoubleMainWindowSize', DoubleMainWindowSize);

  for LineCount := 1 to MaxLines do
  begin
    initFile.WriteString('General Settings', 'ShutdownLine' + IntToStr(LineCount), '"' + ShutdownMessage[LineCount] + '"');
  end;

  // Pop accounts + ssl
  for MailCount := 1 to MaxEmailAccounts do
  begin
    sPOPAccount := Format('%.2u', [MailCount], localeFormat);
    initFile.WriteString('POP Accounts', 'Server' + sPOPAccount,
      pop[MailCount].server);
    initFile.WriteString('POP Accounts', 'User' + sPOPAccount, pop[MailCount].user);
    initFile.WriteString('POP Accounts', 'Password' + sPOPAccount, pop[MailCount].pword);
    initFile.WriteString('POP Accounts', 'Port_ssl' + sPOPAccount, pop[MailCount].port_ssl);
  end;

  for ScreenCount := 1 to MaxScreens do
  begin
    for LineCount := 1 to MaxLines do
    begin
      sGameLine := 'GameServer' + Format('%.2u', [ScreenCount], localeFormat) + '-'
        + Format('%.2u', [LineCount], localeFormat);
      initfile.WriteString('Game Servers', sGameLine, gameServer[ScreenCount, LineCount]);
    end;
  end;

  for boincAccountsCount := 1 to maxBoincAccounts do
  begin
    initfile.WriteString('Boinc Servers', 'Server'+Format('%.2u', [boincAccountsCount], localeFormat), boincAccount[boincAccountsCount].server);
    initfile.WriteString('Boinc Servers', 'User'+Format('%.2u', [boincAccountsCount], localeFormat), boincAccount[boincAccountsCount].user);
    initfile.WriteString('Boinc Servers', 'Password'+Format('%.2u', [boincAccountsCount], localeFormat), boincAccount[boincAccountsCount].password);
  end;

  // Save Actions
  // and delete those we loaded but aren't now used.
  // [ and delete two further sets of keys - to clean up from older builds which
  // stored unused actions ]
  initFile.WriteInteger('Actions', 'ActionIndexCol', ActionIndexCol);
  initFile.WriteInteger('Actions', 'ActionIfCol', ActionIfCol);
  initFile.WriteInteger('Actions', 'ActionVariableCol', ActionVariableCol);
  initFile.WriteInteger('Actions', 'ActionIsCol', ActionIsCol);
  initFile.WriteInteger('Actions', 'ActionValueCol', ActionValueCol);
  initFile.WriteInteger('Actions', 'ActionThenCol', ActionThenCol);
  initFile.WriteInteger('Actions', 'ActionActionCol', ActionActionCol);
  initFile.WriteInteger('Actions', 'ActionEnabledCol', ActionEnabledCol);
  initFile.WriteInteger('Actions', 'ActionLiveValueCol', ActionLiveValueCol);
  initFile.WriteInteger('Actions', 'ActionCompareCol', ActionCompareCol);
  initFile.WriteInteger('Actions', 'ActionStateCol', ActionStateCol);

  for ActionsCount := 1 to MaxActions do
  begin
    sPrefix := 'Action' + Format('%.2u', [ActionsCount], localeFormat);
    if (ActionsCount <= totalactions) then
    begin
      initfile.WriteString('Actions', sPrefix + 'Variable', actionsArray[ActionsCount, 1]);
      initfile.WriteString('Actions', sPrefix + 'Condition', actionsArray[ActionsCount, 2]);
      initfile.WriteString('Actions', sPrefix + 'ConditionValue',
        actionsArray[ActionsCount, 3]);
      initfile.WriteString('Actions', sPrefix + 'Action', actionsArray[ActionsCount, 4]);
      initfile.WriteString('Actions', sPrefix + 'Enabled', actionsArray[ActionsCount, 5]);
      initfile.WriteString('Actions', sPrefix + 'CompareMode', actionsArray[ActionsCount, 6]);
    end
    else
    begin
      initfile.DeleteKey('Actions', sPrefix + 'Variable');
      initfile.DeleteKey('Actions', sPrefix + 'Condition');
      initfile.DeleteKey('Actions', sPrefix + 'ConditionValue');
      initfile.DeleteKey('Actions', sPrefix + 'Action');
      initfile.DeleteKey('Actions', sPrefix + 'Enabled');
      initfile.DeleteKey('Actions', sPrefix + 'CompareMode');
    end;
  end;
  
  initFile.WriteBool('General Settings', 'EnableRemoteSend', EnableRemoteSend);
  initFile.WriteInteger('Remote Display', 'Role', MirrorRole);
  initFile.WriteInteger('Remote Display', 'Port', MirrorPort);
  initFile.WriteString('Remote Display', 'Name', MirrorName);
  initFile.WriteBool('Remote Display', 'LocalOnly', MirrorLocalOnly);
  initFile.WriteBool('Remote Display', 'FallbackToLocal', MirrorFallback);
  initFile.WriteBool('External Application Control', 'Enabled', DirectEnabled);
  initFile.WriteBool('External Application Control', 'AllowScreens', ExternalScreens);
  initFile.WriteBool('External Application Control', 'AllowThemes', ExternalThemes);
  initFile.WriteBool('External Application Control', 'SaveScreens', ExternalPersist);
  initFile.WriteBool('External Application JSON', 'Enabled', JsonEnabled);
  initFile.WriteBool('External Application JSON', 'AllowScreens', JsonScreens);
  initFile.WriteBool('External Application JSON', 'AllowThemes', JsonThemes);
  initFile.WriteBool('External Application JSON', 'SaveScreens', JsonPersist);
  initFile.WriteString('General Settings', 'RemoteSendBindIP', RemoteSendBindIP);
  initFile.WriteString('General Settings', 'RemoteSendPort', RemoteSendPort);
  initFile.WriteString('General Settings', 'RemoteSendPassword', RemoteSendPassword);
  initFile.WriteBool('General Settings', 'RemoteSendUseSSL', RemoteSendUseSSL);
  initFile.WriteInteger('General Settings', 'ActionsTimer', ActionsTimer);

  for i := 1 to MaxPerfCounters do
  begin
    initfile.WriteString('PerfSettings', 'PerfObject'+Format('%.2u', [i], localeFormat), PerfSettings[i].PerfObject);
    initfile.WriteString('PerfSettings', 'Counter'+Format('%.2u', [i], localeFormat), PerfSettings[i].Counter);
    initfile.WriteString('PerfSettings', 'Instance'+Format('%.2u', [i], localeFormat), PerfSettings[i].Instance);
    initfile.WriteInteger('PerfSettings', 'Format'+Format('%.2u', [i], localeFormat), PerfSettings[i].Format);
    initfile.WriteInteger('PerfSettings', 'Scaling'+Format('%.2u', [i], localeFormat), PerfSettings[i].Scaling);
    initfile.WriteString('PerfSettings', 'Alias'+Format('%.2u', [i], localeFormat), PerfSettings[i].AliasName);
    initfile.WriteInteger('PerfSettings', 'Conversion'+Format('%.2u', [i], localeFormat), PerfSettings[i].Conversion);
    initfile.WriteInteger('PerfSettings', 'Rounding'+Format('%.2u', [i], localeFormat), PerfSettings[i].Rounding);
  end;

  initfile.EraseSection('RSS');

  for i := 0 to RSSList.Names.Count - 1  do
    initfile.WriteString('RSS', RSSList.Names[i], RSSList.Addresses[i]);

  for i := 1 to 8 do
    initfile.WriteString('Global Custom Characters', 'Slot' + IntToStr(i),
      GlobalCustomCharacters[i]);

  for i := 0 to MaxSavedCustoms -1 do
    initfile.WriteString('Saved Custom Characters', inttostr(i), inttostr(SavedCustomChars[i][0])+' '+
                                                                 inttostr(SavedCustomChars[i][1])+' '+
                                                                 inttostr(SavedCustomChars[i][2])+' '+
                                                                 inttostr(SavedCustomChars[i][3])+' '+
                                                                 inttostr(SavedCustomChars[i][4])+' '+
                                                                 inttostr(SavedCustomChars[i][5])+' '+
                                                                 inttostr(SavedCustomChars[i][6])+' '+
                                                                 inttostr(SavedCustomChars[i][7]));

  initFile.WriteBool('General Settings', 'SkinError', SkinError);

  initfile.WriteBool('General Settings', 'ShowNetStats', ShowNetStats);
  initfile.WriteBool('General Settings', 'ShowMisc', ShowMisc);
  initfile.WriteBool('General Settings', 'ShowLCDFeatures', ShowLCDFeatures);
  initfile.WriteBool('General Settings', 'ShowPlugins', ShowPlugins);
  initfile.WriteBool('General Settings', 'ShowCharEditor', ShowCharEditor);
  initfile.WriteBool('General Settings', 'ShowPerf', ShowPerf);
  initfile.WriteBool('General Settings', 'ShowSysinfo', ShowSysinfo);
  initfile.WriteBool('General Settings', 'ShowWinamp', ShowWinamp);
  initfile.WriteBool('General Settings', 'ShowRSS', ShowRSS);
  initfile.WriteBool('General Settings', 'ShowGameStats', ShowGameStats);
  initfile.WriteBool('General Settings', 'ShowBOINC', ShowBOINC);
  initfile.WriteBool('General Settings', 'ShowFoldingAtHome', ShowFoldingAtHome);
  initfile.WriteBool('General Settings', 'ShowEmail', ShowEmail);

  initfile.WriteInteger('General Settings', 'TabsPosition', Ord(TabsPosition));

  initfile.WriteInteger('General Settings', 'ActionLogTop', ActionLogTop);
  initfile.WriteInteger('General Settings', 'ActionLogLeft', ActionLogLeft);
  initfile.WriteInteger('General Settings', 'ActionLogHeight', ActionLogHeight);
  initfile.WriteInteger('General Settings', 'ActionLogWidth', ActionLogWidth);

  initfile.WriteInteger('General Settings', 'CCharFormTop', CCharFormTop);
  initfile.WriteInteger('General Settings', 'CCharFormLeft', CCharFormLeft);
  initfile.WriteBool('Window Positions', 'GlyphPositionSaved',
    (CCharFormLeft <> UnsetWindowPosition) and (CCharFormTop <> UnsetWindowPosition));
  initfile.WriteInteger('Window Positions', 'CreditsLeft', CreditsFormLeft);
  initfile.WriteInteger('Window Positions', 'CreditsTop', CreditsFormTop);
  initfile.WriteInteger('Window Positions', 'CopyFilesLeft', CopyFilesFormLeft);
  initfile.WriteInteger('Window Positions', 'CopyFilesTop', CopyFilesFormTop);
  initfile.WriteInteger('Window Positions', 'DemoColorsLeft', DemoColorsFormLeft);
  initfile.WriteInteger('Window Positions', 'DemoColorsTop', DemoColorsFormTop);

  initfile.WriteBool('General Settings', 'OneBySixteenFixup', OneBySixteenFixup);
  initfile.WriteBool('General Settings', 'ShowLegacyLoader', ShowLegacyLoader);
  initfile.WriteString('Plugin Execution', 'DirectPlugins', DirectPluginNames);
  FPluginSettings.SaveToIni(initfile);
  initfile.WriteBool('General Settings', 'Snapping', Snapping);
  initfile.WriteInteger('General Settings', 'ExceptionOption', ExceptionOption);
  initFile.WriteString('General Settings', 'ExceptionText', ExceptionText);
  initfile.WriteString('Plugin Demo Colors', 'demoColA', ColorToString(demoColA));
  initfile.WriteString('Plugin Demo Colors', 'demoColB', ColorToString(demoColB));
  initfile.WriteString('Plugin Demo Colors', 'demoColC', ColorToString(demoColC));
  initfile.WriteString('Plugin Demo Colors', 'demoColD', ColorToString(demoColD));
  initfile.WriteString('Plugin Demo Colors', 'demoColE', ColorToString(demoColE));
  initfile.WriteString('Plugin Demo Colors', 'demoColF', ColorToString(demoColF));

  WideDir := UTF8Decode(ExtractFileDir(sFileName));
  if Windows.GetTempFileNameW(PWideChar(WideDir), 'lcd', 0, @TempBuffer[0]) = 0 then
    RaiseLastOSError;
  WideTemp := PWideChar(@TempBuffer[0]);
  TempName := UTF8Encode(WideTemp);
  initfile.Rename(TempName, False);
  initfile.UpdateFile;
  MoveFlags := ConfigMoveWriteThrough;
  if ReplaceExisting then
    MoveFlags := MoveFlags or MOVEFILE_REPLACE_EXISTING;
  WideTarget := UTF8Decode(sFileName);
  if not MoveFileExW(PWideChar(WideTemp), PWideChar(WideTarget), MoveFlags) then
    RaiseLastOSError;
  finally
    initfile.Free;
    if TempName <> '' then
      SysUtils.DeleteFile(TempName);
  end;

end;


end.
