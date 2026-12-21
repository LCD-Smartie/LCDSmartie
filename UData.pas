unit UData;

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
 *  $Source: /root/lcdsmartie-cvsbackup/lcdsmartie/UData.pas,v $
 *  $Revision: 1.73 $ $Date: 2007/01/04 11:37:03 $
 *****************************************************************************}

interface

uses
  Classes, SysUtils, UDataEmail, Math, UConfig, SyncObjs, UPluginHost, UPluginDescription, UPluginSettings;

type
  TPluginCacheEntry = class
    Value: String;
    Timestamp: QWord;
    Generation: Cardinal;
  end;

  TDataStorage = array[0..100] of String;
  TBarGlyphSlots = array[1..8] of Boolean;
  TGlyphOwner = (goEmpty, goGlobal, goScreen, goInline, goPlugin);
  TGlyphOwners = array[1..8] of TGlyphOwner;

  TData = Class(TObject)
  private
    bNewScreenEvent: Boolean;
    bForceRefresh: Boolean;
    PreviewUnavailable, PreviewFlash, PreviewRefreshPlugins: Boolean;
    PreviewThreadID: TThreadID;
    ActionValuePreview: Boolean;
    PreviewStorage: TDataStorage;
    PreviewWidth, PreviewScreenNumber, PreviewDepth: Integer;
    PreviewGlyphs: TGlyphBank;
    BarCollecting, BarRendering: Boolean;
    BarGlyphs: TGlyphBank;
    BarReserved: TBarGlyphSlots;
    BarOwners: TGlyphOwners;
    PluginGlyphDepth: Integer;
    PreviewPluginCache, PreviewRefreshedKeys: TStringList;
    PreviewCacheLock: SyncObjs.TCriticalSection;

    // DLL plugins
    FPlugins: TPluginManager;
    FPluginCache, FPluginOccurrences: TStringList;


    // email thread
    EmailThread : TEmailDataThread;  // keep a copy for mainline "GotMail"

    DataThreads : TList;  // of TDataThread

    function PluginCacheKey(Index, Func: Integer; const A, B: String): String;
    function ScreenPluginValue(Index, Func: Integer; const A, B, Key: String; ExpectedGeneration: Cardinal): String;
    procedure ClearPluginCache;
    procedure ClearPreviewPluginCache;
    procedure SuppressPreviewExternalVariables(var Line: String);
    function IsPreviewMode: Boolean;
    function FindPreviewPluginResult(const Key: String; PluginIndex: Integer; out Value: String; ExpectedGeneration: Cardinal): Boolean;
    procedure RememberPreviewPluginResult(const Key, Value: String; PluginIndex: Integer; ExpectedGeneration: Cardinal);
    property PreviewMode: Boolean read IsPreviewMode;
    // other variables
    procedure ResolveOtherVariables(var line: String);
    procedure ResolveDirectVariables(var Line: String);
    procedure ResolveTimeVariable(var line: String);
    procedure ResolveStringFunctionVariables(var line: String);
    procedure ResolveStyledBars(var Line: String);
    procedure ReserveBarReferences(const Line: String);
    procedure ResolveLCDFunctionVariables(var line: String);
    // file data
    procedure ResolveFileVariables(var line: String);
    // dll plugins
    function ResolvePluginAnswer(const Answer: String; Row: Integer): String;
    procedure ResolvePluginVariables(var line: String; qstattemp: Integer;
      bCacheResults: Boolean);

    // e-mail stuff
    function  GetGotEmail : boolean;
  public
    cLastKeyPressed: Char;
    storage: TDataStorage;
    procedure EvaluatePreview(const ScreenData: UConfig.TScreen; ScreenNumber, Width, Height: Integer;
      Flash, RefreshPlugins: Boolean; var Glyphs: TGlyphBank; out Lines: TScreenText; out Unavailable: Boolean; DraftConfig: TConfig = nil);
    procedure EvaluateActionValue(const Expression: String; PreviewOnly: Boolean; out Value, Diagnostic: String);
    procedure BeginStyledBarFrame(const Sources: TGlyphSources);
    procedure FinishStyledBarFrame(var Lines: TScreenText; Height: Integer; var Glyphs: TGlyphBank);
    procedure EndStyledBarFrame;
    procedure ScreenStart;
    procedure ScreenEnd;
    procedure NewScreen(bYes: Boolean);
    function change(line: String; qstattemp: Integer = 1;
      bCacheResults: Boolean = false): String;
    function CallPlugin(uiDll: Integer; iFunc: Integer;
                    const sParam1: String; const sParam2:String; ExpectedGeneration: Cardinal = 0) : String;
    function CallPluginToken(uiDll: Integer; const FunctionToken, A, B: String): String;
    function FindPlugin(const sDllName: String): Cardinal;
    function GetPluginInfo(dllName: string) : String;
    function GetPluginDemos(dllName: string) : String;
    function GetPluginFunctions(const Name: String): String;
    function GetPluginDescription(const Name: String): String;
    function GetPluginSettings(const Name: String; out Definitions: TPluginSettingDefinitions;
      out Values: TPluginSettingValues; out Warning: String): Boolean;
    function ApplyPluginSettings(const Name: String; const Values: TPluginSettingValues;
      out ErrorText: String): Boolean;
    function TryCachedPluginDescriptions(const Name: String; out Descriptions: TPluginFunctionDescriptions): Boolean;
    function GetPluginFunctionDescriptions(const Name: String;
      out Descriptions: TPluginFunctionDescriptions): Boolean;
    function GetPluginArch(dllName: string) : integer;
    function GetPluginStatus(const Name: String): String;
    function TryPluginStatusSnapshot(Values: TStrings): Boolean;
    function PluginDiagnostics: String;
    function PluginDirect(const Name: String): Boolean;
    procedure SetPluginDirect(const Name: String; Direct: Boolean);
    procedure RestartPlugin(const Name: String);
    constructor Create;
    destructor Destroy; override;
    function CanExit: Boolean;
    procedure StartDataThreads;
    procedure RefreshDataThreads;
    //
    property GotEmail : boolean read GetGotEmail;
  end;

// Standalone sample with its own character bank; never evaluates plugins or writes to LCD.
function BuildBarSample(Style, Percent, Width: Integer; out Glyphs: TGlyphBank): String;

implementation

uses
  Windows, Forms, Dialogs, StrUtils, Winsock,
  UMain, UUtils,
  DataThread, UDataNetwork, UDataDisk, UDataGame, UDataSystem,
  UDataBoinc,  UDataFolding, UDataRSS, UDataDNet,
  UDataWinamp, UDataSender, UDataPerf, UDirectControl, UExternalJson;

threadvar
  ActivePluginDepth: Integer;
  ActivePluginKeys: array[1..32] of String;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      M A I N   D A T A    F U N C T I O N S                           ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

constructor TData.Create;
var
//  status: Integer;
//  WSAData: TWSADATA;
  DataThread : TDataThread;
begin
  inherited;

//  status := WSAStartup(MAKEWORD(2,0), WSAData);
//  if status <> 0 then
//     raise Exception.Create('WSAStartup failed');

  if Assigned(Config) then
    FPlugins := TPluginManager.Create(ExtractFilePath(Application.ExeName) + 'plugins',
      Config.PluginSettings, Config.Save)
  else FPlugins := TPluginManager.Create(ExtractFilePath(Application.ExeName) + 'plugins');
  FPluginCache := TStringList.Create;
  FPluginCache.CaseSensitive := True;
  FPluginCache.Sorted := True;
  FPluginOccurrences := TStringList.Create;
  FPluginOccurrences.CaseSensitive := True;
  FPluginOccurrences.Sorted := True;

  PreviewCacheLock := SyncObjs.TCriticalSection.Create;
  PreviewRefreshedKeys := TStringList.Create;
  PreviewRefreshedKeys.CaseSensitive := True;
  PreviewPluginCache := TStringList.Create;
  PreviewPluginCache.CaseSensitive := True;
  DataThreads := TList.Create;

  EmailThread := TEmailDataThread.Create;  // keep a copy for mainline GotEmail call
  DataThreads.Add(EmailThread);

  DataThread := TGameDataThread.Create;
  DataThreads.Add(DataThread);

  DataThread := TNetworkDataThread.Create;
  DataThreads.Add(DataThread);

  DataThread := TDiskDataThread.Create;
  DataThreads.Add(DataThread);

  DataThread := TSystemDataThread.Create;
  DataThreads.Add(DataThread);

  DataThread := TBOINCDataThread.Create;
  DataThreads.Add(DataThread);

  DataThread := TFoldingDataThread.Create;
  DataThreads.Add(DataThread);

  DataThread := TDNetDataThread.Create;
  DataThreads.Add(DataThread);
  
  DataThread := TSenderDataThread.Create;
  DataThreads.Add(DataThread);

  DataThread := TPerfDataThread.Create;
  DataThreads.Add(DataThread);

  DataThread := TRSSDataThread.Create;
  DataThreads.Add(DataThread);
end;

function TData.CanExit: Boolean;
var Loop: Integer;
begin
  for Loop := 0 to DataThreads.Count - 1 do TDataThread(DataThreads[Loop]).Terminate;
  FPlugins.Shutdown;
  Result := True;
end;

destructor TData.Destroy;
var
  Loop : longint;
begin

  for Loop := 0 to DataThreads.Count-1 do begin
    TDataThread(DataThreads[Loop]).WaitFor;
    TDataThread(DataThreads[Loop]).Free;
  end;

  DataThreads.Free;
  FPlugins.Free;
  ClearPluginCache;
  FPluginCache.Free;
  FPluginOccurrences.Free;
  ClearPreviewPluginCache;
  PreviewPluginCache.Free;
  PreviewRefreshedKeys.Free;
  PreviewCacheLock.Free;
  WSACleanup();

  inherited;
end;

procedure TData.StartDataThreads;
var
  Loop: Integer;
begin
  for Loop := 0 to DataThreads.Count - 1 do
    TDataThread(DataThreads[Loop]).Start;
end;

procedure TData.RefreshDataThreads;
var
  Loop : longint;
begin
  // Invalidate the plugin cache for the next screen render as well.
  bForceRefresh := True;
  for Loop := 0 to DataThreads.Count-1 do begin
    TDataThread(DataThreads[Loop]).ForceRefresh;
  end;
end;

procedure TData.NewScreen(bYes: Boolean);
var
  Loop : longint;
begin
  bNewScreenEvent := bYes;
  if (bYes) then
  begin
    bForceRefresh := true;
    for Loop := 0 to DataThreads.Count-1 do begin
      TDataThread(DataThreads[Loop]).Active := false;
      TDataThread(DataThreads[Loop]).Refresh;
    end;
  end;
end;

procedure TData.ScreenStart;
begin
  FPluginOccurrences.Clear;
end;

procedure TData.ScreenEnd;
begin
  bForceRefresh := false;
end;

const
  // Barra-inspired styles 1..8 use glyph rows from functions 1, 2, 3, 5, 7, 6, 8 and 13.
  // Styles 9 and 10 add original ramp and diamond patterns.
  // https://github.com/Limbos-goodies-for-LCDSmartie/barra
  // Index 0 is empty; indices 1..5 represent filled pixel columns.
  StyledBarCount = 10;
  StyledBarGlyphs: array[1..StyledBarCount, 0..5] of TCustomArray = (
    ((0,31,0,0,0,0,31,0), (0,31,0,16,16,0,31,0),
     (0,31,0,24,24,0,31,0), (0,31,0,28,28,0,31,0),
     (0,31,0,30,30,0,31,0), (0,31,0,31,31,0,31,0)),
    ((0,0,0,0,21,0,0,0), (0,0,0,16,21,0,0,0),
     (0,0,0,24,29,0,0,0), (0,0,0,28,29,0,0,0),
     (0,0,0,30,31,0,0,0), (0,0,0,31,31,0,0,0)),
    ((0,0,0,0,0,31,0,0), (0,0,16,16,16,23,0,0),
     (0,0,24,24,24,27,0,0), (0,0,28,28,28,29,0,0),
     (0,0,30,30,30,30,0,0), (0,0,31,31,31,31,0,0)),
    ((0,0,21,0,0,0,21,0), (0,0,21,0,16,0,21,0),
     (0,0,21,8,16,8,21,0), (0,0,21,8,20,8,21,0),
     (0,0,12,10,20,10,21,0), (0,0,21,10,21,10,21,0)),
    ((31,0,31,0,31,0,31,0), (31,16,31,0,31,16,31,0),
     (31,24,31,0,31,24,31,0), (31,28,31,0,31,28,31,0),
     (31,30,31,0,31,30,31,0), (31,31,31,0,31,31,31,0)),
    // 6: wide outer rails
    ((31,0,0,0,0,0,0,31), (31,0,16,16,16,16,0,31),
     (31,0,24,24,24,24,0,31), (31,0,28,28,28,28,0,31),
     (31,0,30,30,30,30,0,31), (31,0,31,31,31,31,0,31)),
    // 7: centre rail
    ((0,0,0,0,31,0,0,0), (0,0,0,16,31,16,0,0),
     (0,0,0,24,31,24,0,0), (0,0,0,28,31,28,0,0),
     (0,0,0,30,31,30,0,0), (0,0,0,31,31,31,0,0)),
    // 8: solid tailless bar
    ((0,0,0,0,0,0,0,0), (0,0,16,16,16,16,0,0),
     (0,0,24,24,24,24,0,0), (0,0,28,28,28,28,0,0),
     (0,0,30,30,30,30,0,0), (0,0,31,31,31,31,0,0)),
    // 9: rising ramp with a dotted base
    ((0,0,0,0,0,0,21,0), (0,0,0,0,0,16,21,0),
     (0,0,0,0,8,24,29,0), (0,0,0,4,12,28,29,0),
     (0,0,2,6,14,30,31,0), (0,1,3,7,15,31,31,0)),
    // 10: diamond-shaped cells
    ((0,0,0,0,0,0,0,0), (0,0,0,16,16,0,0,0),
     (0,0,8,24,24,8,0,0), (0,4,12,28,28,12,4,0),
     (0,4,14,30,30,14,4,0), (0,4,14,31,31,14,4,0)));
  StyledBarNames: array[1..StyledBarCount] of String =
    ('$Bar1', '$Bar2', '$Bar3', '$Bar4', '$Bar5', '$Bar6', '$Bar7', '$Bar8', '$Bar9', '$Bar10');

function HasStyledBar(const Line: String): Boolean;
var Style: Integer;
begin
  if Pos('$Bar', Line) > 0 then
    for Style := Low(StyledBarNames) to High(StyledBarNames) do
      if Pos(StyledBarNames[Style] + '(', Line) > 0 then Exit(True);
  Result := False;
end;

procedure TData.BeginStyledBarFrame(const Sources: TGlyphSources);
var Slot: Integer;
begin
  BarCollecting := True;
  BarRendering := False;
  FillChar(BarReserved, SizeOf(BarReserved), 0);
  for Slot := 1 to 8 do
    case Sources[Slot] of
      gsGlobal: BarOwners[Slot] := goGlobal;
      gsScreen: BarOwners[Slot] := goScreen;
      else BarOwners[Slot] := goEmpty;
    end;
end;

procedure TData.EndStyledBarFrame;
begin
  BarCollecting := False;
  BarRendering := False;
end;

procedure TData.ReserveBarReferences(const Line: String);
var I, Code: Integer; Rest, Prefix, Postfix: String;
    Args: array[1..maxArgs] of String; NumArgs: Cardinal;
  procedure ReserveCode(Value: Integer);
  begin
    case Value of
      0..15: BarReserved[(Value mod 8) + 1] := True;
      176: BarReserved[1] := True;
      158: BarReserved[2] := True;
      128..130: BarReserved[Value - 127] := True;
      131..136: BarReserved[Value - 128] := True;
    end;
  end;
begin
  for I := 1 to Length(Line) do ReserveCode(Ord(Line[I]));
  // In deferred lines, character and legacy bar commands may still be textual.
  Rest := Line;
  while decodeArgs(Rest, '$Chr', maxArgs, Args, Prefix, Postfix, NumArgs) do
  begin
    if (NumArgs = 1) and TryStrToInt(Trim(Args[1]), Code) then ReserveCode(Code)
    else for I := 1 to 8 do BarReserved[I] := True;
    Rest := Postfix;
  end;
  if Pos('$Bar(', Line) > 0 then
  begin
    BarReserved[3] := True;
    BarReserved[4] := True;
  end;
end;

function AllocateStyledGlyph(Style, Amount: Integer; var Bank: TGlyphBank;
  var Reserved: TBarGlyphSlots; const Owners: TGlyphOwners): Integer;
var I: Integer; Owner: TGlyphOwner;
begin
  for I := 1 to 8 do
    if (Reserved[I] or (Owners[I] <> goEmpty)) and
      CompareMem(@Bank[I], @StyledBarGlyphs[Style, Amount], SizeOf(TCustomArray)) then
    begin
      Reserved[I] := True;
      Exit(I);
    end;
  // Prefer empty slots, then borrow unreferenced global and screen chars.
  // Inline and plugin definitions are fixed and can never be borrowed.
  for Owner := goEmpty to goScreen do
    for I := 1 to 8 do
      if not Reserved[I] and (Owners[I] = Owner) then
      begin
        Reserved[I] := True;
        Bank[I] := StyledBarGlyphs[Style, Amount];
        Exit(I);
      end;
  Result := 0;
end;

function RenderStyledBar(Style, Width, Filled: Integer; UseCustom: Boolean;
  var Glyphs: TGlyphBank; var UsedSlots: TBarGlyphSlots; const Owners: TGlyphOwners): String;
var Count: Integer;
  function TryRender(PixelCount: Integer; out Text: String): Boolean;
  var Bank: TGlyphBank; Reserved: TBarGlyphSlots; Slot, Cell, Pixels: Integer;
      Mapping: array[0..5] of Integer;
  begin
    Text := '';
    Bank := Glyphs;
    Reserved := UsedSlots;
    FillChar(Mapping, SizeOf(Mapping), 0);
    for Cell := 0 to Width - 1 do
    begin
      Pixels := EnsureRange(PixelCount - Cell * 5, 0, 5);
      if Mapping[Pixels] = 0 then
        Mapping[Pixels] := AllocateStyledGlyph(Style, Pixels, Bank, Reserved, Owners);
      Slot := Mapping[Pixels];
      if Slot = 0 then Exit(False);
      Text := Text + Chr(Slot - 1);
    end;
    Glyphs := Bank;
    UsedSlots := Reserved;
    Result := True;
  end;
begin
  Result := '';
  if Width = 0 then Exit;
  Count := EnsureRange((Filled + 2) div 5, 0, Width);
  if UseCustom then
  begin
    if TryRender(Filled, Result) then Exit;
    // Two custom patterns can keep the requested style at whole-cell resolution.
    if TryRender(Count * 5, Result) then Exit;
  end;
  // CGRAM capacity exhausted: use full and empty ROM characters only.
  Result := StringOfChar(#255, Count) + StringOfChar('_', Width - Count);
end;

function StyledBarFillPixels(Current, Total: Double; Width: Integer): Integer;
begin
  Result := 0;
  if (Current > 0) and (Total > 0) then
    if Current >= Total then Result := Width * 5
    else Result := Floor(Current / Total * (Width * 5) + 1e-10);
end;

function RenderLegacyBar(SpaceCount, Filled: Integer): String;
begin
  if Filled > SpaceCount then Filled := SpaceCount;
  Result := '';
  Result := StringOfChar(#255, Max(0, Filled div 3));
  if Filled mod 3 = 1 then Result := Result + Chr(131);
  if Filled mod 3 = 2 then Result := Result + Chr(132);
  Result := Result + StringOfChar('_', Max(0, Round(SpaceCount / 3) - Length(Result)));
end;

function BuildBarSample(Style, Percent, Width: Integer; out Glyphs: TGlyphBank): String;
var Owners: TGlyphOwners; UsedSlots: TBarGlyphSlots; Slot, Definition: Integer;
    Glyph: TCustomArray;
begin
  Glyphs := Default(TGlyphBank);
  Width := EnsureRange(Width, 1, MaxCols);
  Percent := EnsureRange(Percent, 0, 100);
  if Style = 0 then
  begin
    // Use the standard legacy custom characters for the sample.
    for Definition := Low(DefaultGlobalGlyphs) to High(DefaultGlobalGlyphs) do
      if TryParseCustomGlyphDefinition(DefaultGlobalGlyphs[Definition], Slot, Glyph) then Glyphs[Slot] := Glyph;
    Exit(RenderLegacyBar(Width * 3, Round(Percent * (Width * 3) / 100)));
  end;
  if (Style < Low(StyledBarNames)) or (Style > High(StyledBarNames)) then Exit('');
  Owners := Default(TGlyphOwners);
  UsedSlots := Default(TBarGlyphSlots);
  Result := RenderStyledBar(Style, Width, StyledBarFillPixels(Percent, 100, Width),
    True, Glyphs, UsedSlots, Owners);
end;

procedure TData.ResolveStyledBars(var Line: String);
var Args: array[1..maxArgs] of String; Prefix, Postfix: String;
    NumArgs: Cardinal; Style, Candidate, First, Found, Width, Filled: Integer; Current, Total: Double;
begin
  while HasStyledBar(Line) do
  begin
    Style := 0;
    First := MaxInt;
    for Candidate := Low(StyledBarNames) to High(StyledBarNames) do
    begin
      Found := Pos(StyledBarNames[Candidate] + '(', Line);
      if (Found > 0) and (Found < First) then
      begin
        Style := Candidate;
        First := Found;
      end;
    end;
    if (Style = 0) or not decodeArgs(Line, StyledBarNames[Style], maxArgs, Args, Prefix, Postfix, NumArgs) then Exit;
    try
      RequiredParameters(NumArgs, 2, 3);
      Current := StrToFloat(change(Args[1]), localeFormat);
      if NumArgs = 2 then
      begin
        Total := 100;
        Width := StrToInt(change(Args[2]));
      end
      else
      begin
        Total := StrToFloat(change(Args[2]), localeFormat);
        Width := StrToInt(change(Args[3]));
      end;
      if IsNan(Current) or IsInfinite(Current) or IsNan(Total) or IsInfinite(Total) then
        raise EConvertError.Create('Invalid numeric value');
      Width := EnsureRange(Width, 0, MaxCols);
      Filled := StyledBarFillPixels(Current, Total, Width);
      Line := Prefix + RenderStyledBar(Style, Width, Filled, BarRendering, BarGlyphs, BarReserved, BarOwners) + Postfix;
    except
      on E: Exception do Line := Prefix + PrintException('[' + Copy(StyledBarNames[Style], 2, MaxInt) + ': ' + CleanString(E.Message) + ']') + Postfix;
    end;
  end;
end;

procedure TData.FinishStyledBarFrame(var Lines: TScreenText; Height: Integer; var Glyphs: TGlyphBank);
var Row, Style, Amount: Integer; Pending, CompletePalette: Boolean;
    Styles: array[1..StyledBarCount] of Boolean;
    Palette: TGlyphBank;
    PaletteReserved: TBarGlyphSlots;
begin
  Pending := False;
  FillChar(Styles, SizeOf(Styles), 0);
  for Row := 1 to Height do
    for Style := Low(StyledBarNames) to High(StyledBarNames) do
      if Pos(StyledBarNames[Style] + '(', Lines[Row]) > 0 then
      begin
        Styles[Style] := True;
        Pending := True;
      end;
  BarCollecting := False;
  if not Pending then
  begin
    for Row := 1 to Height do RestoreScreenErrorLiterals(Lines[Row]);
    Exit;
  end;
  // All data and inline definitions have been evaluated before allocating CGRAM.
  for Row := 1 to Height do ReserveBarReferences(Lines[Row]);
  BarGlyphs := Glyphs;
  // Reserve every fill pattern of the styles used in this frame, in a fixed
  // order. Changing a meter value then changes only the text, not CGRAM.
  // Commit only if the entire palette fits; mixed styles or explicit glyphs
  // can require the existing on-demand allocation and capacity fallback.
  Palette := BarGlyphs;
  PaletteReserved := BarReserved;
  CompletePalette := True;
  for Style := Low(StyledBarNames) to High(StyledBarNames) do
    if Styles[Style] then
      for Amount := 0 to 5 do
        if AllocateStyledGlyph(Style, Amount, Palette, PaletteReserved, BarOwners) = 0 then
          CompletePalette := False;
  if CompletePalette then
  begin
    BarGlyphs := Palette;
    BarReserved := PaletteReserved;
  end;
  BarRendering := True;
  try
    for Row := 1 to Height do
      if HasStyledBar(Lines[Row]) and BeginScreenErrorEvaluation then
      try
        try
          ResolveStringFunctionVariables(Lines[Row]);
          CheckScreenEvaluation(Lines[Row]);
        except
          on E: Exception do Lines[Row] := PrintException('[Data: ' + E.Message + ']');
        end;
      finally
        EndScreenErrorEvaluation(Lines[Row], True);
      end;
    Glyphs := BarGlyphs;
  finally
    BarRendering := False;
    for Row := 1 to Height do RestoreScreenErrorLiterals(Lines[Row]);
  end;
end;

function TData.IsPreviewMode: Boolean;
begin
  Result := (PreviewThreadID <> 0) and (PreviewThreadID = GetCurrentThreadID);
end;

function TData.FindPreviewPluginResult(const Key: String; PluginIndex: Integer; out Value: String; ExpectedGeneration: Cardinal): Boolean;
var
  Index: Integer; Entry: TPluginCacheEntry; Session: TPluginSession;
begin
  PreviewCacheLock.Enter;
  try
    Index := PreviewPluginCache.IndexOf(Key);
    Result := Index >= 0;
    if Result then
    begin
      Entry := TPluginCacheEntry(PreviewPluginCache.Objects[Index]);
      Session := FPlugins.Sessions[PluginIndex];
      Result := Assigned(Session) and (Entry.Generation = Session.Generation) and
        (Session.Alive or IsPluginDiagnostic(Entry.Value)) and
        ((ExpectedGeneration = 0) or (Session.Generation = ExpectedGeneration));
      if Result then Value := Entry.Value;
    end;
  finally
    PreviewCacheLock.Leave;
  end;
end;

procedure TData.RememberPreviewPluginResult(const Key, Value: String; PluginIndex: Integer; ExpectedGeneration: Cardinal);
var Index: Integer; Entry: TPluginCacheEntry;
begin
  PreviewCacheLock.Enter;
  try
    if (ExpectedGeneration <> 0) and
      (FPlugins.Sessions[PluginIndex].Generation <> ExpectedGeneration) then Exit;
    Index := PreviewPluginCache.IndexOf(Key);
    if Index >= 0 then Entry := TPluginCacheEntry(PreviewPluginCache.Objects[Index])
    else
    begin
      if PreviewPluginCache.Count >= 256 then
      begin
        PreviewPluginCache.Objects[0].Free;
        PreviewPluginCache.Delete(0);
      end;
      Entry := TPluginCacheEntry.Create;
      PreviewPluginCache.AddObject(Key, Entry);
    end;
    Entry.Value := Value;
    Entry.Generation := FPlugins.Sessions[PluginIndex].Generation;
  finally PreviewCacheLock.Leave; end;
end;

procedure TData.ClearPreviewPluginCache;
var I: Integer;
begin
  PreviewCacheLock.Enter;
  try
    for I := 0 to PreviewPluginCache.Count - 1 do PreviewPluginCache.Objects[I].Free;
    PreviewPluginCache.Clear;
  finally PreviewCacheLock.Leave; end;
end;

procedure TData.SuppressPreviewExternalVariables(var Line: String);
var
  Args: array[1..MaxArgs] of String;
  Prefix, Postfix: String;
  Count: Cardinal;

  procedure ReplaceExternal(const Command, Placeholder: String);
  begin
    while DecodeArgs(Line, Command, MaxArgs, Args, Prefix, Postfix, Count) do
    begin
      PreviewUnavailable := True;
      Line := Prefix + Placeholder + Postfix;
    end;
  end;

begin
  ReplaceExternal('$Sender', '[remote]');
  ReplaceExternal('$LogFile', '[log]');
  ReplaceExternal('$File', '[file]');
end;

procedure TData.EvaluatePreview(const ScreenData: UConfig.TScreen; ScreenNumber, Width, Height: Integer;
  Flash, RefreshPlugins: Boolean; var Glyphs: TGlyphBank; out Lines: TScreenText; out Unavailable: Boolean; DraftConfig: TConfig);
var
  Row: Integer;
  Sources: TGlyphSources;
  BaseGlyphs: TGlyphBank;
begin
  PreviewStorage := storage;
  PreviewThreadID := GetCurrentThreadID;
  PreviewUnavailable := False;
  PreviewWidth := Width;
  PreviewScreenNumber := ScreenNumber;
  PreviewFlash := Flash;
  PreviewRefreshPlugins := RefreshPlugins;
  PreviewRefreshedKeys.Clear;
  PreviewGlyphs := Glyphs;
  PreviewDepth := 0;
  if Assigned(DraftConfig) then DraftConfig.ResolveGlyphsForScreen(ScreenData, BaseGlyphs, Sources)
  else config.ResolveGlyphsForScreen(ScreenData, BaseGlyphs, Sources);
  BeginStyledBarFrame(Sources);
  try
    for Row := 1 to Height do
      Lines[Row] := change(ScreenData.line[Row].text, Row);
    FinishStyledBarFrame(Lines, Height, PreviewGlyphs);
    for Row := 1 to Height do
    begin
      if ScreenData.line[Row].center then
        Lines[Row] := CenterText(Lines[Row], Width);
      if Pos('$', Lines[Row]) > 0 then PreviewUnavailable := True;
    end;
    Glyphs := PreviewGlyphs;
    Unavailable := PreviewUnavailable;
  finally
    EndStyledBarFrame;
    PreviewThreadID := 0;
    PreviewRefreshPlugins := False;
    PreviewRefreshedKeys.Clear;
    PreviewStorage := Default(TDataStorage);
    PreviewDepth := 0;
  end;

  for Row := 1 to Height - 1 do
    if ScreenData.line[Row].contNextLine then
      Lines[Row + 1] := Copy(Lines[Row], Width + 1, MaxInt);
end;

procedure TData.EvaluateActionValue(const Expression: String; PreviewOnly: Boolean;
  out Value, Diagnostic: String);
begin
  Value := '';
  Diagnostic := '';
  if PreviewOnly then
  begin
    PreviewStorage := storage;
    PreviewThreadID := GetCurrentThreadID;
    ActionValuePreview := True;
    PreviewUnavailable := False;
    PreviewRefreshPlugins := True;
    PreviewFlash := LCDSmartieDisplayForm.doesflash;
    PreviewWidth := config.width;
    PreviewScreenNumber := LCDSmartieDisplayForm.CurrentScreen;
    PreviewDepth := 0;
    PreviewRefreshedKeys.Clear;
    PreviewGlyphs := Default(TGlyphBank);
  end;
  BeginActionDiagnosticCapture;
  try
    try
      Value := change(Expression);
    except
      on E: Exception do Diagnostic := E.Message;
    end;
  finally
    if Diagnostic = '' then Diagnostic := EndActionDiagnosticCapture
    else EndActionDiagnosticCapture;
    if PreviewOnly then
    begin
      if PreviewUnavailable and (Diagnostic = '') then Diagnostic := 'Value unavailable in preview.';
      ActionValuePreview := False;
      PreviewThreadID := 0;
      PreviewRefreshPlugins := False;
      PreviewRefreshedKeys.Clear;
      PreviewStorage := Default(TDataStorage);
      PreviewDepth := 0;
    end;
  end;
  if (Diagnostic = '') and (Pos('$', Expression) = 1) and (Value = Expression) then
    Diagnostic := 'Unresolved LCD Smartie command.';
end;

function TData.change(line: String; qstattemp: Integer = 1;
   bCacheResults: Boolean = false): String;
label
  endChange;
var
  Loop, GameScreen, DirectIndex: Integer;
begin
  if PreviewMode then
  begin
    if PreviewDepth >= 12 then
    begin
      PreviewUnavailable := True;
      Exit(PrintException('[Data: evaluation limit exceeded]'));
    end;
    Inc(PreviewDepth);
  end;
  if not BeginScreenErrorEvaluation then
  begin
    if PreviewMode then Dec(PreviewDepth);
    Exit(PrintException('[Data: evaluation limit exceeded]'));
  end;
  try
  try
      CheckScreenEvaluation(Line);
      for DirectIndex := 1 to 32 do
        Line := StringReplace(Line, '$(direct' + IntToStr(DirectIndex) + ')',
          '$DirectEval(' + IntToStr(DirectIndex) + ')', [rfReplaceAll, rfIgnoreCase]);
      Line := StringReplace(Line, '$(directact)', '$DirectEval(Command)', [rfReplaceAll, rfIgnoreCase]);
      Line := StringReplace(Line, '$(directscr)', '$DirectEval(Screen)', [rfReplaceAll, rfIgnoreCase]);
      Line := StringReplace(Line, '$(directtheme)', '$DirectEval(Theme)', [rfReplaceAll, rfIgnoreCase]);
      if PreviewMode and not ActionValuePreview then SuppressPreviewExternalVariables(Line);
      for Loop := 0 to DataThreads.Count-1 do begin
        if TObject(DataThreads[Loop]) is TGameDataThread then
        begin
          if PreviewMode then GameScreen := PreviewScreenNumber
          else GameScreen := LCDSmartieDisplayForm.activeScreen;
          TGameDataThread(DataThreads[Loop]).ResolveGameVariables(Line, qstattemp, GameScreen);
        end
        else if not PreviewMode or ActionValuePreview or not (TObject(DataThreads[Loop]) is TSenderDataThread) then
          TDataThread(DataThreads[Loop]).ResolveVariables(Line);
        if (Pos('$', line) = 0) then goto endChange;
      end;

      ResolveDirectVariables(Line);
      ResolvePluginVariables(line, qstattemp, bCacheResults);
      if (Pos('$', line) = 0) then goto endChange;
      ResolveOtherVariables(Line);
      if not PreviewMode or ActionValuePreview then ResolveFileVariables(Line);
      if (Pos('$', line) = 0) then goto endChange;
      ResolveLCDFunctionVariables(Line);
      ResolveWinampVariables(line);
      if (Pos('$', line) = 0) then goto endChange;
      ResolveTimeVariable(Line);

endChange:
  // Styled bars must wait until all screen rows have revealed their custom chars.
  if not (BarCollecting and HasStyledBar(Line)) then
    ResolveStringFunctionVariables(Line); // only do these after all others resolved
  CheckScreenEvaluation(Line);
  except
    on E: Exception do
    begin
      line := PrintException('[Unhandled Exception: ' + CleanString(E.Message) + ']');
    end;
  end;

  line := StringReplace(line, Chr($A), '', [rfReplaceAll]);
  line := StringReplace(line, Chr($D), '', [rfReplaceAll]);
  line := StringReplace(line, #226+#150+#136, #255, [rfReplaceAll]); // full Block
  line := StringReplace(line, #194+#176, #176, [rfReplaceAll]); // Degree - hd44780 only has a square degree in 223 so this is a custom
  line := StringReplace(line, #226+#128+#153, #39, [rfReplaceAll]); // Utf8 apostrophe
  line := StringReplace(line, #239+#191+#189, '?', [rfReplaceAll]); // un-representable character
  result := line;
  finally
    EndScreenErrorEvaluation(Result, BarCollecting or BarRendering);
    if PreviewMode then Dec(PreviewDepth);
  end;
end;


///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      E - M A I L    C H E C K I N G    P R O  C E D U R E S           ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

function TData.GetGotEmail : boolean;
begin
  Result := false;
  if assigned(EmailThread) then
    Result := EmailThread.GotEmail;
end;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      R E S O L V E    O T H E R    V A R I A B L E S                  ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////

procedure TData.ResolveDirectVariables(var Line: String);
var Args: array[1..MaxArgs] of String; Prefix, Postfix, Value, Remaining, Processed, RemainingValue: String; Count: Cardinal;
  function NestedArgument(const Before: String): Boolean;
  var I, J, Depth: Integer; Name: String;
  begin
    // These functions evaluate their arguments with change(). Let that inner
    // evaluation retrieve Direct data after the enclosing arguments are split.
    I := 1;
    Depth := 0;
    while I <= Length(Before) do
    begin
      if Depth > 0 then
      begin
        case Before[I] of
          '(': Inc(Depth);
          ')': Dec(Depth);
        end;
      end
      else if Before[I] = '$' then
      begin
        J := I + 1;
        while (J <= Length(Before)) and (Before[J] in ['A'..'Z', 'a'..'z', '0'..'9']) do Inc(J);
        if (J <= Length(Before)) and (Before[J] = '(') then
        begin
          Name := Copy(Before, I, J - I);
          if (Name = '$dll') or (Name = '$Add') or (Name = '$Sub') or (Name = '$Mul') or
             (Name = '$Div') or (Name = '$Round') or (Name = '$Count') or (Name = '$Store') or
             (Name = '$Fetch') or (Name = '$Center') or (Name = '$Chr') or (Name = '$Fill') or
             (Name = '$Color') or (Name = '$Bar') or HasStyledBar(Name + '(') or (Name = '$File') or
             (Name = '$LogFile') or (Name = '$MObutton') then
          begin Depth := 1; I := J; end;
        end;
      end;
      Inc(I);
    end;
    Result := Depth > 0;
  end;
begin
  if Pos('$DirectEval(', Line) > 0 then
  begin
    Remaining := Line;
    Processed := '';
    while DecodeArgs(Remaining, '$DirectEval', MaxArgs, Args, Prefix, Postfix, Count) do
    begin
      if NestedArgument(Processed + Prefix) then
        Processed := Processed + Copy(Remaining, 1, Length(Remaining) - Length(Postfix))
      else
      begin
        RequiredParameters(Count, 1, 1);
        Value := ExternalDirectValue(Trim(Args[1]), Config.DirectEnabled, Config.JsonEnabled);
        if Args[1] = 'Command' then
        begin
          if Value <> '1' then Value := '0';
        end
        else if Args[1] = 'Theme' then
        begin
          if Value = '' then Value := '0';
        end
        else if Pos('$', Value) > 0 then Value := change(Value);
        Processed := Processed + Prefix + EscapeScreenLiterals(Value);
      end;
      Remaining := Postfix;
      CheckScreenEvaluation(Processed + Remaining);
    end;
    Line := Processed + Remaining;
  end;
  if Pos('$Direct(', Line) = 0 then Exit;
  Remaining := Line;
  Processed := '';
  while DecodeArgs(Remaining, '$Direct', MaxArgs, Args, Prefix, Postfix, Count) do
  begin
    if NestedArgument(Processed + Prefix) then
      Processed := Processed + Copy(Remaining, 1, Length(Remaining) - Length(Postfix))
    else
    begin
      try
        RequiredParameters(Count, 1, 1);
        Value := Trim(Args[1]);
        if Value = '' then raise Exception.Create('Missing Direct value name');
        if Config.JsonEnabled and JsonExternalValue(Value, RemainingValue) then
          Processed := Processed + Prefix + EscapeScreenLiterals(RemainingValue)
        else
          Processed := Processed + Prefix + EscapeScreenLiterals(DirectValue(Value, Config.DirectLegacy or Config.DirectEnabled));
      except on E: Exception do Processed := Processed + Prefix + PrintException('[Direct: ' + E.Message + ']'); end;
    end;
    Remaining := Postfix;
    CheckScreenEvaluation(Processed + Remaining);
  end;
  Line := Processed + Remaining;
end;

procedure TData.ResolveOtherVariables(var line: String);
var
  args: Array [1..maxArgs] of String;
  prefix, postfix: String;
  numArgs: Cardinal;
  spacecount, StorageIndex: Integer;
  ccount: double;
  tempst : String;
  iPos1, iPos2 : Integer;
  screenResolution: String;
  t: extended;
  fmt: TFormatSettings;
begin
  fmt := DefaultFormatSettings;
  fmt.DecimalSeparator := '.';

  while decodeArgs(line, '$ActionEnabled', maxArgs, args, prefix, postfix, numargs) do
  begin
    try
      RequiredParameters(numargs, 1, 1);
      StorageIndex := StrToInt(args[1]);
      if (StorageIndex < Low(config.actionsArray)) or (StorageIndex > High(config.actionsArray)) then
        raise ERangeError.Create('Action index out of range.');
      if LowerCase(config.actionsArray[StorageIndex, 5]) = 'true' then
        tempst := '1'
      else
        tempst := '0';
      line := prefix + tempst + postfix;
    except
      on E: Exception do
        line := prefix + PrintException('[ActionEnabled: ' + E.Message + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$ScreenReso', maxArgs, args, prefix, postfix, numargs) do
  begin
    try
      RequiredParameters(numargs, 1, 1);
      StorageIndex := StrToInt(args[1]);
      if (StorageIndex < 0) or (StorageIndex >= Screen.MonitorCount) then
        raise ERangeError.Create('Monitor index out of range.');
      screenResolution := IntToStr(Screen.Monitors[StorageIndex].Width) + 'x' +
        IntToStr(Screen.Monitors[StorageIndex].Height);
      line := prefix + screenResolution + postfix;
    except
      on E: Exception do
        line := prefix + PrintException('[ScreenReso: ' + E.Message + ']') + postfix;
    end;
  end;

  if (pos('$ScreenReso', line) <> 0) then
  begin
    screenResolution := IntToStr(Screen.DesktopWidth) + 'x' +
      IntToStr(Screen.DesktopHeight);

    line := StringReplace(line, '$ScreenReso', screenResolution,
      [rfReplaceAll]);
  end;

  if decodeArgs(line, '$MObutton', maxArgs, args, prefix, postfix, numargs)
    then
  begin
    spacecount := 0;
    if (numargs = 1) and (cLastKeyPressed = change(args[1])) then spacecount := 1;

    line := prefix + intToStr(spacecount) + postfix;
  end;

  if pos('$ScreenChanged', line) <> 0 then
  begin
    spacecount := 0;
    if bNewScreenEvent and (not PreviewMode or ActionValuePreview) then
      spacecount := 1;

    line := StringReplace(line, '$ScreenChanged', IntToStr(spacecount), [rfReplaceAll]);
  end;

  while decodeArgs(line, '$Count', maxArgs, args, prefix, postfix, numargs)
    do
  begin
    ccount := 0;
    try
      RequiredParameters(numargs, 1, 1);
      tempst := change(args[1]);
      iPos1 := 1;
      iPos2 := pos('#', tempst);

      repeat
        if (iPos2 = 0) then
          ccount := ccount + StrToFloatN(tempst, iPos1, length(tempst)-iPos1+1)
        else
          ccount := ccount + StrToFloatN(tempst, iPos1, iPos2-iPos1);
        iPos1 := iPos2 + 1;
        iPos2 := PosEx('#', tempst, iPos1);
      until (iPos1 = 1);

      line := prefix + FloatToStr(ccount, fmt) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Count: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Store', maxArgs, args, prefix, postfix, numargs)
  do
  begin
    try
      RequiredParameters(numargs, 2, 2);
      StorageIndex := StrToInt(change(args[2]));
      if (StorageIndex < Low(storage)) or (StorageIndex > High(storage)) then
        raise ERangeError.Create('Storage index out of range.');
      if PreviewMode then PreviewStorage[StorageIndex] := change(args[1])
      else storage[StorageIndex] := change(args[1]);
      line := prefix + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Count: '
          + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Fetch', maxArgs, args, prefix, postfix, numargs)
  do
  begin
    ccount := 0;
    try
      RequiredParameters(numargs, 1, 1);
      StorageIndex := StrToInt(change(args[1]));
      if (StorageIndex < Low(storage)) or (StorageIndex > High(storage)) then
        raise ERangeError.Create('Storage index out of range.');
      if PreviewMode then line := prefix + PreviewStorage[StorageIndex] + postfix
      else line := prefix + storage[StorageIndex] + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Count: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Round', maxArgs, args, prefix, postfix, numargs)
  do
  begin
    try
      RequiredParameters(numargs, 2, 2);
      t := power(10, strtoint(change(args[2])));
      line := prefix + floattostr(round(strtofloat(change(args[1]),fmt)*t)/t,fmt) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Round: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Add', maxArgs, args, prefix, postfix, numargs)
  do
  begin
    try
      RequiredParameters(numargs, 2, 2);
      line := prefix + floattostr(strtofloat(change(args[1]),fmt) + strtofloat(change(args[2]),fmt),fmt) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Add: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Sub', maxArgs, args, prefix, postfix, numargs)
  do
  begin
    try
      RequiredParameters(numargs, 2, 2);
      line := prefix + floattostr(strtofloat(change(args[1]),fmt) - strtofloat(change(args[2]),fmt),fmt) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Sub: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Mul', maxArgs, args, prefix, postfix, numargs)
  do
  begin
    try
      RequiredParameters(numargs, 2, 2);
      line := prefix + floattostr(strtofloat(change(args[1]),fmt) * strtofloat(change(args[2]),fmt),fmt) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Mul: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Div', maxArgs, args, prefix, postfix, numargs)
  do
  begin
    try
      RequiredParameters(numargs, 2, 2);
      line := prefix + floattostr(strtofloat(change(args[1]),fmt) / strtofloat(change(args[2]),fmt),fmt) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Div: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while pos('$ActiveScreen', line) <> 0 do
  begin
    if PreviewMode then
      line := StringReplace(line, '$ActiveScreen', IntToStr(PreviewScreenNumber), [rfReplaceAll])
    else
      line := StringReplace(line, '$ActiveScreen', IntToStr(LCDSmartieDisplayForm.CurrentScreen), [rfReplaceAll])
  end;

end;

procedure TData.ResolveTimeVariable(var line: String);
var
  tempst, line2 : String;
  StartPos, EndPos: Integer;
begin
  while pos('$Time(', line) <> 0 do
  begin
    CheckScreenEvaluation(Line, '$Time');
    StartPos := Pos('$Time(', Line);
    EndPos := PosEx(')', Line, StartPos + 6);
    try
      line2 := copy(line, StartPos + 6, length(line));
      if (pos(')', line2) = 0) then
        raise Exception.Create('No ending bracket');
      line2 := copy(line2, 1, pos(')', line2)-1);
      tempst := formatdatetime(line2, now, localeFormat);
      line := StringReplace(line, '$Time(' + line2 + ')', tempst, []);
    except
      on E: Exception do
      begin
        if EndPos = 0 then EndPos := Length(Line);
        Delete(Line, StartPos, EndPos - StartPos + 1);
        Insert(PrintException('[Time: ' + E.Message + ']'), Line, StartPos);
      end;
    end;
  end;
end;

procedure TData.ResolveLCDFunctionVariables(var line: String);
var
  spaceline, line2 : String;
  h, iPos1, iPos2 : Integer;
  args: Array [1..maxArgs] of String;
  prefix, postfix: String;
  numArgs: Cardinal;
  r,g,b, Slot: Integer;
  Glyph: TCustomArray;
  Origin: TGlyphOwner;
begin
  iPos1 :=  pos('$CustomChar(', line);
  while (iPos1 <> 0) do
  begin
    CheckScreenEvaluation(Line, '$CustomChar');
    try
      iPos2 := PosEx(')', line, iPos1+12);
      if (iPos2 = 0) then
        raise Exception.Create('No ending bracket');
      if not TryParseCustomGlyphRows(Copy(Line, iPos1 + 12, iPos2 - (iPos1 + 12)), Slot, Glyph) then
        raise Exception.Create('Invalid char definition');
      if PluginGlyphDepth > 0 then Origin := goPlugin else Origin := goInline;
      // Source priority is evaluated per slot; only same or higher owners can replace it.
      if not BarCollecting or (Origin >= BarOwners[Slot]) then
      begin
        if BarCollecting then
        begin
          BarOwners[Slot] := Origin;
          BarReserved[Slot] := True;
        end;
        if PreviewMode then PreviewGlyphs[Slot] := Glyph
        else LCDSmartieDisplayForm.customchar(AnsiMidStr(line, iPos1+12, iPos2-(iPos1+12)));
      end;
      Delete(line, iPos1, iPos2-iPos1+1);
    except
      on E: Exception do
      begin
        if iPos2 = 0 then iPos2 := Length(Line);
        Delete(Line, iPos1, iPos2 - iPos1 + 1);
        Insert(PrintException('[CustomChar: ' + E.Message + ']'), Line, iPos1);
      end;
    end;
    iPos1 :=  PosEx('$CustomChar(', line, iPos1);
  end;

  while (pos('$Flash(', line) <> 0) and not (BarCollecting and HasStyledBar(Line)) do
  begin
    CheckScreenEvaluation(Line, '$Flash');
    try
      iPos1 := Pos('$Flash(', Line);
      iPos2 := PosEx('$)$', Line, iPos1 + 7);
      if iPos2 = 0 then raise Exception.Create('Missing closing $)$');
      line2 := Copy(Line, iPos1 + 7, iPos2 - iPos1 - 7);
      if (PreviewMode and PreviewFlash) or ((not PreviewMode) and LCDSmartieDisplayForm.doesflash) then
      begin
        spaceline := '';
        for h := 1 to length(line2) do
        begin
          spaceline := spaceline + ' ';
        end;
      end
      else
      begin
        spaceline := line2;
      end;
      Delete(Line, iPos1, iPos2 + 3 - iPos1);
      Insert(spaceline, Line, iPos1);
    except
      on E: Exception do
      begin
        iPos1 := Pos('$Flash(', Line);
        iPos2 := PosEx('$)$', Line, iPos1 + 7);
        if iPos2 = 0 then iPos2 := Length(Line) else Inc(iPos2, 2);
        Delete(Line, iPos1, iPos2 - iPos1 + 1);
        Insert(PrintException('[Flash: ' + E.Message + ']'), Line, iPos1);
      end;
    end;
  end;

  while decodeArgs(line, '$Color', maxArgs, args, prefix, postfix, numargs)
  do
  begin
    try
      RequiredParameters(numargs, 3, 3);
      r := strtoint(change(args[1]));
      g := strtoint(change(args[2]));
      b := strtoint(change(args[3]));
      if r > 255 then r := 255;
      if g > 255 then g := 255;
      if b > 255 then b := 255;
      if r < 0 then r := 0;
      if g < 0 then g := 0;
      if b < 0 then b := 0;
      if not PreviewMode then LCDSmartieDisplayForm.lcd.SetColor(r, g, b);
      line := prefix + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Color: '
          + CleanString(E.Message) + ']') + postfix;
    end;
  end;

end;

procedure TData.ResolveStringFunctionVariables(var line: String);
var
  args: Array [1..maxArgs] of String;
  prefix, postfix: String;
  numArgs: Cardinal;
  x, iPos1, iPos2, iPos3: Integer;
  spacecount : Integer;
  spaceline : string;
begin
  ResolveStyledBars(Line);
  if BarRendering and (Pos('$Flash(', Line) > 0) then ResolveLCDFunctionVariables(Line);

  iPos1 := pos('$Right(', line);
  while iPos1 <> 0 do
  begin
    CheckScreenEvaluation(Line, '$Right');
    try
      iPos2 := PosEx(',$', line, iPos1+1);
      if (iPos2 = 0) then
        raise Exception.Create('Missing ",$"');

      iPos3 := PosEx('%)', line, iPos2+2);
      if (iPos3 = 0) then
        raise Exception.Create('Missing "%)"');

      spacecount := StrToIntN(line, iPos2 + 2, iPos3-(iPos2+2));
      if spacecount > 65535 then raise Exception.Create('Column number exceeds 65535');
      Delete(line, iPos2, (iPos3+2)-iPos2);
      Delete(line, iPos1, 7);
      if (spacecount >  iPos2-(iPos1+7)) then
        Insert(DupeString(' ', spacecount-(iPos2-(iPos1+7))), line, iPos1);
    except
      on E: Exception do
      begin
        if iPos2 = 0 then iPos3 := 0;
        if iPos3 = 0 then iPos3 := Length(Line) else Inc(iPos3);
        Delete(Line, iPos1, iPos3 - iPos1 + 1);
        Insert(PrintException('[Right: ' + E.Message + ']'), Line, iPos1);
      end;
    end;

    iPos1 := PosEx('$Right(',line,iPos1);
  end;

  while decodeArgs(line, '$Center', maxArgs, args, prefix, postfix, numargs)
    do
  begin
    try
      RequiredParameters(numargs, 1, 2);
      if numargs = 1 then
      begin
        if PreviewMode then spacecount := PreviewWidth else spacecount := config.width;
      end
      else spacecount := StrToInt(change(args[2]));
      if spacecount > 65535 then raise Exception.Create('Column number exceeds 65535');
      if PreviewMode then spacecount := EnsureRange(spacecount, 0, MaxCols);

      line := prefix + CenterText(change(args[1]), spacecount) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Center: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Chr', maxArgs, args, prefix, postfix, numargs) do
  begin
    try
      RequiredParameters(numargs, 1, 1);
      line := prefix + Chr(StrToInt(change(args[1]))) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Chr: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$Fill', maxArgs, args, prefix, postfix, numargs) do
  begin
    try
      RequiredParameters(numargs, 1, 1);
      if not TryStrToInt(change(args[1]), spacecount) then
        raise Exception.Create('Expected a column number');
      // Allow long scrolling text without allocating an unbounded string.
      if spacecount > 65535 then
        raise Exception.Create('Column number exceeds 65535');
      if PreviewMode then spacecount := EnsureRange(spacecount, 0, MaxCols);
      spaceline := '';

      if spacecount > length(prefix) then
        spaceline := DupeString(' ', spacecount - length(prefix));

      line := prefix + spaceline + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Fill: ' + E.Message + ']') +
        postfix;
    end;
  end;

  while decodeArgs(line, '$Bar', maxArgs, args, prefix, postfix, numargs)
    do
  begin
    try
      RequiredParameters(numargs, 3, 3);
      spacecount := StrToInt(change(args[3]));
      if spacecount > 65535 then raise Exception.Create('Bar width exceeds 65535');
      spacecount := Max(0, spacecount) * 3;
      if PreviewMode then spacecount := EnsureRange(spacecount, 0, MaxCols * 3);

      if (StrToFloat(change(args[2]), localeFormat) <> 0) then
        x := round(StrToFloat(change(args[1]), localeFormat)
                  * spacecount / StrToFloat(change(args[2]), localeFormat))
      else x := 0;

      line := prefix + RenderLegacyBar(spacecount, x) + postfix;
    except
      on E: Exception do line := prefix + PrintException('[Bar: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;

end;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      L O A D   F R O M    F I L E    P R O C E D U R E S              ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////


procedure TData.ResolveFileVariables(var line: String);
var
  hdcounter: Integer;
  args: Array [1..maxArgs] of String;
  prefix, postfix: String;
  numArgs: Cardinal;
  spaceline, sFileloc : string;
  i,iFileline: Integer;
  FileStream: TFileStream;
  Lines: TStringList;
  fFile3: textfile;
  line3 : string;
  iBytesToRead: Integer;
  counter3: Integer;
begin
  hdcounter := 0;
  while decodeArgs(line, '$LogFile', maxArgs, args, prefix, postfix,
    numargs) do
  begin
    try
      hdcounter := hdcounter + 1;
      if hdcounter > 4 then
        raise Exception.Create('Too many log file commands');

      RequiredParameters(numargs, 2, 2);
      sFileloc := change(args[1]);
      if sFileloc = '' then raise Exception.Create('Missing file name');
      if (sFileloc[1] = '"') and (sFileloc[Length(sFileLoc)] = '"') then
        sFileloc := copy(sFileloc, 2, Length(sFileloc)-2);

      if (not FileExists(sFileloc)) then
        raise Exception.Create('No such file');

      iFileline := StrToInt(change(args[2]));

      if iFileline > 3 then iFileline := 3;
      if iFileline < 0 then iFileline := 0;

      FileStream := TFileStream.Create(sFileloc, fmOpenRead or fmShareDenyNone);
      try
        iBytesToRead := 1024;
        if FileStream.Size < iBytesToRead then iBytesToRead := FileStream.Size;
        if iBytesToRead = 0 then raise Exception.Create('File is empty');
        SetLength(spaceline, iBytesToRead);
        FileStream.Seek(-iBytesToRead, soFromEnd);
        FileStream.ReadBuffer(spaceline[1], iBytesToRead);
      finally
        FileStream.Free;
      end;

      Lines := TStringList.Create;
      try
        Lines.Text := spaceline;
        i := Lines.Count - Max(1, iFileline);
        if (i < 0) or (i >= Lines.Count) then raise Exception.Create('Line not available');
        spaceline := stripspaces(Lines[i]);
      finally
        Lines.Free;
      end;
      if (pos('] ', spaceline) <> 0) then
        spaceline := copy(spaceline, pos('] ', spaceline) + 2, length(spaceline));

      for i := 0 to 7 do spaceline := StringReplace(spaceline, chr(i), '',
        [rfReplaceAll]);
      line := prefix + spaceline + postfix;
    except
      on E: Exception do line := prefix + PrintException('[LogFile: '
        + CleanString(E.message) + ']') + postfix;
    end;
  end;

  while decodeArgs(line, '$File', maxArgs, args, prefix, postfix, numargs) do
  begin
    try
      RequiredParameters(numargs, 2, 2);
      sFileloc := change(args[1]);
      if sFileloc = '' then raise Exception.Create('Missing file name');
      if (sFileloc[1] = '"') and (sFileloc[Length(sFileLoc)] = '"') then
        sFileloc := copy(sFileloc, 2, Length(sFileloc)-2);
      iFileline := StrToInt(change(args[2]));
      if (not FileExists(sFileloc)) then
        raise Exception.Create('No such file');
      assignfile(fFile3, sFileloc);
      reset(fFile3);
      try
        line3 := '';
        for counter3 := 1 to iFileline do
        begin
          if EOF(fFile3) then raise Exception.Create('Line not available');
          ReadLn(fFile3, line3);
        end;
      finally
        CloseFile(fFile3);
      end;
      line := prefix + line3 + postfix;
    except
      on E: Exception do line := prefix + PrintException('[File: '
        + CleanString(E.Message) + ']') + postfix;
    end;
  end;
end;

///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////
////                                                                       ////
////      D L L    P L U G I N        P R O C E D U R E S                  ////
////                                                                       ////
///////////////////////////////////////////////////////////////////////////////
///////////////////////////////////////////////////////////////////////////////


function TData.ResolvePluginAnswer(const Answer: String; Row: Integer): String;
begin
  Inc(PluginGlyphDepth);
  try
    Result := change(Answer, Row);
  finally
    Dec(PluginGlyphDepth);
  end;
end;

function TData.PluginCacheKey(Index, Func: Integer; const A, B: String): String;
begin
  // Length prefixes preserve arbitrary commas, separators and nested results.
  Result := IntToStr(Index) + ':' + IntToStr(Func) + ':' +
    IntToStr(Length(A)) + ':' + A + IntToStr(Length(B)) + ':' + B;
end;

procedure TData.ClearPluginCache;
var I: Integer;
begin
  for I := 0 to FPluginCache.Count - 1 do FPluginCache.Objects[I].Free;
  FPluginCache.Clear;
end;

function TData.ScreenPluginValue(Index, Func: Integer; const A, B, Key: String; ExpectedGeneration: Cardinal): String;
var Occurrence, CacheIndex: Integer; CacheKey: String; Entry: TPluginCacheEntry;
    Session: TPluginSession; Tick, Interval: QWord;
begin
  Session := FPlugins.Sessions[Index];
  if Session = nil then Exit('[Dll: Plugin could not be loaded]');
  if (ExpectedGeneration <> 0) and (Session.Generation <> ExpectedGeneration) then
    Exit('[Dll: Plugin restarted; retry named function]');
  CacheIndex := FPluginOccurrences.IndexOf(Key);
  if CacheIndex < 0 then
  begin
    Occurrence := 1;
    FPluginOccurrences.AddObject(Key, TObject(PtrInt(Occurrence)));
  end
  else
  begin
    Occurrence := PtrInt(FPluginOccurrences.Objects[CacheIndex]) + 1;
    FPluginOccurrences.Objects[CacheIndex] := TObject(PtrInt(Occurrence));
  end;
  // Separate occurrences of an identical expression preserve the historical
  // behavior of plugins whose functions advance an internal cursor or state.
  CacheKey := IntToStr(Occurrence) + ':' + Key;
  CacheIndex := FPluginCache.IndexOf(CacheKey);
  Tick := GetTickCount64;
  Interval := Max(QWord(Max(0, config.dllPeriod)), QWord(Session.Interval));
  if CacheIndex >= 0 then
  begin
    Entry := TPluginCacheEntry(FPluginCache.Objects[CacheIndex]);
    if not bForceRefresh and Session.Alive and
      (Entry.Generation = Session.Generation) and (Tick - Entry.Timestamp < Interval) then
      Exit(Entry.Value);
  end
  else
  begin
    if FPluginCache.Count >= 4096 then
    begin
      FPluginCache.Objects[0].Free;
      FPluginCache.Delete(0);
    end;
    Entry := TPluginCacheEntry.Create;
    FPluginCache.AddObject(CacheKey, Entry);
  end;
  Result := CallPlugin(Index, Func, A, B, ExpectedGeneration);
  if (ExpectedGeneration <> 0) and (Session.Generation <> ExpectedGeneration) then
  begin Entry.Generation := 0; Entry.Timestamp := 0; Exit; end;
  Entry.Value := Result;
  Entry.Timestamp := GetTickCount64;
  Entry.Generation := Session.Generation;
end;

procedure TData.ResolvePluginVariables(var Line: String; qstattemp: Integer;
  bCacheResults: Boolean);
var Args: array[1..MaxArgs] of String; Prefix, Postfix, Answer, Key, PluginName, A, B,
    FunctionToken, AliasError: String;
    NumArgs, ExpectedGeneration: Cardinal; PluginIndex, Func, ActiveIndex: Integer;
begin
  while DecodeArgs(Line, '$dll', MaxArgs, Args, Prefix, Postfix, NumArgs) do
  begin
    try
      RequiredParameters(NumArgs, 4, 4);
      PluginName := change(Args[1]);
      FunctionToken := change(Args[2]);
      ExpectedGeneration := 0;
      if TryStrToInt(FunctionToken, Func) then
      begin
        if Func = 0 then Func := 10;
        A := change(Args[3], qstattemp);
        B := change(Args[4], qstattemp);
        if (config.DirectLegacy or config.JsonEnabled) and SameText(NormalizePluginName(PluginName), 'direct.dll') and
           LegacyDirectValue(Func, A, B, Answer, config.DirectLegacy, config.JsonEnabled) then
        begin
          Line := Prefix + ResolvePluginAnswer(Answer, qstattemp) + Postfix;
          Continue;
        end;
        PluginIndex := FindPlugin(PluginName);
      end
      else
      begin
        if not IsPluginFunctionAlias(FunctionToken) then
          raise Exception.Create('Invalid function name or number');
        PluginIndex := FindPlugin(PluginName);
        if not FPlugins.ResolveAlias(PluginIndex, FunctionToken,
          not PreviewMode or PreviewRefreshPlugins, Func, ExpectedGeneration, AliasError) then
        begin
          if PreviewMode then PreviewUnavailable := True;
          if PreviewMode and (not PreviewRefreshPlugins) and (AliasError = '') then
          begin Line := Prefix + '[plugin]' + Postfix; Continue; end;
          raise Exception.Create(AliasError);
        end;
        A := change(Args[3], qstattemp);
        B := change(Args[4], qstattemp);
      end;
      Key := PluginCacheKey(PluginIndex, Func, A, B);
      for ActiveIndex := 1 to ActivePluginDepth do
        if ActivePluginKeys[ActiveIndex] = Key then
          raise Exception.Create('Recursive plugin call: ' + PluginName + ' function ' + IntToStr(Func));
      // Leave room for evaluation of the next call's arguments.
      if (ActivePluginDepth >= High(ActivePluginKeys) - 2) or
         (PreviewMode and (ActivePluginDepth >= 10)) then
        raise Exception.Create('Plugin nesting limit exceeded');
      Inc(ActivePluginDepth);
      ActivePluginKeys[ActivePluginDepth] := Key;
      try
        if PreviewMode then
        begin
          if PreviewRefreshPlugins and (PreviewRefreshedKeys.IndexOf(Key) < 0) then
          begin
            PreviewRefreshedKeys.Add(Key);
            Answer := CallPlugin(PluginIndex, Func, A, B, ExpectedGeneration);
            RememberPreviewPluginResult(Key, Answer, PluginIndex, ExpectedGeneration);
          end
          else if not FindPreviewPluginResult(Key, PluginIndex, Answer, ExpectedGeneration) then
          begin
            PreviewUnavailable := True;
            Answer := '[plugin]';
          end;
        end
        else
        begin
          if bCacheResults then Answer := ScreenPluginValue(PluginIndex, Func, A, B, Key, ExpectedGeneration)
          else Answer := CallPlugin(PluginIndex, Func, A, B, ExpectedGeneration);
          RememberPreviewPluginResult(Key, Answer, PluginIndex, ExpectedGeneration);
        end;
        if IsPluginDiagnostic(Answer) then
        begin
          if PreviewMode then PreviewUnavailable := True;
          Answer := PrintException(Answer);
        end
        else Answer := ResolvePluginAnswer(Answer, qstattemp);
        Line := Prefix + Answer + Postfix;
      finally
        ActivePluginKeys[ActivePluginDepth] := '';
        Dec(ActivePluginDepth);
      end;
    except on E: Exception do
      Line := Prefix + PrintException('[Dll: ' + CleanString(E.Message) + ']') + Postfix;
    end;
  end;
end;

function TData.PluginDirect(const Name: String): Boolean;
var Names: TStringList;
begin
  Names := TStringList.Create;
  try
    Names.Delimiter := ';';
    Names.StrictDelimiter := True;
    Names.CaseSensitive := False;
    Names.DelimitedText := config.DirectPluginNames;
    Result := Names.IndexOf(NormalizePluginName(Name)) >= 0;
  finally Names.Free; end;
end;

function TData.FindPlugin(const sDllName: String): Cardinal;
begin
  Result := FPlugins.Find(sDllName, config.ShowLegacyLoader, PluginDirect(sDllName));
end;

function TData.CallPlugin(uiDll: Integer; iFunc: Integer;
  const sParam1, sParam2: String; ExpectedGeneration: Cardinal): String;
begin
  if iFunc = 0 then iFunc := 10;
  if (iFunc < 1) or (iFunc > PluginMaxFunctions) then Exit('[Dll: Function number out of range]');
  Result := FPlugins.Execute(uiDll, PluginCall, iFunc, sParam1, sParam2, ExpectedGeneration);
end;

function TData.CallPluginToken(uiDll: Integer; const FunctionToken, A, B: String): String;
var FunctionId: Integer; Generation: Cardinal; ErrorText: String;
begin
  if TryStrToInt(FunctionToken, FunctionId) then
    Exit(CallPlugin(uiDll, FunctionId, A, B));
  if not FPlugins.ResolveAlias(uiDll, FunctionToken, True, FunctionId, Generation, ErrorText) then
    Exit('[Dll: ' + ErrorText + ']');
  Result := CallPlugin(uiDll, FunctionId, A, B, Generation);
end;

function TData.GetPluginInfo(dllName: String): String;
begin
  Result := FPlugins.Execute(FindPlugin(dllName), PluginInfo, 0, '', '');
  if IsPluginDiagnostic(Result) then raise Exception.Create(Result);
end;

function TData.GetPluginDemos(dllName: String): String;
begin
  Result := FPlugins.Execute(FindPlugin(dllName), PluginDemo, 0, '', '');
  if IsPluginDiagnostic(Result) then raise Exception.Create(Result);
end;

function TData.GetPluginFunctions(const Name: String): String;
begin
  Result := FPlugins.Execute(FindPlugin(Name), PluginFunctions, 0, '', '');
  if IsPluginDiagnostic(Result) then raise Exception.Create(Result);
end;

function TData.GetPluginDescription(const Name: String): String;
begin
  Result := FPlugins.Execute(FindPlugin(Name), PluginDescription, 0, '', '');
  if IsPluginDiagnostic(Result) then Result := '';
end;

function TData.GetPluginSettings(const Name: String; out Definitions: TPluginSettingDefinitions;
  out Values: TPluginSettingValues; out Warning: String): Boolean;
begin
  Result := FPlugins.GetSettings(FindPlugin(Name), Definitions, Values, Warning);
end;

function TData.ApplyPluginSettings(const Name: String; const Values: TPluginSettingValues;
  out ErrorText: String): Boolean;
begin
  Result := FPlugins.ApplySettings(FindPlugin(Name), Values, ErrorText);
  // A changed settings generation invalidates cached screen and preview values,
  // even when a rejected change had to restart the worker with its old settings.
  ClearPluginCache;
  ClearPreviewPluginCache;
end;

function TData.TryCachedPluginDescriptions(const Name: String;
  out Descriptions: TPluginFunctionDescriptions): Boolean;
begin
  Result := FPlugins.TryCachedDescriptions(Name, Descriptions);
end;

function TData.GetPluginFunctionDescriptions(const Name: String;
  out Descriptions: TPluginFunctionDescriptions): Boolean;
begin
  Result := FPlugins.DescribeFunctions(FindPlugin(Name), True, Descriptions);
end;

function TData.GetPluginArch(dllName: String): Integer;
var Session: TPluginSession;
begin
  Session := FPlugins.Sessions[FindPlugin(dllName)];
  if Assigned(Session) then Result := Session.Kind else Result := 0;
end;

function TData.GetPluginStatus(const Name: String): String;
begin
  Result := FPlugins.Status(Name);
end;

function TData.TryPluginStatusSnapshot(Values: TStrings): Boolean;
begin
  Result := FPlugins.TryStatusSnapshot(Values);
end;

function TData.PluginDiagnostics: String;
begin
  Result := FPlugins.Diagnostics;
end;

procedure TData.RestartPlugin(const Name: String);
begin
  FPlugins.Restart(FindPlugin(Name), PluginDirect(Name));
  ClearPluginCache;
  ClearPreviewPluginCache;
end;

procedure TData.SetPluginDirect(const Name: String; Direct: Boolean);
var Names: TStringList; Canonical: String; I: Integer;
begin
  Canonical := NormalizePluginName(Name);
  Names := TStringList.Create;
  try
    Names.Delimiter := ';';
    Names.StrictDelimiter := True;
    Names.CaseSensitive := False;
    Names.DelimitedText := config.DirectPluginNames;
    I := Names.IndexOf(Canonical);
    if Direct and (I < 0) then Names.Add(Canonical)
    else if not Direct and (I >= 0) then Names.Delete(I);
    config.DirectPluginNames := Names.DelimitedText;
  finally Names.Free; end;
  RestartPlugin(Name);
end;

end.
