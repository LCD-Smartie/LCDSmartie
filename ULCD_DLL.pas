unit ULCD_DLL;

interface

uses
  ULCD;

type
  pboolean = ^boolean;
  TCustomArray = array[0..7] of byte;

  TInitFunc = function(SizeX,SizeY : byte; StartupParameters : pchar; OK : pboolean) : pchar; stdcall;
  TDoneProc = procedure; stdcall;
  TSetPositionProc = procedure(X, Y: byte); stdcall;
  TWriteProc = procedure(Str : pchar); stdcall;
  TCustomChar = procedure(Chr : byte; Data : TCustomArray); stdcall;
  TReadKeyFunc = function : word; stdcall;
  TSetBacklightProc = procedure(LightOn : boolean); stdcall;
  TSetContrastProc = procedure(Contrast : byte); stdcall;
  TSetBrightnessProc = procedure(Brightness : byte); stdcall;
  TPowerResumeProc = procedure; stdcall;
  TSetGPOProc = procedure(GPO : byte; GPOOn : boolean); stdcall;
  TSetFanProc = procedure(T1,T2 : byte); stdcall;
  TCustomCharIndex = function(Index : byte) : byte; stdcall;
  TSetColorProc = procedure(Red: byte; Green: byte; Blue: byte); stdcall;

  TLCD_DLL = class(TLCD)
  public
    procedure SetPosition(X, Y: integer); override;
    procedure Write(Str: string); override;
    procedure Flush; override;
    procedure CustomChar(Chr: integer; Data: array of byte); override;
    procedure Setbacklight(On: boolean); override;
    function  ReadKey(var Key: char) : Boolean; override;
    procedure SetFan(T1, T2: integer); override;
    procedure SetGPO(gpo: Byte; On: boolean); override;
    procedure SetContrast(Level: integer); override;
    procedure SetBrightness(Level: integer); override;
    procedure PowerResume; override;
    procedure SetColor(Red: byte; Green: byte; Blue: byte); override;
    constructor CreateDLL(SizeX,SizeY : byte; DLLName,StartupParameters : string);
    destructor Destroy; override;
  private
    { Private declarations }
    MyDLL: HMODULE;
    InitFunc : TInitFunc;
    DoneProc : TDoneProc;
    FlushProc : TDoneProc;
    SetPositionProc : TSetPositionProc;
    WriteProc : TWriteProc;
    CustomCharProc : TCustomChar;
    ReadKeyFunc : TReadKeyFunc;
    SetBacklightProc : TSetBacklightProc;
    SetContrastProc : TSetContrastProc;
    SetBrightnessProc : TSetBrightnessProc;
    PowerResumeProc : TPowerResumeProc;
    SetGPOProc : TSetGPOProc;
    SetFanProc : TSetFanProc;
    CustomIndex : TCustomCharIndex;
    CustomCharIndex : array[1..8] of byte;
    SetColorProc: TSetColorProc;
    OK : boolean;
    InitAttempted: Boolean;
  end;

implementation

uses
  Windows,SysUtils;

constructor TLCD_DLL.CreateDLL(SizeX,SizeY : byte; DLLName,StartupParameters : string);
var
  S : string;
  Loop : byte;
begin
  inherited Create;
  CustomCharIndex[1] := 176;
  CustomCharIndex[2] := 158;
  for Loop := 3 to 8 do
    CustomCharIndex[Loop] := 128+Loop;
  S := ExtractFilePath(ParamStr(0)) + 'displays\' + DLLName;
  if not FileExists(S) then
    raise EInOutError.Create('DLL not found: ' + S);
  MyDLL := LoadLibrary(PChar(S));
  if MyDLL = 0 then
    raise EInOutError.Create('Unable to load display DLL ' + DLLName + ': ' + SysErrorMessage(GetLastError));

  InitFunc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_Init'));
  DoneProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_Done'));
  FlushProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_Flush'));
  SetPositionProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_SetPosition'));
  WriteProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_Write'));
  CustomCharProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_CustomChar'));
  ReadKeyFunc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_ReadKey'));
  SetBacklightProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_SetBacklight'));
  SetContrastProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_SetContrast'));
  SetBrightnessProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_SetBrightness'));
  PowerResumeProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_PowerResume'));
  SetGPOProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_SetGPO'));
  SetFanProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_SetFan'));
  CustomIndex := GetProcAddress(MyDLL, PChar('DISPLAYDLL_CustomCharIndex'));
  SetColorProc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_SetColor'));
  if not Assigned(InitFunc) then
    raise EInOutError.Create('Missing DISPLAYDLL_Init in ' + DLLName);
  if not Assigned(WriteProc) then
    raise EInOutError.Create('Missing DISPLAYDLL_Write in ' + DLLName);

  // Even a failed initialization can have opened a socket or serial port.
  InitAttempted := True;
  S := String(InitFunc(SizeX, SizeY, PChar(StartupParameters), @OK));
  if not OK then
    raise EInOutError.Create('DLL Initialize error: ' + S);
  if Assigned(CustomIndex) then
    for Loop := 1 to 8 do
      CustomCharIndex[Loop] := CustomIndex(Loop);
end;

destructor TLCD_DLL.Destroy;
begin
  OK := False;
  try
    if MyDLL <> 0 then
    try
      if InitAttempted and Assigned(DoneProc) then
      begin
        InitAttempted := False;
        try
          DoneProc;
        except
          on E: Exception do OutputDebugString(PChar('Display driver cleanup: ' + E.Message));
        end;
      end;
    finally
      if not FreeLibrary(MyDLL) then
        OutputDebugString(PChar('Display DLL unload: ' + SysErrorMessage(GetLastError)));
      MyDLL := 0;
    end;
  finally
    inherited Destroy;
  end;
end;

procedure TLCD_DLL.Flush;
begin
  if OK and Assigned(FlushProc) then
  try
    FlushProc;
  except
    on E: Exception do RecordFrameError('Flush: ' + E.Message);
  end;
end;

procedure TLCD_DLL.PowerResume;
begin
  if OK and assigned(PowerResumeProc) then begin
    try
      PowerResumeProc;
    except
    end;
  end;
end;

procedure TLCD_DLL.setContrast(Level: integer);
begin
  if OK and assigned(SetContrastProc) then begin
    try
      SetContrastProc(Level);
    except
    end;
  end;
end;

procedure TLCD_DLL.SetBrightness(Level: integer);
begin
  if OK and assigned(SetBrightnessProc) then begin
    try
      SetBrightnessProc(Level);
    except
    end;
  end;
end;

procedure TLCD_DLL.setGPO(GPO: byte; On: boolean);
begin
  if OK and assigned(SetGPOProc) then begin
    try
      SetGPOProc(GPO,On);
    except
    end;
  end;
end;

procedure TLCD_DLL.setFan(T1, T2: integer);
begin
  if OK and assigned(SetFanProc) then begin
    try
      SetFanProc(T1,T2);
    except
    end;
  end;
end;

procedure TLCD_DLL.SetBacklight(On: boolean);
begin
  if OK and assigned(SetBacklightProc) then begin
    try
      SetBacklightProc(On);
    except
    end;
  end;
end;

procedure TLCD_DLL.CustomChar(Chr: Integer; Data: array of byte);
var
  Data1 : TCustomArray;
begin
  if OK and assigned(CustomCharProc) then begin
    try
      move(Data,Data1,8);
      CustomCharProc(Chr,Data1);
    except
      on E: Exception do RecordFrameError('CustomChar: ' + E.Message);
    end;
  end;
end;

procedure TLCD_DLL.SetPosition(x, y: integer);
begin
  if OK and assigned(SetPositionProc) then begin
    try
      SetPositionProc(X,Y);
    except
      on E: Exception do RecordFrameError('SetPosition: ' + E.Message);
    end;
  end;
end;

function TLCD_DLL.ReadKey(var Key: char) : Boolean;
var
  W : word;
begin
  Result := false;
  Key := #0;
  if OK and assigned(ReadKeyFunc) then begin
    try
      W := ReadKeyFunc;
      if (W < 256) then begin
        Key := char(W and $FF);
        Result := true;
      end;
    except
    end;
  end;
end;

procedure TLCD_DLL.SetColor(Red: byte; Green: byte; Blue: byte);
begin
  if OK and assigned(SetColorProc) then begin
    try
      SetColorProc(Red, Green, Blue);
    except
    end;
  end;
end;

procedure TLCD_DLL.Write(Str: String);
var
  i: byte;
begin
  if OK then begin
    // these two loops to handle
    // (a) legacy custom characters used by LCD Smartie
    for i:= 1 to Length(str) do
    begin
      case Ord(str[i]) of
        176: str[i]:=Chr(0);
        158: str[i]:=Chr(1);
        131: str[i]:=Chr(2);
        132: str[i]:=Chr(3);
        133: str[i]:=Chr(4);
        134: str[i]:=Chr(5);
        135: str[i]:=Chr(6);
        136: str[i]:=Chr(7);
      end;
    end;

    // (b) As we pass to the dll a null terminated string it would think chr(0)
    //     is the end of line.
    for i:= 1 to Length(str) do
    begin
      case byte(str[i]) of
        0 : str[i] := Chr(CustomCharIndex[1]);
        1 : str[i] := Chr(CustomCharIndex[2]);
        2 : str[i] := Chr(CustomCharIndex[3]);
        3 : str[i] := Chr(CustomCharIndex[4]);
        4 : str[i] := Chr(CustomCharIndex[5]);
        5 : str[i] := Chr(CustomCharIndex[6]);
        6 : str[i] := Chr(CustomCharIndex[7]);
        7 : str[i] := Chr(CustomCharIndex[8]);
      end;
      if str[i] = #0 then
      begin
        RecordFrameError('Invalid null character in display driver mapping');
        Exit;
      end;
    end;
    // (Note) dll's should either handle 176, 158, 131, 132, 133, 134, 135, 136
    //        directly or return a CustomIndex

    if assigned(WriteProc) then begin
      try
        WriteProc(pchar(Str));
      except
        on E: Exception do RecordFrameError('Write: ' + E.Message);
      end;
    end;
  end;
end;

end.
