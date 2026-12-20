unit UPerfCounters;

{$MODE Delphi}

interface

uses Classes, SysUtils, UConfig, Windows, JwaPdh, SyncObjs;

type
  TPerfReading = record
    Valid: Boolean;
    Value, Status: String;
  end;
  TPerfReadings = array[1..MaxPerfCounters] of TPerfReading;

  TPerfSampler = class(TThread)
  private
    FLock: TCriticalSection;
    FWake: TEvent;
    FSetting: TPerfSettings;
    FDescription: String;
    FReading: TPerfReading;
    FGeneration: Integer;
    function GetDescription: String;
  protected
    procedure Execute; override;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Close;
    procedure SelectCounter(const Setting: TPerfSettings);
    function Poll: TPerfReading;
    property Description: String read GetDescription;
    property Reading: TPerfReading read Poll;
  end;

function PerfSettingAssigned(const Setting: TPerfSettings): Boolean;
function SamePerfSetting(const A, B: TPerfSettings): Boolean;
function PerfCommand(Slot: Integer; const Setting: TPerfSettings): String;
function PerfCounterPath(const Setting: TPerfSettings): String;
function PerfStatusText(Status: DWORD): String;
function PerfEnumerateObjects(Objects: TStrings; Refresh: Boolean): DWORD;
function PerfEnumerateItems(const ObjectName: String; Counters, Instances: TStrings): DWORD;
function PerfOpenQuery(out Query: PDH_HQUERY): DWORD;
procedure PerfCloseQuery(var Query: PDH_HQUERY);
function PerfAddCounter(Query: PDH_HQUERY; const Setting: TPerfSettings; out Counter: PDH_HCOUNTER): DWORD;
function PerfCollect(Query: PDH_HQUERY): DWORD;
function PerfRead(Counter: PDH_HCOUNTER; const Setting: TPerfSettings): TPerfReading;
function PerfCounterDescription(Counter: PDH_HCOUNTER): String;
function LocalPerfName(const EnglishName: String): String;

implementation

uses JwaPdhMsg, JwaWinReg, Math;

const
  PerfDetailWizard = $400;

function PerfSettingAssigned(const Setting: TPerfSettings): Boolean;
begin
  Result := (Setting.PerfObject <> '') and (Setting.Counter <> '');
end;

function SamePerfSetting(const A, B: TPerfSettings): Boolean;
begin
  Result := (A.PerfObject = B.PerfObject) and (A.Counter = B.Counter) and
    (A.Instance = B.Instance) and (A.Format = B.Format) and (A.Scaling = B.Scaling) and
    (A.Conversion = B.Conversion) and (A.Rounding = B.Rounding);
end;

function PerfCommand(Slot: Integer; const Setting: TPerfSettings): String;
begin
  if Setting.AliasName <> '' then Result := '$Perf(' + Setting.AliasName + ')'
  else Result := '$Perf(' + IntToStr(Slot) + ')';
end;

function PerfCounterPath(const Setting: TPerfSettings): String;
begin
  Result := '\' + Setting.PerfObject;
  if Setting.Instance <> '' then Result := Result + '(' + Setting.Instance + ')';
  Result := Result + '\' + Setting.Counter;
end;

function PerfStatusText(Status: DWORD): String;
begin
  case Status of
    0, PDH_CSTATUS_NEW_DATA: Result := 'Live';
    PDH_CSTATUS_NO_INSTANCE: Result := 'Instance is not currently available';
    PDH_CSTATUS_NO_OBJECT: Result := 'Performance object is unavailable';
    PDH_CSTATUS_NO_COUNTER: Result := 'Counter is unavailable';
    PDH_NO_DATA, PDH_INVALID_DATA, PDH_CSTATUS_INVALID_DATA: Result := 'No valid sample yet';
    else Result := 'PDH error 0x' + IntToHex(Status, 8);
  end;
end;

procedure ReadMultiString(const Buffer: array of WideChar; Values: TStrings);
var First, Last: Integer; Item: UnicodeString;
begin
  Values.Clear;
  First := 0;
  while (First < Length(Buffer)) and (Buffer[First] <> #0) do
  begin
    Last := First;
    while (Last < Length(Buffer)) and (Buffer[Last] <> #0) do Inc(Last);
    SetString(Item, PWideChar(@Buffer[First]), Last - First);
    Values.Add(UTF8Encode(Item));
    First := Last + 1;
  end;
end;

function PerfEnumerateObjects(Objects: TStrings; Refresh: Boolean): DWORD;
var Size: DWORD; Buffer: array of WideChar; Attempt: Integer;
begin
  Objects.Clear;
  Size := 0;
  Result := PdhEnumObjectsW(nil, nil, nil, Size, PerfDetailWizard, Refresh);
  for Attempt := 1 to 3 do
  begin
    if Result <> PDH_MORE_DATA then Break;
    SetLength(Buffer, Max(1, Integer(Size)) + 1);
    Size := Length(Buffer);
    Result := PdhEnumObjectsW(nil, nil, @Buffer[0], Size, PerfDetailWizard, False);
  end;
  if Result = 0 then ReadMultiString(Buffer, Objects);
end;

function PerfEnumerateItems(const ObjectName: String; Counters, Instances: TStrings): DWORD;
var CounterSize, InstanceSize: DWORD; CounterBuffer, InstanceBuffer: array of WideChar;
    Name: UnicodeString; Attempt, I, J, Found: Integer; RawInstances: TStringList; Item: String;
begin
  Counters.Clear;
  Instances.Clear;
  Name := UTF8Decode(ObjectName);
  CounterSize := 0;
  InstanceSize := 0;
  Result := PdhEnumObjectItemsW(nil, nil, PWideChar(Name), nil, CounterSize, nil, InstanceSize, PerfDetailWizard, 0);
  for Attempt := 1 to 3 do
  begin
    if Result <> PDH_MORE_DATA then Break;
    SetLength(CounterBuffer, Max(1, Integer(CounterSize)) + 1);
    SetLength(InstanceBuffer, Max(1, Integer(InstanceSize)) + 1);
    CounterSize := Length(CounterBuffer);
    InstanceSize := Length(InstanceBuffer);
    Result := PdhEnumObjectItemsW(nil, nil, PWideChar(Name), @CounterBuffer[0], CounterSize,
      @InstanceBuffer[0], InstanceSize, PerfDetailWizard, 0);
  end;
  if Result <> 0 then Exit;
  ReadMultiString(CounterBuffer, Counters);
  RawInstances := TStringList.Create;
  try
    ReadMultiString(InstanceBuffer, RawInstances);
    for I := 0 to RawInstances.Count - 1 do
    begin
      Item := RawInstances[I];
      Found := 0;
      for J := 0 to I - 1 do if SameText(RawInstances[J], Item) then Inc(Found);
      if Found > 0 then Item := Item + '#' + IntToStr(Found);
      Instances.Add(Item);
    end;
  finally
    RawInstances.Free;
  end;
end;

function PerfOpenQuery(out Query: PDH_HQUERY): DWORD;
begin
  Query := 0;
  Result := PdhOpenQueryW(nil, 0, Query);
end;

procedure PerfCloseQuery(var Query: PDH_HQUERY);
begin
  if Query <> 0 then PdhCloseQuery(Query);
  Query := 0;
end;

function PerfAddCounter(Query: PDH_HQUERY; const Setting: TPerfSettings; out Counter: PDH_HCOUNTER): DWORD;
var Path: UnicodeString;
begin
  Counter := 0;
  Path := UTF8Decode(PerfCounterPath(Setting));
  Result := PdhAddCounterW(Query, PWideChar(Path), 0, Counter);
  if Result <> 0 then Counter := 0;
end;

function PerfCollect(Query: PDH_HQUERY): DWORD;
begin
  Result := PdhCollectQueryData(Query);
end;

function PerfRead(Counter: PDH_HCOUNTER; const Setting: TPerfSettings): TPerfReading;
const Formats: array[0..2] of DWORD = (PDH_FMT_LONG, PDH_FMT_DOUBLE, PDH_FMT_LARGE);
      Scales: array[0..4] of DWORD = (0, PDH_FMT_NOSCALE, PDH_FMT_1000, PDH_FMT_NODATA, PDH_FMT_NOCAP100);
      Factors: array[0..10] of Double = (1, 0.001, 0.000001, 0.000000001, 0.000000000001,
        1/1024, 1/1048576, 1/1073741824, 1/1099511627776, 8, 0.000008);
var V: PDH_FMT_COUNTERVALUE; Status: DWORD; Fmt: TFormatSettings; FormatIndex, Conversion, Rounding: Integer; Number: Double; Pattern: String;
begin
  Result := Default(TPerfReading);
  FormatIndex := EnsureRange(Setting.Format, 0, 2);
  Conversion := EnsureRange(Setting.Conversion, 0, High(Factors));
  Rounding := EnsureRange(Setting.Rounding, 0, 7);
  // Read the full range before unit conversion, even if the original format was integer.
  if Conversion <> 0 then FormatIndex := 1;
  FillChar(V, SizeOf(V), 0);
  Status := PdhGetFormattedCounterValue(Counter, Formats[FormatIndex] or Scales[EnsureRange(Setting.Scaling, 0, 4)], nil, V);
  if (Status = 0) and ((V.CStatus = PDH_CSTATUS_VALID_DATA) or (V.CStatus = PDH_CSTATUS_NEW_DATA)) then
  begin
    Fmt := DefaultFormatSettings;
    Fmt.DecimalSeparator := '.';
    case FormatIndex of
      0: Result.Value := IntToStr(V.longValue);
      1: begin
           if IsNan(V.doubleValue) or IsInfinite(V.doubleValue) then
           begin
             Result.Status := 'Counter returned a non-finite value';
             Exit;
           end;
           Number := V.doubleValue * Factors[Conversion];
           if IsNan(Number) or IsInfinite(Number) then
           begin
             Result.Status := 'Converted value is outside the numeric range';
             Exit;
           end;
           if Rounding = 0 then Result.Value := FloatToStr(Number, Fmt)
           else
           begin
             Pattern := '0';
             if Rounding > 1 then Pattern := Pattern + '.' + StringOfChar('0', Rounding - 1);
             Result.Value := FormatFloat(Pattern, Number, Fmt);
           end;
         end;
      2: Result.Value := IntToStr(V.largeValue);
    end;
    if (FormatIndex <> 1) and (Rounding > 1) then
      Result.Value := Result.Value + '.' + StringOfChar('0', Rounding - 1);
    Result.Valid := True;
    Result.Status := 'Live';
  end
  else
  begin
    if (V.CStatus <> PDH_CSTATUS_VALID_DATA) and (V.CStatus <> PDH_CSTATUS_NEW_DATA) then Status := V.CStatus;
    Result.Status := PerfStatusText(Status);
  end;
end;

function PerfCounterDescription(Counter: PDH_HCOUNTER): String;
var Size: DWORD; Buffer: array of Byte; Info: PPDH_COUNTER_INFO_W;
begin
  Result := '';
  Size := 0;
  if PdhGetCounterInfoW(Counter, True, Size, nil) <> PDH_MORE_DATA then Exit;
  if Size = 0 then Exit;
  SetLength(Buffer, Size);
  Info := PPDH_COUNTER_INFO_W(@Buffer[0]);
  if (PdhGetCounterInfoW(Counter, True, Size, Info) = 0) and Assigned(Info^.szExplainText) then
    Result := UTF8Encode(UnicodeString(Info^.szExplainText));
end;

function LocalPerfName(const EnglishName: String): String;
var Name: UnicodeString; Index, Size, DataType, Bytes: DWORD; Buffer: array of WideChar;
    Names: TStringList; I: Integer;
begin
  Result := EnglishName;
  Name := UTF8Decode(EnglishName);
  if PdhLookupPerfIndexByNameW(nil, PWideChar(Name), Index) <> 0 then
  begin
    // Windows exposes the English performance-name index table separately from the active locale.
    Bytes := 0;
    if Windows.RegQueryValueExW(JwaWinReg.HKEY_PERFORMANCE_TEXT, 'Counter', nil, @DataType, nil, @Bytes) <> ERROR_SUCCESS then Exit;
    if Bytes = 0 then Exit;
    SetLength(Buffer, Bytes div SizeOf(WideChar) + 1);
    if Windows.RegQueryValueExW(JwaWinReg.HKEY_PERFORMANCE_TEXT, 'Counter', nil, @DataType, PByte(@Buffer[0]), @Bytes) <> ERROR_SUCCESS then Exit;
    Names := TStringList.Create;
    try
      ReadMultiString(Buffer, Names);
      Index := 0;
      I := 0;
      while I + 1 < Names.Count do
      begin
        if SameText(Names[I + 1], EnglishName) then
        begin
          Index := StrToIntDef(Names[I], 0);
          Break;
        end;
        Inc(I, 2);
      end;
      if Index = 0 then Exit;
    finally
      Names.Free;
    end;
  end;
  Size := 0;
  if PdhLookupPerfNameByIndexW(nil, Index, nil, Size) <> PDH_MORE_DATA then Exit;
  SetLength(Buffer, Size + 1);
  if PdhLookupPerfNameByIndexW(nil, Index, @Buffer[0], Size) = 0 then
    Result := UTF8Encode(UnicodeString(PWideChar(@Buffer[0])));
end;

constructor TPerfSampler.Create;
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FLock := TCriticalSection.Create;
  FWake := TEvent.Create(nil, False, False, '');
  Start;
end;

destructor TPerfSampler.Destroy;
begin
  Terminate;
  FWake.SetEvent;
  WaitFor;
  FWake.Free;
  FLock.Free;
  inherited Destroy;
end;

procedure TPerfSampler.Close;
begin
  SelectCounter(Default(TPerfSettings));
end;

procedure TPerfSampler.SelectCounter(const Setting: TPerfSettings);
begin
  FLock.Enter;
  try
    if SamePerfSetting(FSetting, Setting) then Exit;
    FSetting := Setting;
    Inc(FGeneration);
    FDescription := '';
    FReading := Default(TPerfReading);
    if PerfSettingAssigned(Setting) then FReading.Status := 'Collecting samples...'
    else FReading.Status := 'Choose a counter';
  finally
    FLock.Leave;
  end;
  FWake.SetEvent;
end;

function TPerfSampler.Poll: TPerfReading;
begin
  FLock.Enter;
  try Result := FReading; finally FLock.Leave; end;
end;

function TPerfSampler.GetDescription: String;
begin
  FLock.Enter;
  try Result := FDescription; finally FLock.Leave; end;
end;

procedure TPerfSampler.Execute;
var Query: PDH_HQUERY; Counter: PDH_HCOUNTER; Setting: TPerfSettings;
    Generation, ActiveGeneration, Samples: Integer; Reading: TPerfReading;
    Description: String; Status: DWORD; LastSample: QWord;
  procedure Publish;
  begin
    FLock.Enter;
    try
      if FGeneration = ActiveGeneration then
      begin
        FReading := Reading;
        FDescription := Description;
      end;
    finally FLock.Leave; end;
  end;
begin
  Query := 0;
  Counter := 0;
  ActiveGeneration := -1;
  Samples := 0;
  LastSample := 0;
  try
    while not Terminated do
    begin
      FLock.Enter;
      try
        Setting := FSetting;
        Generation := FGeneration;
      finally FLock.Leave; end;
      if Generation <> ActiveGeneration then
      begin
        PerfCloseQuery(Query);
        Counter := 0;
        ActiveGeneration := Generation;
        Description := '';
        Reading := Default(TPerfReading);
        Samples := 0;
        LastSample := 0;
        if PerfSettingAssigned(Setting) then
        begin
          Status := PerfOpenQuery(Query);
          if Status = 0 then Status := PerfAddCounter(Query, Setting, Counter);
          if Status = 0 then
          begin
            Description := PerfCounterDescription(Counter);
            Reading.Status := 'Collecting samples...';
          end
          else
          begin
            Reading.Status := PerfStatusText(Status);
            PerfCloseQuery(Query);
          end;
        end
        else Reading.Status := 'Choose a counter';
        Publish;
      end;
      if (Query <> 0) and ((LastSample = 0) or (GetTickCount64 - LastSample >= 1000)) then
      begin
        LastSample := GetTickCount64;
        Inc(Samples);
        Reading := Default(TPerfReading);
        Status := PerfCollect(Query);
        if Status = 0 then Reading := PerfRead(Counter, Setting)
        else Reading.Status := PerfStatusText(Status);
        if not Reading.Valid and (Samples = 1) then Reading.Status := 'Collecting samples...';
        Publish;
      end;
      if not Terminated then FWake.WaitFor(1000);
    end;
  finally
    PerfCloseQuery(Query);
  end;
end;

end.
