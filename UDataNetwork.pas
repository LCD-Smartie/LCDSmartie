unit UDataNetwork;

{$MODE Delphi}

interface

uses
  SysUtils, DataThread, UMain, UConfig, UNetworkAdapters;

type
  TNetworkStatistics =
    (nsNetIPAddress, nsNetIPAddresses, nsNetIPCount, nsNetAdapter, nsNetDownK, nsNetUpK, nsNetDownM, nsNetUpM,
     nsNetDownG, nsNetUpG, nsNetErrDown, nsNetErrUp, nsNetErrTot, nsNetUniDown,
     nsNetUniUp, nsNetUniTot, nsNetNuniDown, nsNetNuniUp, nsNetNuniTot,
     nsNetPackTot, nsNetDiscDown, nsNetDiscUp, nsNetDiscTot, nsNetSpDownK,
     nsNetSpUpK, nsNetSpDownM, nsNetSpUpM);

const
  NetKeyPrefix = '$Net';
  NetIPAddressKey = NetKeyPrefix + 'IPaddress';
  NetIPAddressesKey = NetKeyPrefix + 'IPaddresses';
  NetIPCountKey = NetKeyPrefix + 'IPcount';
  NetAdapterKey = NetKeyPrefix + 'Adapter';
  NetDownKKey = NetKeyPrefix + 'DownK';
  NetUpKKey = NetKeyPrefix + 'UpK';
  NetDownMKey = NetKeyPrefix + 'DownM';
  NetUpMKey = NetKeyPrefix + 'UpM';
  NetDownGKey = NetKeyPrefix + 'DownG';
  NetUpGKey = NetKeyPrefix + 'UpG';
  NetErrDownKey = NetKeyPrefix + 'ErrDown';
  NetErrUpKey = NetKeyPrefix + 'ErrUp';
  NetErrTotKey = NetKeyPrefix + 'ErrTot';
  NetUniDownKey = NetKeyPrefix + 'UniDown';
  NetUniUpKey = NetKeyPrefix + 'UniUp';
  NetUniTotKey = NetKeyPrefix + 'UniTot';
  NetNuniDownKey = NetKeyPrefix + 'NuniDown';
  NetNuniUpKey = NetKeyPrefix + 'NuniUp';
  NetNuniTotKey = NetKeyPrefix + 'NuniTot';
  NetPackTotKey = NetKeyPrefix + 'PackTot';
  NetDiscDownKey = NetKeyPrefix + 'DiscDown';
  NetDiscUpKey = NetKeyPrefix + 'DiscUp';
  NetDiscTotKey = NetKeyPrefix + 'DiscTot';
  NetSpDownKKey = NetKeyPrefix + 'SpDownK';
  NetSpUpKKey = NetKeyPrefix + 'SpUpK';
  NetSpDownMKey = NetKeyPrefix + 'SpDownM';
  NetSpUpMKey = NetKeyPrefix + 'SpUpM';

  NetworkUserHints : array[TNetworkStatistics] of string = (
    'IP address (preferred or numbered)',
    'All detected IP addresses',
    'Number of detected IP addresses',
    'Adapter name (adapter number)',
    'Total Down (adapter number)  (KB)',
    'Total up (adapter number)  (KB)',
    'Total Down (adapter number)  (MB)',
    'Total up (adapter number)  (MB)',
    'Total Down (adapter number)  (GB)',
    'Total up (adapter number)  (GB)',
    'Errors down (adapter number)',
    'Errors up (adapter number)',
    'Total Errors (adapter number)',
    'Unicast Packets down (adapter number)',
    'Unicast Packets up (adapter number)',
    'Total Uni. Packets (adapter number)',
    'Non-Uni. Packets down (adapter number)',
    'Non-Uni. Packets up (adapter number)',
    'Total Non-Uni. Packets (adapter number)',
    'Total nr of Packets (adapter number)',
    'Discards down (adapter number)',
    'Discards up (adapter number)',
    'Total Discards (adapter number)',
    'Speed Down (adapter number)  (KB)',
    'Speed Up (adapter number)  (KB)',
    'Speed Down (adapter number)  (MB)',
    'Speed Up (adapter number)  (MB)');

  NetworkStatisticsKeys : array[TNetworkStatistics] of string =
    (NetIPAddressKey, NetIPAddressesKey, NetIPCountKey, NetAdapterKey, NetDownKKey, NetUpKKey, NetDownMKey, NetUpMKey,
     NetDownGKey, NetUpGKey, NetErrDownKey, NetErrUpKey, NetErrTotKey, NetUniDownKey,
     NetUniUpKey, NetUniTotKey, NetNuniDownKey, NetNuniUpKey, NetNuniTotKey,
     NetPackTotKey, NetDiscDownKey, NetDiscUpKey, NetDiscTotKey, NetSpDownKKey,
     NetSpUpKKey, NetSpDownMKey, NetSpUpMKey);

  FirstNetworkStat = nsNetIPAddress;
  LastNetworkStat = nsNetSpUpM;

type
  TNetworkDataThread = class(TDataThread)
  private
    FInterfaces: TNetworkInterfaces;
    FSpeeds: TNetworkSpeeds;
    FSampleTick: QWord;
    FSampleError: String;
    procedure ResolveNetVariable(Variable: TNetworkStatistics; var Line: String);
  protected
    function AllowRefresh: Boolean; override;
    procedure DoUpdate; override;
  public
    constructor Create;
    procedure ResolveVariables(var Line: String); override;
  end;

implementation

uses Windows, UUtils;

constructor TNetworkDataThread.Create;
begin
  inherited Create(1000);
  FSampleError := 'Waiting for network adapter data';
end;

function TNetworkDataThread.AllowRefresh: Boolean;
begin
  Result := True;
end;

procedure TNetworkDataThread.DoUpdate;
var
  Current: TNetworkInterfaces;
  Speeds: TNetworkSpeeds;
  SampleTick, Elapsed: QWord;
begin
  try
    Current := ReadNetworkInterfaces;
    SampleTick := GetTickCount64;
    fDataLock.Enter;
    try
      Elapsed := 0;
      if FSampleTick <> 0 then Elapsed := SampleTick - FSampleTick;
      Speeds := CalculateNetworkSpeeds(FInterfaces, Current, Elapsed);
      FInterfaces := Current;
      FSpeeds := Speeds;
      FSampleTick := SampleTick;
      FSampleError := '';
    finally
      fDataLock.Leave;
    end;
  except
    on E: Exception do
    begin
      fDataLock.Enter;
      try
        FInterfaces := nil;
        FSpeeds := nil;
        FSampleTick := 0;
        FSampleError := E.Message;
      finally
        fDataLock.Leave;
      end;
    end;
  end;
end;

procedure TNetworkDataThread.ResolveNetVariable(Variable : TNetworkStatistics; var Line : string);
var
  VarKey : string;
  args: Array [1..maxArgs] of String;
  prefix, postfix: String;
  numArgs: Cardinal;
  adapterNum, InterfaceNumber, AddressNumber: Integer;
  Binding: TNetworkAdapterBinding;
  Info: TNetworkInterface;
  Speed: TNetworkSpeed;
  Value: String;
  exceptionString: string;
begin
  VarKey := NetworkStatisticsKeys[Variable];
  while decodeArgs(Line, VarKey, maxArgs, args, prefix, postfix, numargs) do begin
    try
      AddressNumber := 0;
      if Variable = nsNetIPAddress then
      begin
        RequiredParameters(numargs, 1, 2);
        if numargs = 2 then
          AddressNumber := StrToInt(LCDSmartieDisplayForm.Data.change(args[2]));
        if (AddressNumber < 0) or (AddressNumber > MaxNetworkAddressNumber) then
          raise ERangeError.Create('IP address number out of range');
      end
      else
        RequiredParameters(numargs, 1, 1);
      adapterNum := StrToInt(LCDSmartieDisplayForm.Data.change(args[1]));
      Binding := config.GetNetworkBinding(adapterNum);
      if Binding.AdapterGuid = '' then
        raise Exception.Create('Adapter ' + IntToStr(adapterNum) + ' is not assigned');

      fDataLock.Enter;
      try
        if FSampleError <> '' then raise Exception.Create(FSampleError);
        InterfaceNumber := FindNetworkInterface(FInterfaces, Binding.AdapterGuid);
        if InterfaceNumber < 0 then
          raise Exception.Create('Adapter ' + IntToStr(adapterNum) + ' (' + Binding.LastName + ') is missing');
        Info := FInterfaces[InterfaceNumber];
        Speed := FSpeeds[InterfaceNumber];
        case Variable of
          nsNetIPAddress: Value := ResolveIPAddress(Binding, Info, AddressNumber);
          nsNetIPAddresses: Value := ListIPAddresses(Binding, Info);
          nsNetIPCount:
            begin
              if not Info.AddressesKnown then raise Exception.Create('IP addresses unavailable');
              Value := IntToStr(Length(Info.IPAddresses));
            end;
          nsNetAdapter:
            begin
              Value := Info.Description;
              if Value = '' then Value := NetworkInterfaceName(Info);
            end;
          nsNetDownK: Value := FloatToStrF(Info.InOctets / 1024.0, ffFixed, 18, 1, localeFormat);
          nsNetUpK: Value := FloatToStrF(Info.OutOctets / 1024.0, ffFixed, 18, 1, localeFormat);
          nsNetDownM: Value := FloatToStrF(Info.InOctets / 1048576.0, ffFixed, 18, 1, localeFormat);
          nsNetUpM: Value := FloatToStrF(Info.OutOctets / 1048576.0, ffFixed, 18, 1, localeFormat);
          nsNetDownG: Value := FloatToStrF(Info.InOctets / 1073741824.0, ffFixed, 18, 1, localeFormat);
          nsNetUpG: Value := FloatToStrF(Info.OutOctets / 1073741824.0, ffFixed, 18, 1, localeFormat);
          nsNetErrDown: Value := IntToStr(Info.InErrors);
          nsNetErrUp: Value := IntToStr(Info.OutErrors);
          nsNetErrTot: Value := IntToStr(Info.InErrors + Info.OutErrors);
          nsNetUniDown: Value := IntToStr(Info.InUnicast);
          nsNetUniUp: Value := IntToStr(Info.OutUnicast);
          nsNetUniTot: Value := IntToStr(Info.InUnicast + Info.OutUnicast);
          nsNetNuniDown: Value := IntToStr(Info.InNonUnicast);
          nsNetNuniUp: Value := IntToStr(Info.OutNonUnicast);
          nsNetNuniTot: Value := IntToStr(Info.InNonUnicast + Info.OutNonUnicast);
          nsNetPackTot: Value := IntToStr(Info.InUnicast + Info.OutUnicast + Info.InNonUnicast + Info.OutNonUnicast);
          nsNetDiscDown: Value := IntToStr(Info.InDiscards);
          nsNetDiscUp: Value := IntToStr(Info.OutDiscards);
          nsNetDiscTot: Value := IntToStr(Info.InDiscards + Info.OutDiscards);
          nsNetSpDownK: Value := FloatToStrF(Speed.DownBytesPerSecond / 1024.0, ffFixed, 18, 1, localeFormat);
          nsNetSpUpK: Value := FloatToStrF(Speed.UpBytesPerSecond / 1024.0, ffFixed, 18, 1, localeFormat);
          nsNetSpDownM: Value := FloatToStrF(Speed.DownBytesPerSecond / 1048576.0, ffFixed, 18, 1, localeFormat);
          nsNetSpUpM: Value := FloatToStrF(Speed.UpBytesPerSecond / 1048576.0, ffFixed, 18, 1, localeFormat);
        end;
      finally
        fDataLock.Leave;
      end;
      Line := prefix + Value + postfix;
    except
      on E: Exception do
      begin
        exceptionString := PrintException('[' + CleanString(VarKey + ': ' + E.Message) + ']');
        Line := prefix + exceptionString + postfix;

      end;
    end;
  end;
end;


procedure  TNetworkDataThread.ResolveVariables(var Line : string);
var
  NetStatLoop : TNetworkStatistics;
begin
  if (pos(NetKeyPrefix, Line) = 0) then exit;
  Active := true;
  for NetStatLoop := FirstNetworkStat to LastNetworkStat do begin
    ResolveNetVariable(NetStatLoop,Line);
  end;
end;

end.
