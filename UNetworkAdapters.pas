unit UNetworkAdapters;

{$mode delphi}

interface

uses
  Windows, SysUtils, UConfig;

type
  TNetworkIPAddress = record
    Text: String;
    Family: Integer;
    DHCPAssigned, Preferred: Boolean;
    Origin: String;
  end;
  TNetworkIPAddresses = array of TNetworkIPAddress;

  TNetworkInterface = record
    AdapterGuid, AliasName, Description, IPAddress: String;
    IPAddresses: TNetworkIPAddresses;
    AddressesKnown: Boolean;
    WindowsIndex: DWORD;
    LegacyNumber: Integer;
    OperStatus: Integer;
    HardwareInterface, FilterInterface: Boolean;
    InOctets, OutOctets, InErrors, OutErrors: QWord;
    InUnicast, OutUnicast, InNonUnicast, OutNonUnicast: QWord;
    InDiscards, OutDiscards: QWord;
  end;
  TNetworkInterfaces = array of TNetworkInterface;
  TNetworkSpeed = record
    DownBytesPerSecond, UpBytesPerSecond: Double;
  end;
  TNetworkSpeeds = array of TNetworkSpeed;

function ReadNetworkInterfaces(IncludeLegacyOrder: Boolean = False): TNetworkInterfaces;
function FindNetworkInterface(const Interfaces: TNetworkInterfaces; const AdapterGuid: String): Integer;
function NetworkInterfaceName(const Info: TNetworkInterface): String;
function NetworkInterfaceStatus(const Info: TNetworkInterface): String;
function BuildLegacyNetworkBindings(const Interfaces: TNetworkInterfaces;
  var Bindings: TNetworkAdapterBindings): Boolean;
function CalculateNetworkSpeeds(const Previous, Current: TNetworkInterfaces;
  ElapsedMilliseconds: QWord): TNetworkSpeeds;
function FindIPAddress(const Info: TNetworkInterface; const AddressText: String): Integer;
function AddressSlotAssigned(const Slot: TNetworkAddressSlot): Boolean;
function AddressModeName(Mode: TNetworkAddressMode): String;
function FindAddressForSlot(const Slot: TNetworkAddressSlot; const Info: TNetworkInterface;
  out Reason: String): Integer;
function InitializeAddressBindings(var Binding: TNetworkAdapterBinding; const Info: TNetworkInterface): Boolean;
function ResolveIPAddress(const Binding: TNetworkAdapterBinding; const Info: TNetworkInterface;
  AddressNumber: Integer = 0): String;
function ListIPAddresses(const Binding: TNetworkAdapterBinding; const Info: TNetworkInterface): String;
function InitializeNetworkBindings(Target: TConfig): Boolean;

implementation

uses IpRtrMib, IpHlpApi, JwaIpTypes, JwaIpHlpApi, JwaWinSock2, JwaWs2TcpIp;

{$PACKRECORDS C}
type
  // Native MIB_IF_ROW2 layout from netioapi.h. The operational flags are one byte.
  TMibInterfaceRow2 = record
    InterfaceLuid: QWord;
    InterfaceIndex: DWORD;
    InterfaceGuid: TGUID;
    AliasName, Description: array[0..256] of WideChar;
    PhysicalAddressLength: DWORD;
    PhysicalAddress, PermanentPhysicalAddress: array[0..31] of Byte;
    Mtu, IfType, TunnelType, MediaType, PhysicalMediumType: DWORD;
    AccessType, DirectionType: DWORD;
    InterfaceAndOperStatusFlags: Byte;
    OperStatus, AdminStatus, MediaConnectState: DWORD;
    NetworkGuid: TGUID;
    ConnectionType: DWORD;
    TransmitLinkSpeed, ReceiveLinkSpeed: QWord;
    InOctets, InUcastPkts, InNUcastPkts, InDiscards, InErrors: QWord;
    InUnknownProtos, InUcastOctets, InMulticastOctets, InBroadcastOctets: QWord;
    OutOctets, OutUcastPkts, OutNUcastPkts, OutDiscards, OutErrors: QWord;
    OutUcastOctets, OutMulticastOctets, OutBroadcastOctets, OutQLen: QWord;
  end;
  PMibInterfaceRow2 = ^TMibInterfaceRow2;
  TMibInterfaceTable2 = record
    NumEntries: DWORD;
    Rows: array[0..0] of TMibInterfaceRow2;
  end;
  PMibInterfaceTable2 = ^TMibInterfaceTable2;
{$PACKRECORDS DEFAULT}

function GetIfTable2(var Table: PMibInterfaceTable2): DWORD; stdcall;
  external 'iphlpapi.dll' name 'GetIfTable2';
procedure FreeMibTable(Table: Pointer); stdcall;
  external 'iphlpapi.dll' name 'FreeMibTable';
function InetNtopW(Family: Integer; Address: Pointer; Buffer: PWideChar;
  BufferLength: NativeUInt): PWideChar; stdcall;
  external 'ws2_32.dll' name 'InetNtopW';

function FindNetworkInterface(const Interfaces: TNetworkInterfaces; const AdapterGuid: String): Integer;
var
  I: Integer;
begin
  if AdapterGuid <> '' then
    for I := 0 to High(Interfaces) do
      if SameText(Interfaces[I].AdapterGuid, AdapterGuid) then Exit(I);
  Result := -1;
end;

function NetworkInterfaceName(const Info: TNetworkInterface): String;
begin
  Result := Info.AliasName;
  if Result = '' then Result := Info.Description;
  if Result = '' then Result := Info.AdapterGuid;
end;

function NetworkInterfaceStatus(const Info: TNetworkInterface): String;
begin
  case Info.OperStatus of
    1: Result := 'Connected';
    2: Result := 'Disconnected';
    3: Result := 'Testing';
    5: Result := 'Dormant';
    6: Result := 'Not present';
    7: Result := 'Lower layer down';
  else
    Result := 'Unknown';
  end;
end;

procedure AssignLegacyNumbers(var Interfaces: TNetworkInterfaces);
var
  Size: ULONG;
  Status: DWORD;
  Table: PMibIfTable;
  Row: PMibIfRow;
  I, J: Integer;
  Matched: Boolean;
begin
  Size := 0;
  Table := nil;
  try
    repeat
      Status := IpHlpApi.GetIfTable(Table, Size, True);
      if Status = ERROR_INSUFFICIENT_BUFFER then ReallocMem(Table, Size);
    until Status <> ERROR_INSUFFICIENT_BUFFER;
    if Status <> NO_ERROR then
      raise EOSError.Create('Could not read the previous adapter order (Windows error ' + IntToStr(Status) + ')');

    Row := @Table^.Table[0];
    for I := 0 to Integer(Table^.dwNumEntries) - 1 do
    begin
      Matched := False;
      for J := 0 to High(Interfaces) do
        if (Interfaces[J].WindowsIndex = Row^.dwIndex) and (Interfaces[J].AdapterGuid <> '') then
        begin
          Interfaces[J].LegacyNumber := I;
          Matched := True;
          Break;
        end;
      if not Matched and (I < LegacyNetworkAdapterCount) then
        raise Exception.Create('Network interfaces changed during initial enumeration. Refresh the adapter list.');
      Inc(Row);
    end;
  finally
    if Assigned(Table) then FreeMem(Table);
  end;
end;

function FindIPAddress(const Info: TNetworkInterface; const AddressText: String): Integer;
var
  I: Integer;
begin
  if AddressText <> '' then
    for I := 0 to High(Info.IPAddresses) do
      if SameText(Info.IPAddresses[I].Text, AddressText) then Exit(I);
  Result := -1;
end;

procedure AddIPAddress(var Info: TNetworkInterface; const AddressText: String; Family: Integer;
  const Address: JwaIpTypes.PIP_ADAPTER_UNICAST_ADDRESS);
var
  Index: Integer;
begin
  if (AddressText = '') or (FindIPAddress(Info, AddressText) >= 0) then Exit;
  Index := Length(Info.IPAddresses);
  SetLength(Info.IPAddresses, Index + 1);
  Info.IPAddresses[Index].Text := AddressText;
  Info.IPAddresses[Index].Family := Family;
  Info.IPAddresses[Index].DHCPAssigned := (Address^.PrefixOrigin = IpPrefixOriginDhcp) or
    (Address^.SuffixOrigin = IpSuffixOriginDhcp);
  Info.IPAddresses[Index].Preferred := Address^.DadState = IpDadStatePreferred;
  if Info.IPAddresses[Index].DHCPAssigned then Info.IPAddresses[Index].Origin := 'DHCP'
  else if (Address^.PrefixOrigin = IpPrefixOriginManual) or
    (Address^.SuffixOrigin = IpSuffixOriginManual) then Info.IPAddresses[Index].Origin := 'Manual'
  else Info.IPAddresses[Index].Origin := 'Automatic';
  // Retain the first IPv4 returned by Windows for the original one-argument command.
  if (Family = AF_INET) and (Info.IPAddress = '') then
    Info.IPAddress := AddressText;
end;

procedure AssignIPAddresses(var Interfaces: TNetworkInterfaces);
var
  Size: ULONG;
  Status: DWORD;
  Buffer, Adapter: JwaIpTypes.PIP_ADAPTER_ADDRESSES;
  Address: JwaIpTypes.PIP_ADAPTER_UNICAST_ADDRESS;
  SockAddr: JwaWinSock2.PSockAddrIn;
  SockAddr6: JwaWs2TcpIp.PSockAddrIn6;
  TextBuffer: array[0..63] of WideChar;
  AddressText: String;
  I: Integer;
begin
  Size := 15000;
  Buffer := nil;
  try
    GetMem(Buffer, Size);
    repeat
      Status := JwaIpHlpApi.GetAdaptersAddresses(AF_UNSPEC,
        GAA_FLAG_SKIP_ANYCAST or GAA_FLAG_SKIP_MULTICAST or GAA_FLAG_SKIP_DNS_SERVER,
        nil, Buffer, @Size);
      if Status = ERROR_BUFFER_OVERFLOW then ReallocMem(Buffer, Size);
    until Status <> ERROR_BUFFER_OVERFLOW;
    if (Status <> NO_ERROR) and (Status <> ERROR_NO_DATA) then Exit;
    for I := 0 to High(Interfaces) do Interfaces[I].AddressesKnown := True;
    if Status = ERROR_NO_DATA then Exit;

    Adapter := Buffer;
    while Assigned(Adapter) do
    begin
      I := FindNetworkInterface(Interfaces, String(Adapter^.AdapterName));
      if (I >= 0) and ((Interfaces[I].WindowsIndex = Adapter^.Union.IfIndex) or
        (Interfaces[I].WindowsIndex = Adapter^.Ipv6IfIndex)) then
      begin
        Address := Adapter^.FirstUnicastAddress;
        while Assigned(Address) do
        begin
          SockAddr := JwaWinSock2.PSockAddrIn(Address^.Address.lpSockaddr);
          if Assigned(SockAddr) then
            case SockAddr^.sin_family of
              AF_INET:
                if Address^.Address.iSockaddrLength >= SizeOf(SockAddr^) then
                begin
                  with SockAddr^.sin_addr.S_un_b do
                    AddressText := Format('%d.%d.%d.%d', [s_b1, s_b2, s_b3, s_b4]);
                  AddIPAddress(Interfaces[I], AddressText, AF_INET, Address);
                end;
              AF_INET6:
                begin
                  SockAddr6 := JwaWs2TcpIp.PSockAddrIn6(SockAddr);
                  if Address^.Address.iSockaddrLength >= SizeOf(SockAddr6^) then
                    if Assigned(InetNtopW(AF_INET6, @SockAddr6^.sin6_addr,
                      @TextBuffer[0], Length(TextBuffer))) then
                      AddIPAddress(Interfaces[I], UTF8Encode(WideString(PWideChar(@TextBuffer[0]))), AF_INET6, Address);
                end;
            end;
          Address := Address^.Next;
        end;
      end;
      Adapter := Adapter^.Next;
    end;
  finally
    FreeMem(Buffer);
  end;
end;

procedure SortByWindowsIndex(var Interfaces: TNetworkInterfaces);
var
  I, J: Integer;
  Value: TNetworkInterface;
begin
  for I := 1 to High(Interfaces) do
  begin
    Value := Interfaces[I];
    J := I - 1;
    while (J >= 0) and (Interfaces[J].WindowsIndex > Value.WindowsIndex) do
    begin
      Interfaces[J + 1] := Interfaces[J];
      Dec(J);
    end;
    Interfaces[J + 1] := Value;
  end;
end;

function ReadNetworkInterfaces(IncludeLegacyOrder: Boolean): TNetworkInterfaces;
var
  Table: PMibInterfaceTable2;
  Row: PMibInterfaceRow2;
  Status: DWORD;
  I: Integer;
begin
  Result := nil;
  Table := nil;
  Status := GetIfTable2(Table);
  if Status <> NO_ERROR then
    raise EOSError.Create('Could not enumerate network adapters (Windows error ' + IntToStr(Status) + ')');
  try
    if not Assigned(Table) then Exit;
    SetLength(Result, Table^.NumEntries);
    Row := @Table^.Rows[0];
    for I := 0 to High(Result) do
    begin
      Result[I].AdapterGuid := GUIDToString(Row^.InterfaceGuid);
      if Result[I].AdapterGuid = '{00000000-0000-0000-0000-000000000000}' then
        Result[I].AdapterGuid := '';
      Result[I].AliasName := UTF8Encode(WideString(PWideChar(@Row^.AliasName[0])));
      Result[I].Description := UTF8Encode(WideString(PWideChar(@Row^.Description[0])));
      Result[I].WindowsIndex := Row^.InterfaceIndex;
      Result[I].LegacyNumber := -1;
      Result[I].OperStatus := Row^.OperStatus;
      Result[I].HardwareInterface := (Row^.InterfaceAndOperStatusFlags and $01) <> 0;
      Result[I].FilterInterface := (Row^.InterfaceAndOperStatusFlags and $02) <> 0;
      Result[I].InOctets := Row^.InOctets;
      Result[I].OutOctets := Row^.OutOctets;
      Result[I].InErrors := Row^.InErrors;
      Result[I].OutErrors := Row^.OutErrors;
      Result[I].InUnicast := Row^.InUcastPkts;
      Result[I].OutUnicast := Row^.OutUcastPkts;
      Result[I].InNonUnicast := Row^.InNUcastPkts;
      Result[I].OutNonUnicast := Row^.OutNUcastPkts;
      Result[I].InDiscards := Row^.InDiscards;
      Result[I].OutDiscards := Row^.OutDiscards;
      Inc(Row);
    end;
  finally
    if Assigned(Table) then FreeMibTable(Table);
  end;
  if IncludeLegacyOrder then AssignLegacyNumbers(Result);
  AssignIPAddresses(Result);
  SortByWindowsIndex(Result);
end;

function BuildLegacyNetworkBindings(const Interfaces: TNetworkInterfaces;
  var Bindings: TNetworkAdapterBindings): Boolean;
var
  I, Number: Integer;
begin
  Result := False;
  for I := 0 to High(Interfaces) do
  begin
    Number := Interfaces[I].LegacyNumber;
    if (Number >= 0) and (Number < LegacyNetworkAdapterCount) and
      (Interfaces[I].AdapterGuid <> '') then
    begin
      Bindings[Number].AdapterGuid := Interfaces[I].AdapterGuid;
      Bindings[Number].LastName := NetworkInterfaceName(Interfaces[I]);
      Result := True;
    end;
  end;
end;

function CalculateNetworkSpeeds(const Previous, Current: TNetworkInterfaces;
  ElapsedMilliseconds: QWord): TNetworkSpeeds;
var
  I, PreviousIndex: Integer;
begin
  Result := nil;
  SetLength(Result, Length(Current));
  if ElapsedMilliseconds = 0 then Exit;
  for I := 0 to High(Current) do
  begin
    PreviousIndex := FindNetworkInterface(Previous, Current[I].AdapterGuid);
    if PreviousIndex < 0 then Continue;
    if (Current[I].OperStatus <> 1) or (Previous[PreviousIndex].OperStatus <> 1) then Continue;
    if Current[I].InOctets >= Previous[PreviousIndex].InOctets then
      Result[I].DownBytesPerSecond := (Current[I].InOctets - Previous[PreviousIndex].InOctets) * 1000.0 / ElapsedMilliseconds;
    if Current[I].OutOctets >= Previous[PreviousIndex].OutOctets then
      Result[I].UpBytesPerSecond := (Current[I].OutOctets - Previous[PreviousIndex].OutOctets) * 1000.0 / ElapsedMilliseconds;
  end;
end;

function InitializeAddressBindings(var Binding: TNetworkAdapterBinding; const Info: TNetworkInterface): Boolean;
var
  Family, I, Count: Integer;
begin
  Result := False;
  if Binding.AddressBindingsInitialized or not Info.AddressesKnown or
     (Length(Info.IPAddresses) = 0) then Exit;

  // Assign IPv4 slots first, preserving their original Windows order, then IPv6.
  Binding.AddressSlots := nil;
  Count := 0;
  for Family := 0 to 1 do
    for I := 0 to High(Info.IPAddresses) do
      if ((Family = 0) = (Info.IPAddresses[I].Family = AF_INET)) and
        (Count < MaxNetworkAddressNumber) then
      begin
        SetLength(Binding.AddressSlots, Count + 1);
        Binding.AddressSlots[Count].Address := Info.IPAddresses[I].Text;
        Inc(Count);
      end;
  Binding.AddressBindingsInitialized := Count > 0;
  Result := Binding.AddressBindingsInitialized;
end;

function AddressSlotAssigned(const Slot: TNetworkAddressSlot): Boolean;
begin
  Result := (Slot.Mode <> namFixed) or (Slot.Address <> '');
end;

function AddressModeName(Mode: TNetworkAddressMode): String;
begin
  case Mode of
    namDHCPv4: Result := 'DHCP IPv4';
    namDHCPv6: Result := 'DHCP IPv6';
  else
    Result := 'Fixed';
  end;
end;

function FindAddressForSlot(const Slot: TNetworkAddressSlot; const Info: TNetworkInterface;
  out Reason: String): Integer;
var
  Family, I: Integer;
begin
  Result := -1;
  Reason := '';
  if not AddressSlotAssigned(Slot) then
  begin
    Reason := 'Address is not assigned';
    Exit;
  end;
  if not Info.AddressesKnown then
  begin
    Reason := 'IP addresses unavailable';
    Exit;
  end;
  if Slot.Mode = namFixed then
  begin
    Result := FindIPAddress(Info, Slot.Address);
    if Result < 0 then Reason := 'IP address ' + Slot.Address + ' is missing';
    Exit;
  end;

  if Slot.Mode = namDHCPv4 then Family := AF_INET else Family := AF_INET6;
  for I := 0 to High(Info.IPAddresses) do
    if (Info.IPAddresses[I].Family = Family) and Info.IPAddresses[I].DHCPAssigned and
      Info.IPAddresses[I].Preferred then
    begin
      if Result >= 0 then
      begin
        Result := -1;
        Reason := 'Multiple ' + AddressModeName(Slot.Mode) + ' leases found';
        Exit;
      end;
      Result := I;
    end;
  if Result < 0 then Reason := 'No active ' + AddressModeName(Slot.Mode) + ' lease';
end;

function ResolveIPAddress(const Binding: TNetworkAdapterBinding; const Info: TNetworkInterface;
  AddressNumber: Integer): String;
var
  Index: Integer;
  Reason: String;
begin
  if AddressNumber = 0 then AddressNumber := Binding.PreferredAddress;
  if AddressNumber = 0 then Exit(Info.IPAddress);
  if (AddressNumber < 1) or (AddressNumber > Length(Binding.AddressSlots)) then
    raise Exception.Create('IP address number ' + IntToStr(AddressNumber) + ' is not assigned');
  if not AddressSlotAssigned(Binding.AddressSlots[AddressNumber - 1]) then
    raise Exception.Create('IP address number ' + IntToStr(AddressNumber) + ' is not assigned');
  Index := FindAddressForSlot(Binding.AddressSlots[AddressNumber - 1], Info, Reason);
  if Index < 0 then raise Exception.Create(Reason);
  Result := Info.IPAddresses[Index].Text;
end;

function ListIPAddresses(const Binding: TNetworkAdapterBinding; const Info: TNetworkInterface): String;
var
  I, Index: Integer;
  Included: array of Boolean;
  Reason: String;

  procedure AppendAddress(AddressIndex: Integer);
  begin
    if (AddressIndex < 0) or Included[AddressIndex] then Exit;
    if Result <> '' then Result := Result + ', ';
    Result := Result + Info.IPAddresses[AddressIndex].Text;
    Included[AddressIndex] := True;
  end;

begin
  if not Info.AddressesKnown then raise Exception.Create('IP addresses unavailable');
  Result := '';
  SetLength(Included, Length(Info.IPAddresses));
  // Stable numbered addresses appear first, followed by newly detected, unassigned addresses.
  for I := 0 to High(Binding.AddressSlots) do
  begin
    Index := FindAddressForSlot(Binding.AddressSlots[I], Info, Reason);
    AppendAddress(Index);
  end;
  for I := 0 to High(Info.IPAddresses) do AppendAddress(I);
end;

function InitializeNetworkBindings(Target: TConfig): Boolean;
var
  Bindings: TNetworkAdapterBindings;
  Initialized: Boolean;
  Interfaces: TNetworkInterfaces;
  I, Index: Integer;
begin
  Result := False;
  Target.GetNetworkBindings(Bindings, Initialized);
  Interfaces := ReadNetworkInterfaces(not Initialized);
  if not Initialized then
  begin
    Initialized := BuildLegacyNetworkBindings(Interfaces, Bindings);
    Result := Initialized;
  end;
  for I := Low(Bindings) to High(Bindings) do
    if (Bindings[I].AdapterGuid <> '') and not Bindings[I].AddressBindingsInitialized then
    begin
      Index := FindNetworkInterface(Interfaces, Bindings[I].AdapterGuid);
      if Index >= 0 then
        if InitializeAddressBindings(Bindings[I], Interfaces[Index]) then Result := True;
    end;
  if Result then Target.SetNetworkBindings(Bindings, Initialized);
end;

end.
