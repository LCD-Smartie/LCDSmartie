unit UNetworkAddressManager;

{$mode delphi}

interface

uses Classes, SysUtils, Forms, Controls, StdCtrls, ComCtrls, Spin, Dialogs,
  Graphics, ExtCtrls, UConfig, UNetworkAdapters;

function ManageIPAddresses(Owner: TForm; AdapterNumber: Integer;
  var Binding: TNetworkAdapterBinding): Boolean;

implementation

uses UInterfaceStyle;

type
  TAddressManager = class(TForm)
  private
    FBinding: TNetworkAdapterBinding;
    FInfo: TNetworkInterface;
    FAssigned, FDetected: TListView;
    FNumber: TSpinEdit;
    FMode: TRadioGroup;
    FPreferred, FStatus: TLabel;
    FAssign, FRelease, FSetPreferred: TButton;
    FBuilding: Boolean;
    FSelectedAddress: String;
    procedure BuildControls;
    procedure RefreshAddresses(Sender: TObject);
    procedure UpdateLists;
    procedure AssignedSelected(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure DetectedSelected(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure ChooseNext(Sender: TObject);
    procedure AssignAddress(Sender: TObject);
    procedure ReleaseAddress(Sender: TObject);
    procedure SetPreferred(Sender: TObject);
    procedure SetAutomatic(Sender: TObject);
    function NumbersFor(const AddressText: String): String;
    procedure ModeChanged(Sender: TObject);
    function SelectedSlot: Integer;
    function SelectedAddressIndex: Integer;
  public
    constructor CreateManager(Owner: TForm; AdapterNumber: Integer;
      const Binding: TNetworkAdapterBinding);
  end;

function AddressFamilyName(const AddressText: String): String;
begin
  if Pos(':', AddressText) > 0 then Result := 'IPv6'
  else Result := 'IPv4';
end;

procedure TAddressManager.BuildControls;
var
  LabelControl: TLabel;
  Button: TButton;
  function NewLabel(const Text: String; X, Y, W: Integer): TLabel;
  begin
    Result := TLabel.Create(Self);
    Result.Parent := Self;
    Result.Caption := Text;
    Result.AutoSize := False;
    Result.WordWrap := True;
    Result.SetBounds(X, Y, W, 20);
  end;
  function NewButton(const Text: String; X, Y, W: Integer; Handler: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(Self);
    Result.Parent := Self;
    Result.Caption := Text;
    Result.SetBounds(X, Y, W, 28);
    Result.OnClick := Handler;
  end;
  function NewList(X, Y, W, H: Integer): TListView;
  begin
    Result := TListView.Create(Self);
    Result.Parent := Self;
    Result.SetBounds(X, Y, W, H);
    Result.ViewStyle := vsReport;
    Result.ReadOnly := True;
    Result.RowSelect := True;
    Result.HideSelection := False;
  end;
  procedure AddColumn(List: TListView; const Text: String; W: Integer);
  var Column: TListColumn;
  begin
    Column := List.Columns.Add;
    Column.Caption := Text;
    Column.Width := W;
  end;
begin
  Position := poOwnerFormCenter;
  BorderStyle := bsDialog;
  ClientWidth := 1120;
  ClientHeight := 580;

  LabelControl := NewLabel('Permanent address numbers belong to this adapter.', 12, 12, 930);
  LabelControl.Font.Style := [fsBold];
  FPreferred := NewLabel('', 12, 38, 930);
  LabelControl := NewLabel('Assigned address numbers', 12, 66, 608);
  LabelControl.Font.Style := [fsBold];
  LabelControl := NewLabel('Select a saved slot to change its binding or make it the preferred IP.', 12, 86, 608);
  LabelControl.Height := 30;
  LabelControl := NewLabel('Addresses currently detected', 632, 66, 476);
  LabelControl.Font.Style := [fsBold];
  LabelControl := NewLabel('Select a detected IP to assign it to a numbered slot.', 632, 86, 476);
  LabelControl.Height := 30;

  FAssigned := NewList(12, 117, 608, 236);
  AddColumn(FAssigned, '#', 42);
  AddColumn(FAssigned, 'Mode', 90);
  AddColumn(FAssigned, 'IP address / current lease', 270);
  AddColumn(FAssigned, 'Status', 105);
  AddColumn(FAssigned, 'Preferred', 75);
  FAssigned.OnSelectItem := AssignedSelected;

  FDetected := NewList(632, 117, 476, 236);
  AddColumn(FDetected, '#', 42);
  AddColumn(FDetected, 'IP address', 240);
  AddColumn(FDetected, 'Family', 65);
  AddColumn(FDetected, 'Origin', 110);
  FDetected.OnSelectItem := DetectedSelected;

  FMode := TRadioGroup.Create(Self);
  FMode.Parent := Self;
  FMode.Caption := 'Address binding mode';
  FMode.SetBounds(12, 360, 608, 50);
  FMode.Columns := 3;
  FMode.Items.Add('Fixed IP');
  FMode.Items.Add('Follow DHCP IPv4');
  FMode.Items.Add('Follow DHCP IPv6');
  FMode.ItemIndex := 0;
  FMode.OnClick := ModeChanged;
  NewLabel('Fixed IP keeps the chosen address. Follow DHCP tracks the current lease for that IP family.', 12, 415, 1096);
  NewLabel('Address number', 12, 441, 100);
  FNumber := TSpinEdit.Create(Self);
  FNumber.Parent := Self;
  FNumber.SetBounds(110, 436, 64, 25);
  FNumber.MinValue := 1;
  FNumber.MaxValue := MaxNetworkAddressNumber;
  FNumber.Value := 1;
  NewButton('Next free', 184, 435, 78, ChooseNext);
  FAssign := NewButton('Assign / rebind', 272, 435, 120, AssignAddress);
  FRelease := NewButton('Release number', 402, 435, 116, ReleaseAddress);
  FSetPreferred := NewButton('Set preferred', 528, 435, 106, SetPreferred);
  NewButton('Use automatic', 644, 435, 108, SetAutomatic);
  NewButton('Refresh', 762, 435, 84, RefreshAddresses);

  FStatus := NewLabel('', 12, 472, 1096);
  FStatus.WordWrap := True;
  FStatus.Height := 38;
  NewLabel('$NetIPaddress(1) uses the preferred IP of adapter 1. $NetIPaddress(1,2) uses slot 2. Automatic uses the detected default IP.', 12, 515, 1096);
  NewLabel('Save mappings in Adapter Manager to apply these changes to the INI profile.', 12, 551, 900);
  Button := NewButton('OK', 936, 540, 82, nil);
  Button.Default := True;
  Button.ModalResult := mrOK;
  Button := NewButton('Cancel', 1026, 540, 82, nil);
  Button.Cancel := True;
  Button.ModalResult := mrCancel;
end;

constructor TAddressManager.CreateManager(Owner: TForm; AdapterNumber: Integer;
  const Binding: TNetworkAdapterBinding);
begin
  inherited CreateNew(Owner);
  FBinding := Binding;
  // Dynamic arrays are reference counted, but not copy-on-write.
  FBinding.AddressSlots := Copy(Binding.AddressSlots, 0, Length(Binding.AddressSlots));
  Caption := 'IP Address Manager - Adapter ' + IntToStr(AdapterNumber) + ' (' + Binding.LastName + ')';
  BuildControls;
  if FBinding.PreferredAddress > 0 then FNumber.Value := FBinding.PreferredAddress;
  RefreshAddresses(nil);
end;

function TAddressManager.NumbersFor(const AddressText: String): String;
var I, Index: Integer; Reason: String;
begin
  Result := '';
  for I := 0 to High(FBinding.AddressSlots) do
  begin
    Index := FindAddressForSlot(FBinding.AddressSlots[I], FInfo, Reason);
    if (Index >= 0) and SameText(FInfo.IPAddresses[Index].Text, AddressText) then
    begin
      if Result <> '' then Result := Result + ',';
      Result := Result + IntToStr(I + 1);
    end;
  end;
  if Result = '' then Result := '-';
end;

procedure TAddressManager.ModeChanged(Sender: TObject);
begin
  if not Assigned(FAssign) then Exit;
  FAssign.Enabled := (FMode.ItemIndex > 0) or (SelectedAddressIndex >= 0);
  if FMode.ItemIndex > 0 then
    FStatus.Caption := 'DHCP follows the active lease of this adapter. No detected address selection is required.'
  else FStatus.Caption := 'Select a detected address to bind its exact IP to a permanent number.';
end;

function TAddressManager.SelectedSlot: Integer;
begin
  Result := 0;
  if Assigned(FAssigned.Selected) then Result := PtrInt(FAssigned.Selected.Data);
end;

function TAddressManager.SelectedAddressIndex: Integer;
begin
  Result := -1;
  if Assigned(FDetected.Selected) then Result := PtrInt(FDetected.Selected.Data) - 1;
end;

procedure TAddressManager.RefreshAddresses(Sender: TObject);
var
  Interfaces: TNetworkInterfaces;
  Index: Integer;
begin
  FInfo := Default(TNetworkInterface);
  try
    Interfaces := ReadNetworkInterfaces;
    Index := FindNetworkInterface(Interfaces, FBinding.AdapterGuid);
    if Index >= 0 then
    begin
      FInfo := Interfaces[Index];
      InitializeAddressBindings(FBinding, FInfo);
      FStatus.Caption := 'Select a detected address and assign it to a permanent number.';
    end
    else
      FStatus.Caption := 'Adapter is missing. Its address numbers remain reserved.';
  except
    on E: Exception do FStatus.Caption := E.Message + '. Refresh to try again.';
  end;
  UpdateLists;
end;

procedure TAddressManager.UpdateLists;
var
  I, Number, Index: Integer;
  Item: TListItem;
  AddressText, StatusText, PreferredText, Reason: String;
begin
  FBuilding := True;
  FAssigned.Items.BeginUpdate;
  FDetected.Items.BeginUpdate;
  try
    FAssigned.Items.Clear;
    FDetected.Items.Clear;
    for I := 0 to High(FBinding.AddressSlots) do
    begin
      if not AddressSlotAssigned(FBinding.AddressSlots[I]) then Continue;
      Number := I + 1;
      AddressText := FBinding.AddressSlots[I].Address;
      Index := FindAddressForSlot(FBinding.AddressSlots[I], FInfo, Reason);
      if Index >= 0 then
      begin
        StatusText := 'Present';
        AddressText := FInfo.IPAddresses[Index].Text;
      end
      else if not FInfo.AddressesKnown then StatusText := 'Unknown'
      else if FBinding.AddressSlots[I].Mode = namFixed then StatusText := 'Missing'
      else if Pos('Multiple', Reason) = 1 then StatusText := 'Ambiguous'
      else StatusText := 'Waiting';
      if AddressText = '' then AddressText := '-';
      Item := FAssigned.Items.Add;
      Item.Caption := IntToStr(Number);
      Item.SubItems.Add(AddressModeName(FBinding.AddressSlots[I].Mode));
      Item.SubItems.Add(AddressText);
      Item.SubItems.Add(StatusText);
      if FBinding.PreferredAddress = Number then Item.SubItems.Add('Yes') else Item.SubItems.Add('');
      Item.Data := Pointer(PtrInt(Number));
      if Number = FNumber.Value then Item.Selected := True;
    end;
    for I := 0 to High(FInfo.IPAddresses) do
    begin
      AddressText := FInfo.IPAddresses[I].Text;
      Item := FDetected.Items.Add;
      Item.Caption := NumbersFor(AddressText);
      Item.SubItems.Add(AddressText);
      Item.SubItems.Add(AddressFamilyName(AddressText));
      Item.SubItems.Add(FInfo.IPAddresses[I].Origin);
      Item.Data := Pointer(PtrInt(I + 1));
      if SameText(AddressText, FSelectedAddress) then Item.Selected := True;
    end;
  finally
    FDetected.Items.EndUpdate;
    FAssigned.Items.EndUpdate;
    FBuilding := False;
  end;
  if FBinding.PreferredAddress = 0 then
  begin
    PreferredText := 'Automatic (first IPv4)';
    if FInfo.IPAddress <> '' then PreferredText := PreferredText + ' - ' + FInfo.IPAddress;
  end
  else
  begin
    PreferredText := 'Address ' + IntToStr(FBinding.PreferredAddress);
    try
      PreferredText := PreferredText + ' - ' + ResolveIPAddress(FBinding, FInfo);
    except
      on E: Exception do PreferredText := PreferredText + ' - ' + E.Message;
    end;
  end;
  FPreferred.Caption := 'Preferred IP: ' + PreferredText;
  FAssign.Enabled := (FMode.ItemIndex > 0) or (SelectedAddressIndex >= 0);
  FRelease.Enabled := SelectedSlot > 0;
  FSetPreferred.Enabled := SelectedSlot > 0;
end;

procedure TAddressManager.AssignedSelected(Sender: TObject; Item: TListItem; Selected: Boolean);
begin
  if FBuilding then Exit;
  if Selected then
  begin
    FNumber.Value := PtrInt(Item.Data);
    FMode.ItemIndex := Ord(FBinding.AddressSlots[FNumber.Value - 1].Mode);
    ModeChanged(nil);
  end;
  FRelease.Enabled := SelectedSlot > 0;
  FSetPreferred.Enabled := SelectedSlot > 0;
end;

procedure TAddressManager.DetectedSelected(Sender: TObject; Item: TListItem; Selected: Boolean);
var Index: Integer;
begin
  if FBuilding then Exit;
  Index := SelectedAddressIndex;
  FAssign.Enabled := (FMode.ItemIndex > 0) or (Index >= 0);
  if Selected and (Index >= 0) then FSelectedAddress := FInfo.IPAddresses[Index].Text;
end;

procedure TAddressManager.ChooseNext(Sender: TObject);
var I: Integer;
begin
  if Length(FBinding.AddressSlots) < MaxNetworkAddressNumber then
    FNumber.Value := Length(FBinding.AddressSlots) + 1
  else
    for I := 0 to High(FBinding.AddressSlots) do
      if not AddressSlotAssigned(FBinding.AddressSlots[I]) then
      begin
        FNumber.Value := I + 1;
        Exit;
      end;
end;

procedure TAddressManager.AssignAddress(Sender: TObject);
var
  Index, Number, OldNumber, I: Integer;
  AddressText, WarningText: String;
  Slot: TNetworkAddressSlot;
begin
  Slot := Default(TNetworkAddressSlot);
  Slot.Mode := TNetworkAddressMode(FMode.ItemIndex);
  if Slot.Mode = namFixed then
  begin
    Index := SelectedAddressIndex;
    if (Index < 0) or (Index > High(FInfo.IPAddresses)) then Exit;
    Slot.Address := FInfo.IPAddresses[Index].Text;
    AddressText := Slot.Address;
  end
  else AddressText := AddressModeName(Slot.Mode);
  Number := FNumber.Value;
  OldNumber := 0;
  for I := 0 to High(FBinding.AddressSlots) do
    if AddressSlotAssigned(FBinding.AddressSlots[I]) and
      (FBinding.AddressSlots[I].Mode = Slot.Mode) and
      ((Slot.Mode <> namFixed) or SameText(FBinding.AddressSlots[I].Address, Slot.Address)) then
    begin
      OldNumber := I + 1;
      Break;
    end;
  if OldNumber = Number then Exit;
  WarningText := '';
  if (Number <= Length(FBinding.AddressSlots)) and AddressSlotAssigned(FBinding.AddressSlots[Number - 1]) then
    WarningText := 'Rebind address ' + IntToStr(Number) + ' to ' + AddressText +
      '? Existing commands using this number will follow the new binding.';
  if OldNumber > 0 then
    WarningText := WarningText + LineEnding + 'Move ' + AddressText + ' from address number ' +
      IntToStr(OldNumber) + '? The old address number will become unassigned.';
  if (WarningText <> '') and (MessageDlg('Change address assignment', Trim(WarningText),
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes) then Exit;
  if Number > Length(FBinding.AddressSlots) then SetLength(FBinding.AddressSlots, Number);
  if OldNumber > 0 then
  begin
    FBinding.AddressSlots[OldNumber - 1] := Default(TNetworkAddressSlot);
    if FBinding.PreferredAddress = OldNumber then FBinding.PreferredAddress := Number;
  end;
  FBinding.AddressSlots[Number - 1] := Slot;
  FBinding.AddressBindingsInitialized := True;
  UpdateLists;
end;

procedure TAddressManager.ReleaseAddress(Sender: TObject);
var Number: Integer;
begin
  Number := SelectedSlot;
  if Number = 0 then Exit;
  if MessageDlg('Release address number', 'Release address ' + IntToStr(Number) +
    '? Existing screen commands using it will become unassigned.',
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
  FBinding.AddressSlots[Number - 1] := Default(TNetworkAddressSlot);
  if FBinding.PreferredAddress = Number then FBinding.PreferredAddress := 0;
  UpdateLists;
end;

procedure TAddressManager.SetPreferred(Sender: TObject);
begin
  if SelectedSlot = 0 then Exit;
  FBinding.PreferredAddress := SelectedSlot;
  UpdateLists;
end;

procedure TAddressManager.SetAutomatic(Sender: TObject);
begin
  FBinding.PreferredAddress := 0;
  UpdateLists;
end;

function ManageIPAddresses(Owner: TForm; AdapterNumber: Integer;
  var Binding: TNetworkAdapterBinding): Boolean;
var Manager: TAddressManager;
begin
  Manager := TAddressManager.CreateManager(Owner, AdapterNumber, Binding);
  try
    StyleNativeSections(Manager);
    Result := Manager.ShowModal = mrOK;
    if Result then Binding := Manager.FBinding;
  finally
    Manager.Free;
  end;
end;

end.
