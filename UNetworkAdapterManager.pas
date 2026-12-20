unit UNetworkAdapterManager;

{$mode delphi}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ComCtrls, Spin, Dialogs, Graphics,
  UConfig, UNetworkAdapters;

function ManageNetworkAdapters(Owner: TForm; Target: TConfig; var SelectedNumber: Integer): Boolean;

implementation

uses UNetworkAddressManager;

type
  TAdapterManager = class(TForm)
  private
    FTarget: TConfig;
    FBindings: TNetworkAdapterBindings;
    FInitialized: Boolean;
    FInterfaces: TNetworkInterfaces;
    FInventoryOK: Boolean;
    FBuildingLists: Boolean;
    FSelectedGuid: String;
    FAssigned, FAvailable: TListView;
    FNumber: TSpinEdit;
    FStatus, FAssignedHeading, FAvailableHeading: TLabel;
    FConnectedOnly, FHideFilters, FHardwareOnly: TCheckBox;
    FAssign, FRelease, FSave, FIPManager: TButton;
    procedure RefreshInventory(Sender: TObject);
    procedure UpdateLists;
    procedure FilterChanged(Sender: TObject);
    function MatchesFilter(const Info: TNetworkInterface): Boolean;
    procedure AssignedSelected(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure AvailableSelected(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure ChooseNext(Sender: TObject);
    procedure AssignNumber(Sender: TObject);
    procedure ReleaseNumber(Sender: TObject);
    procedure SaveMappings(Sender: TObject);
    procedure ManageAddresses(Sender: TObject);
    function NumberFor(const AdapterGuid: String): Integer;
    function SelectedInterface: Integer;
    procedure AddColumn(List: TListView; const Caption: String; Width: Integer);
    procedure BuildControls;
  public
    constructor CreateManager(Owner: TForm; Target: TConfig; SelectedNumber: Integer);
    property SelectedNumber: TSpinEdit read FNumber;
  end;

procedure TAdapterManager.AddColumn(List: TListView; const Caption: String; Width: Integer);
var
  Column: TListColumn;
begin
  Column := List.Columns.Add;
  Column.Caption := Caption;
  Column.Width := Width;
end;

procedure TAdapterManager.BuildControls;
var
  LabelControl: TLabel;
  Button: TButton;

  function NewLabel(const Text: String; X, Y: Integer): TLabel;
  begin
    Result := TLabel.Create(Self);
    Result.Parent := Self;
    Result.Caption := Text;
    Result.SetBounds(X, Y, 880, 20);
  end;

  function NewButton(const Text: String; X, Y, W: Integer; Handler: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(Self);
    Result.Parent := Self;
    Result.Caption := Text;
    Result.SetBounds(X, Y, W, 28);
    Result.OnClick := Handler;
  end;

  function NewCheckBox(const Text: String; X, W: Integer; Checked: Boolean): TCheckBox;
  begin
    Result := TCheckBox.Create(Self);
    Result.Parent := Self;
    Result.Caption := Text;
    Result.SetBounds(X, 36, W, 22);
    Result.AutoSize := False;
    Result.Checked := Checked;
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
    Result.MultiSelect := False;
  end;

begin
  Caption := 'Network Adapter Manager';
  Position := poOwnerFormCenter;
  BorderStyle := bsDialog;
  ClientWidth := 1120;
  ClientHeight := 508;
  LabelControl := NewLabel('Smartie numbers stay with their assigned network interface.', 12, 12);
  LabelControl.Font.Style := [fsBold];
  FConnectedOnly := NewCheckBox('Connected only', 12, 140, True);
  FConnectedOnly.Hint := 'Show interfaces currently connected. Clear to see disconnected and missing assignments.';
  FConnectedOnly.ShowHint := True;
  FHideFilters := NewCheckBox('Hide filter interfaces', 166, 160, True);
  FHideFilters.Hint := 'Hide Windows network filter interfaces. VPNs and virtual network adapters can still appear.';
  FHideFilters.ShowHint := True;
  FHardwareOnly := NewCheckBox('Hardware adapters only', 340, 188, False);
  FHardwareOnly.Hint := 'Restrict the list to interfaces reported by Windows as hardware adapters.';
  FHardwareOnly.ShowHint := True;
  NewLabel('Hidden assignments keep their numbers.', 550, 39);

  FAssignedHeading := NewLabel('Assigned numbers', 12, 69);
  FAvailableHeading := NewLabel('Interfaces currently detected', 526, 69);

  FAssigned := NewList(12, 88, 500, 292);
  AddColumn(FAssigned, '#', 42);
  AddColumn(FAssigned, 'Interface', 178);
  AddColumn(FAssigned, 'Status', 90);
  AddColumn(FAssigned, 'Preferred IP', 126);
  AddColumn(FAssigned, 'IPs', 40);
  FAssigned.OnSelectItem := AssignedSelected;
  FAssigned.OnDblClick := ManageAddresses;

  FAvailable := NewList(526, 88, 582, 292);
  AddColumn(FAvailable, '#', 40);
  AddColumn(FAvailable, 'Interface', 178);
  AddColumn(FAvailable, 'Windows index', 90);
  AddColumn(FAvailable, 'Status', 90);
  AddColumn(FAvailable, 'Preferred IP', 125);
  AddColumn(FAvailable, 'IPs', 40);
  FAvailable.OnSelectItem := AvailableSelected;

  NewLabel('Smartie number', 12, 394);
  FNumber := TSpinEdit.Create(Self);
  FNumber.Parent := Self;
  FNumber.SetBounds(108, 390, 70, 25);
  FNumber.MinValue := 0;
  FNumber.MaxValue := MaxNetworkAdapterNumber;
  Button := NewButton('Next free', 186, 389, 80, ChooseNext);
  Button.Hint := 'Choose the next number above existing assignments';
  Button.ShowHint := True;
  FAssign := NewButton('Assign / rebind', 274, 389, 120, AssignNumber);
  FAssign.Hint := 'Bind the selected detected interface to the number shown';
  FAssign.ShowHint := True;
  FRelease := NewButton('Release number', 402, 389, 120, ReleaseNumber);
  NewButton('Refresh interfaces', 535, 389, 135, RefreshInventory);
  FIPManager := NewButton('IP addresses...', 682, 389, 120, ManageAddresses);
  FIPManager.Hint := 'Manage address numbers and the preferred IP for the selected assigned adapter.';
  FIPManager.ShowHint := True;
  FStatus := NewLabel('', 12, 428);
  FStatus.AutoSize := False;
  FStatus.Width := 1092;
  FStatus.Height := 38;
  FStatus.WordWrap := True;
  FSave := NewButton('Save mappings', 890, 468, 130, SaveMappings);
  FSave.Default := True;
  Button := NewButton('Cancel', 1030, 468, 78, nil);
  Button.Cancel := True;
  Button.ModalResult := mrCancel;
  FConnectedOnly.OnChange := FilterChanged;
  FHideFilters.OnChange := FilterChanged;
  FHardwareOnly.OnChange := FilterChanged;
end;

constructor TAdapterManager.CreateManager(Owner: TForm; Target: TConfig; SelectedNumber: Integer);
begin
  inherited CreateNew(Owner);
  FTarget := Target;
  Target.GetNetworkBindings(FBindings, FInitialized);
  BuildControls;
  FNumber.Value := SelectedNumber;
  RefreshInventory(nil);
end;

function TAdapterManager.NumberFor(const AdapterGuid: String): Integer;
var
  I: Integer;
begin
  if AdapterGuid <> '' then
    for I := Low(FBindings) to High(FBindings) do
      if SameText(FBindings[I].AdapterGuid, AdapterGuid) then Exit(I);
  Result := -1;
end;

function TAdapterManager.SelectedInterface: Integer;
begin
  Result := -1;
  if Assigned(FAvailable.Selected) then
    Result := PtrInt(FAvailable.Selected.Data) - 1;
end;

procedure TAdapterManager.RefreshInventory(Sender: TObject);
var I, Index: Integer;
begin
  try
    FInterfaces := ReadNetworkInterfaces(not FInitialized);
    FInventoryOK := True;
    if not FInitialized then
      FInitialized := BuildLegacyNetworkBindings(FInterfaces, FBindings);
    for I := Low(FBindings) to High(FBindings) do
      if (FBindings[I].AdapterGuid <> '') and not FBindings[I].AddressBindingsInitialized then
      begin
        Index := FindNetworkInterface(FInterfaces, FBindings[I].AdapterGuid);
        if Index >= 0 then InitializeAddressBindings(FBindings[I], FInterfaces[Index]);
      end;
    FStatus.Caption := 'Select an interface and enter a Smartie number. Missing numbers stay reserved.';
  except
    on E: Exception do
    begin
      FInventoryOK := False;
      FInterfaces := nil;
      FStatus.Caption := E.Message + '. Refresh to try again.';
    end;
  end;
  UpdateLists;
end;

function TAdapterManager.MatchesFilter(const Info: TNetworkInterface): Boolean;
begin
  Result := (not FConnectedOnly.Checked or (Info.OperStatus = 1)) and
    (not FHideFilters.Checked or not Info.FilterInterface) and
    (not FHardwareOnly.Checked or (Info.HardwareInterface and not Info.FilterInterface));
end;

procedure TAdapterManager.FilterChanged(Sender: TObject);
begin
  UpdateLists;
  if FInventoryOK then
    FStatus.Caption := 'Filters affect the lists only. All assignments remain reserved.';
end;

procedure TAdapterManager.UpdateLists;
var
  I, Index, Number, AssignedTotal: Integer;
  NameText, StatusText, Address, IPCount: String;
  Item: TListItem;
begin
  FBuildingLists := True;
  FAssigned.Items.BeginUpdate;
  FAvailable.Items.BeginUpdate;
  try
    FAssigned.Items.Clear;
    FAvailable.Items.Clear;
    AssignedTotal := 0;
    for Number := Low(FBindings) to High(FBindings) do
    begin
      if FBindings[Number].AdapterGuid = '' then Continue;
      Inc(AssignedTotal);
      Index := FindNetworkInterface(FInterfaces, FBindings[Number].AdapterGuid);
      NameText := FBindings[Number].LastName;
      StatusText := 'Missing';
      Address := '';
      IPCount := '0';
      if not FInventoryOK then StatusText := 'Unknown';
      if Index >= 0 then
      begin
        NameText := NetworkInterfaceName(FInterfaces[Index]);
        StatusText := NetworkInterfaceStatus(FInterfaces[Index]);
        try
          Address := ResolveIPAddress(FBindings[Number], FInterfaces[Index]);
        except
          on E: Exception do Address := 'Unavailable';
        end;
        if FInterfaces[Index].AddressesKnown then
          IPCount := IntToStr(Length(FInterfaces[Index].IPAddresses))
        else IPCount := '?';
        FBindings[Number].LastName := NameText;
        if not MatchesFilter(FInterfaces[Index]) then Continue;
      end
      else if FConnectedOnly.Checked then Continue;
      Item := FAssigned.Items.Add;
      Item.Caption := IntToStr(Number);
      Item.SubItems.Add(NameText);
      Item.SubItems.Add(StatusText);
      Item.SubItems.Add(Address);
      Item.SubItems.Add(IPCount);
      Item.Data := Pointer(PtrInt(Number + 1));
      if Number = FNumber.Value then Item.Selected := True;
    end;
    for I := 0 to High(FInterfaces) do
    begin
      if not MatchesFilter(FInterfaces[I]) then Continue;
      Number := NumberFor(FInterfaces[I].AdapterGuid);
      Item := FAvailable.Items.Add;
      if Number >= 0 then Item.Caption := IntToStr(Number) else Item.Caption := '-';
      Item.SubItems.Add(NetworkInterfaceName(FInterfaces[I]));
      Item.SubItems.Add(IntToStr(FInterfaces[I].WindowsIndex));
      Item.SubItems.Add(NetworkInterfaceStatus(FInterfaces[I]));
      Address := FInterfaces[I].IPAddress;
      if Number >= 0 then
        try
          Address := ResolveIPAddress(FBindings[Number], FInterfaces[I]);
        except
          on E: Exception do Address := 'Unavailable';
        end;
      Item.SubItems.Add(Address);
      if FInterfaces[I].AddressesKnown then Item.SubItems.Add(IntToStr(Length(FInterfaces[I].IPAddresses)))
      else Item.SubItems.Add('?');
      Item.Data := Pointer(PtrInt(I + 1));
      if SameText(FInterfaces[I].AdapterGuid, FSelectedGuid) then Item.Selected := True;
    end;
  finally
    FAvailable.Items.EndUpdate;
    FAssigned.Items.EndUpdate;
    FBuildingLists := False;
  end;
  FAssignedHeading.Caption := Format('Assigned numbers (%d of %d shown)', [FAssigned.Items.Count, AssignedTotal]);
  FAvailableHeading.Caption := Format('Detected interfaces (%d of %d shown)', [FAvailable.Items.Count, Length(FInterfaces)]);
  FAssign.Enabled := SelectedInterface >= 0;
  FRelease.Enabled := Assigned(FAssigned.Selected);
  FIPManager.Enabled := FRelease.Enabled;
  FSave.Enabled := FInitialized;
end;

procedure TAdapterManager.AssignedSelected(Sender: TObject; Item: TListItem; Selected: Boolean);
begin
  if FBuildingLists then Exit;
  if Selected then FNumber.Value := PtrInt(Item.Data) - 1;
  FRelease.Enabled := Assigned(FAssigned.Selected);
  FIPManager.Enabled := FRelease.Enabled;
end;

procedure TAdapterManager.AvailableSelected(Sender: TObject; Item: TListItem; Selected: Boolean);
var
  Index: Integer;
begin
  if FBuildingLists then Exit;
  FAssign.Enabled := SelectedInterface >= 0;
  if Selected then
  begin
    Index := PtrInt(Item.Data) - 1;
    FSelectedGuid := FInterfaces[Index].AdapterGuid;
    FStatus.Caption := FInterfaces[Index].Description + ' | ' + FInterfaces[Index].AdapterGuid;
  end;
end;

procedure TAdapterManager.ChooseNext(Sender: TObject);
var
  Number, FreeNumber: Integer;
begin
  for Number := High(FBindings) downto Low(FBindings) do
    if FBindings[Number].AdapterGuid <> '' then
    begin
      if Number < High(FBindings) then FNumber.Value := Number + 1
      else
        for FreeNumber := Low(FBindings) to High(FBindings) do
          if FBindings[FreeNumber].AdapterGuid = '' then
          begin
            FNumber.Value := FreeNumber;
            Break;
          end;
      Exit;
    end;
  FNumber.Value := Low(FBindings);
end;

procedure TAdapterManager.AssignNumber(Sender: TObject);
var
  Index, Number, OldNumber: Integer;
  NameText, WarningText: String;
begin
  Index := SelectedInterface;
  if (Index < 0) or (Index > High(FInterfaces)) then Exit;
  if FInterfaces[Index].AdapterGuid = '' then
  begin
    ShowMessage('Windows did not provide a permanent identity for this interface.');
    Exit;
  end;
  Number := FNumber.Value;
  NameText := NetworkInterfaceName(FInterfaces[Index]);
  OldNumber := NumberFor(FInterfaces[Index].AdapterGuid);
  if OldNumber = Number then Exit;
  WarningText := '';
  if FBindings[Number].AdapterGuid <> '' then
    WarningText := 'Number ' + IntToStr(Number) + ' currently targets ' + FBindings[Number].LastName +
      '. Existing commands using this number will target ' + NameText + '.';
  if OldNumber >= 0 then
    WarningText := WarningText + LineEnding + 'Move ' + NameText + ' from number ' +
      IntToStr(OldNumber) + '? Commands using the old number will become unassigned.';
  if (WarningText <> '') and (MessageDlg('Change adapter assignment', Trim(WarningText),
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes) then Exit;
  if OldNumber >= 0 then
  begin
    // Address numbers follow their existing adapter when its Smartie number moves.
    FBindings[Number] := FBindings[OldNumber];
    FBindings[OldNumber] := Default(TNetworkAdapterBinding);
  end;
  FBindings[Number].AdapterGuid := FInterfaces[Index].AdapterGuid;
  FBindings[Number].LastName := NameText;
  InitializeAddressBindings(FBindings[Number], FInterfaces[Index]);
  FInitialized := True;
  UpdateLists;
  FStatus.Caption := 'Number ' + IntToStr(Number) + ' assigned to ' + NameText + '. Save mappings to apply.';
end;

procedure TAdapterManager.ReleaseNumber(Sender: TObject);
var
  Number: Integer;
begin
  if not Assigned(FAssigned.Selected) then Exit;
  Number := PtrInt(FAssigned.Selected.Data) - 1;
  if MessageDlg('Release adapter number',
    'Release number ' + IntToStr(Number) + '? Existing screen commands using it will become unassigned.',
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
  FBindings[Number] := Default(TNetworkAdapterBinding);
  UpdateLists;
end;

procedure TAdapterManager.ManageAddresses(Sender: TObject);
var Number: Integer;
begin
  if not Assigned(FAssigned.Selected) then Exit;
  Number := PtrInt(FAssigned.Selected.Data) - 1;
  if ManageIPAddresses(Self, Number, FBindings[Number]) then
  begin
    UpdateLists;
    FStatus.Caption := 'IP address mappings updated. Save mappings to apply.';
  end;
end;

procedure TAdapterManager.SaveMappings(Sender: TObject);
var
  Previous: TNetworkAdapterBindings;
  Initialized: Boolean;
begin
  FTarget.GetNetworkBindings(Previous, Initialized);
  FTarget.SetNetworkBindings(FBindings, FInitialized);
  try
    FTarget.Save;
    ModalResult := mrOK;
  except
    on E: Exception do
    begin
      FTarget.SetNetworkBindings(Previous, Initialized);
      ShowMessage('Could not save adapter mappings: ' + E.Message);
    end;
  end;
end;

function ManageNetworkAdapters(Owner: TForm; Target: TConfig; var SelectedNumber: Integer): Boolean;
var
  Manager: TAdapterManager;
begin
  Manager := TAdapterManager.CreateManager(Owner, Target, SelectedNumber);
  try
    Result := Manager.ShowModal = mrOK;
    if Result then SelectedNumber := Manager.SelectedNumber.Value;
  finally
    Manager.Free;
  end;
end;

end.
