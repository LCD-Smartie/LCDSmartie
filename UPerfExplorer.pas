unit UPerfExplorer;

{$MODE Delphi}

interface

uses Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, Graphics, UConfig, UPerfCounters;

type
  TPerfExplorerForm = class(TForm)
  private
    FObjects, FCounters, FInstances: TStringList;
    FSampler: TPerfSampler;
    FSettings: TPerfSettingsArray;
    FLoading: Boolean;
    FTimer: TTimer;
    FObjectSearch, FCounterSearch, FAlias: TEdit;
    FObjectList, FCounterList: TListBox;
    FCommon, FInstance, FFormat, FScale, FSlot, FConversion, FRounding: TComboBox;
    FValue, FStatus, FPath, FSaveNote: TLabel;
    FDescription: TMemo;
    FSave, FSaveInsert: TButton;
    FSavedSlot: Integer;
    procedure RefreshObjects(Sender: TObject);
    procedure ObjectSearchChanged(Sender: TObject);
    procedure CounterSearchChanged(Sender: TObject);
    procedure ObjectChanged(Sender: TObject);
    procedure ObjectSelectionChanged(Sender: TObject; User: Boolean);
    procedure CounterSelectionChanged(Sender: TObject; User: Boolean);
    procedure SampleChanged(Sender: TObject);
    procedure SampleTick(Sender: TObject);
    procedure UpdateSaveNote;
    procedure AliasChanged(Sender: TObject);
    procedure CommonChanged(Sender: TObject);
    procedure SlotChanged(Sender: TObject);
    procedure SaveClick(Sender: TObject);
    procedure RefreshSlots(SelectedSlot: Integer);
    procedure LoadSetting(const Setting: TPerfSettings);
    procedure LoadObjectItems(const ObjectName: String);
    procedure ShowReading(const Reading: TPerfReading);
    function SelectedSetting: TPerfSettings;
    function SaveSelection: Boolean;
  public
    constructor CreateExplorer(AOwner: TComponent; InitialSlot: Integer);
    destructor Destroy; override;
    property SavedSlot: Integer read FSavedSlot;
  end;

function PerfSlotCaption(Index: Integer; const Setting: TPerfSettings): String;

implementation

uses Math, StrUtils, UWindowPlacement, LazUTF8;

const
  NoInstance = '(No instance)';
  CommonNames: array[0..8] of String = ('CPU usage (total)', 'Available memory (MB)',
    'Committed memory (%)', 'Disk throughput (bytes/sec)', 'Disk free space (%)',
    'Network throughput (bytes/sec)', 'Running processes', 'System uptime (seconds)', 'Process memory (bytes)');
  CommonObjects: array[0..8] of String = ('Processor', 'Memory', 'Memory', 'PhysicalDisk',
    'LogicalDisk', 'Network Interface', 'System', 'System', 'Process');
  CommonCounters: array[0..8] of String = ('% Processor Time', 'Available MBytes', '% Committed Bytes In Use',
    'Disk Bytes/sec', '% Free Space', 'Bytes Total/sec', 'Processes', 'System Up Time', 'Working Set');
  CommonInstances: array[0..8] of String = ('_Total', '', '', '_Total', '_Total', '', '', '', '');
  CommonFormats: array[0..8] of Integer = (1, 2, 1, 1, 1, 1, 0, 2, 2);

function PerfSlotCaption(Index: Integer; const Setting: TPerfSettings): String;
begin
  Result := Format('%.2d  ', [Index]);
  if PerfSettingAssigned(Setting) then
  begin
    if Setting.AliasName <> '' then Result := Result + Setting.AliasName + '  |  ';
    Result := Result + Setting.PerfObject + ' / ' + Setting.Counter;
    if Setting.Instance <> '' then Result := Result + ' (' + Setting.Instance + ')';
  end
  else Result := Result + 'Available slot';
end;

constructor TPerfExplorerForm.CreateExplorer(AOwner: TComponent; InitialSlot: Integer);
var Toolbar, Body, ObjectPanel, CounterPanel, DetailPanel, Bottom, SlotRow, ButtonRow, OptionsRow: TPanel;
    RefreshButton, CloseButton: TButton; I, FirstFree: Integer; Header: TLabel;
  function Panel(Parent: TWinControl; AlignTo: TAlign; AWidth, AHeight: Integer): TPanel;
  begin
    Result := TPanel.Create(Self);
    Result.Parent := Parent;
    Result.BevelOuter := bvNone;
    Result.Align := AlignTo;
    if AWidth > 0 then Result.Width := AWidth;
    if AHeight > 0 then Result.Height := AHeight;
  end;
  function CaptionLabel(Parent: TWinControl; const Text: String; AHeight: Integer): TLabel;
  begin
    Result := TLabel.Create(Self);
    Result.Parent := Parent;
    Result.Top := Parent.ClientHeight;
    Result.Align := alTop;
    Result.AutoSize := False;
    Result.Height := AHeight;
    Result.Caption := Text;
    Result.Layout := tlCenter;
  end;
  function Combo(Parent: TWinControl; const HintText: String): TComboBox;
  begin
    Result := TComboBox.Create(Self);
    Result.Parent := Parent;
    Result.Top := Parent.ClientHeight;
    Result.Align := alTop;
    Result.BorderSpacing.Bottom := 6;
    Result.Style := csDropDownList;
    Result.Hint := HintText;
    Result.ShowHint := True;
  end;
  procedure MakeBrowser(Parent: TPanel; const Title, SearchHint: String; out Search: TEdit; out List: TListBox);
  begin
    Header := CaptionLabel(Parent, Title, 24);
    Header.Font.Style := [fsBold];
    Search := TEdit.Create(Self);
    Search.Parent := Parent;
    Search.Top := Parent.ClientHeight;
    Search.Align := alTop;
    Search.BorderSpacing.Bottom := 6;
    Search.TextHint := SearchHint;
    List := TListBox.Create(Self);
    List.Parent := Parent;
    List.Align := alClient;
    List.ParentShowHint := False;
    List.ShowHint := True;
  end;
  function MakeButton(Parent: TWinControl; const Text: String; Width: Integer): TButton;
  begin
    Result := TButton.Create(Self);
    Result.Parent := Parent;
    Result.Align := alRight;
    Result.Width := Width;
    Result.BorderSpacing.Left := 6;
    Result.Caption := Text;
  end;
begin
  inherited CreateNew(AOwner, 0);
  FLoading := True;
  Caption := 'Windows performance counter explorer';
  Width := 1090;
  Height := 650;
  Constraints.MinWidth := 890;
  Constraints.MinHeight := 545;
  Position := poOwnerFormCenter;
  Font.Name := 'Segoe UI';
  Font.Height := -13;
  FObjects := TStringList.Create;
  FCounters := TStringList.Create;
  FInstances := TStringList.Create;
  FObjects.Sorted := True;
  FObjects.Duplicates := dupIgnore;
  FCounters.Sorted := True;
  FCounters.Duplicates := dupIgnore;
  FSampler := TPerfSampler.Create;
  Config.GetPerfSettings(FSettings);

  Toolbar := Panel(Self, alTop, 0, 50);
  Toolbar.BorderWidth := 10;
  Header := TLabel.Create(Self);
  Header.Parent := Toolbar;
  Header.Align := alLeft;
  Header.Layout := tlCenter;
  Header.Caption := 'Common counters';
  Header.BorderSpacing.Right := 10;
  RefreshButton := MakeButton(Toolbar, 'Refresh catalog', 125);
  RefreshButton.OnClick := RefreshObjects;
  FCommon := TComboBox.Create(Self);
  FCommon.Name := 'CommonCounters';
  FCommon.Parent := Toolbar;
  FCommon.Align := alClient;
  FCommon.Style := csDropDownList;
  FCommon.Items.Add('Choose a common measurement...');
  for I := Low(CommonNames) to High(CommonNames) do FCommon.Items.Add(CommonNames[I]);
  FCommon.ItemIndex := 0;
  FCommon.OnChange := CommonChanged;

  Bottom := Panel(Self, alBottom, 0, 117);
  Bottom.BorderWidth := 10;
  SlotRow := Panel(Bottom, alTop, 0, 29);
  ButtonRow := Panel(Bottom, alBottom, 0, 28);
  Header := TLabel.Create(Self);
  Header.Parent := SlotRow;
  Header.Align := alLeft;
  Header.Layout := tlCenter;
  Header.Caption := 'Save to';
  Header.BorderSpacing.Right := 8;
  FSlot := TComboBox.Create(Self);
  FSlot.Name := 'SaveSlot';
  FSlot.Parent := SlotRow;
  FSlot.Align := alClient;
  FSlot.Style := csDropDownList;
  OptionsRow := Panel(Bottom, alTop, 0, 36);
  Header := TLabel.Create(Self);
  Header.Parent := OptionsRow;
  Header.SetBounds(0, 4, 92, 24);
  Header.Caption := 'Alias (optional)';
  FAlias := TEdit.Create(Self);
  FAlias.Parent := OptionsRow;
  FAlias.Name := 'CounterAlias';
  FAlias.SetBounds(96, 1, 150, 25);
  FAlias.MaxLength := 32;
  FAlias.Text := '';
  FAlias.TextHint := 'e.g. GPU';
  FAlias.Hint := 'Unique name for $Perf(alias). Letters, digits and underscores; the number still works.';
  FAlias.ShowHint := True;
  Header := TLabel.Create(Self);
  Header.Parent := OptionsRow;
  Header.SetBounds(260, 4, 70, 24);
  Header.Caption := 'Conversion';
  FConversion := TComboBox.Create(Self);
  FConversion.Parent := OptionsRow;
  FConversion.Name := 'UnitConversion';
  FConversion.SetBounds(334, 1, 240, 25);
  FConversion.Style := csDropDownList;
  FConversion.Items.AddStrings(['None (original unit)', 'Bytes to kB (1000)', 'Bytes to MB (1000^2)',
    'Bytes to GB (1000^3)', 'Bytes to TB (1000^4)', 'Bytes to KiB (1024)', 'Bytes to MiB (1024^2)',
    'Bytes to GiB (1024^3)', 'Bytes to TiB (1024^4)', 'Bytes to bits', 'Bytes to megabits (Mbps for bytes/sec)']);
  FConversion.ItemIndex := 0;
  FConversion.Hint := 'Converts the numeric reading, including byte rates. Add a unit label as screen text if desired.';
  FConversion.ShowHint := True;
  Header := TLabel.Create(Self);
  Header.Parent := OptionsRow;
  Header.SetBounds(586, 4, 65, 24);
  Header.Caption := 'Rounding';
  FRounding := TComboBox.Create(Self);
  FRounding.Parent := OptionsRow;
  FRounding.Name := 'RoundingPlaces';
  FRounding.SetBounds(658, 1, 142, 25);
  FRounding.Style := csDropDownList;
  FRounding.Items.Add('Original precision');
  for I := 0 to 6 do
    if I = 0 then FRounding.Items.Add('Whole number')
    else FRounding.Items.Add(IntToStr(I) + ' decimal places');
  FRounding.ItemIndex := 0;
  FRounding.Hint := 'Rounds the output after conversion, with the selected number of decimal places.';
  FRounding.ShowHint := True;
  FSaveNote := TLabel.Create(Self);
  FSaveNote.Parent := ButtonRow;
  FSaveNote.Align := alClient;
  FSaveNote.Layout := tlCenter;
  FSaveNote.WordWrap := True;
  FSaveNote.AutoSize := False;
  CloseButton := MakeButton(ButtonRow, 'Close', 80);
  CloseButton.ModalResult := mrCancel;
  CloseButton.Cancel := True;
  FSaveInsert := MakeButton(ButtonRow, 'Save + Insert', 116);
  FSaveInsert.Name := 'SaveAndInsert';
  FSaveInsert.OnClick := SaveClick;
  FSave := MakeButton(ButtonRow, 'Save counter', 108);
  FSave.Name := 'SaveCounter';
  FSave.OnClick := SaveClick;

  Body := Panel(Self, alClient, 0, 0);
  Body.BorderWidth := 10;
  ObjectPanel := Panel(Body, alLeft, 245, 0);
  ObjectPanel.BorderSpacing.Right := 10;
  DetailPanel := Panel(Body, alRight, 350, 0);
  DetailPanel.BorderSpacing.Left := 10;
  CounterPanel := Panel(Body, alClient, 0, 0);
  MakeBrowser(ObjectPanel, '1  Performance object', 'Search objects...', FObjectSearch, FObjectList);
  MakeBrowser(CounterPanel, '2  Counter', 'Search counters...', FCounterSearch, FCounterList);
  FObjectSearch.OnChange := ObjectSearchChanged;
  FCounterSearch.OnChange := CounterSearchChanged;
  FObjectSearch.Name := 'ObjectSearch';
  FObjectSearch.Text := '';
  FCounterSearch.Name := 'CounterSearch';
  FCounterSearch.Text := '';
  FObjectList.Name := 'ObjectList';
  FCounterList.Name := 'CounterList';
  FObjectList.OnSelectionChange := ObjectSelectionChanged;
  FCounterList.OnSelectionChange := CounterSelectionChanged;

  CaptionLabel(DetailPanel, 'Windows counter description', 24).Font.Style := [fsBold];
  FPath := CaptionLabel(DetailPanel, '', 45);
  FPath.WordWrap := True;
  FPath.ShowHint := True;
  FStatus := CaptionLabel(DetailPanel, 'Choose an object and counter', 32);
  FStatus.Name := 'LiveStatus';
  FStatus.WordWrap := True;
  FValue := CaptionLabel(DetailPanel, '--', 50);
  FValue.Name := 'LiveValue';
  FValue.Font.Height := -28;
  FValue.Font.Style := [fsBold];
  CaptionLabel(DetailPanel, 'Live value (same format as $Perf)', 22);
  FScale := Combo(DetailPanel, 'Retains the Windows PDH scaling flags used by existing LCD Smartie configurations.');
  FScale.Name := 'CounterScale';
  FScale.Items.AddStrings(['Windows default', 'No default scaling', 'Multiply by 1,000', 'No data (legacy flag)', 'Allow values above 100']);
  FScale.ItemIndex := 0;
  FScale.OnChange := SampleChanged;
  CaptionLabel(DetailPanel, 'Scaling (advanced)', 20);
  FFormat := Combo(DetailPanel, 'Choose decimal, 32-bit integer or 64-bit integer according to the measurement.');
  FFormat.Name := 'NumberFormat';
  FFormat.Items.AddStrings(['Whole number (32-bit)', 'Decimal number', 'Large whole number (64-bit)']);
  FFormat.ItemIndex := 1;
  FFormat.OnChange := SampleChanged;
  CaptionLabel(DetailPanel, 'Number format', 20);
  FInstance := Combo(DetailPanel, 'Select an instance, for example _Total, a disk, network adapter or process.');
  FInstance.Name := 'CounterInstance';
  FInstance.Style := csDropDown;
  FInstance.OnChange := SampleChanged;
  Header := CaptionLabel(DetailPanel, '3  Instance and live sample', 24);
  Header.Font.Style := [fsBold];
  FDescription := TMemo.Create(Self);
  FDescription.Name := 'CounterDescription';
  FDescription.Parent := DetailPanel;
  FDescription.Align := alClient;
  FDescription.ReadOnly := True;
  FDescription.WordWrap := True;
  FDescription.ScrollBars := ssAutoVertical;
  FDescription.Text := 'Choose a measurement to see what Windows reports.';
  FTimer := TTimer.Create(Self);
  FTimer.Enabled := False;
  FTimer.Interval := 1000;
  FTimer.OnTimer := SampleTick;
  FirstFree := 0;
  for I := 1 to MaxPerfCounters do
    if not PerfSettingAssigned(FSettings[I]) then begin FirstFree := I; Break; end;
  if (InitialSlot < 1) or (InitialSlot > MaxPerfCounters) then InitialSlot := FirstFree;
  RefreshSlots(InitialSlot);
  FSlot.OnChange := SlotChanged;
  RefreshObjects(nil);
  if (InitialSlot > 0) and PerfSettingAssigned(FSettings[InitialSlot]) then SlotChanged(nil)
  else
  begin
    FCommon.ItemIndex := 1;
    CommonChanged(nil);
  end;
  FAlias.OnChange := AliasChanged;
  FConversion.OnChange := SampleChanged;
  FRounding.OnChange := SampleChanged;
  FTimer.Enabled := True;
end;

destructor TPerfExplorerForm.Destroy;
begin
  FLoading := True;
  if Assigned(FTimer) then FTimer.Enabled := False;
  FSampler.Free;
  FInstances.Free;
  FCounters.Free;
  FObjects.Free;
  inherited Destroy;
end;

procedure FilterList(Source: TStrings; Dest: TListBox; const Search, Keep: String);
var I: Integer; Needle: String;
begin
  Needle := UTF8LowerCase(Trim(Search));
  Dest.Items.BeginUpdate;
  try
    Dest.Items.Clear;
    for I := 0 to Source.Count - 1 do
      if (Needle = '') or (Pos(Needle, UTF8LowerCase(Source[I])) > 0) then Dest.Items.Add(Source[I]);
    Dest.ItemIndex := Dest.Items.IndexOf(Keep);
  finally Dest.Items.EndUpdate; end;
end;

procedure TPerfExplorerForm.RefreshObjects(Sender: TObject);
var Setting: TPerfSettings; Status: DWORD; OldCursor: TCursor;
begin
  Setting := SelectedSetting;
  FLoading := True;
  FStatus.Caption := 'Loading Windows performance objects...';
  FStatus.Update;
  OldCursor := Screen.Cursor;
  Screen.Cursor := crHourGlass;
  try
    Status := PerfEnumerateObjects(FObjects, True);
    FilterList(FObjects, FObjectList, FObjectSearch.Text, Setting.PerfObject);
  finally
    Screen.Cursor := OldCursor;
    FLoading := False;
  end;
  if Status <> 0 then FStatus.Caption := PerfStatusText(Status)
  else if PerfSettingAssigned(Setting) then LoadSetting(Setting)
  else if FObjectList.Items.Count > 0 then
  begin
    FObjectList.ItemIndex := 0;
    ObjectChanged(nil);
  end;
end;

procedure TPerfExplorerForm.ObjectSearchChanged(Sender: TObject);
var Keep: String;
begin
  if FLoading or not Assigned(FInstance) then Exit;
  Keep := FObjectList.GetSelectedText;
  FLoading := True;
  try FilterList(FObjects, FObjectList, FObjectSearch.Text, Keep); finally FLoading := False; end;
  if FObjectList.ItemIndex < 0 then
  begin
    FLoading := True;
    try
      FCounterList.Clear;
      FInstance.Clear;
    finally FLoading := False; end;
    SampleChanged(nil);
  end;
end;

procedure TPerfExplorerForm.CounterSearchChanged(Sender: TObject);
var Keep: String;
begin
  if FLoading or not Assigned(FInstance) then Exit;
  Keep := FCounterList.GetSelectedText;
  FLoading := True;
  try FilterList(FCounters, FCounterList, FCounterSearch.Text, Keep); finally FLoading := False; end;
  if (FCounterList.ItemIndex < 0) and (FCounterList.Items.Count > 0) then FCounterList.ItemIndex := 0;
  SampleChanged(nil);
end;

procedure TPerfExplorerForm.LoadObjectItems(const ObjectName: String);
var Status: DWORD; OldCursor: TCursor;
begin
  FStatus.Caption := 'Loading counters...';
  FStatus.Update;
  OldCursor := Screen.Cursor;
  Screen.Cursor := crHourGlass;
  try Status := PerfEnumerateItems(ObjectName, FCounters, FInstances);
  finally Screen.Cursor := OldCursor; end;
  FilterList(FCounters, FCounterList, FCounterSearch.Text, '');
  FInstance.Items.Clear;
  FInstance.Items.Add(NoInstance);
  FInstance.Items.AddStrings(FInstances);
  if FInstances.Count > 0 then
  begin
    FInstance.ItemIndex := FInstance.Items.IndexOf('_Total');
    if FInstance.ItemIndex < 0 then FInstance.ItemIndex := 1;
  end
  else FInstance.ItemIndex := 0;
  if FCounterList.Items.Count > 0 then FCounterList.ItemIndex := 0;
  if Status <> 0 then FStatus.Caption := PerfStatusText(Status);
end;

procedure TPerfExplorerForm.ObjectSelectionChanged(Sender: TObject; User: Boolean);
begin
  if User then ObjectChanged(Sender);
end;

procedure TPerfExplorerForm.CounterSelectionChanged(Sender: TObject; User: Boolean);
begin
  if User then SampleChanged(Sender);
end;

procedure TPerfExplorerForm.ObjectChanged(Sender: TObject);
begin
  if FLoading then Exit;
  FLoading := True;
  try
    FCounterSearch.Text := '';
    LoadObjectItems(FObjectList.GetSelectedText);
  finally FLoading := False; end;
  SampleChanged(nil);
end;

function TPerfExplorerForm.SelectedSetting: TPerfSettings;
begin
  Result := Default(TPerfSettings);
  if Assigned(FObjectList) then Result.PerfObject := FObjectList.GetSelectedText;
  if Assigned(FCounterList) then Result.Counter := FCounterList.GetSelectedText;
  if Assigned(FInstance) and (FInstance.Text <> NoInstance) then Result.Instance := FInstance.Text;
  if Assigned(FFormat) then Result.Format := EnsureRange(FFormat.ItemIndex, 0, 2);
  if Assigned(FScale) then Result.Scaling := EnsureRange(FScale.ItemIndex, 0, 4);
  if Assigned(FAlias) then Result.AliasName := Trim(FAlias.Text);
  if Assigned(FConversion) then Result.Conversion := EnsureRange(FConversion.ItemIndex, 0, 10);
  if Assigned(FRounding) then Result.Rounding := EnsureRange(FRounding.ItemIndex, 0, 7);
end;

procedure TPerfExplorerForm.ShowReading(const Reading: TPerfReading);
begin
  if Reading.Valid then
  begin
    if FValue.Caption <> Reading.Value then FValue.Caption := Reading.Value;
    FValue.Font.Color := $00006020;
  end
  else
  begin
    FValue.Caption := '--';
    FValue.Font.Color := clGrayText;
  end;
  FStatus.Caption := Reading.Status;
end;

procedure TPerfExplorerForm.SampleChanged(Sender: TObject);
var Setting: TPerfSettings;
begin
  if FLoading then Exit;
  Setting := SelectedSetting;
  FSampler.SelectCounter(Setting);
  ShowReading(FSampler.Reading);
  if PerfSettingAssigned(Setting) then FPath.Caption := PerfCounterPath(Setting)
  else FPath.Caption := '';
  FPath.Hint := FPath.Caption;
  if FSampler.Description <> '' then FDescription.Text := FSampler.Description
  else FDescription.Text := 'Loading Windows counter description...';
  UpdateSaveNote;
end;

procedure TPerfExplorerForm.AliasChanged(Sender: TObject);
begin
  if not FLoading then UpdateSaveNote;
end;

procedure TPerfExplorerForm.UpdateSaveNote;
var Slot: Integer; Setting: TPerfSettings; ErrorText, NumericCommand: String;
begin
  Setting := SelectedSetting;
  Slot := FSlot.ItemIndex + 1;
  ErrorText := PerfAliasError(Setting.AliasName, FSettings, Slot);
  FSave.Enabled := PerfSettingAssigned(Setting) and (Slot > 0) and (ErrorText = '');
  FSaveInsert.Enabled := FSave.Enabled;
  FSaveNote.Font.Color := clWindowText;
  if ErrorText <> '' then
  begin
    FSaveNote.Caption := ErrorText;
    FSaveNote.Font.Color := clRed;
    Exit;
  end;
  if Slot < 1 then
  begin
    FSaveNote.Caption := 'Choose a slot before saving.';
    Exit;
  end;
  NumericCommand := '$Perf(' + IntToStr(Slot) + ')';
  FSaveNote.Caption := 'Screen command: ' + PerfCommand(Slot, Setting);
  if Setting.AliasName <> '' then FSaveNote.Caption := FSaveNote.Caption + '  |  ' + NumericCommand;
  if (FSettings[Slot].AliasName <> '') and not SameText(FSettings[Slot].AliasName, Setting.AliasName) then
    FSaveNote.Caption := 'Renaming/removing alias ' + FSettings[Slot].AliasName + ' affects existing references.'
  else if PerfSettingAssigned(FSettings[Slot]) and not SamePerfSetting(FSettings[Slot], Setting) then
    FSaveNote.Caption := FSaveNote.Caption + ' (updates existing uses)';
end;

procedure TPerfExplorerForm.SampleTick(Sender: TObject);
var Reading: TPerfReading; Description: String;
begin
  if FLoading then Exit;
  Reading := FSampler.Poll;
  ShowReading(Reading);
  Description := FSampler.Description;
  if (Description = '') and (Reading.Status <> 'Collecting samples...') then
    Description := 'Windows has not supplied a description for this counter.';
  if (Description <> '') and (FDescription.Text <> Description) then FDescription.Text := Description;
end;

procedure TPerfExplorerForm.LoadSetting(const Setting: TPerfSettings);
begin
  if not PerfSettingAssigned(Setting) then Exit;
  FLoading := True;
  try
    FObjectSearch.Text := '';
    FCounterSearch.Text := '';
    if FObjects.IndexOf(Setting.PerfObject) < 0 then FObjects.Add(Setting.PerfObject);
    FilterList(FObjects, FObjectList, '', Setting.PerfObject);
    LoadObjectItems(Setting.PerfObject);
    if FCounters.IndexOf(Setting.Counter) < 0 then FCounters.Add(Setting.Counter);
    FilterList(FCounters, FCounterList, '', Setting.Counter);
    if Setting.Instance <> '' then
    begin
      if FInstance.Items.IndexOf(Setting.Instance) < 0 then FInstance.Items.Add(Setting.Instance);
      FInstance.ItemIndex := FInstance.Items.IndexOf(Setting.Instance);
    end
    else FInstance.ItemIndex := 0;
    FFormat.ItemIndex := EnsureRange(Setting.Format, 0, 2);
    FScale.ItemIndex := EnsureRange(Setting.Scaling, 0, 4);
    FAlias.Text := Setting.AliasName;
    FConversion.ItemIndex := EnsureRange(Setting.Conversion, 0, 10);
    FRounding.ItemIndex := EnsureRange(Setting.Rounding, 0, 7);
  finally FLoading := False; end;
  SampleChanged(nil);
end;

procedure TPerfExplorerForm.CommonChanged(Sender: TObject);
var Index: Integer; Setting: TPerfSettings;
begin
  Index := FCommon.ItemIndex - 1;
  if (Index < Low(CommonNames)) or (Index > High(CommonNames)) then Exit;
  Setting := Default(TPerfSettings);
  Setting.PerfObject := LocalPerfName(CommonObjects[Index]);
  Setting.Counter := LocalPerfName(CommonCounters[Index]);
  Setting.Instance := CommonInstances[Index];
  Setting.Format := CommonFormats[Index];
  Setting.AliasName := Trim(FAlias.Text);
  LoadSetting(Setting);
  // Network adapters and processes require the actual selected instance.
  if (Setting.Instance = '') and (FInstances.Count > 0) then
  begin
    FInstance.ItemIndex := 1;
    SampleChanged(nil);
  end;
end;

procedure TPerfExplorerForm.RefreshSlots(SelectedSlot: Integer);
var I: Integer;
begin
  FLoading := True;
  try
    FSlot.Items.Clear;
    for I := 1 to MaxPerfCounters do FSlot.Items.Add(PerfSlotCaption(I, FSettings[I]));
    FSlot.ItemIndex := SelectedSlot - 1;
  finally FLoading := False; end;
end;

procedure TPerfExplorerForm.SlotChanged(Sender: TObject);
var Slot: Integer;
begin
  if FLoading then Exit;
  Slot := FSlot.ItemIndex + 1;
  if (Slot >= 1) and PerfSettingAssigned(FSettings[Slot]) then LoadSetting(FSettings[Slot])
  else
  begin
    FLoading := True;
    try FAlias.Text := ''; finally FLoading := False; end;
    SampleChanged(nil);
  end;
end;

function TPerfExplorerForm.SaveSelection: Boolean;
var Setting: TPerfSettings; Slot: Integer;
begin
  Setting := SelectedSetting;
  Slot := FSlot.ItemIndex + 1;
  Result := PerfSettingAssigned(Setting) and (Slot >= 1) and (Slot <= MaxPerfCounters);
  if not Result then Exit;
  Result := PerfAliasError(Setting.AliasName, FSettings, Slot) = '';
  if not Result then Exit;
  Config.SetPerfSetting(Slot, Setting);
  FSettings[Slot] := Setting;
  FSavedSlot := Slot;
  RefreshSlots(Slot);
  FSaveNote.Caption := 'Saved ' + PerfCommand(Slot, Setting);
end;

procedure TPerfExplorerForm.SaveClick(Sender: TObject);
begin
  if SaveSelection and (Sender = FSaveInsert) then ModalResult := mrOK;
end;

end.
