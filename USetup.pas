unit USetup;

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
 *  $Source: /root/lcdsmartie-cvsbackup/lcdsmartie/USetup.pas,v $
 *  $Revision: 1.64 $ $Date: 2011/06/04 16:48:30 $
 *****************************************************************************}
interface

uses
  Commctrl,
  Dialogs, Grids, StdCtrls, Controls, Spin, Buttons, ComCtrls, Classes,
  Forms, ExtCtrls, FileCtrl,
  ExtDlgs, CheckLst, Menus, SpinEx, RTTICtrls, Process, FileUtil,
  Windows, Types, LMessages, UConfig, UActionRules, ULCDPreview, UEditLine, LazFileUtils, Clipbrd, UxTheme, Graphics, UPerfCounters, UPluginCatalog, UPluginDescription, UPluginSettings, UToolsPanel;

const
  NoVariable = 'Variable:';
  ActionVariableColumn = 1;
  ActionLiveColumn = 2;
  ActionOperatorColumn = 3;
  ActionTargetColumn = 4;
  ActionModeColumn = 5;
  ActionStateColumn = 6;
  ActionCommandColumn = 7;
  ActionEnabledColumn = 8;

{ TSetupForm }
type
  TGlyphPixelEditor = class(TCustomControl)
  private
    FGlyph: TCustomArray;
    FPreviousGlyph: TCustomArray;
    FHasPrevious: Boolean;
    FDrawing, FPaintPixel: Boolean;
    FColumn, FRow: Integer;
    FOnGlyphChange: TNotifyEvent;
    procedure SetGlyph(const Value: TCustomArray);
    procedure PaintPixel(Column, Row: Integer);
    procedure GlyphChanged;
    procedure WMGetDlgCode(var Message: TLMNoParams); message LM_GETDLGCODE;
  protected
    procedure Paint; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure DoEnter; override;
    procedure DoExit; override;
  public
    procedure LoadGlyph(const Value: TCustomArray; KeepUndo: Boolean = False);
    procedure UndoRedo;
    property Glyph: TCustomArray read FGlyph write SetGlyph;
    property HasPrevious: Boolean read FHasPrevious;
    property OnGlyphChange: TNotifyEvent read FOnGlyphChange write FOnGlyphChange;
  end;

  TGlyphDestination = (gdSaved, gdGlobal, gdScreen);
  TLineOverflow = (loScroll, loSteady, loContinue);
  TLineAlignment = (laLeft, laCenter);

  TProcessEntry = record
    WindowTitle: string;
    Pid: integer;
  end;

type
  TProcessList = array of TProcessEntry;

type
  TCheckBoxArray = array of TCheckBox; // for custom character editor

type
  TSetupForm = class(TForm)
    ActionAddButton: TButton;
    ActionDeleteButton: TButton;
    ActionsStringGrid: TStringGrid;
    RunActionsWhileOpen: TCheckBox;
    ActionMonitorNote, ActionDetailsLabel: TLabel;
    ActionsTabSheet: TTabSheet;
    ActionsTimerSpinEdit: TSpinEdit;
    AppendConfigNameCheckBox: TCheckBox;
    AutoStart: TRadioButton;
    AutoStartHide: TRadioButton;
    Bevel1: TBevel;
    BitBtn1: TBitBtn;
    BitBtn2: TBitBtn;
    BitBtn3: TBitBtn;
    BitBtn4: TBitBtn;
    BacklightBitBtn: TBitBtn;
    BoincServerIndexComboBox: TComboBox;
    AddRSSButton: TButton;
    ActionLogButton: TButton;
    ActionMoveUpButton, ActionMoveDownButton: TButton;
    BrightnessTrackBar: TTrackBar;
    Button1: TButton;
    CChar1SpeedButton: TSpeedButton;
    CChar2SpeedButton: TSpeedButton;
    CChar3SpeedButton: TSpeedButton;
    CChar4SpeedButton: TSpeedButton;
    CChar5SpeedButton: TSpeedButton;
    CChar6SpeedButton: TSpeedButton;
    CChar7SpeedButton: TSpeedButton;
    CChar8SpeedButton: TSpeedButton;
    ExceptionTextEdit: TEdit;
    EnableSnappingCheckBox: TCheckBox;
    DistributedNetBrowseButton: TSpeedButton;
    DistributedNetLogfileEdit: TEdit;
    GroupBox15, PlaybackGroup, ScreenToolsGroup, LineExchangeGroup: TGroupBox;
    GroupBox16: TGroupBox;
    LCDOutputGroup, WindowBehaviorGroup, RemoteListenerGroup, RemoteSecurityGroup,
    RemoteNoticeGroup, InfoStatusGroup, InfoCreditsGroup, LocalDirectGroup: TGroupBox;
    DirectEnableCheck, DirectScreenCheck, DirectPersistCheck, DirectThemeCheck: TCheckBox;
    DirectStatusLabel, DirectHelpLabel: TLabel;
    DirectGuideButton, DirectDiagnosticsButton: TButton;
    ExternalTransportPages: TPageControl;
    ExternalRegistryPage, ExternalJsonPage: TTabSheet;
    JsonEnableCheck, JsonScreenCheck, JsonPersistCheck, JsonThemeCheck: TCheckBox;
    JsonStatusLabel, JsonHelpLabel: TLabel;
    JsonGuideButton, JsonDiagnosticsButton: TButton;
    InfoCreditsLogo: TImage;
    InfoCreditsVersion, InfoCreditsAuthor: TLabel;
    ShutdownHelpLabel, LCDCustomSizeHint, LCDRowsLabel, LCDColumnsLabel, LCDLimitsLabel: TLabel;
    Label18: TLabel;
    Label34: TLabel;
    ActionNewMenuItem: TMenuItem;
    ActionDuplicateMenuItem: TMenuItem;
    ActionDeleteMenuItem: TMenuItem;
    Label43: TLabel;
    Label5: TLabel;
    Label60: TLabel;
    Label61: TLabel;
    Label62: TLabel;
    Label81: TLabel;
    Label82: TLabel;
    Label83: TLabel;








    HideScreenNoTextMenuItem: TMenuItem;
    HideScreensWithTextMenuItem: TMenuItem;
    HideNotEnabledMenuItem: TMenuItem;
    HideEnabledMenuItem: TMenuItem;
    MenuItem1: TMenuItem;








    MoveLinePopupMenu: TPopupMenu;
    ExceptOpt0RadioButton: TRadioButton;
    ExceptOpt1RadioButton: TRadioButton;
    ExceptOpt2RadioButton: TRadioButton;
    PluginsColorChooserPopupMenu: TPopupMenu;
    ScreenEnabledCheckBox: TCheckBox;
    ScreenLabel: TLabel;
    ScreenSpinEdit: TSpinEdit;
    ScreenSpinEditPopupMenu: TPopupMenu;
    GroupBox3: TGroupBox;
    Label80: TLabel;
    PluginTypeLabel: TLabel;
    OneBySixteenLCDFixupCheckBox: TCheckBox;
    GroupBox1: TGroupBox;
    ComPortsButton: TButton;
    ContrastTrackBar: TTrackBar;
    Label78: TLabel;
    Label79: TLabel;
    ScreenFilterButton, ClearScreenFilterButton: TButton;
    ScreenNameEdit, ThemeNameEdit: TEdit;
    ScreenNameLabel: TLabel;
    CopyTargetName, MoveTargetName, SwapTargetName: TLabel;
    ScreenFilterMenuItem, ClearScreenFilterMenuItem: TMenuItem;
    ShowNetStatsCheckBox: TCheckBox;
    ShowGameStatsCheckBox: TCheckBox;
    ShowBOINCCheckBox: TCheckBox;
    ShowFoldingAtHomeCheckBox: TCheckBox;
    ShowEmailCheckBox: TCheckBox;
    ShowMiscCheckBox: TCheckBox;
    ShowLCDFeaturesCheckBox: TCheckBox;
    ShowPluginsCheckBox: TCheckBox;
    ShowCharEditorCheckBox: TCheckBox;
    ShowPerfCheckBox: TCheckBox;
    ShowSysinfoCheckBox: TCheckBox;
    ShowWinampCheckBox: TCheckBox;
    ShowRssCheckBox: TCheckBox;
    ColorSchemeComboBox: TComboBox;
    LeftTabsPositionComboBox: TComboBox;
    CopyToScreenButton: TButton;
    CopyToScreenSpinEdit: TSpinEdit;
    CustomCharsSizeEdit: TSpinEdit;
    CustomLinesSizeEdit: TSpinEdit;
    CustomTitleTIEdit1: TTIEdit;
    DisplayPluginList: TComboBox;
    DisplayPluginsLabel: TLabel;
    DLLCheckIntervalSpinEdit: TSpinEdit;
    EmulateLCDCheckbox: TCheckBox;
    DoubleMainWindowCheckBox: TCheckBox;
    ExportLinesButton: TButton;
    GroupBox13: TGroupBox;
    GroupBox14: TGroupBox;
    GroupBox4: TGroupBox;
    GroupBox5: TGroupBox;
    IconSelectComboBox: TComboBox;
    IDLabel: TLabel;
    ImportLinesButton: TButton;
    Label1: TLabel;
    Label10: TLabel;
    Label14: TLabel;
    Label3: TLabel;
    Label45: TLabel;
    Label58: TLabel;
    Label59: TLabel;
    Label6: TLabel;
    ProxyHelpLabel: TLabel;
    Label71: TLabel;
    Label77: TLabel;
    ExportMenuItem: TMenuItem;
    ExportClipboard: TMenuItem;
    ExportFile: TMenuItem;
    ImportMenuItem: TMenuItem;
    ImportClipboard: TMenuItem;
    ImportFile: TMenuItem;
    ActionsExportImportPoup: TPopupMenu;
    Label9: TLabel;
    LCDSizeComboBox: TComboBox;
















    MoveToScreenButton: TButton;
    MoveToScreenSpinEdit: TSpinEdit;
    ParametersEdit: TEdit;
    ProgramRefreshIntervalSpinEdit: TSpinEdit;
    ProgramScrollIntervalSpinEdit: TSpinEdit;
    ProgramSettingsGroupBox: TGroupBox;
    RandomizeScreensCheckBox: TCheckBox;
    SkinSelectComboBox: TComboBox;
    GroupBox2: TGroupBox;
    Label76: TLabel;
    OpenPluginFolderButton: TButton;
    CustomCharUseButton: TButton;
    CustomCharCreateButton: TButton;
    CustomCharInvertButton: TButton;
    CustomCharClearButton: TButton;
    DuplicateActionButton: TButton;
    HidePluginMenuItem: TMenuItem;
    Label20: TLabel;
    Label21: TLabel;
    Label75: TLabel;
    ExportPopupMenu: TPopupMenu;
    ImportPopupMenu: TPopupMenu;
    ExportClipboardMenuItem: TMenuItem;
    ExportFileMenuItem: TMenuItem;
    ImportClipboardMenuItem: TMenuItem;
    ImportFileMenuItem: TMenuItem;
    ImportFileOpenDialog: TOpenDialog;
    ExportFileSaveDialog: TSaveDialog;
    CustomCharGridMirrorSpeedButton: TSpeedButton;
    StartAsAdminCheckBox: TCheckBox;
    StartAsAdminHelp: TLabel;
    MultipleInstancesGroup: TGroupBox;
    InstanceIntro, InstanceArgumentsHeading, InstanceArguments: TLabel;
    InstanceExamplesHeading, InstanceExamples: TLabel;
    StayOnTopCheckBox: TCheckBox;
    StickyCheckbox: TCheckBox;
    SwapWithScreenButton: TButton;
    SwapWithScreenSpinEdit: TSpinEdit;
    TabSheet2: TTabSheet;
    ThemeNumberSpinEdit: TSpinEdit;
    TimeToShowSpinEdit: TSpinEdit;
    TransitionStyleComboBox: TComboBox;
    TransitionTimeSpinEdit: TSpinEdit;
    TrayIconPreview16: TImage;
    TrayIconPreview32: TImage;
    UnHidePluginMenuItem: TMenuItem;
    ShowHiddenPluginsMenuItem: TMenuItem;
    ShowSupportingLibrariesMenuItem: TMenuItem;
    PluginsListBoxPopupMenu: TPopupMenu;
    PluginDiagnosticsButton: TButton;
    RestartPluginMenuItem, DirectPluginMenuItem, PluginDiagnosticsMenuItem: TMenuItem;
    UpdateRSSButton: TButton;
    DeleteRSSButton: TButton;
    RSSNameEdit: TEdit;
    Label41: TLabel;
    Label72: TLabel;
    Label74: TLabel;
    PluginVersionLabel: TLabel;
    Label73: TLabel;
    PluginDeveloperLabel: TLabel;
    PluginDemoListBox: TListBox;
    ScrollBox2: TScrollBox;








    Splitter1: TSplitter;








    UsageLabel: TLabel;
    AdvancedNetworkButton: TButton;
    ProxySummaryLabel: TLabel;
    WindowsVersionLabel: TLabel;
    GroupBox6: TGroupBox;
    Label69: TLabel;
    Label70: TLabel;
    RunTimeLabel: TLabel;
    PerfCountersListBox: TListBox;
    PerfTabSheet: TTabSheet;
    InfoTimer: TTimer;
    InfoTabSheet, ToolsTabSheet: TTabSheet;
    StorageStringGrid: TStringGrid;
    UseTaskSchedulerCheckBox: TCheckBox;
    CopyingFileLabel: TLabel;
    BoincServerEdit: TEdit;
    BoincUserNameEdit: TEdit;
    BoincPasswordEdit: TEdit;
    Label52: TLabel;
    Label53: TLabel;
    Label54: TLabel;
    Label63: TLabel;
    MiCopyConfigBitBtn: TBitBtn;
    Label47: TLabel;
    MiCurrentConfigLabel: TLabel;
    MiRiRefreshBitBtn: TBitBtn;
    MiStartupItemsLaunchBitBtn: TBitBtn;
    MiStartupItemsCheckListBox: TCheckListBox;
    MiStartupItemAddBitBtn: TBitBtn;
    MiStartupItemRemoveBitBtn: TBitBtn;
    MiConfigsLoadBitBtn: TBitBtn;
    MiConfigsRefreshBitBtn: TBitBtn;
    GroupBox10: TGroupBox;
    Label46: TLabel;
    MiConfigsListBox: TFileListBox;
    MiCreateNewProgDirButton1: TButton;
    MiStartupItemsRefreshBitBtn: TBitBtn;
    MiRiStopInstanceBitBtn: TBitBtn;
    MiDeleteBitBtn: TBitBtn;
    MiNewConfigBitBtn: TBitBtn;
    Btn_PluginRefresh: TButton;
    ButtonsListBox: TListBox;
    CCharTabSheet: TTabSheet;
    CreateCCharLocSpinEdit: TSpinEdit;
    MiConfigNameEdit: TEdit;
    EmailAccountComboBox: TComboBox;
    EmailCheckTimeSpinEdit: TSpinEdit;
    EmailLastFromRadioButton: TRadioButton;
    EmailLastSubjectRadioButton: TRadioButton;
    EmailLoginEdit: TEdit;
    EmailMessageCountRadioButton: TRadioButton;
    EmailPasswordEdit: TEdit;
    EmailServerEdit: TEdit;
    EmailSSLEdit: TEdit;
    EmailTabSheet: TTabSheet;
    EnableRemoteSendCheckBox: TCheckBox;
    FoldEnableCheckBox: TCheckBox;
    FoldingAtHomeEmailEdit: TEdit;
    FoldingAtHomeListBox: TListBox;
    FoldingAtHomeTabSheet: TTabSheet;
    GameServerEdit: TEdit;
    GamestatsListBox: TListBox;
    GamestatsRefreshTimeSpinEdit: TSpinEdit;
    GameStatsTabSheet: TTabSheet;
    GameTypeComboBox: TComboBox;
    GroupBox7: TGroupBox;
    GroupBox8: TGroupBox;
    HideOnStartup: TCheckBox;
    InternetListBox: TListBox;
    InternetTabSheet: TTabSheet;
    Label11: TLabel;
    Label12: TLabel;
    Label13: TLabel;
    Label15: TLabel;
    Label16: TLabel;
    Label17: TLabel;
    Label19: TLabel;
    Label2: TLabel;
    Label22: TLabel;
    Label23: TLabel;
    Label24: TLabel;
    Label25: TLabel;
    Label26: TLabel;
    Label27: TLabel;
    Label28: TLabel;
    Label29: TLabel;
    Label30: TLabel;
    Label31: TLabel;
    Label32: TLabel;
    Label33: TLabel;
    Label35: TLabel;
    Label36: TLabel;
    Label37: TLabel;
    Label38: TLabel;
    Label39: TLabel;
    Label40: TLabel;
    Label42: TLabel;
    Label48: TLabel;
    Label49: TLabel;
    Label50: TLabel;
    Label55: TLabel;
    Label56: TLabel;
    Label57: TLabel;
    LastKeyPressedEdit: TEdit;
    LCDFeaturesTabSheet: TTabSheet;
    LeftPageControl: TPageControl;
    MainPageControl: TPageControl;
    MultiInstancePageControl: TPageControl;
    MiCopyToNewRadioButton: TRadioButton;
    RadioButton2: TRadioButton;
    RSSAddressTMemoEdit: TMemo;
    MiscListBox: TListBox;
    MiscTabSheet: TTabSheet;
    MyTabSheet: TTabSheet;
    NetworkStatsAdapterListButton: TButton;
    NetworkAdapterNumberSpin: TSpinEdit;
    NetworkAddressNumberSpin: TSpinEdit;
    NetworkAddressNumberLabel: TLabel;
    NetworkAdapterNumberLabel: TLabel;
    NetworkStatsListBox: TListBox;
    NetworkStatsTabSheet: TTabSheet;
    NoAutoStart: TRadioButton;
    OpenDialog3: TOpenDialog;
    Panel2: TPanel;
    GlyphDestinationCombo, GlyphSlotCombo: TComboBox;
    GlyphSaveButton, GlyphUndoButton, GlyphAssignButton, GlyphMirrorButton: TButton;
    GlyphClearSlotButton: TButton;
    GlyphEditorScroll: TScrollBox;
    GlyphTargetLabel, DestinationLabel: TLabel;
    ScreenGlyphEditButton, ScreenGlyphInsertButton: TButton;
    PluginListBox: TFileListBox;
    PluginsTabSheet: TTabSheet;
    QStatLabel: TLabel;
    RemoteSendBindIPEdit: TEdit;
    RemoteSendGenerateCertKeyButton: TButton;
    RemoteSendPasswordEdit: TEdit;
    RemoteSendPortEdit: TEdit;
    RemoteSendUseSSLCheckBox: TCheckBox;
    RssTypeComboBox: TComboBox;
    ScreensTabSheet: TTabSheet;
    BOINCListBox: TListBox;
    BOINCTabSheet: TTabSheet;
    BOINCEnableCheckBox: TCheckBox;
    ShutdownMessageGroup: TGroupBox;
    ShutdownCommandsGroup: TGroupBox;
    ShutdownBacklightCheck, ShutdownClearCheck: TCheckBox;
    ShutdownCommandsHelp: TLabel;
    RssMaxFreqSpinedit: TSpinEdit;
    RssItemNumSpinEdit: TSpinEdit;
    StartupTabSheet: TTabSheet;
    MiRunningInstancesListGrid: TStringGrid;
    SysInfoListBox: TListBox;
    SysInfoTabSheet: TTabSheet;
    TabSheet1: TTabSheet;
    MultiInstanceTabSheet: TTabSheet;
    MiConfigsTabSheet: TTabSheet;
    MiRunningProcessesTabSheet: TTabSheet;
    MiStartupItemsTabSheet: TTabSheet;
    VariableEdit: TEdit;
    OpenDialog2: TOpenDialog;
    InsertButton: TButton;
    OpenDialog1: TOpenDialog;
    OpenIco: TOpenPictureDialog;
    WinampListBox: TListBox;
    WinampLocationBrowseButton: TSpeedButton;
    WinampLocationEdit: TEdit;
    WinampLocationLabel: TLabel;
    WinampTabSheet: TTabSheet;
    procedure ActionLogButtonClick(Sender: TObject);
    procedure AddRSSButtonClick(Sender: TObject);
    procedure BacklightBitBtnClick(Sender: TObject);
    procedure Button1Click(Sender: TObject);
    procedure InfoCreditsLogoClick(Sender: TObject);
    procedure CustomCharClearButtonClick(Sender: TObject);
    procedure CustomCharCreateButtonClick(Sender: TObject);
    procedure CustomCharInvertButtonClick(Sender: TObject);
    procedure CustomCharUseButtonClick(Sender: TObject);
    procedure ExportClipboardClick(Sender: TObject);
    procedure ExportFileClick(Sender: TObject);
    procedure ExportFileMenuItemClick(Sender: TObject);
    procedure ExportLinesButtonClick(Sender: TObject);
    procedure ThemeNumberChanged(Sender: TObject);
    procedure ScreenDestinationChanged(Sender: TObject);
    procedure ScreenFilterButtonClick(Sender: TObject);
    procedure ClearScreenFilterClick(Sender: TObject);
    procedure AdvancedNetworkButtonClick(Sender: TObject);
    procedure HideEnabledMenuItemClick(Sender: TObject);
    procedure HideNotEnabledMenuItemClick(Sender: TObject);
    procedure HidePluginMenuItemClick(Sender: TObject);
    procedure HideScreenNoTextMenuItemClick(Sender: TObject);
    procedure HideScreensWithTextMenuItemClick(Sender: TObject);
    procedure IconSelectComboBoxChange(Sender: TObject);
    procedure IconSelectComboBoxGetItems(Sender: TObject);
    procedure ImportClipboardClick(Sender: TObject);
    procedure ImportFileClick(Sender: TObject);
    procedure ImportFileMenuItemClick(Sender: TObject);
    procedure ImportLinesButtonClick(Sender: TObject);
    procedure ImportLinesClipboardMenuItemClick(Sender: TObject);
    procedure ExportLinesClipboardMenuitemClick(Sender: TObject);
    procedure DeleteRSSButtonClick(Sender: TObject);
    procedure DuplicateActionButtonClick(Sender: TObject);
    procedure FormChangeBounds(Sender: TObject);
    procedure InfoTimerTimer(Sender: TObject);
    procedure LeftTabsPositionComboBoxChange(Sender: TObject);
    procedure LineUpDownContextPopup(Sender: TObject; MousePos: TPoint;
      var Handled: Boolean);
    procedure LineUpDownClick(Sender: TObject; Button: TUDBtnType);
    procedure LineClearButtonClick(Sender: TObject);
    procedure MainPageControlResize(Sender: TObject);
    procedure MenuItem1Click(Sender: TObject);
    procedure MoveLineMenuItemClick(Sender: TObject);
    procedure OpenPluginFolderButtonClick(Sender: TObject);
    procedure PluginDemoListBoxClick(Sender: TObject);
    procedure ListBoxKeyUp(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure PluginDemoListBoxDrawItem(Control: TWinControl; Index: Integer;
      ARect: TRect; State: TOwnerDrawState);
    procedure PluginListBoxMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure ShowHiddenPluginsMenuItemClick(Sender: TObject);
    procedure ShowSupportingLibrariesClick(Sender: TObject);
    procedure ShowTabsCheckBoxClick(Sender: TObject);
    procedure SkinSelectComboBoxChange(Sender: TObject);
    procedure SkinSelectComboBoxGetItems(Sender: TObject);
    procedure CCharSpeedButtonClick(Sender: TObject);
    procedure Splitter1ChangeBounds(Sender: TObject);
    procedure UnHidePluginMenuItemClick(Sender: TObject);
    procedure UpdateRSSButtonClick(Sender: TObject);
    procedure VariableEditChange(Sender: TObject);
    procedure ActionsStringGridDragDrop(Sender, Source: TObject; X, Y: Integer);
    procedure ActionsStringGridDragOver(Sender, Source: TObject; X, Y: Integer;
      State: TDragState; var Accept: Boolean);
    procedure ActionsStringGridMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure ActionsStringGridSelectEditor(Sender: TObject;
      aCol, aRow: integer; var Editor: TWinControl);
    procedure ActionsStringGridSelection(Sender: TObject; aCol, aRow: integer);
    procedure ActionsStringGridPrepareCanvas(Sender: TObject; aCol, aRow: Integer; aState: TGridDrawState);
    procedure BitBtn4Click(Sender: TObject);
    procedure BoincPasswordEditChange(Sender: TObject);
    procedure BoincServerEditChange(Sender: TObject);
    procedure BoincServerIndexComboBoxChange(Sender: TObject);
    procedure BoincUserNameEditChange(Sender: TObject);
    procedure ComPortsButtonClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormShow(Sender: TObject);
    procedure LCDSizeComboBoxChange(Sender: TObject);
    procedure MiConfigsListBoxClick(Sender: TObject);
    procedure MiConfigsLoadBitBtnClick(Sender: TObject);
    procedure MiConfigsRefreshBitBtnClick(Sender: TObject);
    procedure MiConfigsTabSheetShow(Sender: TObject);
    procedure MiCopyConfigBitBtnClick(Sender: TObject);
    procedure MiCreateNewProgDirButton1Click(Sender: TObject);
    procedure InvertButtonClick(Sender: TObject);
    procedure SelectAllButtonClick(Sender: TObject);
    procedure MiDeleteBitBtnClick(Sender: TObject);
    procedure MiNewConfigBitBtnClick(Sender: TObject);
    procedure MiRiRefreshBitBtnClick(Sender: TObject);
    procedure MiRiStopInstanceBitBtnClick(Sender: TObject);
    procedure MiRunningProcessesTabSheetShow(Sender: TObject);
    procedure MiStartupItemAddBitBtnClick(Sender: TObject);
    procedure MiStartupItemRemoveBitBtnClick(Sender: TObject);
    procedure MiStartupItemsLaunchBitBtnClick(Sender: TObject);
    procedure MiStartupItemsRefreshBitBtnClick(Sender: TObject);
    procedure MiStartupItemsTabSheetShow(Sender: TObject);
    procedure RssPageChange(Sender: TObject);
    procedure ScreenSpinEditChange(Sender: TObject);
    procedure UseTaskSchedulerCheckBoxChange(Sender: TObject);
    procedure WinampListBoxClick(Sender: TObject);
    procedure InsertButtonClick(Sender: TObject);
    procedure SysInfoListBoxClick(Sender: TObject);
    procedure InternetListBoxClick(Sender: TObject);
    procedure QStatLabelClick(Sender: TObject);
    procedure MiscListBoxClick(Sender: TObject);
    procedure LeftPageControlChange(Sender: TObject);
    procedure GameServerEditExit(Sender: TObject);
    procedure BOINCListBoxClick(Sender: TObject);
    procedure DistributedNetBrowseButtonClick(Sender: TObject);
    procedure EmailAccountComboBoxChange(Sender: TObject);
    procedure LineOverflowClick(Sender: TObject);
    procedure LineAlignmentClick(Sender: TObject);
    procedure WinampLocationBrowseButtonClick(Sender: TObject);
    procedure GamestatsListBoxClick(Sender: TObject);
    procedure LineEditEnter(Sender: TObject);
    procedure NetworkStatsListBoxClick(Sender: TObject);
    procedure FoldingAtHomeListBoxClick(Sender: TObject);
    procedure ApplyButtonClick(Sender: TObject);
    procedure SaveAsButtonClick(Sender: TObject);
    procedure OKButtonClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure MainPageControlChange(Sender: TObject);
    procedure ActionAddButtonClick(Sender: TObject);
    procedure ActionDeleteButtonClick(Sender: TObject);
    procedure ActionMoveUpButtonClick(Sender: TObject);
    procedure ActionMoveDownButtonClick(Sender: TObject);
    procedure ActionsStringGridRowMoved(Sender: TObject; IsColumn: Boolean; FromIndex, ToIndex: Integer);
    procedure ButtonsListBoxClick(Sender: TObject);
    procedure StickyCheckboxClick(Sender: TObject);
    procedure ColorSchemeComboBoxChange(Sender: TObject);
    procedure DisplayPluginListChange(Sender: TObject);
    procedure ContrastTrackBarChange(Sender: TObject);
    procedure BrightnessTrackBarChange(Sender: TObject);
    procedure Btn_PluginRefreshClick(Sender: TObject);
    procedure PluginListBoxClick(Sender: TObject);
    procedure PluginDiagnosticsClick(Sender: TObject);
    procedure RestartPluginClick(Sender: TObject);
    procedure DirectPluginClick(Sender: TObject);
    procedure ShutdownEditEnter(Sender: TObject);
    procedure DrawPreviewIcons(const sIconFileName: string);
    procedure LineEditClick(Sender: TObject);
    procedure CCharEditGridChange(Sender: TObject);
    procedure GlyphSaveClick(Sender: TObject);
    procedure GlyphUndoClick(Sender: TObject);
    procedure GlyphMirrorClick(Sender: TObject);
    procedure GlyphAssignClick(Sender: TObject);
    procedure ScreenGlyphEditClick(Sender: TObject);
    procedure ScreenGlyphInsertClick(Sender: TObject);
    procedure GlobalGlyphClick(Sender: TObject);
    procedure GlyphClearSlotClick(Sender: TObject);
    procedure GlyphDestinationChange(Sender: TObject);
    procedure GlyphSlotChange(Sender: TObject);
    procedure GlyphDragOver(Sender, Source: TObject; X, Y: Integer; State: TDragState; var Accept: Boolean);
    procedure GlyphDragDrop(Sender, Source: TObject; X, Y: Integer);
    procedure NetworkStatsAdapterListButtonClick(Sender: TObject);
    procedure CopyToScreenButtonClick(Sender: TObject);
    procedure MoveToScreenButtonClick(Sender: TObject);
    procedure SwapWithScreenButtonClick(Sender: TObject);
    procedure DirectPermissionChange(Sender: TObject);
    procedure JsonPermissionChange(Sender: TObject);
    procedure ExternalTransportPagesChange(Sender: TObject);
    procedure JsonGuideButtonClick(Sender: TObject);
    procedure JsonDiagnosticsButtonClick(Sender: TObject);
    procedure DirectGuideButtonClick(Sender: TObject);
    procedure DirectDiagnosticsButtonClick(Sender: TObject);
    procedure RemoteSendGenerateCertKeyButtonClick(Sender: TObject);
    procedure RemoteSendUseSSLCheckBoxClick(Sender: TObject);
    procedure FoldEnableCheckBoxClick(Sender: TObject);
    procedure BOINCEnableCheckBoxClick(Sender: TObject);
    procedure FormEditApply(Sender: TObject);
    procedure FormEditOk(Sender: TObject);
    procedure FormEditCancel(Sender: TObject);
    procedure FormEditMemoEnter(Sender: TObject);
    procedure FormEditMemoOnClick(Sender: TObject);
    procedure PluginListBoxDrawItem(Control: TWinControl; Index: Integer;
      Rect: TRect; State: TOwnerDrawState);
    procedure OncolButton1ColorChanged(Sender: TObject);
  private
    FToolsPanel: TToolsPanel;
    PixelEditor: TGlyphPixelEditor;
    SavedCustomCharButtons: array[0..MaxSavedCustoms - 1] of TSpeedButton;
    GlobalGlyphButtons: array[1..8] of TSpeedButton;
    SelectedScreenGlyph: Integer;
    FormEditArray: Array [1..MaxLines] of TFormEdit;
    LineEditArray: Array[1..MaxLines] of TEdit;
    RowNumbers, ShutdownNumbers: array[1..MaxLines] of TLabel;
    WorkspacePanel, EditorPane, RowPanel, LineHeader: TPanel;
    LineViewport, PreviewScroll: TScrollBox;
    MotionHeader, ContinueHeader, AlignHeader: TLabel;
    PreviewSplitter: TPanel;
    SplitterDragging: Boolean;
    SplitterDragStartY, SplitterStartHeight: Integer;
    PreviewZoom: TComboBox;
    PreviewPreferredHeight, PreviewColumns, PreviewRows: Integer;
    LineEditButtonArray: Array[1..MaxLines] of TSpeedButton;
    LineClearButtonArray: Array[1..MaxLines] of TSpeedButton;
    LineUpDownArray: Array[1..MaxLines] of TUpDown;
    MoveLinePopupItems: Array[1..MaxLines] of TMenuItem;
    OverflowButtons: array[1..MaxLines, TLineOverflow] of TSpeedButton;
    AlignmentButtons: array[1..MaxLines, TLineAlignment] of TSpeedButton;
    ContinuedLineLabel: array[1..MaxLines] of TLabel;
    OverflowMode: array[1..MaxLines] of TLineOverflow;
    AlignmentMode: array[1..MaxLines] of TLineAlignment;
    ShutdownEditArray: Array[1..MaxLines] of TMemo;
    CCharSpeedButtonArray: Array[1..8] of TSpeedButton;
    DLLPath: string;
    DraftDriverParameters: TStringList;
    EditingDriverName: String;
    LoadingDrivers: Boolean;
    ActionMonitor: TActionEvaluations;
    setupbutton: integer;
    LastScreenLine: Integer;
    ScreenNextButton, ScreenPreviousButton, QuickInsertButton: TButton;
    QuickPickerGroup: TGroupBox;
    QuickSearch: TEdit;
    QuickResults: TListBox;
    QuickTargetLabel: TLabel;
    QuickCommands: TStringList;
    FEditingThemeNumber: Integer;
    FLoadingScreenNames: Boolean;
    FProxyServer: String;
    FProxyPort: Integer;
    shdownmessagebutton: integer;
    CurrentlyShownEmailAccount: integer;
    CurrentScreen: integer;
    DetectedOS: string;
    ShowHiddenPlugins: boolean;
    FHiddenPlugins, FPluginKinds: TStringList;
    FHiddenLibraryCount: Integer;
    PluginSearchEdit: TEdit;
    PluginV1Filter, PluginV2Filter: TCheckBox;
    PluginStatusLabel, PluginMetadataLabel, PluginSearchLabel, PluginExamplesLabel: TLabel;
    PluginStatusTimer: TTimer;
    FPluginLoading: Boolean;
    FLoadingSetup, FAppearanceLoading, FDriverHintPending: Boolean;
    FDraftConfig: TConfig;
    FDraftEnabledTouched: array[1..MaxScreens] of Boolean;
    FDisplayLevelsPreviewed: Boolean;
    FLoadingBoinc: Boolean;
    FPluginRawMode, FPluginHasSettings, FPluginUpdatingCommand: Boolean;
    FPluginSettingsWarning, FPluginRawCommand: String;
    FPluginSettingDefinitions: TPluginSettingDefinitions;
    FPluginSettingValues: TPluginSettingValues;
    FPluginFunctionCount: Integer;
    FPluginDefaultFunction: String;
    FPluginMetadataName: String;
    FPluginDescriptions: TPluginFunctionDescriptions;
    PluginV2Panel: TPanel;
    PluginFunctionLabel, PluginFunctionDescription, PluginArgumentNotice: TLabel;
    PluginNoArgumentsLabel, PluginCustomModeLabel: TLabel;
    PluginSettingsLabel, PluginCommandLabel: TLabel;
    PluginCommandPreview: TEdit;
    PluginEditFunctionButton: TButton;
    PluginFunctionCombo: TComboBox;
    PluginAliasCheck: TCheckBox;
    PluginSettingsButton: TButton;
    MirrorGroup: TGroupBox;
    MirrorRoleCombo: TComboBox;
    MirrorNameEdit: TEdit;
    MirrorPortEdit: TSpinEdit;
    MirrorLocalCheck, MirrorFallbackCheck: TCheckBox;
    MirrorNameLabel, MirrorPortLabel, MirrorStatusLabel, MirrorDetailLabel, MirrorSourcesLabel, MirrorCodeNotice: TLabel;
    MirrorSources: TListBox;
    MirrorCopyButton, MirrorPasteButton, MirrorRenewButton, MirrorDiagnosticsButton, MirrorLegacyButton, MirrorBackButton: TButton;
    MirrorSendLed, MirrorReceiveLed: TShape;
    MirrorSendLabel, MirrorReceiveLabel: TLabel;
    MirrorTimer: TTimer;
    MirrorDraftCode: String;
    MirrorLegacyVisible, MirrorRenewPending, MirrorPairPending: Boolean;
    PluginParameterLabels: array[0..1] of TLabel;
    PluginParameterStatus: array[0..1] of TLabel;
    PluginParameterEdits: array[0..1] of TEdit;
    PluginParameterChoices: array[0..1] of TComboBox;
    LineCount: Integer;
    PreviewGroup: TGroupBox;
    LCDPreview: TLCDPreview;
    MiscBarPreviewGroup: TGroupBox;
    MiscBarPreview: TLCDPreview;
    MiscBarSampleSlider: TTrackBar;
    MiscBarSampleLabel: TLabel;
    PerfBrowseButton, PerfEditButton: TButton;
    PerfSavedCount, PerfLiveValue, PerfLiveStatus, PerfLivePath: TLabel;
    PerfSampleTimer: TTimer;
    PerfSampler: TPerfSampler;
    PerfSelectedSlot: Integer;
    PerfLoading: Boolean;
    PreviewInfoLabel: TLabel;
    PreviewAnimate: TCheckBox;
    PreviewRefreshButton: TButton;
    PreviewTimer: TTimer;
    PreviewSignature: String;
    procedure UpdateActionDetails;
    procedure UpdateActionMoveButtons;
    function GridActionSignature(Row: Integer): String;
    function InsertActionRow: Integer;
    procedure LoadCCharSpeedButtonGlyphs;
    procedure SaveScreen(scr: integer);
    procedure LoadScreen(scr: integer);
    procedure RefreshScreenLineControls;
    procedure LayoutScreenSections;
    procedure BuildScreenEditor;
    function BuiltInCommand(Source: TObject; Index: Integer): String;
    procedure BuildQuickPicker;
    procedure CacheQuickPluginExamples(const Name: String);
    procedure CacheQuickFileExamples(Entry: TPluginCatalogEntry; const Name: String);
    procedure QuickSearchChanged(Sender: TObject);
    procedure QuickSearchKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure QuickResultChanged(Sender: TObject);
    procedure QuickInsertClick(Sender: TObject);
    procedure MoveScreenClick(Sender: TObject);
    procedure MoveScreenWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer;
      MousePos: TPoint; var Handled: Boolean);
    procedure UpdateQuickTarget;
    procedure HideQuickResults;
    procedure LayoutEditorRows(Sender: TObject);
    procedure PreviewSplitterMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure PreviewSplitterMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure PreviewSplitterMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure LayoutPreviewSurface(Sender: TObject);
    procedure PreviewZoomChanged(Sender: TObject);
    procedure UpdateScreenFilterIndicator;
    procedure ApplyScreenFilter;
    function ScreenMatchesCurrentFilter(Number: Integer): Boolean;
    function DraftThemeName(Number: Integer): String;
    procedure SaveThemeName;
    procedure UpdateProxySummary;
    procedure LayoutOtherTabs;
    procedure RefreshDirectControls;
    procedure LayoutLCDConnection;
    procedure PreviewTimerTick(Sender: TObject);
    procedure BuildMiscBarPreview;
    procedure BuildPerfTab;
    procedure BuildPluginManager;
    procedure EnsurePluginCatalog;
    procedure InitializeSetupDraft;
    procedure CommitSetupDraft;
    procedure SaveEmailAccount;
    procedure BuildMirrorControls;
    procedure LayoutMirrorControls;
    procedure MirrorRoleChanged(Sender: TObject);
    procedure MirrorTick(Sender: TObject);
    procedure MirrorCopy(Sender: TObject);
    procedure MirrorPaste(Sender: TObject);
    procedure MirrorRenew(Sender: TObject);
    procedure MirrorDiagnostics(Sender: TObject);
    procedure MirrorToggleLegacy(Sender: TObject);
    procedure LayoutPluginManager(Sender: TObject);
    procedure FilterPluginList;
    function PluginCatalogInfo(const Name: String): TPluginFileInfo;
    function PluginFileKind(const Name: String): TPluginFileKind;
    function PluginProtocolLabel(const Name: String): String;
    function SelectedPluginName: String;
    procedure PluginSearchChanged(Sender: TObject);
    procedure PluginStatusTick(Sender: TObject);
    procedure ClearPluginDetails;
    procedure PluginFunctionChanged(Sender: TObject);
    procedure PluginParameterChanged(Sender: TObject);
    procedure RefreshPluginCommand;
    function SelectPluginExample: Boolean;
    procedure PluginRawCommandChanged(Sender: TObject);
    procedure PluginEditFunctionClick(Sender: TObject);
    procedure UpdatePluginArgumentStatus(Index: Integer; const Parameter: TPluginParameterDescription;
      const Value: String);
    procedure RefreshPluginDescriptionAfterSettings(const Name: String);
    procedure LoadPluginDescriptions(const Name: String);
    procedure PluginSettingsClick(Sender: TObject);
    procedure UpdatePluginSettingsButton(const Name: String);
    procedure RefreshPerfSlots(PreferredSlot: Integer = 0);
    procedure PerfSavedSelection(Sender: TObject; User: Boolean);
    procedure PerfSavedInsert(Sender: TObject);
    procedure PerfBrowseClick(Sender: TObject);
    procedure PerfSampleTick(Sender: TObject);
    procedure UpdatePerfReading(const Reading: TPerfReading);
    procedure UpdateMiscBarPreview(Sender: TObject);
    procedure MiscSelectionChanged(Sender: TObject; User: Boolean);
    procedure GetPreviewColors(out Foreground, Background: TColor);
    procedure PreviewRefreshPluginsClick(Sender: TObject);
    function SelectedDriverName: String;
    procedure LoadHint(DisplayDLLName: string);
    procedure LoadConfig(Sender: TObject);
    procedure LoadSettings(Sender: TObject);
    function ApplySettings(ForceDriverReconnect: Boolean): Boolean;
    procedure CustomCharToButtonGlyph(Button: TSpeedButton; CustomArray: TCustomArray);
    procedure SavedCustomCharButtonClick(Sender: TObject);
    function ScreenGlyphUsedInline(Slot: Integer; IncludeReferences: Boolean): Boolean;
    function SaveGlyphTo(Destination: TGlyphDestination; Slot: Integer; const Glyph: TCustomArray): Boolean;
    function FindFreeScreenGlyphSlot: Integer;
    function CurrentGlyphDestination: TGlyphDestination;
    function CurrentGlyphSlot: Integer;
    procedure SelectGlyphDestination(Destination: TGlyphDestination; Slot: Integer);
    procedure UpdateGlyphDestination;
    function GlyphDestinationName(Destination: TGlyphDestination; Slot: Integer): String;
    procedure WriteScreenGlyph(Screen, Slot: Integer; const Definition: String);
    procedure WriteGlobalGlyph(Slot: Integer; const Definition: String);
    procedure RefreshGlobalGlyphs;
    procedure EditGlyphSlot(Screen, Slot: Integer);
    function GetDraggedGlyph(Source: TObject; out Glyph: TCustomArray; out DisplaySlot: Integer): Boolean;
    function CanInsertScreenGlyph: Boolean;
    procedure InsertVariableText(Sender: TObject; PreserveSelection: Boolean);
    procedure InsertGlyphAtPosition(Editor: TCustomEdit; Position: Integer; const CommandText: String);
    function GlyphDropPosition(Editor: TEdit; X, Y: Integer): Integer;
    procedure CCharDefFormApply(Sender: TObject);
    procedure CCharDefFormOK(Sender: TObject);
    procedure CCharDefFormCancel(Sender: TObject);
    procedure CCharDefFormEditEnter(Sender: TObject);
    procedure RememberGlyphWindow(Sender: TObject; var CloseAction: TCloseAction);
    procedure RememberLineWindow(Sender: TObject; var CloseAction: TCloseAction);
    procedure PluginsColorChooser(X, Y: integer);
  public
    procedure RefreshActionMonitor(const AppliedResults: TActionEvaluations; Executing: Boolean);
    procedure SyncAppliedActionEnabled(Index: Integer; const Previous, Current: String);
    function ImportActionLines(const Lines: TStrings): Boolean;
    procedure ExportActionLines(Row: Integer; Lines: TStrings);
    function MoveActionRow(Source, Destination: Integer): Boolean;
    procedure ImportScreenLines(const Lines: TStrings);
    procedure ExportScreenLines(Lines: TStrings);
    destructor Destroy; override;
  end;

procedure UpdateSetupForm(cKey: char);

var
  SourceCol, SourceRow: integer;
{$IFDEF STANDALONESETUP}
  SetupForm: TSetupForm;
  ConfigFileName: String = 'config.ini';
  ProcessesList: TProcessList;
  FileSelectList: TCheckListBox;
{$ENDIF}

implementation

uses UInterfaceStyle,
  ShellApi, SysUtils, dateutils, UCCharDef, UWindowPlacement, UCredits, UExternalDialog, USetupOptions, UExternalJson, URemoteDisplay,
{$IFNDEF STANDALONESETUP}
  UMain,
{$ELSE}
  JwaTlHelp32,
  strutils,
{$ENDIF}
   UDataNetwork, UNetworkAdapterManager, UDataWinamp, UData, UPerfExplorer, UPluginDiagnostics, UPluginSettingsDialog, Math,
  UIconUtils, UUtils, IpRtrMib, IpHlpApi, lazutf8, registry, IniFiles, StrUtils, fpjson;

{$R *.lfm}

procedure TSetupForm.VariableEditChange(Sender: TObject);
begin
  VariableEdit.Hint:=VariableEdit.Text;
end;

procedure TSetupForm.BuildPerfTab;
var Header, ButtonsPanel, SamplePanel: TPanel;
  function AddLabel(Parent: TWinControl; const Text: String; Height: Integer): TLabel;
  begin
    Result := TLabel.Create(Self);
    Result.Parent := Parent;
    Result.Top := Parent.ClientHeight;
    Result.Align := alTop;
    Result.AutoSize := False;
    Result.Height := Height;
    Result.Caption := Text;
    Result.WordWrap := True;
    Result.Layout := tlCenter;
  end;
begin
  PerfSampler := TPerfSampler.Create;
  Header := TPanel.Create(Self);
  Header.Parent := PerfTabSheet;
  Header.Align := alTop;
  Header.Height := 64;
  Header.BevelOuter := bvNone;
  Header.BorderWidth := 5;
  PerfBrowseButton := TButton.Create(Self);
  PerfBrowseButton.Parent := Header;
  PerfBrowseButton.Align := alTop;
  PerfBrowseButton.Height := 30;
  PerfBrowseButton.Caption := 'Browse Windows counters...';
  PerfBrowseButton.Hint := 'Search performance counters, inspect live samples and save to a numbered slot.';
  PerfBrowseButton.ShowHint := True;
  PerfBrowseButton.OnClick := PerfBrowseClick;
  PerfSavedCount := AddLabel(Header, 'Saved counters', 22);
  PerfSavedCount.Font.Style := [fsBold];
  SamplePanel := TPanel.Create(Self);
  SamplePanel.Parent := PerfTabSheet;
  SamplePanel.Align := alBottom;
  SamplePanel.Height := 145;
  SamplePanel.BevelOuter := bvNone;
  SamplePanel.BorderWidth := 5;
  ButtonsPanel := TPanel.Create(Self);
  ButtonsPanel.Parent := SamplePanel;
  ButtonsPanel.Align := alBottom;
  ButtonsPanel.Height := 30;
  ButtonsPanel.BevelOuter := bvNone;
  PerfEditButton := TButton.Create(Self);
  PerfEditButton.Parent := ButtonsPanel;
  PerfEditButton.Align := alClient;
  PerfEditButton.Caption := 'Edit selected counter...';
  PerfEditButton.Enabled := False;
  PerfEditButton.OnClick := PerfBrowseClick;
  PerfLivePath := AddLabel(SamplePanel, '', 45);
  PerfLivePath.ShowHint := True;
  PerfLiveStatus := AddLabel(SamplePanel, 'Select a saved counter', 23);
  PerfLiveValue := AddLabel(SamplePanel, '--', 37);
  PerfLiveValue.Font.Height := -23;
  PerfLiveValue.Font.Style := [fsBold];
  PerfCountersListBox := TListBox.Create(Self);
  PerfCountersListBox.Parent := PerfTabSheet;
  PerfCountersListBox.Align := alClient;
  PerfCountersListBox.BorderSpacing.Left := 5;
  PerfCountersListBox.BorderSpacing.Right := 5;
  PerfCountersListBox.OnSelectionChange := PerfSavedSelection;
  PerfCountersListBox.OnDblClick := PerfSavedInsert;
  PerfCountersListBox.OnKeyUp := ListBoxKeyUp;
  PerfSampleTimer := TTimer.Create(Self);
  PerfSampleTimer.Enabled := False;
  PerfSampleTimer.Interval := 1000;
  PerfSampleTimer.OnTimer := PerfSampleTick;
end;

procedure TSetupForm.RefreshPerfSlots(PreferredSlot: Integer);
var Settings: TPerfSettingsArray; I, Row: Integer;
begin
  if not Assigned(PerfCountersListBox) or not Assigned(config) then Exit;
  if PreferredSlot = 0 then PreferredSlot := PerfSelectedSlot;
  Config.GetPerfSettings(Settings);
  PerfLoading := True;
  PerfCountersListBox.Items.BeginUpdate;
  try
    PerfCountersListBox.Items.Clear;
    Row := -1;
    for I := 1 to MaxPerfCounters do
      if PerfSettingAssigned(Settings[I]) then
      begin
        PerfCountersListBox.Items.AddObject(PerfSlotCaption(I, Settings[I]), TObject(PtrInt(I)));
        if I = PreferredSlot then Row := PerfCountersListBox.Items.Count - 1;
      end;
    if (Row = -1) and (PerfCountersListBox.Items.Count > 0) then Row := 0;
    PerfCountersListBox.ItemIndex := Row;
    PerfSavedCount.Caption := Format('Saved counters (%d / %d)', [PerfCountersListBox.Items.Count, MaxPerfCounters]);
  finally
    PerfCountersListBox.Items.EndUpdate;
    PerfLoading := False;
  end;
  PerfSavedSelection(nil, False);
end;

procedure TSetupForm.UpdatePerfReading(const Reading: TPerfReading);
begin
  if Reading.Valid then
  begin
    PerfLiveValue.Caption := Reading.Value;
    PerfLiveValue.Font.Color := UiSuccessText;
  end
  else
  begin
    PerfLiveValue.Caption := '--';
    PerfLiveValue.Font.Color := clGrayText;
  end;
  PerfLiveStatus.Caption := Reading.Status;
end;

procedure TSetupForm.PerfSavedSelection(Sender: TObject; User: Boolean);
var Settings: TPerfSettingsArray; Slot: Integer;
begin
  if PerfLoading or not Assigned(config) or not Assigned(PerfSampler) then Exit;
  Slot := 0;
  if PerfCountersListBox.ItemIndex >= 0 then Slot := PtrInt(PerfCountersListBox.Items.Objects[PerfCountersListBox.ItemIndex]);
  PerfSelectedSlot := Slot;
  PerfEditButton.Enabled := Slot > 0;
  PerfSampler.Close;
  if Slot > 0 then
  begin
    Config.GetPerfSettings(Settings);
    PerfLivePath.Caption := PerfCounterPath(Settings[Slot]);
    PerfLivePath.Hint := PerfLivePath.Caption;
    if LeftPageControl.ActivePage = PerfTabSheet then
    begin
      VariableEdit.Text := PerfCommand(Slot, Settings[Slot]);
      PerfSampler.SelectCounter(Settings[Slot]);
      UpdatePerfReading(PerfSampler.Reading);
    end;
  end
  else
  begin
    PerfLivePath.Caption := '';
    PerfLiveValue.Caption := '--';
    PerfLiveStatus.Caption := 'Browse counters to save a measurement';
    if LeftPageControl.ActivePage = PerfTabSheet then VariableEdit.Text := NoVariable;
  end;
end;

procedure TSetupForm.PerfSavedInsert(Sender: TObject);
var Settings: TPerfSettingsArray;
begin
  if PerfSelectedSlot > 0 then
  begin
    Config.GetPerfSettings(Settings);
    VariableEdit.Text := PerfCommand(PerfSelectedSlot, Settings[PerfSelectedSlot]);
    InsertButtonClick(nil);
  end;
end;

procedure TSetupForm.PerfSampleTick(Sender: TObject);
begin
  if (LeftPageControl.ActivePage = PerfTabSheet) and (PerfSelectedSlot > 0) then
    UpdatePerfReading(PerfSampler.Poll);
end;

procedure TSetupForm.PerfBrowseClick(Sender: TObject);
var Explorer: TPerfExplorerForm; InitialSlot, SavedSlot: Integer; InsertSaved: Boolean;
    Settings: TPerfSettingsArray;
begin
  InitialSlot := 0;
  if Sender = PerfEditButton then InitialSlot := PerfSelectedSlot;
  PerfSampleTimer.Enabled := False;
  PerfSampler.Close;
  SavedSlot := 0;
  InsertSaved := False;
  Explorer := nil;
  try
    Explorer := TPerfExplorerForm.CreateExplorer(Self, InitialSlot);
    RestoreWindowBounds(Explorer, Self, UnsetWindowPosition, UnsetWindowPosition, Explorer.Width, Explorer.Height);
    StyleNativeSections(Explorer);
    InsertSaved := Explorer.ShowModal = mrOK;
    SavedSlot := Explorer.SavedSlot;
  finally
    Explorer.Free;
    RefreshPerfSlots(SavedSlot);
    PerfSampleTimer.Enabled := LeftPageControl.ActivePage = PerfTabSheet;
  end;
  if InsertSaved and (SavedSlot > 0) then
  begin
    Config.GetPerfSettings(Settings);
    VariableEdit.Text := PerfCommand(SavedSlot, Settings[SavedSlot]);
    InsertButtonClick(nil);
  end;
end;

// fix some silliness in the way controls are resized(or rather, not resized)
procedure TSetupForm.FormChangeBounds(Sender: TObject);
var
  i: integer;
begin
  While MainPageControl.Width > width - MainPageControl.Left do
    begin
      i := width - (MainPageControl.Left + MainPageControl.Width);
      Splitter1.MoveSplitter(i);
    end;
end;

procedure TSetupForm.BacklightBitBtnClick(Sender: TObject);
begin
  if LCDSmartieDisplayForm.Backlight then
  begin
    BacklightBitBtn.Caption := 'Backlight On';
    LCDSmartieDisplayForm.backlit();
  end
  else
  begin
    BacklightBitBtn.Caption := 'Backlight Off';
    LCDSmartieDisplayForm.backlit();
  end;
end;

procedure TSetupForm.InfoCreditsLogoClick(Sender: TObject);
begin
  DoCreditsForm(Self);
end;

procedure TSetupForm.Button1Click(Sender: TObject);
var
  loop: integer;
begin
  if CCharDefForm = nil then
  begin
    CCharDefForm := TCCharDefForm.Create(Self);
    CCharDefForm.PopupMode := pmExplicit;
    CCharDefForm.PopupParent := Self;
    CCharDefForm.OnClose := RememberGlyphWindow;
    CCharDefForm.CCharDefFormApplyButton.OnClick := CCharDefFormApply;
    CCharDefForm.CCharDefFormOKButton.OnClick := CCharDefFormOK;
    CCharDefForm.CCharDefFormCancelButton.OnClick := CCharDefFormCancel;
    CCharDefForm.ShowScreenNumber(ScreenSpinEdit.Value);
    if config.Snapping then
    begin
      CCharDefForm.SnapOptions.SnapFormTarget := true;
      CCharDefForm.SnapOptions.SnapToForms := true;
      CCharDefForm.SnapOptions.SnapToMonitor := true;
    end
    else
    begin
      CCharDefForm.SnapOptions.SnapFormTarget := false;
      CCharDefForm.SnapOptions.SnapToForms := false;
      CCharDefForm.SnapOptions.SnapToMonitor := false;
    end;

    for  loop := 1 to 8 do
    begin
      CCharDefForm.EditArray[loop].OnEnter := CCharDefFormEditEnter;
      CCharDefForm.EditArray[loop].Text := FDraftConfig.screen[ScreenSpinEdit.Value].CustomCharacters[loop];
    end;

  end;

  if not CCharDefForm.Visible then
  begin
    RestoreWindowBounds(CCharDefForm, Self, config.CCharFormLeft,
      config.CCharFormTop, 0, 0);
    StyleNativeSections(CCharDefForm);
    CCharDefForm.Show;
    CCharDefForm.EditArray[1].SetFocus;
  end
  else
    CCharDefForm.BringToFront;
end;

////////////////////////////
// Import/Export lines /////
////////////////////////////
procedure TSetupForm.ImportLinesButtonClick(Sender: TObject);
begin
  ImportPopupMenu.PopUp;
end;

procedure TSetupForm.ExportLinesButtonClick(Sender: TObject);
begin
  ExportPopupMenu.PopUp;
end;

procedure TSetupForm.ImportScreenLines(const Lines: TStrings);
var
  Entry, Key: String;
  Index, Row: Integer;
begin
  for Index := 0 to Lines.Count - 1 do
  begin
    Entry := Lines[Index];
    for Row := 1 to MaxLines do
    begin
      Key := Format('Text%.2d="', [Row]);
      if (Pos(Key, Entry) = 1) and (Length(Entry) > Length(Key)) and
        (Entry[Length(Entry)] = '"') then
      begin
        LineEditArray[Row].Text := Copy(Entry, Length(Key) + 1,
          Length(Entry) - Length(Key) - 1);
        Break;
      end;
    end;
    for Row := 1 to 8 do
    begin
      Key := 'CustomCharacters' + IntToStr(Row) + '=';
      if Pos(Key, Entry) = 1 then
      begin
        FDraftConfig.screen[ScreenSpinEdit.Value].CustomCharacters[Row] :=
          Copy(Entry, Length(Key) + 1, MaxInt);
        Break;
      end;
    end;
  end;
  LoadCCharSpeedButtonGlyphs;
end;

procedure TSetupForm.ExportScreenLines(Lines: TStrings);
var Row: Integer;
begin
  Lines.Clear;
  for Row := 1 to MaxLines do
    Lines.Add(Format('Text%.2d="%s"', [Row, LineEditArray[Row].Text]));
  for Row := 1 to 8 do
    Lines.Add('CustomCharacters' + IntToStr(Row) + '=' +
      FDraftConfig.screen[ScreenSpinEdit.Value].CustomCharacters[Row]);
end;

procedure TSetupForm.ImportFileMenuItemClick(Sender: TObject);
var Lines: TStringList;
begin
  if not ImportFileOpenDialog.Execute then Exit;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(ImportFileOpenDialog.FileName);
    ImportScreenLines(Lines);
  finally
    Lines.Free;
  end;
end;

procedure TSetupForm.ExportFileMenuItemClick(Sender: TObject);
var Lines: TStringList;
begin
  ExportFileSaveDialog.FileName := 'screen' + IntToStr(ScreenSpinEdit.Value) + '.txt';
  if not ExportFileSaveDialog.Execute then Exit;
  Lines := TStringList.Create;
  try
    ExportScreenLines(Lines);
    Lines.SaveToFile(ExportFileSaveDialog.FileName);
  finally
    Lines.Free;
  end;
end;

procedure TSetupForm.ImportLinesClipboardMenuItemClick(Sender: TObject);
var
  Clipboard: TClipboard;
  Lines: TStringList;
begin
  Clipboard := TClipboard.Create;
  Lines := TStringList.Create;
  try
    Lines.Text := Clipboard.AsText;
    ImportScreenLines(Lines);
  finally
    Lines.Free;
    Clipboard.Free;
  end;
end;

procedure TSetupForm.ExportLinesClipboardMenuitemClick(Sender: TObject);
var
  Clipboard: TClipboard;
  Lines: TStringList;
begin
  Clipboard := TClipboard.Create;
  Lines := TStringList.Create;
  try
    ExportScreenLines(Lines);
    Clipboard.AsText := Lines.Text;
  finally
    Lines.Free;
    Clipboard.Free;
  end;
end;

procedure TSetupForm.AddRSSButtonClick(Sender: TObject);
var
  i: integer;
begin
  if (length(RSSNameEdit.Text) > 0) and (length(RSSAddressTMemoEdit.Text) > 0) then
  begin
    for i := 0 to FDraftConfig.RSSList.Names.Count -1 do
      if RSSNameEdit.Text = FDraftConfig.RSSList.Names[i] then
      begin
        showmessage('Choose a name that doesn''t already exist or use Update instead');
        Exit;
      end;

    FDraftConfig.RSSList.Names.Add(RSSNameEdit.Text);
    FDraftConfig.RSSList.Addresses.Add(RSSAddressTMemoEdit.Text);
    InternetListBox.Items := FDraftConfig.RSSList.Names;

  end;
end;

procedure TSetupForm.ActionLogButtonClick(Sender: TObject);
begin
  LCDSmartieDisplayForm.ShowActionLogMenuItemClick(Sender);
end;

procedure TSetupForm.UpdateRSSButtonClick(Sender: TObject);
begin
  if (length(RSSNameEdit.Text) > 0) and (length(RSSAddressTMemoEdit.Text) > 0) and (InternetListBox.ItemIndex >= 0) then
  begin
    FDraftConfig.RSSList.Names[InternetListBox.ItemIndex] := RSSNameEdit.Text;
    FDraftConfig.RSSList.Addresses[InternetListBox.ItemIndex] := RSSAddressTMemoEdit.Text;
    InternetListBox.Items := FDraftConfig.RSSList.Names;
  end;
end;

procedure TSetupForm.DeleteRSSButtonClick(Sender: TObject);
begin
  if (InternetListBox.ItemIndex >= 0) then
  begin
    FDraftConfig.RSSList.Names.Delete(InternetListBox.ItemIndex);
    FDraftConfig.RSSList.Addresses.Delete(InternetListBox.ItemIndex);
    InternetListBox.Items := FDraftConfig.RSSList.Names;
  end;
end;

function CorrectPlural(const s: string; Count: Integer): string;
begin
  Result := IntToStr(Count) + ' ' + s;
  if Count<>1 then begin
    Result := Result + 's';
  end;
end;

function HumanReadableTime(Time: Double): string;
//Time is in seconds
const
  SecondsPerMinute = 60;
  SecondsPerHour = 60*SecondsPerMinute;
  SecondsPerDay = 24*SecondsPerHour;
  SecondsPerWeek = 7*SecondsPerDay;
  SecondsPerYear = 365*SecondsPerDay;

var
  Years, Weeks, Days, Hours, Minutes, Seconds: Int64;

begin
  Try
    Years := Trunc(Time/SecondsPerYear);
    Time := Time - Years*SecondsPerYear;
    Weeks := Trunc(Time/SecondsPerWeek);
    Time := Time - Weeks*SecondsPerWeek;
    Days := Trunc(Time/SecondsPerDay);
    Time := Time - Days*SecondsPerDay;
    Hours := Trunc(Time/SecondsPerHour);
    Time := Time - Hours*SecondsPerHour;
    Minutes := Trunc(Time/SecondsPerMinute);
    Time := Time - Minutes*SecondsPerMinute;
    Seconds := Trunc(Time);

    if Years>5000 then begin
      Result := IntToStr(Round(Years/1000))+' millennia';
    end else if Years>500 then begin
      Result := IntToStr(Round(Years/100))+' centuries';
    end else if Years>0 then begin
      Result := CorrectPlural('year', Years) + ' ' + CorrectPlural('week', Weeks);
    end else if Weeks>0 then begin
      Result := CorrectPlural('week', Weeks) + ' ' + CorrectPlural('day', Days);
    end else if Days>0 then begin
      Result := CorrectPlural('day', Days) + ' ' + CorrectPlural('hour', Hours);
    end else if Hours>0 then begin
      Result := CorrectPlural('hour', Hours) + ' ' + CorrectPlural('minute', Minutes);
    end else if Minutes>0 then begin
      Result := CorrectPlural('minute', Minutes)+ ' ' + CorrectPlural('second', Seconds);
    end else begin
      Result := CorrectPlural('second', Seconds);
    end;
  Except
    Result := 'an eternity';
  End;
end;

procedure TSetupForm.InfoTimerTimer(Sender: TObject);
var
  i: integer;
begin
  for i := 0 to length(LCDSmartieDisplayForm.Data.storage) - 1 do
    if LCDSmartieDisplayForm.Data.storage[i] <> '' then
      StorageStringGrid.Cells[1,i+1] :=  LCDSmartieDisplayForm.Data.storage[i];

  RunTimeLabel.Caption :=  HumanReadableTime(secondsbetween(Now, LCDSmartieDisplayForm.StartTime));
  WindowsVersionLabel.Caption := DetectedOS;
  if MainPageControl.ActivePage = TabSheet1 then RefreshDirectControls;
  if MainPageControl.ActivePage = ScreensTabSheet then
  begin
    UpdateScreenFilterIndicator;
    ScreenDestinationChanged(nil);
  end;
end;

procedure TSetupForm.LeftTabsPositionComboBoxChange(Sender: TObject);
begin
  if LeftTabsPositionComboBox.ItemIndex in [0..Ord(High(TTabPosition))] then
    LeftPageControl.TabPosition := TTabPosition(LeftTabsPositionComboBox.ItemIndex);
end;

procedure TSetupForm.LineUpDownContextPopup(Sender: TObject; MousePos: TPoint;
  var Handled: Boolean);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
    if Sender = LineUpDownArray[loop] then
      MoveLinePopupMenu.Tag := loop;
end;

procedure TSetupForm.LineUpDownClick(Sender: TObject; Button: TUDBtnType);
var
  TempLine: String;
  loop: integer;
  iLine: integer;
begin
  with Sender as TUpDown do
  begin
    for loop := 1 to LineCount do
      if Sender = LineUpDownArray[loop] then
        iLine := loop;

    TempLine := LineEditArray[iLine].Text;

    if Button = btNext then
    begin
      if iLine = 1 then Exit; // this line can not go any higher
      LineEditArray[iLine].Text := LineEditArray[iLine - 1].Text;
      LineEditArray[iLine - 1].Text := TempLine;
    end
    else
    if Button = btPrev then
    begin
      if iLine = LineCount then Exit; // this line can not go any lower
      LineEditArray[iLine].Text := LineEditArray[iLine + 1].Text;
      LineEditArray[iLine + 1].Text := TempLine;
    end;
  end;
end;

procedure TSetupForm.LineClearButtonClick(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
  if Sender = LineClearButtonArray[loop] then
    begin
      LineEditArray[loop].Clear;
      // dont know if we want to do this yet
      //if assigned(FormEditArray[Loop]) then
      //  FormEditArray[Loop].Memo1.Clear;
    end;
end;

procedure TSetupForm.LayoutScreenSections;
var
  GlyphTop, PageWidth, WorkspaceTop, DesiredPreview, EditorHeight, FinderHeight,
  FooterWidth, ExchangeLeft, ExchangeWidth, ButtonWidth, ButtonTop, SettingsWidth, TimingWidth, CW, NameRight: Integer;
begin
  if FLoadingSetup or not Assigned(WorkspacePanel) or not Assigned(PreviewGroup) or not Assigned(PreviewSplitter) then Exit;
  PageWidth := ScreensTabSheet.ClientWidth;
  if PageWidth >= 836 then
  begin
    SettingsWidth := EnsureRange((PageWidth - 28) * 48 div 100, 370,
      Min(500, PageWidth - 448));
    // Keep the fixed label, number and navigation columns; halve only the name column.
    SettingsWidth := 236 + Max(64, (SettingsWidth - 236) div 2);
    TimingWidth := EnsureRange((PageWidth - SettingsWidth - 28) * 52 div 100, 250, 320);
  end
  else
  begin
    SettingsWidth := EnsureRange((PageWidth - 20) div 2, 300, 368);
    TimingWidth := PageWidth - SettingsWidth - 20;
  end;
  GroupBox15.SetBounds(6, 8, SettingsWidth, 172);
  PlaybackGroup.SetBounds(14 + SettingsWidth, 8, TimingWidth, 172);
  CW := GroupBox15.ClientWidth;
  // A dedicated navigation column keeps both names aligned and clear of the buttons.
  NameRight := CW - 66;
  ScreenLabel.SetBounds(8, 8, 100, 17);
  ScreenSpinEdit.SetBounds(110, 4, 48, 24);
  ScreenNameLabel.Visible := False;
  ScreenNameEdit.SetBounds(166, 4, Max(60, NameRight - 166), 24);
  ScreenEnabledCheckBox.SetBounds(8, 35, 100, 23);
  ScreenFilterButton.SetBounds(8, 62, 108, 27);
  ClearScreenFilterButton.SetBounds(122, 62, 65, 27);
  Label82.SetBounds(8, 96, 52, 18);
  Label81.SetBounds(64, 94, Max(80, NameRight - 64), 28);
  Label18.SetBounds(8, 132, 104, 17);
  ThemeNumberSpinEdit.SetBounds(110, 126, 48, 24);
  ThemeNameEdit.SetBounds(166, 126, Max(60, NameRight - 166), 24);
  if Assigned(ScreenNextButton) then
  begin
    ScreenNextButton.SetBounds(CW - 58, 4, 50, 68);
    ScreenPreviousButton.SetBounds(CW - 58, 78, 50, 68);
  end;

  CW := PlaybackGroup.ClientWidth;
  Label5.SetBounds(8, 8, 94, 17);
  TimeToShowSpinEdit.SetBounds(104, 4, 48, 23);
  Label43.SetBounds(158, 8, 28, 17);
  StickyCheckbox.SetBounds(188, 7, 55, 20);
  Label60.SetBounds(8, 40, 94, 17);
  TransitionStyleComboBox.SetBounds(104, 36, Max(80, CW - 112), 24);
  Label61.SetBounds(8, 72, 94, 17);
  TransitionTimeSpinEdit.SetBounds(104, 68, 48, 24);
  Label62.SetBounds(158, 72, 80, 17);
  RandomizeScreensCheckBox.SetBounds(8, 102, 210, 20);
  GlyphTop := ScreensTabSheet.ClientHeight - GroupBox3.Height - 6;
  GroupBox3.SetBounds(6, GlyphTop, 481, 62);
  if PageWidth >= 836 then
  begin
    ScreenToolsGroup.SetBounds(22 + SettingsWidth + TimingWidth, 8,
      PageWidth - SettingsWidth - TimingWidth - 28, 172);
    CopyToScreenButton.SetBounds(8, 4, 90, 28);
    CopyToScreenSpinEdit.SetBounds(106, 6, 60, 24);
    MoveToScreenButton.SetBounds(8, 54, 90, 28);
    MoveToScreenSpinEdit.SetBounds(106, 56, 60, 24);
    SwapWithScreenButton.SetBounds(8, 104, 90, 28);
    SwapWithScreenSpinEdit.SetBounds(106, 106, 60, 24);
    ExchangeLeft := GroupBox3.Left + GroupBox3.Width + 8;
    ExchangeWidth := PageWidth - ExchangeLeft - 6;
    LineExchangeGroup.SetBounds(ExchangeLeft, GlyphTop, ExchangeWidth, GroupBox3.Height);
    WorkspaceTop := 188;
  end
  else
  begin
    ScreenToolsGroup.SetBounds(6, 188, 398, 72);
    CopyToScreenButton.SetBounds(6, 4, 74, 28);
    CopyToScreenSpinEdit.SetBounds(84, 7, 43, 23);
    MoveToScreenButton.SetBounds(130, 4, 74, 28);
    MoveToScreenSpinEdit.SetBounds(208, 7, 43, 23);
    SwapWithScreenButton.SetBounds(254, 4, 74, 28);
    SwapWithScreenSpinEdit.SetBounds(332, 7, 43, 23);
    LineExchangeGroup.SetBounds(412, 188, PageWidth - 418, 72);
    WorkspaceTop := 268;
  end;
  if Assigned(CopyTargetName) then
  begin
    CW := ScreenToolsGroup.ClientWidth;
    if PageWidth >= 836 then
    begin
      CopyTargetName.Alignment := taLeftJustify;
      MoveTargetName.Alignment := taLeftJustify;
      SwapTargetName.Alignment := taLeftJustify;
      CopyTargetName.SetBounds(CopyToScreenSpinEdit.Left, 33, CW - CopyToScreenSpinEdit.Left - 8, 17);
      MoveTargetName.SetBounds(MoveToScreenSpinEdit.Left, 83, CW - MoveToScreenSpinEdit.Left - 8, 17);
      SwapTargetName.SetBounds(SwapWithScreenSpinEdit.Left, 133, CW - SwapWithScreenSpinEdit.Left - 8, 17);
    end
    else
    begin
      CopyTargetName.Alignment := taRightJustify;
      MoveTargetName.Alignment := taRightJustify;
      SwapTargetName.Alignment := taRightJustify;
      CopyTargetName.SetBounds(6, 34, 121, 17);
      MoveTargetName.SetBounds(130, 34, 121, 17);
      SwapTargetName.SetBounds(254, 34, 121, 17);
    end;
    ScreenDestinationChanged(nil);
  end;
  FooterWidth := LineExchangeGroup.ClientWidth;
  ButtonWidth := Min(88, Max(67, (FooterWidth - 20) div 2));
  ButtonTop := Max(2, (LineExchangeGroup.ClientHeight - 28) div 2);
  ImportLinesButton.SetBounds(8, ButtonTop, ButtonWidth, 28);
  ExportLinesButton.SetBounds(14 + ButtonWidth, ButtonTop, ButtonWidth, 28);
  WorkspacePanel.SetBounds(6, WorkspaceTop, PageWidth - 12,
    Max(152, GlyphTop - WorkspaceTop - 8));

  FinderHeight := 0;
  if Assigned(QuickPickerGroup) then FinderHeight := 54;
  DesiredPreview := PreviewPreferredHeight;
  if DesiredPreview = 0 then
    DesiredPreview := Max((WorkspacePanel.Height - FinderHeight) div 2,
      WorkspacePanel.Height - FinderHeight - 20 - Max(1, LineCount) * 26 - 6);
  DesiredPreview := EnsureRange(DesiredPreview, 76,
    Max(76, WorkspacePanel.Height - FinderHeight - 70));
  EditorHeight := WorkspacePanel.ClientHeight - FinderHeight - DesiredPreview - 6;
  EditorPane.SetBounds(0, 0, WorkspacePanel.ClientWidth, EditorHeight);
  if Assigned(QuickPickerGroup) then
  begin
    QuickPickerGroup.SetBounds(0, EditorHeight + 4, WorkspacePanel.ClientWidth, 46);
    QuickInsertButton.SetBounds(QuickPickerGroup.ClientWidth - 104, 3, 96, 27);
    QuickTargetLabel.SetBounds(QuickInsertButton.Left - 94, 8, 90, 17);
    QuickSearch.SetBounds(8, 5, Max(80, QuickTargetLabel.Left - 16), 24);
  end;
  PreviewSplitter.SetBounds(0, EditorHeight + FinderHeight, WorkspacePanel.ClientWidth, 6);
  PreviewGroup.SetBounds(0, EditorHeight + FinderHeight + 6, WorkspacePanel.ClientWidth, DesiredPreview);
  if Assigned(QuickResults) then
  begin
    // Results occupy the preview area, leaving screen lines and the finder visible.
    QuickResults.SetBounds(0, PreviewGroup.Top, WorkspacePanel.ClientWidth, DesiredPreview);
    PreviewGroup.Visible := not QuickResults.Visible;
    if QuickResults.Visible then QuickResults.BringToFront;
  end;
  LayoutEditorRows(nil);
end;

procedure TSetupForm.PreviewSplitterMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if Button <> mbLeft then Exit;
  SplitterDragging := True;
  SplitterDragStartY := PreviewSplitter.ClientToScreen(Point(X, Y)).Y;
  SplitterStartHeight := PreviewGroup.Height;
  Windows.SetCapture(PreviewSplitter.Handle);
end;

procedure TSetupForm.PreviewSplitterMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Integer);
begin
  if not SplitterDragging then Exit;
  PreviewPreferredHeight := EnsureRange(SplitterStartHeight + SplitterDragStartY -
    PreviewSplitter.ClientToScreen(Point(X, Y)).Y, 76, Max(76, WorkspacePanel.Height - 124));
  LayoutScreenSections;
end;

procedure TSetupForm.PreviewSplitterMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if Button <> mbLeft then Exit;
  SplitterDragging := False;
  Windows.ReleaseCapture;
end;

procedure TSetupForm.LayoutEditorRows(Sender: TObject);
var
  Line, RowWidth, VisibleLines, Y: Integer;
  Overflow: TLineOverflow;
  AlignChoice: TLineAlignment;
const
  OverflowLeft: array[TLineOverflow] of Integer = (0, 40, 96);
  OverflowWidth: array[TLineOverflow] of Integer = (40, 46, 28);
  AlignmentLeft: array[TLineAlignment] of Integer = (0, 37);
  AlignmentWidth: array[TLineAlignment] of Integer = (37, 45);
begin
  if FLoadingSetup or not Assigned(RowPanel) or not Assigned(LineEditArray[MaxLines]) or
    not Assigned(AlignHeader) then Exit;
  VisibleLines := LineCount;
  if VisibleLines <= 0 then VisibleLines := MaxLines;
  RowWidth := Max(300, LineViewport.ClientWidth - 18);
  RowPanel.Width := RowWidth;
  RowPanel.Height := VisibleLines * 26;
  MotionHeader.Left := RowWidth - 218;
  ContinueHeader.Left := RowWidth - 122;
  AlignHeader.Left := RowWidth - 84;
  for Line := 1 to VisibleLines do
  begin
    Y := (Line - 1) * 26;
    RowNumbers[Line].SetBounds(2, Y + 5, 25, 16);
    LineEditArray[Line].SetBounds(28, Y, Max(20, RowWidth - 314), 25);
    ContinuedLineLabel[Line].SetBounds(32, Y + 5, 180, 17);
    LineEditButtonArray[Line].SetBounds(RowWidth - 286, Y, 23, 25);
    LineClearButtonArray[Line].SetBounds(RowWidth - 262, Y, 23, 25);
    LineUpDownArray[Line].SetBounds(RowWidth - 238, Y, 17, 25);
    for Overflow := Low(TLineOverflow) to High(TLineOverflow) do
      OverflowButtons[Line, Overflow].SetBounds(RowWidth - 220 + OverflowLeft[Overflow],
        Y + 1, OverflowWidth[Overflow], 23);
    for AlignChoice := Low(TLineAlignment) to High(TLineAlignment) do
      AlignmentButtons[Line, AlignChoice].SetBounds(RowWidth - 86 + AlignmentLeft[AlignChoice],
        Y + 1, AlignmentWidth[AlignChoice], 23);
  end;
end;

procedure TSetupForm.LayoutPreviewSurface(Sender: TObject);
var Dots: Integer;
begin
  if not Assigned(LCDPreview) or not Assigned(PreviewZoom) then Exit;
  Dots := PreviewZoom.ItemIndex;
  if (Dots <= 0) or (PreviewColumns <= 0) or (PreviewRows <= 0) then
    LCDPreview.Align := alClient
  else
  begin
    LCDPreview.Align := alNone;
    LCDPreview.Width := (PreviewColumns * 8 - 3) * Dots + 24;
    LCDPreview.Height := (PreviewRows * 10 - 2) * Dots + 22;
  end;
end;

procedure TSetupForm.PreviewZoomChanged(Sender: TObject);
begin
  PreviewScroll.HorzScrollBar.Position := 0;
  PreviewScroll.VertScrollBar.Position := 0;
  LCDPreview.Left := 0;
  LCDPreview.Top := 0;
  LayoutPreviewSurface(nil);
  LCDPreview.Invalidate;
end;

procedure TSetupForm.PreviewTimerTick(Sender: TObject);
var
  ScreenData: UConfig.TScreen;
  Glyphs: TGlyphBank;
  Sources: TGlyphSources;
  Lines: TScreenText;
  Row, Columns, Rows, ScreenNumber, SizeIndex: Integer;
  Foreground, Background: TColor;
  Signature, Info: String;
  MissingData, Animate, ResetScroll: Boolean;
begin
  if not Visible or (MainPageControl.ActivePage <> ScreensTabSheet) or
    not PreviewGroup.Visible or not Assigned(config) or not Assigned(LCDPreview) then Exit;

  SizeIndex := LCDSizeComboBox.ItemIndex + 1;
  if (SizeIndex < 1) or (SizeIndex > MaxScreenSizes) then Exit;
  Columns := ScreenSizes[SizeIndex].XSize;
  Rows := ScreenSizes[SizeIndex].YSize;
  if Columns = 0 then
  begin
    Columns := CustomCharsSizeEdit.Value;
    Rows := CustomLinesSizeEdit.Value;
  end;
  Columns := EnsureRange(Columns, 1, MaxCols);
  Rows := EnsureRange(Rows, 1, MaxLines);
  ScreenNumber := ScreenSpinEdit.Value;
  ScreenData := FDraftConfig.screen[ScreenNumber];
  Signature := IntToStr(ScreenNumber) + '/' + IntToStr(Columns) + '/' + IntToStr(Rows);

  for Row := 1 to Rows do
  begin
    ScreenData.line[Row].text := LineEditArray[Row].Text;
    if Assigned(FormEditArray[Row]) and FormEditArray[Row].Visible then
      ScreenData.line[Row].text := FormEditArray[Row].Memo1.Text;
    ScreenData.line[Row].center := AlignmentMode[Row] = laCenter;
    ScreenData.line[Row].noscroll := OverflowMode[Row] <> loScroll;
    ScreenData.line[Row].contNextLine := (Row < Rows) and (OverflowMode[Row] = loContinue);
    Signature := Signature + #30 + IntToStr(Ord(OverflowMode[Row])) +
      IntToStr(Ord(AlignmentMode[Row])) + ScreenData.line[Row].text;
  end;
  if Assigned(CCharDefForm) and CCharDefForm.Visible then
    for Row := 1 to 8 do
      ScreenData.CustomCharacters[Row] := CCharDefForm.EditArray[Row].Text;

  FDraftConfig.ResolveGlyphsForScreen(ScreenData, Glyphs, Sources);
  MissingData := False;
  Animate := PreviewAnimate.Checked;
  {$IFNDEF STANDALONESETUP}
  if Assigned(LCDSmartieDisplayForm.Data) then
  begin
    if ExceptOpt1RadioButton.Checked then
      SetPreviewExceptionOptions(1, ExceptionTextEdit.Text)
    else if ExceptOpt2RadioButton.Checked then
      SetPreviewExceptionOptions(2, ExceptionTextEdit.Text)
    else
      SetPreviewExceptionOptions(0, ExceptionTextEdit.Text);
    try
      LCDSmartieDisplayForm.Data.EvaluatePreview(ScreenData, ScreenNumber, Columns, Rows,
      Animate and ((GetTickCount64 div 750) mod 2 = 1),
      Sender = PreviewRefreshButton, Glyphs, Lines, MissingData, FDraftConfig);
    finally
      ClearPreviewExceptionOptions;
    end;
  end
  else
  {$ENDIF}
  begin
    for Row := 1 to Rows do Lines[Row] := ScreenData.line[Row].text;
    MissingData := True;
  end;

  GetPreviewColors(Foreground, Background);

  ResetScroll := Signature <> PreviewSignature;
  PreviewSignature := Signature;
  if (PreviewColumns <> Columns) or (PreviewRows <> Rows) then
  begin
    PreviewColumns := Columns;
    PreviewRows := Rows;
    LayoutPreviewSurface(nil);
  end;
  LCDPreview.UpdateFrame(Lines, ScreenData, Glyphs, Columns, Rows,
    ProgramScrollIntervalSpinEdit.Value, Foreground, Background, Animate, ResetScroll);
  Info := IntToStr(Columns) + ' x ' + IntToStr(Rows) + ' - Screen ' + IntToStr(ScreenNumber);
  if MissingData then Info := Info + ' - Some data is unavailable in preview';
  if PreviewInfoLabel.Caption <> Info then PreviewInfoLabel.Caption := Info;
end;

procedure TSetupForm.GetPreviewColors(out Foreground, Background: TColor);
begin
  Foreground := clBlack;
  case ColorSchemeComboBox.ItemIndex of
    0: Background := $0001FFA8;
    1: Background := $00FDF103;
    2: Background := clYellow;
    3: Background := clWhite;
    4:
      begin
        Background := $00FFCE00;
        Foreground := clWhite;
      end;
    else Background := $0001FFA8;
  end;
  {$IFNDEF STANDALONESETUP}
  if ColorSchemeComboBox.ItemIndex = 5 then
    LCDSmartieDisplayForm.GetPreviewSkinColors(Foreground, Background);
  {$ENDIF}

end;

procedure TSetupForm.BuildMiscBarPreview;
var SampleControls: TPanel;
begin
  MiscBarPreviewGroup := TGroupBox.Create(Self);
  MiscBarPreviewGroup.Name := 'MiscBarPreviewGroup';
  MiscBarPreviewGroup.Parent := MiscTabSheet;
  MiscBarPreviewGroup.Caption := 'Bar preview';
  MiscBarPreviewGroup.SetBounds(MiscListBox.Left, Label34.Top - Scale96ToForm(106),
    MiscListBox.Width, Scale96ToForm(102));
  MiscBarPreviewGroup.Anchors := [akLeft, akRight, akBottom];
  MiscBarPreviewGroup.Visible := False;

  SampleControls := TPanel.Create(MiscBarPreviewGroup);
  SampleControls.Parent := MiscBarPreviewGroup;
  SampleControls.Align := alBottom;
  SampleControls.BevelOuter := bvNone;
  SampleControls.Height := Scale96ToForm(30);
  SampleControls.BorderWidth := Scale96ToForm(3);
  MiscBarSampleLabel := TLabel.Create(MiscBarPreviewGroup);
  MiscBarSampleLabel.Parent := SampleControls;
  MiscBarSampleLabel.Align := alLeft;
  MiscBarSampleLabel.Layout := tlCenter;
  MiscBarSampleLabel.AutoSize := False;
  MiscBarSampleLabel.Width := Scale96ToForm(92);
  MiscBarSampleLabel.Caption := 'Sample 57%';
  MiscBarSampleSlider := TTrackBar.Create(MiscBarPreviewGroup);
  MiscBarSampleSlider.Name := 'MiscBarSampleSlider';
  MiscBarSampleSlider.Parent := SampleControls;
  MiscBarSampleSlider.Align := alClient;
  MiscBarSampleSlider.Min := 0;
  MiscBarSampleSlider.Max := 100;
  MiscBarSampleSlider.Position := 57;
  MiscBarSampleSlider.TickStyle := ComCtrls.tsNone;
  MiscBarSampleSlider.PageSize := 10;
  MiscBarSampleSlider.Hint := 'Adjust the sample fill percentage. This does not change the command to be inserted.';
  MiscBarSampleSlider.ShowHint := True;
  MiscBarSampleSlider.AccessibleName := 'Bar sample percentage';

  MiscBarPreview := TLCDPreview.Create(MiscBarPreviewGroup);
  MiscBarPreview.Name := 'MiscBarPreviewLCD';
  MiscBarPreview.Parent := MiscBarPreviewGroup;
  MiscBarPreview.Align := alClient;
  MiscBarPreview.Hint := 'Ten-character sample with its own LCD character bank.';
  MiscBarPreview.ShowHint := True;
  MiscBarSampleSlider.OnChange := UpdateMiscBarPreview;
  MiscListBox.OnSelectionChange := MiscSelectionChanged;
end;

procedure TSetupForm.UpdateMiscBarPreview(Sender: TObject);
const SampleWidth = 10;
var Style, ListBottom: Integer; Glyphs: TGlyphBank; Lines: TScreenText;
    SampleScreen: UConfig.TScreen; Foreground, Background: TColor;
begin
  if not Assigned(MiscBarPreviewGroup) or not Assigned(MiscBarPreview) then Exit;
  Style := MiscListBox.ItemIndex - 10;
  ListBottom := Label34.Top;
  if (Style < 0) or (Style > 5) then
  begin
    MiscBarPreviewGroup.Visible := False;
    MiscListBox.Height := Max(1, ListBottom - MiscListBox.Top);
    Exit;
  end;
  MiscBarPreviewGroup.SetBounds(MiscListBox.Left,
    ListBottom - MiscBarPreviewGroup.Height - Scale96ToForm(4),
    MiscListBox.Width, MiscBarPreviewGroup.Height);
  MiscListBox.Height := Max(1, MiscBarPreviewGroup.Top - MiscListBox.Top - Scale96ToForm(4));
  MiscBarPreviewGroup.Visible := True;
  MiscBarSampleLabel.Caption := Format('Sample %d%%', [MiscBarSampleSlider.Position]);
  SampleScreen := Default(UConfig.TScreen);
  SampleScreen.line[1].noscroll := True;
  Lines[1] := BuildBarSample(Style, MiscBarSampleSlider.Position, SampleWidth, Glyphs);
  GetPreviewColors(Foreground, Background);
  MiscBarPreview.UpdateFrame(Lines, SampleScreen, Glyphs, SampleWidth, 1, 200,
    Foreground, Background, False, True);
end;

procedure TSetupForm.MiscSelectionChanged(Sender: TObject; User: Boolean);
begin
  if User then MiscListBoxClick(Sender)
  else UpdateMiscBarPreview(Sender);
end;

procedure TSetupForm.PreviewRefreshPluginsClick(Sender: TObject);
var
  PreviousCursor: TCursor;
begin
  PreviousCursor := Screen.Cursor;
  PreviewTimer.Enabled := False;
  PreviewRefreshButton.Enabled := False;
  Screen.Cursor := crHourGlass;
  try
    PreviewInfoLabel.Caption := 'Refreshing plugin data...';
    PreviewGroup.Refresh;
    PreviewTimerTick(PreviewRefreshButton);
  finally
    Screen.Cursor := PreviousCursor;
    PreviewRefreshButton.Enabled := True;
    PreviewTimer.Enabled := True;
  end;
end;

procedure TSetupForm.LayoutLCDConnection;
var
  Measure: TBitmap;
  TextBounds: TRect;
  Text: UnicodeString;
  RowHeight: Integer;

  function WrappedHeight(LabelControl: TLabel): Integer;
  begin
    Measure.Canvas.Font.Assign(LabelControl.Font);
    Text := UTF8Decode(LabelControl.Caption);
    TextBounds := Rect(0, 0, Max(1, LabelControl.Width), 0);
    Windows.DrawTextW(Measure.Canvas.Handle, PWideChar(Text), Length(Text),
      TextBounds, DT_CALCRECT or DT_WORDBREAK or DT_NOPREFIX);
    Result := Max(Measure.Canvas.TextHeight('Ag'), TextBounds.Bottom - TextBounds.Top);
  end;

begin
  if not Assigned(UsageLabel) or not Assigned(IDLabel) or
     not Assigned(LCDOutputGroup) or not Assigned(GroupBox1) then Exit;
  Measure := TBitmap.Create;
  try
    DisplayPluginList.Width := Max(80, GroupBox5.ClientWidth - DisplayPluginList.Left - 8);
    IDLabel.Width := GroupBox5.ClientWidth - 16;
    ParametersEdit.Width := GroupBox5.ClientWidth - 16;
    UsageLabel.Width := GroupBox5.ClientWidth - 16;
    IDLabel.Height := WrappedHeight(IDLabel);
    Label14.Top := IDLabel.Top + IDLabel.Height + 9;
    ComPortsButton.SetBounds(GroupBox5.ClientWidth - 112 - 8,
      Label14.Top - 5, 112, 28);
    ParametersEdit.Top := Label14.Top + 28;
    UsageLabel.Top := ParametersEdit.Top + ParametersEdit.Height + 10;
    UsageLabel.Height := WrappedHeight(UsageLabel);
    RowHeight := Max(161, UsageLabel.Top + UsageLabel.Height +
      (GroupBox5.Height - GroupBox5.ClientHeight) + 10);
    GroupBox5.Height := RowHeight;
    LCDOutputGroup.Height := RowHeight;
  finally
    Measure.Free;
  end;
  if Assigned(GroupBox13) then
    GroupBox13.SetBounds(GroupBox5.Left, GroupBox5.Top + GroupBox5.Height + 8,
      GroupBox5.Width, 124);
  GroupBox1.Top := GroupBox5.Top + GroupBox5.Height + 8;
end;

procedure TSetupForm.LayoutOtherTabs;
var
  LeftWidth, RightLeft, RightWidth, TotalWidth, H, Y, W, Col, Row3Height: Integer;

  procedure Columns(Page: TTabSheet);
  begin
    TotalWidth := Page.ClientWidth;
    LeftWidth := Max(290, (TotalWidth - 20) div 2);
    RightLeft := 14 + LeftWidth;
    RightWidth := Max(290, TotalWidth - RightLeft - 6);
  end;

  procedure ExternalButtons(Page: TTabSheet; Guide, Diagnostics: TButton);
  var BW, BottomRow: Integer;
  begin
    BottomRow := Page.ClientHeight - 32;
    if Page.ClientWidth >= 320 then
    begin
      BW := Min(180, (Page.ClientWidth - 22) div 2);
      Guide.SetBounds(8, BottomRow, BW, 28);
      Diagnostics.SetBounds(14 + BW, BottomRow, BW, 28);
    end
    else
    begin
      BW := Min(180, Page.ClientWidth - 16);
      Guide.SetBounds(8, BottomRow - 34, BW, 28);
      Diagnostics.SetBounds(8, BottomRow, BW, 28);
    end;
    Guide.Anchors := [akLeft, akBottom];
    Diagnostics.Anchors := [akLeft, akBottom];
  end;

begin
  if FLoadingSetup or not Assigned(InfoStatusGroup) or not Assigned(StorageStringGrid) then Exit;

  // Actions: a common margin for the list, explanation and command rows.
  W := ActionsTabSheet.ClientWidth;
  H := ActionsTabSheet.ClientHeight;
  ActionMoveDownButton.SetBounds(W - 94, 8, 88, 28);
  ActionMoveUpButton.SetBounds(W - 188, 8, 88, 28);
  RunActionsWhileOpen.SetBounds(6, 12, 340, 20);
  ActionMonitorNote.SetBounds(6, 40, W - 12, 17);
  Y := H - 36;
  ActionDeleteButton.SetBounds(W - 86, Y, 80, 30);
  DuplicateActionButton.SetBounds(W - 172, Y, 80, 30);
  ActionAddButton.SetBounds(W - 258, Y, 80, 30);
  ActionLogButton.SetBounds(W - 344, Y, 80, 30);
  Label24.SetBounds(6, Y + 8, 106, 17);
  ActionsTimerSpinEdit.SetBounds(116, Y + 3, 65, 24);
  ActionDetailsLabel.SetBounds(6, Y - 30, W - 12, 26);
  ActionsStringGrid.SetBounds(6, 61, W - 12, Max(60, Y - 95));

  Columns(TabSheet2);
  LeftWidth := Max(290, (TotalWidth - 20) * 55 div 100);
  RightLeft := 14 + LeftWidth;
  RightWidth := TotalWidth - RightLeft - 6;
  if RightWidth < 250 then
  begin
    RightWidth := 250;
    LeftWidth := TotalWidth - RightWidth - 20;
    RightLeft := 14 + LeftWidth;
  end;
  GroupBox5.SetBounds(6, 8, LeftWidth, GroupBox5.Height);
  LCDOutputGroup.SetBounds(RightLeft, 8, RightWidth, 161);
  GroupBox1.SetBounds(RightLeft, 177, RightWidth, 58);
  LayoutLCDConnection;

  // Program settings: pair similarly sized groups and keep appearance controls together.
  Columns(MyTabSheet);
  ProgramSettingsGroupBox.SetBounds(6, 8, LeftWidth, 120);
  GroupBox4.SetBounds(RightLeft, 8, RightWidth, 120);
  GroupBox2.SetBounds(6, 136, LeftWidth, 154);
  WindowBehaviorGroup.SetBounds(RightLeft, 136, RightWidth, 154);
  Row3Height := 198;
  GroupBox14.SetBounds(6, 298, LeftWidth, Row3Height);
  GroupBox16.SetBounds(RightLeft, 298, RightWidth, Row3Height);
  ProgramRefreshIntervalSpinEdit.Left := Min(190, ProgramSettingsGroupBox.ClientWidth - 83);
  ProgramScrollIntervalSpinEdit.Left := ProgramRefreshIntervalSpinEdit.Left;
  DLLCheckIntervalSpinEdit.Left := ProgramRefreshIntervalSpinEdit.Left;
  ProxySummaryLabel.SetBounds(8, 8, GroupBox4.ClientWidth - 16, 23);
  ProxyHelpLabel.SetBounds(8, 34, GroupBox4.ClientWidth - 16, 30);
  AdvancedNetworkButton.SetBounds(8, 68, 160, 28);
  Col := GroupBox14.ClientWidth div 2;
  ShowWinampCheckBox.Left := Col;
  ShowRssCheckBox.Left := Col;
  ShowGameStatsCheckBox.Left := Col;
  ShowBOINCCheckBox.Left := Col;
  ShowFoldingAtHomeCheckBox.Left := Col;
  ShowEmailCheckBox.Left := Col;
  ShowSysinfoCheckBox.Top := 23;
  ShowNetStatsCheckBox.Top := 41;
  ShowPerfCheckBox.Top := 59;
  ShowMiscCheckBox.Top := 77;
  ShowLCDFeaturesCheckBox.Top := 95;
  ShowPluginsCheckBox.Top := 113;
  ShowCharEditorCheckBox.Top := 131;
  ShowWinampCheckBox.Top := 23;
  ShowRssCheckBox.Top := 41;
  ShowGameStatsCheckBox.Top := 59;
  ShowBOINCCheckBox.Top := 77;
  ShowFoldingAtHomeCheckBox.Top := 95;
  ShowEmailCheckBox.Top := 113;
  Label77.Top := 157;
  LeftTabsPositionComboBox.Top := 152;
  ExceptOpt0RadioButton.Top := 8;
  ExceptOpt1RadioButton.Top := 34;
  ExceptionTextEdit.Top := 58;
  ExceptOpt2RadioButton.Top := 89;

  Columns(StartupTabSheet);
  GroupBox7.SetBounds(6, 8, LeftWidth, 138);
  GroupBox8.SetBounds(RightLeft, 8, RightWidth, 138);
  HideOnStartup.Top := 6;
  StartAsAdminCheckBox.Top := 30;
  StartAsAdminHelp.SetBounds(8, 54, GroupBox8.ClientWidth - 16, 58);
  MultipleInstancesGroup.SetBounds(6, 154, TotalWidth - 12, 160);
  W := MultipleInstancesGroup.ClientWidth;
  Col := (W - 28) * 42 div 100;
  InstanceIntro.SetBounds(8, 4, W - 16, 34);
  InstanceArgumentsHeading.SetBounds(8, 42, Col, 18);
  InstanceArguments.SetBounds(8, 62, Col, 72);
  InstanceExamplesHeading.SetBounds(20 + Col, 42, W - Col - 28, 18);
  InstanceExamples.SetBounds(20 + Col, 62, W - Col - 28, 72);
  Y := MultipleInstancesGroup.Top + MultipleInstancesGroup.Height + 8;
  ShutdownMessageGroup.SetBounds(6, Y, LeftWidth,
    Max(138, Min(60 + EnsureRange(LineCount, 1, MaxLines) * 24,
      StartupTabSheet.ClientHeight - Y - 8)));
  ShutdownCommandsGroup.SetBounds(RightLeft, Y, RightWidth, ShutdownMessageGroup.Height);
  ShutdownCommandsHelp.Width := ShutdownCommandsGroup.ClientWidth - 16;
  ScrollBox2.SetBounds(8, 24, ShutdownMessageGroup.ClientWidth - 16,
    Max(32, ShutdownMessageGroup.ClientHeight - 32));

  Columns(TabSheet1);
  RemoteListenerGroup.Caption := 'Remote display sharing';
  RemoteListenerGroup.SetBounds(RightLeft, 8, RightWidth, 122);
  RemoteSecurityGroup.SetBounds(RightLeft, 138, RightWidth, 190);
  RemoteNoticeGroup.SetBounds(RightLeft, 336, RightWidth, 104);
  LocalDirectGroup.SetBounds(6, 8, LeftWidth,
    RemoteNoticeGroup.Top + RemoteNoticeGroup.Height - 8);
  ExternalButtons(ExternalRegistryPage, DirectGuideButton, DirectDiagnosticsButton);
  ExternalButtons(ExternalJsonPage, JsonGuideButton, JsonDiagnosticsButton);
  RemoteSendPasswordEdit.Left := RemoteSendBindIPEdit.Left;
  RemoteSendPasswordEdit.Width := RemoteSecurityGroup.ClientWidth - RemoteSendPasswordEdit.Left - 8;
  RemoteSendGenerateCertKeyButton.SetBounds(8, 138, 150, 28);
  Label55.Visible := False;
  Label49.Caption := 'Screen data may contain personal information. SSL encrypts the connection.';
  Label49.SetBounds(8, 8, RemoteNoticeGroup.ClientWidth - 16, 44);
  Label38.AutoSize := False;
  Label38.WordWrap := True;
  Label38.SetBounds(8, 54, RemoteNoticeGroup.ClientWidth - 16, 30);
  if Assigned(MirrorGroup) then
  begin
    MirrorGroup.SetBounds(RightLeft, 8, RightWidth, 432);
    MirrorBackButton.SetBounds(8, 77, Min(170, RemoteNoticeGroup.ClientWidth - 16), 24);
    LayoutMirrorControls;
  end;

  TotalWidth := InfoTabSheet.ClientWidth;
  LeftWidth := Max(346, (TotalWidth - 20) * 3 div 5);
  GroupBox6.SetBounds(6, 8, LeftWidth, Max(300, InfoTabSheet.ClientHeight - 16));
  InfoStatusGroup.SetBounds(14 + LeftWidth, 8, TotalWidth - LeftWidth - 20, 130);
  if Assigned(InfoCreditsGroup) then
    InfoCreditsGroup.SetBounds(InfoStatusGroup.Left,
      Max(InfoStatusGroup.Top + InfoStatusGroup.Height + 8,
        GroupBox6.Top + GroupBox6.Height - Scale96ToForm(180)),
      InfoStatusGroup.Width, Scale96ToForm(180));
  StorageStringGrid.ColWidths[1] := Max(100, StorageStringGrid.ClientWidth -
    StorageStringGrid.ColWidths[0] - 4);
end;

procedure TSetupForm.MainPageControlResize(Sender: TObject);
begin
  LayoutScreenSections;
  LayoutOtherTabs;
  MainPageControl.Invalidate;
end;

procedure TSetupForm.MoveLineMenuItemClick(Sender: TObject);
var
  loop: integer;
  LineTemp: string;
begin
  for loop := 1 to MaxLines do
    if Sender = MoveLinePopupItems[loop] then
      break;

  LineTemp := LineEditArray[MoveLinePopupMenu.Tag].Text;
  LineEditArray[MoveLinePopupMenu.Tag].Text := LineEditArray[loop].Text;
  LineEditArray[loop].Text := LineTemp;
end;

procedure TSetupForm.OpenPluginFolderButtonClick(Sender: TObject);
begin
  ShellExecute(0, Nil, pchar('plugins'), Nil, Nil, SW_NORMAL);
end;

destructor TSetupForm.Destroy;
begin
  FLoadingSetup := True;
  {$IFNDEF STANDALONESETUP}
  if FDisplayLevelsPreviewed and Assigned(config) and Assigned(LCDSmartieDisplayForm) and
    Assigned(LCDSmartieDisplayForm.Lcd) and not bTerminating then
  begin
    LCDSmartieDisplayForm.Lcd.SetContrast(config.DLL_contrast);
    LCDSmartieDisplayForm.Lcd.SetBrightness(config.DLL_brightness);
  end;
  {$ENDIF}
  PerfLoading := True;
  if Assigned(PerfSampleTimer) then PerfSampleTimer.Enabled := False;
  FreeAndNil(PerfSampler);
  if Assigned(PluginStatusTimer) then PluginStatusTimer.Enabled := False;
  FreeAndNil(FHiddenPlugins);
  FreeAndNil(FPluginKinds);
  FreeAndNil(QuickCommands);
  FreeAndNil(DraftDriverParameters);
  FreeAndNil(FDraftConfig);
  inherited Destroy;
end;

function TSetupForm.SelectedDriverName: String;
begin
  if DisplayPluginList.ItemIndex > 0 then Result := DisplayPluginList.Text
  else Result := '';
end;

procedure TSetupForm.LoadHint(DisplayDLLName: string);
type
  TUsageFunc = function: PChar; stdcall;
var
  MyDLL: HMODULE;
  UsageFunc: TUsageFunc;
begin
  UsageLabel.Caption := 'no parameters';
  IDLabel.Caption := 'Warning: DLL may not be compatible!';
  ParametersEdit.Text := '';
  if FileExists(DisplayDLLName) then
  begin
    try
      MyDLL := LoadLibrary(PChar(DisplayDLLName));
      if (MyDLL = 0) and (GetLastError = 193) then
      {$IF Defined(CPUX64)}
        IDLabel.Caption := 'Warning: 32 bit DLL is not compatible!';
      {$ELSEIF Defined(CPUX86)}
        IDLabel.Caption := 'Warning: 64 bit DLL is not compatible!';
      {$IFEND}
      if MyDLL <> 0 then
      try
        UsageFunc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_Usage'));
        if assigned(UsageFunc) then
          UsageLabel.Caption := string(UsageFunc);
        UsageFunc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_DriverName'));

        if assigned(UsageFunc) then
          IDLabel.Caption := string(UsageFunc);
        UsageFunc := GetProcAddress(MyDLL, PChar('DISPLAYDLL_DefaultParameters'));
        if assigned(UsageFunc) then
          ParametersEdit.Text := string(UsageFunc);

      finally
        FreeLibrary(MyDLL);
      end;
    except
      on e: Exception do ;
    end;
  end;
end;

procedure TSetupForm.FormShow(Sender: TObject);
var
  Anchor: TCustomForm;
begin
  {$IFDEF STANDALONESETUP}
  MultiInstanceTabSheet.TabVisible := true;
  SetupForm.BorderIcons := [biSystemMenu,biMinimize];
  BitBtn1.Caption := '&Save';
  BitBtn1.Hint := 'Save configuration';
  BitBtn2.Caption := '&Exit';
  BitBtn2.Kind := bkClose;
  BitBtn3.Caption := 'S&ave as';
  BitBtn3.Hint := 'Save under a different filename';
  BitBtn3.OnClick := SaveAsButtonClick;
  BitBtn4.Visible := true;
  LoadConfig(Sender);
  if not FileExists(ConfigFileName) then
  exitprocess(1);
  {$ENDIF}
  InitializeSetupDraft;
  UpdateScreenFilterIndicator;
  Anchor := nil;
  if Owner is TCustomForm then Anchor := TCustomForm(Owner);
  // Populate controls and restore the window size as one layout operation.
  FLoadingSetup := True;
  DisableAutoSizing;
  try
    RestoreWindowBounds(Self, Anchor, config.SettingsFormPosLeft,
      config.SettingsFormPosTop, config.SettingsFormPosWidth, config.SettingsFormPosHeight);
    LoadSettings(Sender);
  finally
    EnableAutoSizing;
    FLoadingSetup := False;
  end;
  RefreshScreenLineControls;
  LeftPageControlChange(nil);
  MainPageControlChange(nil);
  if Assigned(FToolsPanel) and (MainPageControl.ActivePage = ToolsTabSheet) then FToolsPanel.Activate;
  if Assigned(PluginStatusTimer) then PluginStatusTimer.Enabled := LeftPageControl.ActivePage = PluginsTabSheet;
  {$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.EnableActionLogDuringSetup;
  {$ENDIF}
  PreviewSignature := '';
  // Draw the first live preview on the next timer tick, after the form is visible.
  PreviewTimer.Enabled := True;

  { The below is commented out as it is reading/writing directly to the device.
    We need to know more details so we can move it in to the lcd code.

     // var section move down to here:
      var
        line, line2: String;
        ch: char;
        laatstepacket: Boolean;

      label nextpacket;

  LCDSmartieDisplayForm.VaComm1.WriteChar(chr($FE));   //probe 4 one-wire devices
  LCDSmartieDisplayForm.VaComm1.WriteChar(chr($C8));
  LCDSmartieDisplayForm.VaComm1.WriteChar(chr($02));


  laatstepacket := false;
nextpacket:
  line := '';
  line2 := '';
  while LCDSmartieDisplayForm.VaComm1.ReadBufUsed >= 1 do
  begin
    LCDSmartieDisplayForm.VaComm1.ReadChar(Ch);
    line := line + ch;
  end;
  if length(line)>13 then
  begin
    if line[1] + line[2]='#*' then
    begin
      if line[3] = chr(10) then laatstepacket := true;
      if (line[5] = chr(0)) and (line[14] = chr(0)) then
      begin
        for i := 0 to 7 do
        begin
          line2 := line2 + IntToHex(ord(line[i + 6]), 2) + ' ';
        end;
        ButtonsListBox.Items.Add(line2);
      end;
    end;
    if laatstepacket <> true then goto nextpacket;
  end;}

end;

procedure TSetupForm.LoadConfig(Sender: TObject);
begin
  {$IFDEF STANDALONESETUP}
  if (ConfigFileName = '') or (not FileExists(ConfigFileName)) then
  begin
    OpenDialog3.Execute;

    if (OpenDialog3.FileName = '')  then
      // Brute force as calling Application.terminate would execute the rest of this procedure first
      exit;

    ConfigFileName := OpenDialog3.Filename;
  end;

    config := TConfig.Create(ConfigFileName);
    Caption := ConfigFileName;
    MiCurrentConfigLabel.Caption := ConfigFileName;
    if not config.load() then
    begin
      ShowMessage('Could not load ' + config.filename + LineEnding + config.LoadError);
      ExitProcess(1);
    end;
  {$ENDIF}
end;

procedure TSetupForm.InitializeSetupDraft;
begin
  if not Assigned(config) then Exit;
  if not Assigned(FDraftConfig) then FDraftConfig := TConfig.Create(config.FileName);
  FDraftConfig.screen := config.screen;
  FDraftConfig.ThemeNames := config.ThemeNames;
  FDraftConfig.ScreenFilter := config.ScreenFilter;
  FDraftConfig.GlobalCustomCharacters := config.GlobalCustomCharacters;
  FDraftConfig.SavedCustomChars := config.SavedCustomChars;
  FDraftConfig.gameServer := config.gameServer;
  FDraftConfig.pop := config.pop;
  FDraftConfig.boincAccount := config.boincAccount;
  FDraftConfig.RSSList.Names.Assign(config.RSSList.Names);
  FDraftConfig.RSSList.Addresses.Assign(config.RSSList.Addresses);
  FDraftConfig.demoColA := config.demoColA;
  FDraftConfig.demoColB := config.demoColB;
  FDraftConfig.demoColC := config.demoColC;
  FDraftConfig.demoColD := config.demoColD;
  FDraftConfig.demoColE := config.demoColE;
  FDraftConfig.demoColF := config.demoColF;
  FillChar(FDraftEnabledTouched, SizeOf(FDraftEnabledTouched), 0);
end;

procedure TSetupForm.CommitSetupDraft;
var Number: Integer; Enabled: Boolean;
begin
  if not Assigned(FDraftConfig) then Exit;
  for Number := 1 to MaxScreens do
  begin
    // An external application or an applied action can change enabled state
    // while Setup is open. An unchanged draft must preserve that live state.
    Enabled := config.screen[Number].settings.enabled;
    config.screen[Number] := FDraftConfig.screen[Number];
    if FDraftEnabledTouched[Number] then config.ExternalScreenOverride[Number] := False
    else
    begin
      config.screen[Number].settings.enabled := Enabled;
      FDraftConfig.screen[Number].settings.enabled := Enabled;
    end;
  end;
  FillChar(FDraftEnabledTouched, SizeOf(FDraftEnabledTouched), 0);
  config.ThemeNames := FDraftConfig.ThemeNames;
  config.ScreenFilter := FDraftConfig.ScreenFilter;
  config.GlobalCustomCharacters := FDraftConfig.GlobalCustomCharacters;
  config.SavedCustomChars := FDraftConfig.SavedCustomChars;
  config.gameServer := FDraftConfig.gameServer;
  config.pop := FDraftConfig.pop;
  config.boincAccount := FDraftConfig.boincAccount;
  config.RSSList.Names.Assign(FDraftConfig.RSSList.Names);
  config.RSSList.Addresses.Assign(FDraftConfig.RSSList.Addresses);
  config.demoColA := FDraftConfig.demoColA;
  config.demoColB := FDraftConfig.demoColB;
  config.demoColC := FDraftConfig.demoColC;
  config.demoColD := FDraftConfig.demoColD;
  config.demoColE := FDraftConfig.demoColE;
  config.demoColF := FDraftConfig.demoColF;
end;

procedure TSetupForm.LoadSettings(Sender: TObject);
var
  SR: TSearchRec;
  Loop, FindResult: integer;
  NetStat: TNetworkStatistics;
  WinampStat: TWinampStat;
  i: integer;
begin
  AppendConfigNameCheckBox.Checked := config.AppendConfigName;
  CustomTitleTIEdit1.Text := config.MainFormCaption;

  {$IFNDEF STANDALONESETUP}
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
  EnableSnappingCheckBox.Checked := config.Snapping;

  MainPageControl.ActivePage := ScreensTabSheet;
  {$ENDIF}

  GameServerEdit.Text := FDraftConfig.gameServer[1, 1];

  ActionsStringGrid.DragMode := dmManual;
  ActionsStringGrid.ColCount := 9;
  ActionsStringGrid.RowCount := 1;
  ActionsStringGrid.EditorMode := False;
  RunActionsWhileOpen.Checked := False;
  ActionMonitor := Default(TActionEvaluations);
  ActionsStringGrid.Cells[0, 0] := '#';
  ActionsStringGrid.Cells[ActionVariableColumn, 0] := 'Variable';
  ActionsStringGrid.Cells[ActionLiveColumn, 0] := 'Live value';
  ActionsStringGrid.Cells[ActionOperatorColumn, 0] := 'Is';
  ActionsStringGrid.Cells[ActionTargetColumn, 0] := 'Target';
  ActionsStringGrid.Cells[ActionModeColumn, 0] := 'Compare';
  ActionsStringGrid.Cells[ActionStateColumn, 0] := 'Condition';
  ActionsStringGrid.Cells[ActionCommandColumn, 0] := 'Action';
  ActionsStringGrid.Cells[ActionEnabledColumn, 0] := 'Enabled';
  ActionsStringGrid.ColWidths[0] := EnsureRange(config.ActionIndexCol, 28, 60);
  ActionsStringGrid.ColWidths[ActionVariableColumn] := EnsureRange(config.ActionVariableCol, 115, 360);
  ActionsStringGrid.ColWidths[ActionLiveColumn] := EnsureRange(config.ActionLiveValueCol, 80, 320);
  ActionsStringGrid.ColWidths[ActionOperatorColumn] := EnsureRange(config.ActionIsCol, 40, 65);
  ActionsStringGrid.ColWidths[ActionTargetColumn] := EnsureRange(config.ActionValueCol, 64, 250);
  ActionsStringGrid.ColWidths[ActionModeColumn] := EnsureRange(config.ActionCompareCol, 74, 120);
  ActionsStringGrid.ColWidths[ActionStateColumn] := EnsureRange(config.ActionStateCol, 110, 250);
  ActionsStringGrid.ColWidths[ActionCommandColumn] := EnsureRange(config.ActionActionCol, 110, 360);
  ActionsStringGrid.ColWidths[ActionEnabledColumn] := EnsureRange(config.ActionEnabledCol, 60, 100);
  ActionsStringGrid.RowCount := config.totalactions + 1;
  for i := 1 to config.totalactions do
  begin
    ActionsStringGrid.Cells[ActionVariableColumn, i] := config.actionsArray[i, 1];
    ActionsStringGrid.Cells[ActionOperatorColumn, i] := ActionOperator(config.actionsArray[i, 2]);
    ActionsStringGrid.Cells[ActionTargetColumn, i] := config.actionsArray[i, 3];
    ActionsStringGrid.Cells[ActionModeColumn, i] := ActionMode(config.actionsArray[i, 6]);
    ActionsStringGrid.Cells[ActionCommandColumn, i] := config.actionsArray[i, 4];
    ActionsStringGrid.Cells[ActionEnabledColumn, i] := config.actionsArray[i, 5];
  end;
  UpdateActionMoveButtons;

  ScreenSpinEdit.MaxValue := MaxScreens;
  ThemeNumberSpinEdit.MaxValue := MaxThemes;

  // Initialize the edited screen even if the spin edit already displays its number.
  ScreenSpinEdit.OnChange := nil;
  try
    {$IFNDEF STANDALONESETUP}
    CurrentScreen := EnsureRange(LCDSmartieDisplayForm.activeScreen, 1, MaxScreens);
    {$ELSE}
    CurrentScreen := 1;
    {$ENDIF}
    if not ScreenMatchesCurrentFilter(CurrentScreen) then
      for i := 1 to MaxScreens do
        if ScreenMatchesCurrentFilter(i) then begin CurrentScreen := i; Break; end;
    ScreenSpinEdit.Value := CurrentScreen;
    LoadScreen(CurrentScreen);
    UpdateScreenFilterIndicator;
  finally
    ScreenSpinEdit.OnChange := ScreenSpinEditChange;
  end;
  ProgramRefreshIntervalSpinEdit.Value := config.refreshRate;
  WinampLocationEdit.Text := config.winampLocation;
  ColorSchemeComboBox.ItemIndex := config.colorOption;
  // Populate the actual selections now; dropdowns enumerate files on demand.
  IconSelectComboBox.Items.Clear;
  IconSelectComboBox.Items.Add(config.sTrayIcon);
  IconSelectComboBox.ItemIndex := 0;
  SkinSelectComboBox.Items.Clear;
  SkinSelectComboBox.Items.Add(config.sSkinPath);
  SkinSelectComboBox.ItemIndex := 0;
  DrawPreviewIcons(IconSelectComboBox.Text);

  DistributedNetLogfileEdit.Text := config.distLog;

  EmailCheckTimeSpinEdit.Value := config.emailPeriod;
  DLLCheckIntervalSpinEdit.Value := config.dllPeriod;
  ProgramScrollIntervalSpinEdit.Value := config.scrollPeriod;

  StayOnTopCheckBox.Checked := config.alwaysOnTop;
  HideOnStartup.Checked := config.bHideOnStartup;
  NoAutoStart.Checked := True;
  AutoStart.Checked := config.bAutoStart;
  AutoStartHide.Checked := config.bAutoStartHide;
  StartAsAdminCheckBox.Checked := config.bStartAsAdmin;
  UseTaskSchedulerCheckBox.Checked := config.bUseTaskScheduler;
  EmulateLCDCheckbox.Checked := config.EmulateLCD;
  DoubleMainWindowCheckBox.Checked := config.DoubleMainWindowSize;
  HideOnStartup.Checked := config.bHideOnStartup;
  ShutdownBacklightCheck.Checked := config.ShutdownBacklightOff;
  ShutdownClearCheck.Checked := config.ShutdownClearDisplay;
  for Loop := 1 to MaxLines do
    ShutdownEditArray[Loop].Text := config.ShutdownMessage[Loop];

  FProxyServer := config.httpProxy;
  FProxyPort := config.httpProxyPort;
  UpdateProxySummary;

  EmailAccountComboBox.Clear;
  for i := 1 to MaxEmailAccounts do
  begin
    EmailAccountComboBox.Items.Add(IntToStr(i));
  end;
  EmailAccountComboBox.ItemIndex := 0;
  CurrentlyShownEmailAccount := 0;
  EmailServerEdit.Text := FDraftConfig.pop[1].server;
  EmailLoginEdit.Text := FDraftConfig.pop[1].user;
  EmailPasswordEdit.Text := FDraftConfig.pop[1].pword;
  EmailSSLEdit.Text := FDraftConfig.pop[1].port_ssl;

  NetworkStatsListBox.Clear;
  for NetStat := FirstNetworkStat to LastNetworkStat do
  begin
    NetworkStatsListBox.Items.Add(NetworkUserHints[NetStat]);
  end;

  WinampListBox.Clear;
  for WinampStat := FirstWinampStat to LastWinampStat do
  begin
    WinampListBox.Items.Add(WinampHints[WinampStat]);
  end;

  LCDSizeComboBox.Items.Clear;
  for i := 1 to MaxScreenSizes do
    LCDSizeComboBox.Items.Add(ScreenSizes[i].SizeName);
  LCDSizeComboBox.ItemIndex := config.ScreenSize - 1;
  CustomLinesSizeEdit.Value := config.Custom_Height;
  CustomCharsSizeEdit.Value := config.Custom_width;
  LCDSizeComboBoxChange(Sender);

  // put display plugin settings on screen
  ContrastTrackBar.position := config.DLL_contrast;
  BrightnessTrackBar.position := config.DLL_brightness;

  if not Assigned(DraftDriverParameters) then DraftDriverParameters := TStringList.Create;
  DraftDriverParameters.Assign(config.DriverParameters);
  RememberDriverParameters(DraftDriverParameters, config.DisplayDLLName, config.DisplayDLLParameters);
  EditingDriverName := '';
  LoadingDrivers := True;
  try
  DisplayPluginList.Items.Clear;
  DisplayPluginList.Items.Add('None');
  DLLPath := extractfilepath(ParamStr(0)) + 'displays\';
  FindResult := findfirst(DLLPath + '*.dll', 0, SR);
  while (FindResult = 0) do
  begin
    DisplayPluginList.Items.Add(extractfilename(SR.Name));
    FindResult := FindNext(SR);
  end;
  findclose(SR);
  DisplayPluginList.ItemIndex := 0;
  for Loop := 0 to DisplayPluginList.Items.Count - 1 do
  begin
    if lowercase(config.DisplayDLLName) = lowercase(DisplayPluginList.Items[Loop]) then
    begin
      DisplayPluginList.ItemIndex := Loop;
    end;
  end;

  if (config.DisplayDLLName <> '') and (DisplayPluginList.ItemIndex = 0) then
    DisplayPluginList.ItemIndex := DisplayPluginList.Items.Add(config.DisplayDLLName);
  finally
    LoadingDrivers := False;
  end;
  DisplayPluginListChange(Sender);

  RandomizeScreensCheckBox.Checked := config.randomScreens;
  GamestatsRefreshTimeSpinEdit.Value := config.gameRefresh;
  FoldingAtHomeEmailEdit.Text := config.foldUserid;

  DirectEnableCheck.Checked := config.DirectEnabled;
  DirectScreenCheck.Checked := config.ExternalScreens;
  DirectPersistCheck.Checked := config.ExternalPersist;
  DirectThemeCheck.Checked := config.ExternalThemes;
  JsonEnableCheck.Checked := config.JsonEnabled;
  JsonScreenCheck.Checked := config.JsonScreens;
  JsonPersistCheck.Checked := config.JsonPersist;
  JsonThemeCheck.Checked := config.JsonThemes;
  JsonPermissionChange(nil);
  DirectPermissionChange(nil);
  RefreshDirectControls;
  MirrorRoleCombo.ItemIndex := config.MirrorRole;
  MirrorNameEdit.Text := config.MirrorName;
  MirrorPortEdit.Value := config.MirrorPort;
  MirrorLocalCheck.Checked := config.MirrorLocalOnly;
  MirrorFallbackCheck.Checked := config.MirrorFallback;
  MirrorDraftCode := '';
  MirrorRoleChanged(nil);
  EnableRemoteSendCheckBox.Checked := config.EnableRemoteSend;
  RemoteSendBindIPEdit.Text := config.RemoteSendBindIP;
  RemoteSendPortEdit.Text := config.RemoteSendPort;
  RemoteSendPasswordEdit.Text := config.RemoteSendPassword;

  RemoteSendUseSSLCheckBox.Checked := config.RemoteSendUseSSL;

  BoincServerIndexComboBox.Items.Clear;
  for i :=1 to MaxBoincAccounts do BoincServerIndexComboBox.Items.Add(inttostr(i));
  BoincServerIndexComboBox.ItemIndex := 0;
  BoincServerIndexComboBoxChange(Sender);

  FoldEnableCheckBox.Checked := config.foldEnabled;
  BOINCEnableCheckBox.Checked := config.boincEnabled;

  if ButtonsListBox.Items.IndexOf('FanSpeed(1,1) (nr,divider)') < 0 then
  begin
    for i := 1 to Min(24, ButtonsListBox.Items.Count - 1) do ButtonsListBox.Items.Delete(1);
    ButtonsListBox.Items.Add('FanSpeed(1,1) (nr,divider)');
    ButtonsListBox.Items.Add('Color(0,255,0) (R,G,B)');
  end;
  LCDFeaturesTabSheet.Enabled := True;

  // Screen re-arrange populate SpinEdits
  CopyToScreenSpinEdit.Value := 1;
  MoveToScreenSpinEdit.Value := 1;
  SwapWithScreenSpinEdit.Value := 1;

  ActionsTimerSpinEdit.Value := config.ActionsTimer;

  for i := 0 to length(LCDSmartieDisplayForm.Data.storage) - 1 do
    StorageStringGrid.Cells[0,i+1] := inttostr(i);

  if LCDSmartieDisplayForm.Backlight then
    BacklightBitBtn.Caption := 'Backlight Off'
  else
    BacklightBitBtn.Caption := 'Backlight On';

  // Load RSS list
  InternetListBox.Items := FDraftConfig.RSSList.Names;

  ShowNetStatsCheckBox.Checked := config.ShowNetStats;
  ShowMiscCheckBox.Checked := config.ShowMisc;
  ShowLCDFeaturesCheckBox.Checked := config.ShowLCDFeatures;
  ShowPluginsCheckBox.Checked := config.ShowPlugins;
  ShowCharEditorCheckBox.Checked := config.ShowCharEditor;
  ShowPerfCheckBox.Checked := config.ShowPerf;
  ShowSysinfoCheckBox.Checked := config.ShowSysinfo;
  ShowWinampCheckBox.Checked := config.ShowWinamp;
  ShowRssCheckBox.Checked := config.ShowRSS;
  ShowGameStatsCheckBox.Checked := config.ShowGameStats;
  ShowBOINCCheckBox.Checked := config.ShowBOINC;
  ShowFoldingAtHomeCheckBox.Checked := config.ShowFoldingAtHome;
  ShowEmailCheckBox.Checked := config.ShowEmail;
  ShowTabsCheckBoxClick(nil);

  LeftTabsPositionComboBox.ItemIndex := Ord(config.TabsPosition);
  LeftPageControl.TabPosition := config.TabsPosition;
  LeftPageControl.ActivePageIndex := EnsureRange(config.LastTabIndex, 0, LeftPageControl.PageCount - 1);
  FToolsPanel.LoadSettings;
  if config.LastMainTabName <> '' then
  begin
    for i := 0 to MainPageControl.PageCount - 1 do
      if SameText(MainPageControl.Pages[i].Name, config.LastMainTabName) then
        MainPageControl.ActivePage := MainPageControl.Pages[i];
  end
  else if config.LastMainTabIndex >= ToolsTabSheet.PageIndex then
    MainPageControl.ActivePageIndex := Min(MainPageControl.PageCount - 1, config.LastMainTabIndex + 1)
  else MainPageControl.ActivePageIndex := Max(0, config.LastMainTabIndex);

  OneBySixteenLCDFixupCheckBox.Checked := config.OneBySixteenFixup;

  case (config.ExceptionOption) of
    0: ExceptOpt0RadioButton.Checked := true;
    1: ExceptOpt1RadioButton.Checked := true;
    2: ExceptOpt2RadioButton.Checked := true;
  end;
  ExceptionTextEdit.Text := config.ExceptionText;

  VariableEdit.Text := NoVariable;
end;

procedure TSetupForm.ActionsStringGridSelectEditor(Sender: TObject;
  aCol, aRow: integer; var Editor: TWinControl);
var
  Items: array [0..41] of string = ('NextTheme', 'LastTheme',
    'NextScreen', 'LastScreen', 'GotoTheme(2)',
    'GotoScreen(2)', 'FreezeScreen', 'UnfreezeScreen', 'ToggleFreeze',
    'RefreshAll', 'Backlight(0/1)',
    'BacklightToggle', 'BacklightFlash(5)',
    'PlayWave[c:\wave.wav]', 'Exec[c:\autoexec.bat]',
    'WinampNextTrack', 'WinampLastTrack',
    'WinampPlay', 'WinampStop', 'WinampPause',
    'WinampShuffle (toggle)', 'WinampVolumeDown',
    'WinampVolumeUp', 'EnableScreen(1-99)',
    'DisableScreen(1-99)', '$dll(name.dll,2,param1,param2)',
    'GPO(1-8,0/1)', 'GPOToggle(1-8)', 'SystemVolumeDown',
    'SystemVolumeMute', 'SystemVolumeUp',
    'GPOFlash(1-8,2)', 'Fan(1-3,0-255)', 'HTTPReq(URL)',
    'HTTPPost(URL,Key1=Data1,Key2=Data2,...)', 'ActionAfterSecs(Action, seconds)', 'ActionAndDisable(Action)', 'EnableAction(ActionIndex, enabled 1/0)',
    'ChangeColor(Red,Green,Blue)(0-255)', 'ShowScreen(2,10)', 'ShowTheme(2,10)', 'ReturnToPrevious()');
begin
  if aCol = ActionOperatorColumn then
  begin
    Editor := ActionsStringGrid.EditorByStyle(cbsPickList);
    TPickListCellEditor(Editor).Items.CommaText := '=,<,>,<=,>=,<>';
  end;
  if aCol = ActionCommandColumn then
  begin
    Editor := ActionsStringGrid.EditorByStyle(cbsPickList);
    TPickListCellEditor(Editor).Items.SetStrings(items);
    TPickListCellEditor(Editor).AutoComplete := true;
    TPickListCellEditor(Editor).AutoDropDown:=true;
  end;
  if aCol = ActionEnabledColumn then
  begin
    Editor := ActionsStringGrid.EditorByStyle(cbsPickList);
    TPickListCellEditor(Editor).Items.CommaText := 'True, False';
  end;
  if aCol = ActionModeColumn then
  begin
    Editor := ActionsStringGrid.EditorByStyle(cbsPickList);
    TPickListCellEditor(Editor).Items.CommaText := 'Auto,Number,Text';
  end;
  if (aRow = 0) or (aCol = 0) or (aCol = ActionLiveColumn) or
    (aCol = ActionStateColumn) then Editor := nil;
end;

procedure TSetupForm.ActionsStringGridMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  pnt: TPoint;
begin
  ActionsStringGrid.MouseToCell(X, Y, SourceCol, SourceRow);
  if SourceRow > 0 then ActionsStringGrid.Row := SourceRow;
  if button = mbRight then
  begin
    if GetCursorPos(pnt) then
    ActionsExportImportPoup.Popup(pnt.X, pnt.Y);
  end
  else if (SourceRow > 0) and (SourceCol = 0) then
    ActionsStringGrid.BeginDrag(False, 4);
end;

procedure TSetupForm.ActionsStringGridDragOver(Sender, Source: TObject; X,
  Y: Integer; State: TDragState; var Accept: Boolean);
  var
  CurrentCol, CurrentRow: integer;
begin
  ActionsStringGrid.MouseToCell(X, Y, CurrentCol, CurrentRow);
  Accept := (Sender = Source) and (SourceRow > 0) and (CurrentRow > 0);
end;

procedure TSetupForm.ActionsStringGridDragDrop(Sender, Source: TObject; X,
  Y: Integer);
var
  DestCol, DestRow: Integer;
begin
  ActionsStringGrid.MouseToCell(X, Y, DestCol, DestRow);
  if DestRow > 0 then MoveActionRow(SourceRow, DestRow);
end;

procedure TSetupForm.ActionsStringGridSelection(Sender: TObject; aCol, aRow: integer);
begin
  if (aRow > 0) and (aCol in [ActionVariableColumn, ActionOperatorColumn,
    ActionTargetColumn, ActionModeColumn, ActionCommandColumn, ActionEnabledColumn]) then
    ActionsStringGrid.Options := ActionsStringGrid.Options + [goEditing]
  else ActionsStringGrid.Options := ActionsStringGrid.Options - [goEditing];
  UpdateActionDetails;
  UpdateActionMoveButtons;
end;

procedure TSetupForm.ActionsStringGridPrepareCanvas(Sender: TObject; aCol, aRow: Integer;
  aState: TGridDrawState);
var StateText: String;
begin
  if (aRow = 0) or (gdSelected in aState) then Exit;
  if aCol = ActionLiveColumn then
  begin
    ActionsStringGrid.Canvas.Brush.Color := UiInfoSurface;
    ActionsStringGrid.Canvas.Font.Color := UiAccentText;
  end
  else if aCol = ActionStateColumn then
  begin
    StateText := ActionsStringGrid.Cells[aCol, aRow];
    if StateText = 'Met - just fired' then
    begin
      ActionsStringGrid.Canvas.Brush.Color := UiTriggeredSurface;
      ActionsStringGrid.Canvas.Font.Color := UiSuccessText;
      ActionsStringGrid.Canvas.Font.Style := [fsBold];
    end
    else if StateText = 'Cleared after firing' then
    begin
      ActionsStringGrid.Canvas.Brush.Color := UiWarningSurface;
      ActionsStringGrid.Canvas.Font.Color := UiWarningText;
      ActionsStringGrid.Canvas.Font.Style := [fsBold];
    end
    else if Pos('Error', StateText) > 0 then
    begin
      ActionsStringGrid.Canvas.Brush.Color := UiErrorSurface;
      ActionsStringGrid.Canvas.Font.Color := UiErrorText;
    end
    else if Pos('Met', StateText) > 0 then
    begin
      ActionsStringGrid.Canvas.Brush.Color := UiSuccessSurface;
      ActionsStringGrid.Canvas.Font.Color := UiSuccessText;
    end
    else
    begin
      ActionsStringGrid.Canvas.Brush.Color := UiNeutralSurface;
      ActionsStringGrid.Canvas.Font.Color := clGrayText;
    end;
  end;
end;

function TSetupForm.GridActionSignature(Row: Integer): String;
begin
  Result := ActionSignature(ActionsStringGrid.Cells[ActionVariableColumn, Row],
    ActionOperatorCode(ActionsStringGrid.Cells[ActionOperatorColumn, Row]),
    ActionsStringGrid.Cells[ActionTargetColumn, Row], ActionsStringGrid.Cells[ActionCommandColumn, Row],
    ActionsStringGrid.Cells[ActionModeColumn, Row]);
end;

procedure TSetupForm.UpdateActionDetails;
var Row: Integer; Evaluation: TActionEvaluation;
begin
  if not Assigned(ActionDetailsLabel) or not Assigned(ActionsStringGrid) then Exit;
  Row := ActionsStringGrid.Row;
  if (Row < 1) or (Row > MaxActions) or (Row >= ActionsStringGrid.RowCount) then
  begin
    ActionDetailsLabel.Caption := 'Select a rule to inspect its evaluated value.';
    Exit;
  end;
  Evaluation := ActionMonitor[Row];
  if Evaluation.Error <> '' then
    ActionDetailsLabel.Caption := Format('Rule %d - %s', [Row, Evaluation.Error])
  else if Evaluation.Evaluated then
  begin
    ActionDetailsLabel.Caption := Format('Rule %d - %s comparison: actual "%s" %s target "%s"',
      [Row, Evaluation.ModeUsed, Evaluation.Value, ActionsStringGrid.Cells[ActionOperatorColumn, Row],
      ActionsStringGrid.Cells[ActionTargetColumn, Row]]);
    if Evaluation.Matched then ActionDetailsLabel.Caption := ActionDetailsLabel.Caption + ' | Met'
    else ActionDetailsLabel.Caption := ActionDetailsLabel.Caption + ' | Not met';
    if Evaluation.LastFired > 0 then ActionDetailsLabel.Caption := ActionDetailsLabel.Caption +
      ' | Last fired ' + FormatDateTime('hh:nn:ss', Evaluation.LastFired);
  end
  else ActionDetailsLabel.Caption := 'Enter a variable, comparison and action to evaluate this rule.';
  ActionDetailsLabel.Hint := ActionDetailsLabel.Caption;
end;

procedure TSetupForm.RefreshActionMonitor(const AppliedResults: TActionEvaluations; Executing: Boolean);
var
  Row: Integer;
  Evaluation: TActionEvaluation;
  Signature, Variable, Code, Value, Diagnostic, StateText: String;
  Applied, Enabled: Boolean;
  procedure SetCell(Column: Integer; const Text: String);
  begin
    if ActionsStringGrid.Cells[Column, Row] <> Text then ActionsStringGrid.Cells[Column, Row] := Text;
  end;
begin
  if not Visible or (MainPageControl.ActivePage <> ActionsTabSheet) then Exit;
  {$IFNDEF STANDALONESETUP}
  if not Assigned(LCDSmartieDisplayForm.Data) then Exit;
  for Row := 1 to Min(MaxActions, ActionsStringGrid.RowCount - 1) do
  begin
    Evaluation := Default(TActionEvaluation);
    Variable := ActionsStringGrid.Cells[ActionVariableColumn, Row];
    Code := ActionOperatorCode(ActionsStringGrid.Cells[ActionOperatorColumn, Row]);
    Signature := GridActionSignature(Row);
    Enabled := not SameText(ActionsStringGrid.Cells[ActionEnabledColumn, Row], 'False');
    Applied := Executing and (Row <= config.totalactions) and
      (AppliedResults[Row].Signature = Signature) and
      SameText(ActionsStringGrid.Cells[ActionEnabledColumn, Row], config.actionsArray[Row, 5]);
    if (Variable = '') or (Code = '') then
      StateText := 'Incomplete'
    else
    begin
      if Applied and AppliedResults[Row].Evaluated then Evaluation := AppliedResults[Row]
      else
      begin
        LCDSmartieDisplayForm.Data.EvaluateActionValue(Variable, True, Value, Diagnostic);
        if Diagnostic <> '' then
        begin
          Evaluation.Evaluated := True;
          Evaluation.Value := Value;
          Evaluation.Error := Diagnostic;
        end
        else CompareActionValues(Value, ActionsStringGrid.Cells[ActionTargetColumn, Row],
          Code, ActionsStringGrid.Cells[ActionModeColumn, Row], Evaluation);
      end;
      if Evaluation.Error <> '' then StateText := 'Error'
      else if not Enabled then StateText := 'Disabled'
      else if Applied and (Evaluation.LastFired > 0) and (SecondsBetween(Now, Evaluation.LastFired) < 5) then
      begin
        if Evaluation.Matched then StateText := 'Met - just fired'
        else StateText := 'Cleared after firing';
      end
      else if Evaluation.Matched then StateText := 'Met (' + Evaluation.ModeUsed + ')'
      else StateText := 'Not met (' + Evaluation.ModeUsed + ')';
      if Executing and not Applied and Enabled and (Evaluation.Error = '') then StateText := 'Draft: ' + StateText;
    end;
    ActionMonitor[Row] := Evaluation;
    if Evaluation.Error <> '' then SetCell(ActionLiveColumn, Evaluation.Error)
    else SetCell(ActionLiveColumn, Evaluation.Value);
    SetCell(ActionStateColumn, StateText);
  end;
  UpdateActionDetails;
  {$ENDIF}
end;

procedure TSetupForm.SyncAppliedActionEnabled(Index: Integer; const Previous, Current: String);
begin
  if (Index < 1) or (Index >= ActionsStringGrid.RowCount) then Exit;
  if (GridActionSignature(Index) = ActionSignature(config.actionsArray[Index, 1],
      config.actionsArray[Index, 2], config.actionsArray[Index, 3], config.actionsArray[Index, 4],
      config.actionsArray[Index, 6])) and
    SameText(ActionsStringGrid.Cells[ActionEnabledColumn, Index], Previous) then
    ActionsStringGrid.Cells[ActionEnabledColumn, Index] := Current;
end;

procedure TSetupForm.BitBtn4Click(Sender: TObject);
begin
  {$IFDEF STANDALONESETUP}
  ConfigFileName := '';
  FormShow(Sender);
  {$ENDIF}
end;

procedure TSetupForm.BoincPasswordEditChange(Sender: TObject);
begin
  if FLoadingBoinc or not Assigned(FDraftConfig) or
    (BoincServerIndexComboBox.ItemIndex < 0) or (BoincServerIndexComboBox.ItemIndex >= MaxBoincAccounts) then Exit;
  FDraftConfig.boincAccount[BoincServerIndexComboBox.ItemIndex+1].password := BoincPasswordEdit.Text;
end;

procedure TSetupForm.BoincServerEditChange(Sender: TObject);
begin
  if FLoadingBoinc or not Assigned(FDraftConfig) or
    (BoincServerIndexComboBox.ItemIndex < 0) or (BoincServerIndexComboBox.ItemIndex >= MaxBoincAccounts) then Exit;
  FDraftConfig.boincAccount[BoincServerIndexComboBox.ItemIndex+1].server := BoincServerEdit.Text;
end;

procedure TSetupForm.BoincServerIndexComboBoxChange(Sender: TObject);
begin
  if not Assigned(FDraftConfig) or (BoincServerIndexComboBox.ItemIndex < 0) or
    (BoincServerIndexComboBox.ItemIndex >= MaxBoincAccounts) then Exit;
  FLoadingBoinc := True;
  try
    BoincServerEdit.Text := FDraftConfig.boincAccount[BoincServerIndexComboBox.ItemIndex+1].server;
    BoincUserNameEdit.Text := FDraftConfig.boincAccount[BoincServerIndexComboBox.ItemIndex+1].user;
    BoincPasswordEdit.Text := FDraftConfig.boincAccount[BoincServerIndexComboBox.ItemIndex+1].password;
  finally FLoadingBoinc := False; end;
end;

procedure TSetupForm.BoincUserNameEditChange(Sender: TObject);
begin
  if FLoadingBoinc or not Assigned(FDraftConfig) or
    (BoincServerIndexComboBox.ItemIndex < 0) or (BoincServerIndexComboBox.ItemIndex >= MaxBoincAccounts) then Exit;
  FDraftConfig.boincAccount[BoincServerIndexComboBox.ItemIndex+1].user := BoincUserNameEdit.Text;
end;

//////////// LIST COM PORTS BUTTON ///////////////////

procedure TSetupForm.ComPortsButtonClick(Sender: TObject);
var
  DeviceBuffer: array of WideChar;
  DeviceName: PWideChar;
  Name: string;
  SerialPorts, ParallelPorts: TStringList;
  Count, ErrorCode: DWORD;
  PortNumber: Integer;
begin
  SerialPorts := TStringList.Create;
  ParallelPorts := TStringList.Create;
  try
    SetLength(DeviceBuffer, 4096);
    repeat
      Count := QueryDosDeviceW(nil, @DeviceBuffer[0], Length(DeviceBuffer));
      if Count <> 0 then
        Break;
      ErrorCode := GetLastError;
      if ErrorCode <> ERROR_INSUFFICIENT_BUFFER then
      begin
        ShowMessage('Unable to list ports. Windows error ' +
          IntToStr(ErrorCode) + ': ' + SysErrorMessage(ErrorCode));
        Exit;
      end;
      SetLength(DeviceBuffer, Length(DeviceBuffer) * 2);
    until False;

    SerialPorts.Sorted := True;
    SerialPorts.Duplicates := dupIgnore;
    ParallelPorts.Sorted := True;
    ParallelPorts.Duplicates := dupIgnore;
    DeviceName := @DeviceBuffer[0];
    while DeviceName^ <> #0 do
    begin
      Name := UpperCase(UTF8Encode(WideString(DeviceName)));
      if TryStrToInt(Copy(Name, 4, MaxInt), PortNumber) and
        (PortNumber > 0) and (Copy(Name, 4, MaxInt) = IntToStr(PortNumber)) then
      begin
        if Copy(Name, 1, 3) = 'COM' then
          SerialPorts.Add(Name)
        else if Copy(Name, 1, 3) = 'LPT' then
          ParallelPorts.Add(Name);
      end;
      Inc(DeviceName, Length(WideString(DeviceName)) + 1);
    end;

    if SerialPorts.Count = 0 then
      SerialPorts.Add('No COM ports found.');
    if ParallelPorts.Count = 0 then
      ParallelPorts.Add('No LPT ports found.');
    ShowMessage('Serial ports:' + LineEnding + SerialPorts.Text +
      LineEnding + 'Parallel ports:' + LineEnding + ParallelPorts.Text);
  finally
    ParallelPorts.Free;
    SerialPorts.Free;
  end;
end;

procedure TSetupForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
var
  Line: Integer;
begin
  if Assigned(FToolsPanel) then FToolsPanel.Deactivate;
  if Assigned(PreviewTimer) then PreviewTimer.Enabled := False;
  if Assigned(PerfSampleTimer) then PerfSampleTimer.Enabled := False;
  if Assigned(PluginStatusTimer) then PluginStatusTimer.Enabled := False;
  if not Assigned(config) then Exit;
  CaptureWindowBounds(Self, config.SettingsFormPosLeft, config.SettingsFormPosTop,
    config.SettingsFormPosWidth, config.SettingsFormPosHeight);
  for Line := 1 to MaxLines do
    if Assigned(FormEditArray[Line]) and FormEditArray[Line].Visible then
      CaptureWindowBounds(FormEditArray[Line], config.EditFormPosLeft, config.EditFormPosTop,
        config.EditFormPosWidth, config.EditFormPosHeight);
  if CCharDefForm <> nil then
  begin
    CCharDefForm.Close;
    CCharDefForm.Free;
    CCharDefForm := nil;
  end;
  {$IFDEF STANDALONESETUP}
  config.Free;
  config := nil;
  {$ENDIF}
end;

procedure TSetupForm.DisplayPluginListChange(Sender: TObject);
var Index: Integer;
begin
  if LoadingDrivers or not Assigned(DraftDriverParameters) then Exit;
  RememberDriverParameters(DraftDriverParameters, EditingDriverName, ParametersEdit.Text);
  EditingDriverName := SelectedDriverName;
  if EditingDriverName <> '' then
  begin
    FDriverHintPending := FLoadingSetup;
    if not FDriverHintPending then LoadHint(DLLPath + EditingDriverName);
    Index := DraftDriverParameters.IndexOfName(EditingDriverName);
    if Index >= 0 then ParametersEdit.Text := DraftDriverParameters.ValueFromIndex[Index];
  end
  else
  begin
    FDriverHintPending := False;
    UsageLabel.Caption := 'no parameters';
    IDLabel.Caption := '';
    ParametersEdit.Text := '';
  end;
  LayoutLCDConnection;
end;

procedure TSetupForm.LCDSizeComboBoxChange(Sender: TObject);
begin
  if LCDSizeComboBox.ItemIndex < 0 then LCDSizeComboBox.ItemIndex := 0;

  if ScreenSizes[LCDSizeComboBox.ItemIndex+1].XSize = 0 then
  begin
    LineCount := CustomLinesSizeEdit.Value;
    CustomLinesSizeEdit.Enabled := true;
    CustomCharsSizeEdit.Enabled := true;
  end else
  begin
    LineCount := ScreenSizes[LCDSizeComboBox.ItemIndex+1].YSize;
    CustomLinesSizeEdit.Enabled := false;
    CustomCharsSizeEdit.Enabled := false;
  end;

  LineCount := EnsureRange(LineCount, 1, MaxLines);
  if Assigned(LCDCustomSizeHint) then
  begin
    if ScreenSizes[LCDSizeComboBox.ItemIndex + 1].XSize = 0 then
      LCDCustomSizeHint.Caption := Format('%d rows x %d characters',
        [LineCount, EnsureRange(CustomCharsSizeEdit.Value, 1, MaxCols)])
    else
      LCDCustomSizeHint.Caption := Format('%d rows x %d characters',
        [LineCount, ScreenSizes[LCDSizeComboBox.ItemIndex + 1].XSize]);
    LCDRowsLabel.Enabled := CustomLinesSizeEdit.Enabled;
    LCDColumnsLabel.Enabled := CustomCharsSizeEdit.Enabled;
    LCDLimitsLabel.Caption := Format('Custom limits: 1-%d rows, 1-%d characters per row',
      [MaxLines, MaxCols]);
  end;
  RefreshScreenLineControls;
  LayoutOtherTabs;
end;

// Multi instance manager
procedure TSetupForm.MiConfigsListBoxClick(Sender: TObject);
begin
  MiConfigNameEdit.Text := ExtractFileName(MiConfigsListBox.FileName);
end;

procedure TSetupForm.MiConfigsLoadBitBtnClick(Sender: TObject);
begin
  {$IFDEF STANDALONESETUP}
  if MiConfigNameEdit.Text <> '' then
  begin
    ConfigFileName := MiConfigNameEdit.Text;
    FormShow(Sender);
  end;
  {$ENDIF}
end;

procedure TSetupForm.MiConfigsRefreshBitBtnClick(Sender: TObject);
var
  sCurrentDir: string;
begin
  // awkward shi as refresh doesnt just refresh the list
  sCurrentDir := MiConfigsListBox.Directory;
  MiConfigsListBox.Directory := '..';
  MiConfigsListBox.Directory := sCurrentDir;
  MiConfigsListBox.Refresh;
end;

procedure TSetupForm.MiConfigsTabSheetShow(Sender: TObject);
begin
  MiConfigsRefreshBitBtnClick(Sender);
end;

procedure TSetupForm.MiCopyConfigBitBtnClick(Sender: TObject);
var
  NewConfigFileName: string;
  len: integer;
  ext: string;
begin
  if MiConfigsListBox.FileName = '' then
    Exit;

  if MiConfigNameEdit.Text = '' then
  begin
    ShowMessage('Configuration file name is empty. Type a new name');
    Exit;
  end;

  len := length(MiConfigNameEdit.Text);
  ext := copy(MiConfigNameEdit.Text, len - 3, 4);
  if (ext = '.ini') then
    NewConfigFileName := ExtractFilePath(application.exename) + MiConfigNameEdit.Text
  else
    NewConfigFileName := ExtractFilePath(application.exename) +
      MiConfigNameEdit.Text + '.ini';

  if FileExists(NewConfigFileName) then
  begin
    ShowMessage('Configuration file (' + NewConfigFileName +
      ') already exists. Choose another name');
    Exit;
  end;

  CopyFile(PChar(MiConfigsListBox.FileName), PChar(NewConfigFileName), True);
  MiConfigsRefreshBitBtnClick(Sender);
end;

// create a new smartie program directory
// I tried to keep this as self contained as possible
procedure TSetupForm.InvertButtonClick(Sender: TObject);
var
  i: integer;
begin
   {$IFDEF STANDALONESETUP}
  for i := 0 to FileSelectList.Count -1 do
    FileSelectList.Checked[i] := not FileSelectList.Checked[i];
   {$ENDIF}
end;

procedure TSetupForm.SelectAllButtonClick(Sender: TObject);
var
  i: integer;
begin
  {$IFDEF STANDALONESETUP}
  for i := 0 to FileSelectList.Count -1 do
    FileSelectList.Checked[i] := true;
  {$ENDIF}
end;

procedure TSetupForm.MiCreateNewProgDirButton1Click(Sender: TObject);
{$IFDEF STANDALONESETUP}
var
  NewDir: string;
  CopyList, CopyPlugins, CopyRootFiles, TmpList: TStringList;
  selectionform: TForm;
  OkButton, CancelButton, SelectAllButton, InvertButton: TButton;
  i, j: integer;
  NewConfig: TConfig;
  selectdir: TSelectDirectoryDialog;
begin

  selectdir := TSelectDirectoryDialog.Create(nil);
  selectdir.Title := 'Select or create new folder';
  selectdir.InitialDir:='.';
  selectdir.Options:=[ofOldStyleDialog, ofCreatePrompt, ofEnableSizing];
  if not selectdir.Execute then
      Exit;
  NewDir := selectdir.FileName;
  selectdir.Free;

  selectionform := TForm.Create(nil);
  RestoreWindowBounds(selectionform, Self, config.CopyFilesFormLeft,
    config.CopyFilesFormTop, 395, 300);
  selectionform.BorderStyle := bsDialog;

  // buttons
  SelectAllButton := TButton.create(selectionform);
  SelectAllButton.Caption := 'Select all';
  SelectAllButton.SetBounds(310, 140, 75, 30);
  SelectAllButton.Parent := selectionform;
  SelectAllButton.OnClick := SelectAllButtonClick;

  InvertButton := TButton.create(selectionform);
  InvertButton.Caption := 'Invert';
  InvertButton.SetBounds(310, 180, 75, 30);
  InvertButton.Parent := selectionform;
  InvertButton.OnClick := InvertButtonClick;

  OkButton := TButton.create(selectionform);
  OkButton.Caption := 'Ok';
  OkButton.SetBounds(310, 220, 75, 30);
  OkButton.Parent := selectionform;
  OkButton.ModalResult := mrOK;

  CancelButton := TButton.create(selectionform);
  CancelButton.Caption := 'Cancel';
  CancelButton.SetBounds(310, 260, 75, 30);
  CancelButton.Parent := selectionform;
  CancelButton.ModalResult := mrCancel;

  FileSelectList := TCheckListBox.Create(selectionform);
  FileSelectList.SetBounds(0, 0, 300, 300);
  FileSelectList.Parent := selectionform;

  TmpList := TStringlist.Create;
  FindAllFiles(TmpList, 'plugins', '*', false);

  FileSelectList.Clear;
  for i := 0 to TmpList.Count - 1 do
  begin
    FileSelectList.AddItem(ExtractFileName(TmpList[i]), nil);
  end;

  selectionform.Caption := 'Select plugins to copy';
  StyleNativeSections(selectionform);
  selectionform.ShowModal;
  CaptureWindowPosition(selectionform, config.CopyFilesFormLeft, config.CopyFilesFormTop);

  if (selectionform.ModalResult = mrCancel) then
  begin
    TmpList.Free;
    FileSelectList.Free;
    selectionform.Free;
    Exit;
  end;

  CopyPlugins := TStringlist.Create;
  for i := 0 to FileSelectList.Count -1 do
  begin
    if FileSelectList.Checked[i] then
       CopyPlugins.Add(FileSelectList.Items[i]);
  end;

  // next window
  TmpList.Clear;
  FindAllFiles(TmpList, '.', '*', false);

  FileSelectList.Clear;
  for i := 0 to TmpList.Count - 1 do
  begin
    FileSelectList.AddItem(ExtractFileName(TmpList[i]), nil);
  end;

  selectionform.Caption := 'Select other files to copy';
  selectionform.ShowModal;
  CaptureWindowPosition(selectionform, config.CopyFilesFormLeft, config.CopyFilesFormTop);

  if (selectionform.ModalResult = mrCancel) then
  begin // user has canceled the operation
    TmpList.Free;
    FileSelectList.Free;
    selectionform.Free;
    Exit;
  end;

  CopyRootFiles := TStringlist.Create;
  for i := 0 to FileSelectList.Count -1 do
  begin
    if FileSelectList.Checked[i] then
       CopyRootFiles.Add(FileSelectList.Items[i]);
  end;

  FileSelectList.Free;
  TmpList.Clear;

  // copy root files and create root dirs
  CopyList := TStringlist.Create;
  CopyList.AddCommaText('DNBridge.dll, LCDSmartie.exe, LCDSmartie.exe.config, LegacyLoader.exe, PluginHost32.exe, PluginHost32.exe.config, PluginHost64.exe, PluginHost64.exe.config');

  for i := 0 to CopyRootFiles.Count -1 do
    CopyList.Add(CopyRootFiles[i]);

  createdir(NewDir);
  createdir(NewDir+'\cache');
  createdir(NewDir+'\displays');
  createdir(NewDir+'\images');
  createdir(NewDir+'\openssl');
  createdir(NewDir+'\plugins');

  for i := 0 to CopyList.Count -1 do
  begin
    CopyingFileLabel.Caption := 'Copying: '+ExtractFileName(CopyList[i]);
    CopyingFileLabel.Repaint;
    copyfile(pchar(CopyList[i]), pchar(NewDir +'\'+CopyList[i]), false);
  end;

  // The host-specific managed bridge and redistributable DLLs must remain
  // together in their architecture directories.
  if DirectoryExists('PluginBridge') then
  begin
    ForceDirectories(NewDir+'\PluginBridge\x86');
    ForceDirectories(NewDir+'\PluginBridge\x64');
    CopyList.Clear;
    FindAllFiles(CopyList, 'PluginBridge', '*', True);
    for i := 0 to CopyList.Count - 1 do
    begin
      ForceDirectories(ExtractFilePath(NewDir+'\'+CopyList[i]));
      CopyFile(PChar(CopyList[i]), PChar(NewDir+'\'+CopyList[i]), False);
    end;
  end;

  // copy displays dir
  CopyList.Clear;
  FindAllFiles(CopyList, 'displays', '*', false);
  for i := 0 to CopyList.Count -1 do
  begin
    CopyingFileLabel.Caption := 'Copying: '+ExtractFileName(CopyList[i]);
    CopyingFileLabel.Repaint;
    copyfile(pchar(CopyList[i]), pchar(NewDir +'\'+CopyList[i]), false);
  end;

  // copy openssl dir
  CopyList.Clear;
  FindAllFiles(CopyList, 'openssl', '*', false);
  for i := 0 to CopyList.Count -1 do
  begin
    CopyingFileLabel.Caption := 'Copying: '+ExtractFileName(CopyList[i]);
    CopyingFileLabel.Repaint;
    copyfile(pchar(CopyList[i]), pchar(NewDir +'\'+CopyList[i]), false);
  end;

  // images dir is different, theres also subdirs
  CopyList.Clear;
  FindAllFiles(CopyList, 'images', '*', false);
  for i := 0 to CopyList.Count -1 do
  begin
    CopyingFileLabel.Caption := 'Copying: '+ExtractFileName(CopyList[i]);
    CopyingFileLabel.Repaint;
    copyfile(pchar(CopyList[i]), pchar(NewDir+'\'+CopyList[i]), false);
  end;

  FindAllDirectories(TmpList, 'images', false);
  for i := 0 to TmpList.Count -1 do
  begin
    CopyList.Clear;
    createdir(NewDir+'\'+TmpList[i]);
    FindAllFiles(CopyList, TmpList[i], '*', false);
    for j := 0 to CopyList.Count -1 do
    begin
      CopyingFileLabel.Caption := 'Copying: '+ExtractFileName(CopyList[i]);
      CopyingFileLabel.Repaint;
      copyfile(pchar(CopyList[j]), pchar(NewDir +'\'+CopyList[j]), false);
    end;
  end;

  // copy plugins
  CopyList.Clear;
  for i := 0 to CopyPlugins.Count -1 do
    CopyList.Add(CopyPlugins[i]);
  for i := 0 to CopyList.Count -1 do
  begin
    CopyingFileLabel.Caption := 'Copying: '+ExtractFileName(CopyList[i]);
    CopyingFileLabel.Repaint;
    copyfile(pchar('plugins\'+CopyList[i]), pchar(NewDir+'\plugins\'+CopyList[i]), false);
  end;
  CopyingFileLabel.Caption := 'Copying config';

  // copy config
  if MiCopyToNewRadioButton.Checked then
  begin
    if not ApplySettings(False) then Exit;
    CopyFile(pchar(config.filename), pchar(NewDir+'\config.ini'), false);
  end
  else
  begin
    NewConfig := TConfig.Create(NewDir+'\config.ini');
    try
      NewConfig.CreateDefaults;
    finally
      NewConfig.Free;
    end;
  end;

  CopyingFileLabel.Caption := 'Done';
{$ELSE}
begin
{$ENDIF}
end;

procedure TSetupForm.MiDeleteBitBtnClick(Sender: TObject);
var
  filename: string;
begin
  if MiConfigsListBox.FileName = '' then
    Exit;

  filename := MiConfigsListBox.FileName;

  case QuestionDlg('Delete Config?', 'Sure to delete' + sLineBreak +
      filename, mtInformation, [mrYes, 'Yes', mrNo,
      'No', 'IsDefault'], '') of
    mrYes: DeleteFile(filename);
  end;
  MiConfigsRefreshBitBtnClick(Sender);
end;

procedure TSetupForm.MiNewConfigBitBtnClick(Sender: TObject);
var
  NewConfig: TConfig;
  NewConfigFileName: string;
  len: integer;
  ext: string;
begin
  if MiConfigNameEdit.Text = '' then
  begin
    ShowMessage('Configuration file name is empty. Type a new name');
    Exit;
  end;

  len := length(MiConfigNameEdit.Text);
  ext := copy(MiConfigNameEdit.Text, len - 3, 4);
  if (ext = '.ini') then
    NewConfigFileName := ExtractFilePath(application.exename) + MiConfigNameEdit.Text
  else
    NewConfigFileName := ExtractFilePath(application.exename) +
      MiConfigNameEdit.Text + '.ini';

  if FileExists(NewConfigFileName) then
  begin
    ShowMessage('Configuration file (' + NewConfigFileName +
      ') already exists. Choose another name');
    Exit;
  end;

  NewConfig := TConfig.Create(NewConfigFileName);
  try
    try
      NewConfig.CreateDefaults;
    except
      on E: Exception do
        ShowMessage('Could not create ' + NewConfigFileName + LineEnding + E.Message);
    end;
  finally
    NewConfig.Free;
  end;
  MiConfigsRefreshBitBtnClick(Sender);
end;

// EnumWindows() callback function. Enumerates windows until function returns false
function EnumWindowsProc(WHandle: HWND; LParM: LParam): longbool; stdcall;
{$IFDEF STANDALONESETUP}
var
  Title: array[0..128] of char;
  sTitle: string;
  pid: DWORD;
  ProcessesListLen: integer;
  Style: Long;
begin
  Result:=True;
  GetWindowText(wHandle, Title,128);
  GetWindowThreadProcessId( wHandle, &pid);
  sTitle:=Title;
  if (pid = LParM) then
  begin
    Style:= GetWindowLong(wHandle, GWL_STYLE);
    if (IsWindowVisible(wHandle) and IsWindow(wHandle)) or (Style = $06C80000) then
    begin
      ProcessesListLen := Length(ProcessesList);
      setLength(ProcessesList, ProcessesListLen + 1);
      ProcessesList[ProcessesListLen].WindowTitle := sTitle;
      ProcessesList[ProcessesListLen].Pid := pid;
      Result := false;
    end;
  end;
{$ELSE}
begin
{$ENDIF}
end;

procedure TSetupForm.MiRiRefreshBitBtnClick(Sender: TObject);
{$IFDEF STANDALONESETUP}
var
  ProcessLoop: BOOL;
  ProcessSnapshotHandle: THandle;
  ProcessEntry32: TProcessEntry32;
  i: integer;
begin
  ProcessSnapshotHandle := CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
  ProcessEntry32.dwSize := SizeOf(ProcessEntry32);
  ProcessLoop := Process32First(ProcessSnapshotHandle, ProcessEntry32);

  setLength(ProcessesList, 0);

  while Integer(ProcessLoop) <> 0 do
  begin
    if ProcessEntry32.szExeFile = 'LCDSmartie.exe' then
    begin

      EnumWindows(@EnumWindowsProc, ProcessEntry32.th32ProcessID);
    end;
    ProcessLoop := Process32Next(ProcessSnapshotHandle, ProcessEntry32);
  end;

  MiRunningInstancesListGrid.Clear;
  MiRunningInstancesListGrid.colcount := 2;
  MiRunningInstancesListGrid.rowcount := 1;
  MiRunningInstancesListGrid.FixedRows := 1;
  MiRunningInstancesListGrid.ColWidths[0] := 185;
  MiRunningInstancesListGrid.ColWidths[1] := 50;

  MiRunningInstancesListGrid.Cells[0, 0] := 'Window Title';
  MiRunningInstancesListGrid.Cells[1, 0] := 'PID';

  for i := 0 to Length(ProcessesList) -1 do
  begin
    MiRunningInstancesListGrid.RowCount := MiRunningInstancesListGrid.RowCount + 1;
    MiRunningInstancesListGrid.Cells[0, MiRunningInstancesListGrid.RowCount-1] := ProcessesList[i].WindowTitle;
    MiRunningInstancesListGrid.Cells[1, MiRunningInstancesListGrid.RowCount-1] := inttostr(ProcessesList[i].Pid);
  end;
{$ELSE}
begin
{$ENDIF}
end;

procedure TSetupForm.MiRiStopInstanceBitBtnClick(Sender: TObject);
{$IFDEF STANDALONESETUP}
var
  pid: integer;
  hnd: THandle;
begin
  pid := StrToInt(MiRunningInstancesListGrid.Cells[1, MiRunningInstancesListGrid.Row]);

  hnd := OpenProcess(PROCESS_TERMINATE, False, pid);
  if hnd > 0 then
    try
      Win32Check(TerminateProcess(hnd, 0));
    finally
      CloseHandle(hnd);
    end;
  MiRiRefreshBitBtnClick(Sender);
{$ELSE}
begin
{$ENDIF}
end;

procedure TSetupForm.MiRunningProcessesTabSheetShow(Sender: TObject);
begin
  MiRiRefreshBitBtnClick(Sender);
end;

procedure TSetupForm.MiStartupItemAddBitBtnClick(Sender: TObject);
{$IFDEF STANDALONESETUP}
var
  sParameters: string;
  pos: integer;
begin
  if (config.bAutoStartHide) then
    sParameters := '-hide ';

  sParameters := sParameters + '-config '+ '"' + config.filename + '"';
  pos := 1;
  CreateShortcut('LCD Smartie '+ExtractSubstr(ExtractFileName(ConfigFileName), pos, ['.']), ExtractFilePath(Application.ExeName)+'LCDSmartie.exe' , sParameters, False);
  MiStartupItemsRefreshBitBtnClick(Sender);
{$ELSE}
begin
{$ENDIF}
end;

procedure TSetupForm.MiStartupItemRemoveBitBtnClick(Sender: TObject);
var
  i: integer;
  empty: string;
begin
  for i := 0 to MiStartupItemsCheckListBox.Count - 1 do
  begin
    if MiStartupItemsCheckListBox.Checked[i] then
    begin
      CreateShortcut(MiStartupItemsCheckListBox.Items[i], empty, empty, True);
    end;
  end;
  MiStartupItemsRefreshBitBtnClick(Sender);
end;

procedure TSetupForm.MiStartupItemsLaunchBitBtnClick(Sender: TObject);
var
  R: TRegistry;
  Dir: string;
  i: integer;
begin
  R := TRegistry.Create(KEY_READ);
  R.RootKey := HKEY_CURRENT_USER;
  R.OpenKeyReadOnly('Software\MicroSoft\Windows\CurrentVersion\Explorer\Shell Folders\');
  Dir := R.ReadString('Startup');

  for i := 0 to MiStartupItemsCheckListBox.Count - 1 do
  begin
    if MiStartupItemsCheckListBox.Checked[i] then
    begin
      ShellExecute(Handle, 'open',
        PChar(Dir + '\' + MiStartupItemsCheckListBox.Items[i] + '.lnk'), '',
        PChar(ExtractFilePath(Application.ExeName)), SW_SHOWNORMAL);
    end;
  end;

  R.Free;
end;

procedure TSetupForm.MiStartupItemsRefreshBitBtnClick(Sender: TObject);
var
  R: TRegistry;
  Dir: string;
  Items: TStringList;
  i: integer;
begin
  R := TRegistry.Create(KEY_READ);
  R.RootKey := HKEY_CURRENT_USER;
  R.OpenKeyReadOnly('Software\MicroSoft\Windows\CurrentVersion\Explorer\Shell Folders\');
  Dir := R.ReadString('Startup');
  Items := TStringList.Create;
  FindAllFiles(Items, Dir, 'LCD Smartie*.lnk', False);
  MiStartupItemsCheckListBox.Clear;
  for i := 0 to Items.Count - 1 do
  begin
    MiStartupItemsCheckListBox.AddItem(ExtractFileNameOnly(
      ExtractFileName(Items[i])), nil);
  end;
  Items.Free;
  R.Free;
end;

procedure TSetupForm.MiStartupItemsTabSheetShow(Sender: TObject);
begin
  MiStartupItemsRefreshBitBtnClick(Sender);
end;

procedure TSetupForm.RssPageChange(Sender: TObject);
var
  feeditem: string;
begin
  if RSSAddressTMemoEdit.Text <> '' then
  begin
    case RssTypeComboBox.ItemIndex of
      0: feeditem := 't';
      1: feeditem := 'd';
      2: feeditem := 'b';
    end;
    VariableEdit.Text := '$Rss(' + RSSAddressTMemoEdit.Text + ',' + feeditem + ',' +
      IntToStr(RssItemNumSpinEdit.Value) + ',' + IntToStr(RssMaxFreqSpinedit.Value) + ')';
  end;
end;
////// end multi instance manager

procedure TSetupForm.SaveScreen(scr: integer);
var
  loop: integer;
begin
  if (scr < 1) or (scr > MaxScreens) then Exit;
  FDraftConfig.screen[scr].Name := Trim(ScreenNameEdit.Text);
  SaveThemeName;
  for loop := 1 to MaxLines do
  begin
    FDraftConfig.screen[scr].line[loop].Text := LineEditArray[loop].Text;
    FDraftConfig.screen[scr].line[loop].center := AlignmentMode[loop] = laCenter;
    FDraftConfig.screen[scr].line[loop].noscroll := OverflowMode[loop] <> loScroll;
    FDraftConfig.screen[scr].line[loop].contNextLine := OverflowMode[loop] = loContinue;
  end;

  if FDraftConfig.screen[scr].settings.Enabled <> ScreenEnabledCheckBox.Checked then
    FDraftEnabledTouched[scr] := True;
  FDraftConfig.screen[scr].settings.Enabled := ScreenEnabledCheckBox.Checked;
  try
    FDraftConfig.screen[scr].settings.theme := ThemeNumberSpinEdit.Value - 1;
  except
    FDraftConfig.screen[scr].settings.theme := 0;
  end;
  try
    FDraftConfig.screen[scr].settings.showTime := TimeToShowSpinEdit.Value;
  except
    FDraftConfig.screen[scr].settings.showTime := 10;
  end;
  FDraftConfig.screen[scr].settings.bSticky := StickyCheckbox.Checked;

{$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.ResetScrollPositions();
{$ENDIF}

  FDraftConfig.screen[scr].settings.TransitionStyle :=
    TTransitionStyle(TransitionStyleComboBox.ItemIndex);
  FDraftConfig.screen[scr].settings.TransitionTime := TransitionTimeSpinEdit.Value;
end;

function CustomGlyphCommand(Slot: Integer; const Glyph: TCustomArray): String;
var
  Row: Integer;
begin
  Result := '$CustomChar(' + IntToStr(Slot);
  for Row := Low(Glyph) to High(Glyph) do
    Result := Result + ',' + IntToStr(Glyph[Row]);
  Result := Result + ')';
end;

function CustomStringToCustomArray(const Definition: String): TCustomArray;
var
  Slot: Integer;
begin
  if not TryParseCustomGlyphDefinition(Definition, Slot, Result) then
    Result := Default(TCustomArray);
end;

procedure TSetupForm.LoadScreen(scr: integer);
var
  ascreen: TScreen;
  loop: integer;
begin
  ascreen := FDraftConfig.screen[scr];
  ScreenEnabledCheckBox.Checked := ascreen.settings.Enabled;
  FLoadingScreenNames := True;
  try
    ScreenNameEdit.Text := ascreen.Name;
    ThemeNumberSpinEdit.Value := EnsureRange(ascreen.settings.theme + 1, 1, MaxThemes);
    FEditingThemeNumber := ThemeNumberSpinEdit.Value;
    ThemeNameEdit.Text := FDraftConfig.ThemeName(FEditingThemeNumber);
  finally FLoadingScreenNames := False; end;
  TimeToShowSpinEdit.Value := ascreen.settings.showTime;
  StickyCheckbox.Checked := ascreen.settings.bSticky;
  TimeToShowSpinEdit.Enabled := not ascreen.settings.bSticky;

  LastScreenLine := 1;
  setupbutton := LastScreenLine;
  UpdateQuickTarget;
  GameServerEdit.Text := FDraftConfig.gameServer[scr, 1];

  ascreen := FDraftConfig.screen[scr];

  if assigned(CCharDefForm) then
  begin
    CCharDefForm.ShowScreenNumber(scr);
    for loop := 1 to 8 do
      CCharDefForm.EditArray[loop].Text := ascreen.CustomCharacters[loop];
  end;

  for loop := 1 to MaxLines do
  begin
    if assigned(FormEditArray[Loop]) then
    begin
      FormEditArray[Loop].Memo1.Clear;
      FormEditArray[Loop].Memo1.Lines.Add(ascreen.line[loop].Text);
    end;

    LineEditArray[loop].Text := ascreen.line[loop].Text;
    if ascreen.line[loop].center then
      AlignmentMode[loop] := laCenter
    else
      AlignmentMode[loop] := laLeft;

    if ascreen.line[loop].contNextLine then
      OverflowMode[loop] := loContinue
    else if ascreen.line[loop].noscroll then
      OverflowMode[loop] := loSteady
    else
      OverflowMode[loop] := loScroll;
  end;
  RefreshScreenLineControls;
  SelectedScreenGlyph := 0;
  UpdateGlyphDestination;
  LoadCCharSpeedButtonGlyphs;
  TransitionStyleComboBox.ItemIndex := Ord(ascreen.settings.TransitionStyle);
  TransitionTimeSpinEdit.Value := ascreen.settings.TransitionTime;
end;

procedure TSetupForm.ScreenSpinEditChange(Sender: TObject);
var Candidate, Direction: Integer;
begin
  if (Sender <> ScreenSpinEdit) and (Sender <> nil) then Exit;
  if not Assigned(config) or (CurrentScreen < 1) or not Assigned(LineEditArray[1]) then Exit;
  Candidate := EnsureRange(ScreenSpinEdit.Value, 1, MaxScreens);
  if Candidate = CurrentScreen then Exit;
  if Candidate > CurrentScreen then Direction := 1 else Direction := -1;
  SaveScreen(CurrentScreen);
  while (Candidate >= 1) and (Candidate <= MaxScreens) and not ScreenMatchesCurrentFilter(Candidate) do
    Inc(Candidate, Direction);
  if (Candidate < 1) or (Candidate > MaxScreens) then Candidate := CurrentScreen;
  ScreenSpinEdit.OnChange := nil;
  try ScreenSpinEdit.Value := Candidate;
  finally ScreenSpinEdit.OnChange := ScreenSpinEditChange; end;
  if Candidate <> CurrentScreen then
  begin
    HideQuickResults;
    CurrentScreen := Candidate;
    LoadScreen(CurrentScreen);
    {$IFNDEF STANDALONESETUP}
    LCDSmartieDisplayForm.RespectManualScreenTheme(CurrentScreen);
    LCDSmartieDisplayForm.ChangeScreen(CurrentScreen);
    {$ENDIF}
  end;
  UpdateScreenFilterIndicator;
end;

procedure TSetupForm.UseTaskSchedulerCheckBoxChange(Sender: TObject);
begin
  if not FLoadingSetup and UseTaskSchedulerCheckBox.Checked and not IsAdministrator then
    ShowMessage('Use task scheduler will not work unless LCD Smartie is running as administrator');

end;

function TSetupForm.BuiltInCommand(Source: TObject; Index: Integer): String;
var WinampStat: TWinampStat; NetStat: TNetworkStatistics;
begin
  Result := NoVariable;
  if Source = WinampListBox then
  begin
    if (Index >= Ord(FirstWinampStat)) and (Index <= Ord(LastWinampStat)) then
    begin
      WinampStat := TWinampStat(Index);
      Result := WinampKeys[WinampStat];
      if WinampStat = wsWinampPosition then Result := Result + '(10)';
    end;
    Exit;
  end;
  if Source = NetworkStatsListBox then
  begin
    if (Index >= Ord(FirstNetworkStat)) and (Index <= Ord(LastNetworkStat)) then
    begin
      NetStat := TNetworkStatistics(Index);
      Result := NetworkStatisticsKeys[NetStat] + '(' + IntToStr(NetworkAdapterNumberSpin.Value);
      if (NetStat = nsNetIPAddress) and (NetworkAddressNumberSpin.Value > 0) then
        Result := Result + ',' + IntToStr(NetworkAddressNumberSpin.Value);
      Result := Result + ')';
    end;
    Exit;
  end;
  if Source = SysInfoListBox then
  begin
    case Index of
      0: Result := '$SysUsername';
      1: Result := '$SysComputername';
      2: Result := '$SysCPUType';
      3: Result := '$SysCPUSpeedMhz';
      4: Result := '$SysCPUSpeedGhz';
      5: Result := '$SysCPUUsage';
      6: Result := '$Bar($SysCPUUsage,100,10)';
      7: Result := '$SysCPUCoreUsage(0, _Total)';
      8: Result := '$SysCPUCoreSpeed(0, _Total)';
      9: Result := '$SysUptime';
      10: Result := '$SysUptims';
      11: Result := '$MemFree';
      12: Result := '$MemUsed';
      13: Result := '$MemTotal';
      14: Result := '$MemF%';
      15: Result := '$MemU%';
      16: Result := '$Bar($MemFree,$MemTotal,10)';
      17: Result := '$Bar($MemUsed,$MemTotal,10)';
      18: Result := '$PageFree';
      19: Result := '$PageUsed';
      20: Result := '$PageTotal';
      21: Result := '$PageF%';
      22: Result := '$PageU%';
      23: Result := '$Bar($PageFree,$PageTotal,10)';
      24: Result := '$Bar($PageUsed,$PageTotal,10)';
      25: Result := '$HDFree(C)';
      26: Result := '$HDUsed(C)';
      27: Result := '$HDTotal(C)';
      28: Result := '$HDFreg(C)';
      29: Result := '$HDUseg(C)';
      30: Result := '$HDTotag(C)';
      31: Result := '$HDF%(C)';
      32: Result := '$HDU%(C)';
      33: Result := '$Bar($HDFree(C),$HDTotal(C),10)';
      34: Result := '$Bar($HDUsed(C),$HDTotal(C),10)';
      35: Result := '$ScreenReso';
      36: Result := '$SysSSActive';
      37: Result := '$SysFSGameActive';
      38: Result := '$SysFSAppActive';
      39: Result := '$SysAppActive(LCDSmartie.exe)';
      else
        Result := NoVariable;
    end;
    Exit;
  end;
  if Source = MiscListBox then
  begin
    case Index of
      0: Result := '$DnetSpeed';
      1: Result := '$DnetDone';
      2: Result := '$Time(d mmmm yyyy hh: nn: ss)';
      3: Result := '°';
      4: Result := '█';
      5: Result := '$Chr(20)';
      6: Result := '$File(C:\file.txt,1)';
      7: Result := '$LogFile(C:\file.log,0)';
      8: Result := '$dll(demo.dll,5,param1,param2)';
      9: Result := '$Count(101#$CPUSpeed#4)';
      10: Result := '$Bar(30,100,20)';
      11: Result := '$Bar1($SysCPUUsage,100,20)';
      12: Result := '$Bar2($SysCPUUsage,100,20)';
      13: Result := '$Bar3($SysCPUUsage,100,20)';
      14: Result := '$Bar4($SysCPUUsage,100,20)';
      15: Result := '$Bar5($SysCPUUsage,100,20)';
      16: Result := '$Right(ins variable(s) here,$3%)';
      17: Result := '$Fill(10)';
      18: Result := '$Flash(insert text here$)$';
      19: Result := '$CustomChar(1, 31, 31, 31, 31, 31, 31, 31, 31)';
      20: Result := '$Rss(URL,t|d|b,ITEM#,MAXFREQHRS)';
      21: Result := '$Center(text here,15)';
      22: Result := '$ScreenChanged';
      23: Result := '$Sender(127.0.0.10,6088,password1234,1,1)';
      24: Result := '$Store(Some Text,0)';
      25: Result := '$Fetch(0)';
      26: Result := '$Round(3.14159265359,3)';
      27: Result := '$Add(3,2)';
      28: Result := '$Sub(5,3)';
      29: Result := '$Mul(2,5)';
      30: Result := '$Div(10,2)';
      31: Result := '$ActionEnabled(1)';
      32: Result := '$ActiveScreen';
      33: Result := '$(direct1)';
      34: Result := '$(directact)';
      35: Result := '$(directscr)';
      36: Result := '$(directtheme)';
      else
        Result := NoVariable;
    end;
    Exit;
  end;
  if Source = BOINCListBox then
  begin
    case Index of
      0: Result := '$BOINCid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      1: Result := '$BOINCcpid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      2: Result := '$BOINCcreate_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      3: Result := '$BOINCname('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      4: Result := '$BOINCcountry('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      5: Result := '$BOINCtotal_credit('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      6: Result := '$BOINCexpavg_credit('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      7: Result := '$BOINCexpavg_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      8: Result := '$BOINCteamid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      9: Result := '$BOINCurl('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
      10: Result := '$BOINCHostid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      11: Result := '$BOINCHostcreate_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      12: Result := '$BOINCHostrpc_seqno('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      13: Result := '$BOINCHostrpc_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      14: Result := '$BOINCHosthost_cpid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      15: Result := '$BOINCHosttotal_credit('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      16: Result := '$BOINCHostexpavg_credit('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      17: Result := '$BOINCHostexpavg_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      18: Result := '$BOINCHostdomain_name('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      19: Result := '$BOINCHostp_ncpus('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      20: Result := '$BOINCHostp_vendor('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      21: Result := '$BOINCHostp_model('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      22: Result := '$BOINCHostp_fpops('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      23: Result := '$BOINCHostp_iops('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      24: Result := '$BOINCHostos_name('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      25: Result := '$BOINCHostos_version('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      26: Result := '$BOINCHostm_nbytes('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      27: Result := '$BOINCHostd_free('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      28: Result := '$BOINCHostd_total('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      29: Result := '$BOINCHostvenue('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
      else
        Result := NoVariable;
    end;
    Exit;
  end;
  if Source = GameTypeComboBox then
  begin
    case Index of
      0: Result := '$Half-life';
      1: Result := '$QuakeII';
      2: Result := '$QuakeIII';
      3: Result := '$Unreal';
      else
        Result := NoVariable;
    end;
    Exit;
  end;
  if Source = FoldingAtHomeListBox then
  begin
    case Index of
      0: Result := '$FOLDUser';
      1: Result := '$FOLDwu';
      2: Result := '$FOLDlastwu';
      3: Result := '$FOLDact50min';
      4: Result := '$FOLDactweek';
      5: Result := '$FOLDscore';
      6: Result := '$FOLDrank';
      7: Result := '$FOLDteamname';
      8: Result := '$FOLDteamscore';
      9: Result := '$FOLDteamwu';
      10: Result := '$FOLDteamlastwu';
      else
        Result := NoVariable;
    end;
    Exit;
  end;
  if Source = ButtonsListBox then
  begin
    case Index of
      0: Result := '$MObutton';
      1: Result := '$FanSpeed(1,1)';
      2: Result := '$Color(0,255,0)';
      3: Result := '$Sensor1';
      4: Result := '$Sensor2';
      5: Result := '$Sensor3';
      6: Result := '$Sensor4';
      7: Result := '$Sensor5';
      8: Result := '$Sensor6';
      9: Result := '$Sensor7';
      10: Result := '$Sensor8';
      else
        Result := NoVariable;
    end;
    Exit;
  end;
end;

procedure TSetupForm.WinampListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := BuiltInCommand(WinampListBox, WinampListBox.ItemIndex);
end;

procedure TSetupForm.InsertButtonClick(Sender: TObject);
begin
  InsertVariableText(Sender, False);
end;

procedure TSetupForm.InsertVariableText(Sender: TObject; PreserveSelection: Boolean);
var
  tempint, loop, Slot: integer;
  Glyph: TCustomArray;
begin
  if (LeftPageControl.ActivePage = PluginsTabSheet) and
    ((Sender = InsertButton) or (Sender = PluginDemoListBox) or (Sender = PluginListBox)) then
  begin
    // Double-clicking a V2 catalog entry opens the command editor. Legacy
    // catalog entries and classic examples retain their quick insertion.
    if (Sender = PluginListBox) and ((Length(FPluginDescriptions) > 0) or FPluginHasSettings) then
    begin
      if PluginV2Panel.Visible then PluginFunctionCombo.SetFocus
      else if Length(FPluginDescriptions) > 0 then PluginEditFunctionClick(nil)
      else if PluginSettingsButton.CanFocus then PluginSettingsButton.SetFocus;
      Exit;
    end;
    if (Sender = PluginDemoListBox) and not SelectPluginExample then Exit;
    if FPluginHasSettings then UpdatePluginSettingsButton(SelectedPluginName);
    RefreshPluginCommand;
    if FPluginHasSettings and (FPluginSettingsWarning <> '') then
    begin
      PluginSettingsButton.SetFocus;
      Exit;
    end;
  end;
  if (setupbutton > MaxLines * 2) and
    (not Assigned(CCharDefForm) or not CCharDefForm.Visible) then
    setupbutton := LastScreenLine;
  if (setupbutton > MaxLines) and (setupbutton <= MaxLines * 2) and
    not Assigned(FormEditArray[setupbutton - MaxLines]) then
    setupbutton := LastScreenLine;

  if VariableEdit.Text <> NoVariable then
  begin
    if setupbutton > (MaxLines * 2) then // in custom char define form
    begin
      if TryParseCustomGlyphDefinition(VariableEdit.Text, Slot, Glyph) then
        CCharDefForm.EditArray[Slot].Text := VariableEdit.Text;
    end
    else if setupbutton > MaxLines then  // in a line edit form
    begin
    for loop := 1 to MaxLines do
    begin
      if assigned(FormEditArray[Loop]) then
      begin
        if Loop = setupbutton - MaxLines then
        begin
          if PreserveSelection then
          begin
            InsertGlyphAtPosition(FormEditArray[Loop].Memo1,
              FormEditArray[Loop].Memo1.SelStart + FormEditArray[Loop].Memo1.SelLength, VariableEdit.Text);
            Exit;
          end;
          tempint := FormEditArray[Loop].Memo1.SelStart;
          FormEditArray[Loop].Memo1.Text := utf8copy(FormEditArray[Loop].Memo1.Text, 1, FormEditArray[Loop].Memo1.SelStart) +
            VariableEdit.Text + utf8copy(FormEditArray[Loop].Memo1.Text, FormEditArray[Loop].Memo1.SelStart +
            1 + FormEditArray[Loop].Memo1.SelLength, UTF8Length(FormEditArray[Loop].Memo1.Text));
          FormEditArray[Loop].Memo1.SetFocus;
          FormEditArray[Loop].Memo1.selstart := tempint + utf8length(VariableEdit.Text);
        end;
      end;
    end;
    end
    else if (ScreensTabSheet.Visible) then // in Screens tab
    begin
      for loop := 1 to MaxLines do
      begin
        if (loop = setupbutton) and (LineEditArray[loop].Enabled) and (LineEditArray[loop].Visible) then
        begin
          if PreserveSelection then
          begin
            InsertGlyphAtPosition(LineEditArray[loop],
              LineEditArray[loop].SelStart + LineEditArray[loop].SelLength, VariableEdit.Text);
            Exit;
          end;
          tempint := LineEditArray[loop].SelStart;
          LineEditArray[loop].Text := utf8copy(LineEditArray[loop].Text, 1, LineEditArray[loop].SelStart) +
          VariableEdit.Text + utf8copy(LineEditArray[loop].Text, LineEditArray[loop].SelStart +
            1 + LineEditArray[loop].SelLength, UTF8Length(LineEditArray[loop].Text));
            LineEditArray[loop].SetFocus;
          LineEditArray[loop].selstart := tempint + utf8length(VariableEdit.Text);
        end;
      end;
    end
    else if (ActionsTabSheet.Visible) then // in Actions tab
    begin
      if (LastKeyPressedEdit.Text = '') and (VariableEdit.Text = '$MObutton') then
      begin
        ShowMessage('please press the button you want to bind');
      end
      else
      begin
        if pos('$MObutton', VariableEdit.Text) <> 0 then
          VariableEdit.Text := '$MObutton(' + LastKeyPressedEdit.Text + ')';
        if ActionsStringGrid.Row > 0 then ActionsStringGrid.Cells[ActionVariableColumn, ActionsStringGrid.Row] := VariableEdit.Text;
      end;
    end
    else if (StartupTabSheet.Visible) then // in startup/shutdown tab
    begin
      for loop := 1 to MaxLines do
      begin
        if (loop = shdownmessagebutton) and (ShutdownEditArray[loop].Enabled) and (ShutdownEditArray[loop].Visible) then
        begin
          if PreserveSelection then
          begin
            InsertGlyphAtPosition(ShutdownEditArray[loop],
              ShutdownEditArray[loop].SelStart + ShutdownEditArray[loop].SelLength, VariableEdit.Text);
            Exit;
          end;
          tempint := ShutdownEditArray[loop].SelStart;
          ShutdownEditArray[loop].Text := utf8copy(ShutdownEditArray[loop].Text, 1, ShutdownEditArray[loop].SelStart) +
          VariableEdit.Text + utf8copy(ShutdownEditArray[loop].Text, ShutdownEditArray[loop].SelStart +
            1 + ShutdownEditArray[loop].SelLength, UTF8Length(ShutdownEditArray[loop].Text));
            ShutdownEditArray[loop].SetFocus;
          ShutdownEditArray[loop].selstart := tempint + utf8length(VariableEdit.Text);
        end;
      end;
    end;
  end;
end;

procedure TSetupForm.SysInfoListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := BuiltInCommand(SysInfoListBox, SysInfoListBox.ItemIndex);
end;

procedure TSetupForm.InternetListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := NoVariable;
  if InternetListBox.ItemIndex >= 0 then
  begin
    RSSNameEdit.Text := FDraftConfig.RSSList.Names[InternetListBox.ItemIndex];
    RSSAddressTMemoEdit.Text := FDraftConfig.RSSList.Addresses[InternetListBox.ItemIndex];
  end;
end;

procedure TSetupForm.QStatLabelClick(Sender: TObject);
begin
  ShellExecute(0, nil, PChar('www.qstat.org'), nil, nil, SW_NORMAL);
end;

procedure TSetupForm.MiscListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := BuiltInCommand(MiscListBox, MiscListBox.ItemIndex);
  UpdateMiscBarPreview(Sender);
end;

procedure TSetupForm.BOINCListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := BuiltInCommand(BOINCListBox, BOINCListBox.ItemIndex);
end;

procedure TSetupForm.LeftPageControlChange(Sender: TObject);
begin
  if FLoadingSetup then Exit;
  if LeftPageControl.ActivePage = PluginsTabSheet then EnsurePluginCatalog;
  if Assigned(VariableEdit) and Assigned(InsertButton) then
  begin
    VariableEdit.Visible := LeftPageControl.ActivePage <> PluginsTabSheet;
    if VariableEdit.Visible then
    begin
      InsertButton.Enabled := True;
      VariableEdit.Hint := '[Variable]';
    end;
  end;
  if Assigned(PluginStatusTimer) then
  begin
    PluginStatusTimer.Enabled := LeftPageControl.ActivePage = PluginsTabSheet;
    if PluginStatusTimer.Enabled then
    begin
      PluginStatusTick(nil);
      RefreshPluginCommand;
    end;
  end;
  if Assigned(PerfSampleTimer) then
  begin
    PerfSampleTimer.Enabled := LeftPageControl.ActivePage = PerfTabSheet;
    if PerfSampleTimer.Enabled then RefreshPerfSlots
    else PerfSampler.Close;
  end;
  if LeftPageControl.ActivePage = WinampTabSheet then
    WinampListBoxClick(Sender);
  if LeftPageControl.ActivePage = SysInfoTabSheet then
    SysInfoListBoxClick(Sender);
  if LeftPageControl.ActivePage = LCDFeaturesTabSheet then
    ButtonsListBoxClick(Sender);
  if LeftPageControl.ActivePage = GameStatsTabSheet then
    GamestatsListBoxClick(Sender);
  if LeftPageControl.ActivePage = InternetTabSheet then
    InternetListBoxClick(Sender);
  if LeftPageControl.ActivePage = MiscTabSheet then
    MiscListBoxClick(Sender);
  if LeftPageControl.ActivePage = BOINCTabSheet then
    BOINCListBoxClick(Sender);
  if LeftPageControl.ActivePage = FoldingAtHomeTabSheet then
    FoldingAtHomeListBoxClick(Sender);
  if LeftPageControl.ActivePage = EmailTabSheet then
    EmailAccountComboBoxChange(Sender);
  if LeftPageControl.ActivePage = NetworkStatsTabSheet then
    NetworkStatsListBoxClick(Sender);
end;


procedure TSetupForm.GameServerEditExit(Sender: TObject);
begin
  if Assigned(FDraftConfig) and (CurrentScreen >= 1) and (CurrentScreen <= MaxScreens) and
    (LastScreenLine >= 1) and (LastScreenLine <= MaxLines) then
    FDraftConfig.gameServer[CurrentScreen, LastScreenLine] := GameServerEdit.Text;
end;

procedure TSetupForm.DistributedNetBrowseButtonClick(Sender: TObject);
var
  line, line2: string;
begin
  // remove duplicate backslash
  line := DistributedNetLogfileEdit.Text;
  line2 := '';
  while pos('\', line) <> 0 do
  begin
    line2 := line2 + copy(line, 1, pos('\', line));
    line := copy(line, pos('\', line) + 1, length(line));
  end;
  opendialog2.InitialDir := line2;
  opendialog2.FileName := DistributedNetLogfileEdit.Text;
  Opendialog2.Execute;
  if opendialog2.FileName <> '' then DistributedNetLogfileEdit.Text :=
      opendialog2.FileName;
end;

procedure TSetupForm.SaveEmailAccount;
begin
  if not Assigned(FDraftConfig) or (CurrentlyShownEmailAccount < 0) or
    (CurrentlyShownEmailAccount >= MaxEmailAccounts) then Exit;
  FDraftConfig.pop[CurrentlyShownEmailAccount + 1].server := EmailServerEdit.Text;
  FDraftConfig.pop[CurrentlyShownEmailAccount + 1].user := EmailLoginEdit.Text;
  FDraftConfig.pop[CurrentlyShownEmailAccount + 1].pword := EmailPasswordEdit.Text;
  FDraftConfig.pop[CurrentlyShownEmailAccount + 1].port_ssl := EmailSSLEdit.Text;
end;

procedure TSetupForm.EmailAccountComboBoxChange(Sender: TObject);
begin
  if FLoadingSetup or not Assigned(FDraftConfig) then Exit;
  SaveEmailAccount;
  if EmailAccountComboBox.ItemIndex < 0 then EmailAccountComboBox.ItemIndex := 0;

  CurrentlyShownEmailAccount := EmailAccountComboBox.ItemIndex;
  EmailServerEdit.Text := FDraftConfig.pop[CurrentlyShownEmailAccount + 1].server;
  EmailLoginEdit.Text := FDraftConfig.pop[CurrentlyShownEmailAccount + 1].user;
  EmailPasswordEdit.Text := FDraftConfig.pop[CurrentlyShownEmailAccount + 1].pword;
  EmailSSLEdit.Text := FDraftConfig.pop[CurrentlyShownEmailAccount + 1].port_ssl;

  if EmailMessageCountRadioButton.Checked then
    VariableEdit.Text := '$Email(' + IntToStr(CurrentlyShownEmailAccount + 1) + ')'
  else if EmailLastSubjectRadioButton.Checked then
    VariableEdit.Text := '$EmailSub(' + IntToStr(CurrentlyShownEmailAccount + 1) + ')'
  else if EmailLastFromRadioButton.Checked then
    VariableEdit.Text := '$EmailFrom(' + IntToStr(CurrentlyShownEmailAccount + 1) + ')';
end;

procedure TSetupForm.RefreshScreenLineControls;
var
  Line, VisibleLines: Integer;
  Continued, ShowLine: Boolean;
  Overflow: TLineOverflow;
  AlignChoice: TLineAlignment;
begin
  if FLoadingSetup or not Assigned(OverflowButtons[MaxLines, loContinue]) then Exit;
  VisibleLines := LineCount;
  if VisibleLines = 0 then VisibleLines := MaxLines;

  for Line := 1 to MaxLines do
  begin
    ShowLine := Line <= VisibleLines;
    Continued := (Line > 1) and ShowLine and (OverflowMode[Line - 1] = loContinue);
    LineEditArray[Line].Enabled := not Continued;
    LineEditArray[Line].Visible := ShowLine and not Continued;
    ContinuedLineLabel[Line].Visible := Continued;
    LineEditButtonArray[Line].Visible := ShowLine;
    LineEditButtonArray[Line].Enabled := not Continued;
    LineClearButtonArray[Line].Visible := ShowLine;
    LineClearButtonArray[Line].Enabled := not Continued;
    LineUpDownArray[Line].Visible := ShowLine;
    LineUpDownArray[Line].Enabled := not Continued;
    MoveLinePopupItems[Line].Visible := ShowLine;
    MoveLinePopupItems[Line].Enabled := not Continued;
    ShutdownEditArray[Line].Visible := ShowLine;
    ShutdownNumbers[Line].Visible := ShowLine;
    RowNumbers[Line].Visible := ShowLine;

    for Overflow := Low(TLineOverflow) to High(TLineOverflow) do
      with OverflowButtons[Line, Overflow] do
      begin
        Visible := ShowLine;
        Enabled := (Overflow <> loContinue) or (Line < VisibleLines);
        case Overflow of
          loScroll: Down := OverflowMode[Line] = loScroll;
          loSteady: Down := OverflowMode[Line] <> loScroll;
          loContinue: Down := Enabled and (OverflowMode[Line] = loContinue);
        end;
      end;
    with OverflowButtons[Line, loContinue] do
      if Enabled then Hint := 'Send text that does not fit to line ' + IntToStr(Line + 1) +
        '. Click again to stop continuation.'
      else Hint := 'There is no next display line.';

    for AlignChoice := Low(TLineAlignment) to High(TLineAlignment) do
      with AlignmentButtons[Line, AlignChoice] do
      begin
        Visible := ShowLine;
        Enabled := not Continued;
        Down := AlignChoice = AlignmentMode[Line];
      end;
  end;

  if (setupbutton >= 1) and (setupbutton <= MaxLines) then
  begin
    setupbutton := Min(setupbutton, VisibleLines);
    while (setupbutton > 1) and not LineEditArray[setupbutton].Enabled do Dec(setupbutton);
    LastScreenLine := setupbutton;
  end;
  UpdateQuickTarget;
  for Line := 1 to MaxLines do
    if Line = LastScreenLine then
    begin
      LineEditArray[Line].Color := UiSelectedLine;
      RowNumbers[Line].Font.Color := UiAccentText;
      RowNumbers[Line].Font.Style := [fsBold];
    end
    else
    begin
      LineEditArray[Line].Color := clWindow;
      RowNumbers[Line].Font.Color := clWindowText;
      RowNumbers[Line].Font.Style := [];
    end;
  LayoutScreenSections;
end;

procedure TSetupForm.LineOverflowClick(Sender: TObject);
var
  Button: TSpeedButton;
  Line: Integer;
begin
  Button := TSpeedButton(Sender);
  Line := Button.Tag div 3;
  case TLineOverflow(Button.Tag mod 3) of
    loScroll: OverflowMode[Line] := loScroll;
    loSteady: if OverflowMode[Line] <> loContinue then OverflowMode[Line] := loSteady;
    loContinue:
      if Button.Down then OverflowMode[Line] := loContinue
      else OverflowMode[Line] := loSteady;
  end;
  RefreshScreenLineControls;
end;

procedure TSetupForm.LineAlignmentClick(Sender: TObject);
var
  Button: TSpeedButton;
begin
  Button := TSpeedButton(Sender);
  AlignmentMode[Button.Tag div 2] := TLineAlignment(Button.Tag mod 2);
end;

procedure TSetupForm.WinampLocationBrowseButtonClick(Sender: TObject);
begin
  opendialog1.Execute;
  if opendialog1.FileName <> '' then WinampLocationEdit.Text := opendialog1.FileName;
end;

procedure TSetupForm.GamestatsListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := BuiltInCommand(GameTypeComboBox, GameTypeComboBox.ItemIndex);
end;

procedure TSetupForm.LineEditEnter(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
  begin
    RowNumbers[loop].Font.Color := clWindowText;
    RowNumbers[loop].Font.Style := [];
    if (LineEditArray[loop] <> Sender) and LineEditArray[loop].Enabled = True then
      LineEditArray[loop].color := clWindow
    else
    if LineEditArray[loop].Enabled = True then
    begin
      LineEditArray[loop].color := UiSelectedLine;
      RowNumbers[loop].Font.Color := UiAccentText;
      RowNumbers[loop].Font.Style := [fsBold];
      LastScreenLine := loop;
      setupbutton := loop;
      HideQuickResults;
      UpdateQuickTarget;
      if Assigned(config) then GameServerEdit.Text := FDraftConfig.gameServer[ScreenSpinEdit.Value, loop];
      if Assigned(LineViewport) then LineViewport.ScrollInView(LineEditArray[loop]);
    end;
  end;
end;

procedure TSetupForm.NetworkStatsListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := BuiltInCommand(NetworkStatsListBox, NetworkStatsListBox.ItemIndex);
end;

procedure TSetupForm.FoldingAtHomeListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := BuiltInCommand(FoldingAtHomeListBox, FoldingAtHomeListBox.ItemIndex);
end;

// for detecting Enter being pressed in a list box
procedure TSetupForm.ListBoxKeyUp(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if Key = VK_RETURN then
    InsertButtonClick(Sender);
end;

procedure TSetupForm.Splitter1ChangeBounds(Sender: TObject);
begin
  if (Splitter1.Left < LeftPageControl.Constraints.MinWidth) then
     if (WindowState <> wsMinimized) and (Splitter1.Left > 0) then
       Splitter1.Left := LeftPageControl.Width;
  self.Update;
end;

// Apply pressed.
procedure TSetupForm.ApplyButtonClick(Sender: TObject);
begin
  // Applying display settings is also an explicit reconnect request.
  ApplySettings(MainPageControl.ActivePage = TabSheet2);
end;

procedure CopyAppliedSettings(Source, Target: TConfig);
begin
  Target.Snapping := Source.Snapping;
  Target.Custom_height := Source.Custom_height;
  Target.Custom_width := Source.Custom_width;
  Target.DisplayDLLName := Source.DisplayDLLName;
  Target.DisplayDLLParameters := Source.DisplayDLLParameters;
  Target.DLL_contrast := Source.DLL_contrast;
  Target.DLL_brightness := Source.DLL_brightness;
  Target.refreshRate := Source.refreshRate;
  Target.scrollPeriod := Source.scrollPeriod;
  Target.dllPeriod := Source.dllPeriod;
  Target.randomScreens := Source.randomScreens;
  Target.winampLocation := Source.winampLocation;
  Target.distLog := Source.distLog;
  Target.emailPeriod := Source.emailPeriod;
  Target.gameRefresh := Source.gameRefresh;
  Target.foldUserid := Source.foldUserid;
  Target.foldEnabled := Source.foldEnabled;
  Target.boincEnabled := Source.boincEnabled;
  Target.alwaysOnTop := Source.alwaysOnTop;
  Target.bHideOnStartup := Source.bHideOnStartup;
  Target.bAutoStart := Source.bAutoStart;
  Target.bAutoStartHide := Source.bAutoStartHide;
  Target.bStartAsAdmin := Source.bStartAsAdmin;
  Target.bUseTaskScheduler := Source.bUseTaskScheduler;
  Target.TabsPosition := Source.TabsPosition;
  Target.colorOption := Source.colorOption;
  Target.EmulateLCD := Source.EmulateLCD;
  Target.DoubleMainWindowSize := Source.DoubleMainWindowSize;
  Target.ShutdownBacklightOff := Source.ShutdownBacklightOff;
  Target.ShutdownClearDisplay := Source.ShutdownClearDisplay;
  Target.ShutdownMessage := Source.ShutdownMessage;
  Target.ActionIndexCol := Source.ActionIndexCol;
  Target.ActionVariableCol := Source.ActionVariableCol;
  Target.ActionLiveValueCol := Source.ActionLiveValueCol;
  Target.ActionIsCol := Source.ActionIsCol;
  Target.ActionValueCol := Source.ActionValueCol;
  Target.ActionCompareCol := Source.ActionCompareCol;
  Target.ActionStateCol := Source.ActionStateCol;
  Target.ActionActionCol := Source.ActionActionCol;
  Target.ActionEnabledCol := Source.ActionEnabledCol;
  Target.actionsArray := Source.actionsArray;
  Target.totalactions := Source.totalactions;
  Target.LastTabIndex := Source.LastTabIndex;
  Target.LastMainTabName := Source.LastMainTabName;
  Target.LastMainTabIndex := Source.LastMainTabIndex;
  Target.sSkinPath := Source.sSkinPath;
  Target.sTrayIcon := Source.sTrayIcon;
  Target.DirectEnabled := Source.DirectEnabled;
  Target.DirectLegacy := Source.DirectLegacy;
  Target.ExternalScreens := Source.ExternalScreens;
  Target.ExternalPersist := Source.ExternalPersist;
  Target.ExternalThemes := Source.ExternalThemes;
  Target.JsonEnabled := Source.JsonEnabled;
  Target.JsonScreens := Source.JsonScreens;
  Target.JsonPersist := Source.JsonPersist;
  Target.JsonThemes := Source.JsonThemes;
  Target.MirrorRole := Source.MirrorRole;
  Target.MirrorName := Source.MirrorName;
  Target.MirrorPort := Source.MirrorPort;
  Target.MirrorLocalOnly := Source.MirrorLocalOnly;
  Target.MirrorFallback := Source.MirrorFallback;
  Target.MirrorPairCode := Source.MirrorPairCode;
  Target.EnableRemoteSend := Source.EnableRemoteSend;
  Target.RemoteSendBindIP := Source.RemoteSendBindIP;
  Target.RemoteSendPort := Source.RemoteSendPort;
  Target.RemoteSendPassword := Source.RemoteSendPassword;
  Target.RemoteSendUseSSL := Source.RemoteSendUseSSL;
  Target.AppendConfigName := Source.AppendConfigName;
  Target.MainFormCaption := Source.MainFormCaption;
  Target.ActionsTimer := Source.ActionsTimer;
  Target.ShowNetStats := Source.ShowNetStats;
  Target.ShowMisc := Source.ShowMisc;
  Target.ShowLCDFeatures := Source.ShowLCDFeatures;
  Target.ShowPlugins := Source.ShowPlugins;
  Target.ShowCharEditor := Source.ShowCharEditor;
  Target.ShowPerf := Source.ShowPerf;
  Target.ShowSysinfo := Source.ShowSysinfo;
  Target.ShowWinamp := Source.ShowWinamp;
  Target.ShowRSS := Source.ShowRSS;
  Target.ShowGameStats := Source.ShowGameStats;
  Target.ShowBOINC := Source.ShowBOINC;
  Target.ShowFoldingAtHome := Source.ShowFoldingAtHome;
  Target.ShowEmail := Source.ShowEmail;
  Target.OneBySixteenFixup := Source.OneBySixteenFixup;
  Target.httpProxy := Source.httpProxy;
  Target.httpProxyPort := Source.httpProxyPort;
  Target.ExceptionOption := Source.ExceptionOption;
  Target.ExceptionText := Source.ExceptionText;
  Target.screen := Source.screen;
  Target.ExternalScreenOverride := Source.ExternalScreenOverride;
  Target.ThemeNames := Source.ThemeNames;
  Target.ScreenFilter := Source.ScreenFilter;
  Target.GlobalCustomCharacters := Source.GlobalCustomCharacters;
  Target.SavedCustomChars := Source.SavedCustomChars;
  Target.gameServer := Source.gameServer;
  Target.pop := Source.pop;
  Target.boincAccount := Source.boincAccount;
  Target.demoColA := Source.demoColA;
  Target.demoColB := Source.demoColB;
  Target.demoColC := Source.demoColC;
  Target.demoColD := Source.demoColD;
  Target.demoColE := Source.demoColE;
  Target.demoColF := Source.demoColF;
  Target.AutoConfigBackup := Source.AutoConfigBackup;
  Target.SettingsFormPosLeft := Source.SettingsFormPosLeft;
  Target.SettingsFormPosTop := Source.SettingsFormPosTop;
  Target.SettingsFormPosWidth := Source.SettingsFormPosWidth;
  Target.SettingsFormPosHeight := Source.SettingsFormPosHeight;
  Target.ScreenSize := Source.ScreenSize;
  Target.DriverParameters.Assign(Source.DriverParameters);
  Target.RSSList.Names.Assign(Source.RSSList.Names);
  Target.RSSList.Addresses.Assign(Source.RSSList.Addresses);
end;

function TSetupForm.ApplySettings(ForceDriverReconnect: Boolean): Boolean;
var
  ReInitLCD, ReloadSkin, AutoStartChanged: boolean;
  x, y: integer;
  loop: integer;
  PreviousActionRules: TActionRuleArray;
  Previous: TConfig;
  PreviousTouched: array[1..MaxScreens] of Boolean;
begin
  Result := False;
  // Collect the current edit into the draft before committing the settings.
  SaveScreen(CurrentScreen);
  SaveEmailAccount;
  Previous := TConfig.Create(config.FileName);
  try
    CopyAppliedSettings(config, Previous);
    Move(FDraftEnabledTouched, PreviousTouched, SizeOf(PreviousTouched));
    try
      CommitSetupDraft;
      ScreenEnabledCheckBox.Checked := FDraftConfig.screen[CurrentScreen].settings.enabled;
      ReInitLCD := ForceDriverReconnect and (SelectedDriverName <> '');

      config.Snapping := EnableSnappingCheckBox.Checked;
      if not SameText(SelectedDriverName, config.DisplayDLLName) or
        ((SelectedDriverName <> '') and (ParametersEdit.Text <> config.DisplayDLLParameters)) or
        (OneBySixteenLCDFixupCheckBox.Checked <> config.OneBySixteenFixup) or
        (LCDSizeComboBox.ItemIndex +1  <> config.ScreenSize) or (CustomLinesSizeEdit.Value <> config.Custom_Height) or (CustomCharsSizeEdit.Value <> config.Custom_width) then
        ReInitLCD := True;
      {$IFNDEF STANDALONESETUP}
      if LCDSmartieDisplayForm.DisplayError then ReInitLCD := True;
      {$ENDIF}
      config.Custom_height := CustomLinesSizeEdit.Value;
      config.Custom_width := CustomCharsSizeEdit.Value;
      config.ScreenSize := LCDSizeComboBox.ItemIndex + 1;
      RememberDriverParameters(DraftDriverParameters, EditingDriverName, ParametersEdit.Text);
      config.DriverParameters.Assign(DraftDriverParameters);
      config.DisplayDLLName := SelectedDriverName;
      if config.DisplayDLLName <> '' then config.DisplayDLLParameters := ParametersEdit.Text;
      config.DLL_contrast := ContrastTrackBar.Position;
      config.DLL_brightness := BrightnessTrackBar.Position;
      config.refreshRate := ProgramRefreshIntervalSpinEdit.Value;
      config.scrollPeriod := ProgramScrollIntervalSpinEdit.Value;
      config.dllPeriod := DLLCheckIntervalSpinEdit.Value;
      config.randomScreens := RandomizeScreensCheckBox.Checked;
      config.winampLocation := WinampLocationEdit.Text;
      config.distLog := DistributedNetLogfileEdit.Text;
      config.emailPeriod := EmailCheckTimeSpinEdit.Value;
      config.gameRefresh := GamestatsRefreshTimeSpinEdit.Value;
      config.foldUserid := FoldingAtHomeEmailEdit.Text;
      config.foldEnabled := FoldEnableCheckBox.Checked;
      config.boincEnabled := BOINCEnableCheckBox.Checked;
      config.alwaysOnTop := StayOnTopCheckBox.Checked;
      AutoStartChanged := (config.bAutoStart <> AutoStart.Checked) or
        (config.bAutoStartHide <> AutoStartHide.Checked) or
        (config.bStartAsAdmin <> StartAsAdminCheckBox.Checked) or
        (config.bUseTaskScheduler <> UseTaskSchedulerCheckBox.Checked);
      config.bHideOnStartup := HideOnStartup.Checked;
      config.bAutoStart := AutoStart.Checked;
      config.bAutoStartHide := AutoStartHide.Checked;
      config.bStartAsAdmin := StartAsAdminCheckBox.Checked;
      config.bUseTaskScheduler := UseTaskSchedulerCheckBox.Checked;
      config.TabsPosition := LeftPageControl.TabPosition;
      config.colorOption := ColorSchemeComboBox.ItemIndex;
      config.EmulateLCD := EmulateLCDCheckbox.Checked;
      config.DoubleMainWindowSize := DoubleMainWindowCheckBox.Checked;
      config.ShutdownBacklightOff := ShutdownBacklightCheck.Checked;
      config.ShutdownClearDisplay := ShutdownClearCheck.Checked;
      for Loop := 1 to MaxLines do
        config.ShutdownMessage[Loop] := ShutdownEditArray[Loop].Text;
      ReloadSkin := False;

      config.ActionIndexCol := ActionsStringGrid.ColWidths[0];
      config.ActionVariableCol := ActionsStringGrid.ColWidths[ActionVariableColumn];
      config.ActionLiveValueCol := ActionsStringGrid.ColWidths[ActionLiveColumn];
      config.ActionIsCol := ActionsStringGrid.ColWidths[ActionOperatorColumn];
      config.ActionValueCol := ActionsStringGrid.ColWidths[ActionTargetColumn];
      config.ActionCompareCol := ActionsStringGrid.ColWidths[ActionModeColumn];
      config.ActionStateCol := ActionsStringGrid.ColWidths[ActionStateColumn];
      config.ActionActionCol := ActionsStringGrid.ColWidths[ActionCommandColumn];
      config.ActionEnabledCol := ActionsStringGrid.ColWidths[ActionEnabledColumn];

      y := 0;
      PreviousActionRules := config.actionsArray;
      config.actionsArray := Default(TActionRuleArray);
      for x := 1 to Min(MaxActions, ActionsStringGrid.RowCount - 1) do
      begin
        if (ActionsStringGrid.Cells[ActionVariableColumn, x] = '') or
           (ActionOperatorCode(ActionsStringGrid.Cells[ActionOperatorColumn, x]) = '') or
           (ActionsStringGrid.Cells[ActionCommandColumn, x] = '') then Continue;
        Inc(y);
        config.actionsArray[y, 1] := ActionsStringGrid.Cells[ActionVariableColumn, x];
        config.actionsArray[y, 2] := ActionOperatorCode(ActionsStringGrid.Cells[ActionOperatorColumn, x]);
        config.actionsArray[y, 3] := ActionsStringGrid.Cells[ActionTargetColumn, x];
        config.actionsArray[y, 4] := ActionsStringGrid.Cells[ActionCommandColumn, x];
        config.actionsArray[y, 5] := ActionsStringGrid.Cells[ActionEnabledColumn, x];
        config.actionsArray[y, 6] := ActionMode(ActionsStringGrid.Cells[ActionModeColumn, x]);
      end;
      config.totalactions := y;
      config.LastTabIndex := LeftPageControl.ActivePageIndex;
      if Assigned(MainPageControl.ActivePage) then
      config.LastMainTabName := MainPageControl.ActivePage.Name;
      config.LastMainTabIndex := MainPageControl.ActivePageIndex;
      // Retain the old numeric mapping for older executables.
      if config.LastMainTabIndex >= ToolsTabSheet.PageIndex then Dec(config.LastMainTabIndex);
      FToolsPanel.ApplySettings;
      if config.sSkinPath <> SkinSelectComboBox.Text then ReloadSkin := True;
      if config.sTrayIcon <> IconSelectComboBox.Text then ReloadSkin := True;
      config.sSkinPath := SkinSelectComboBox.Text;
      config.sTrayIcon := IconSelectComboBox.Text;
      config.DirectEnabled := DirectEnableCheck.Checked;
      config.DirectLegacy := config.DirectEnabled;
      config.ExternalScreens := DirectScreenCheck.Checked;
      config.ExternalPersist := DirectPersistCheck.Checked;
      config.ExternalThemes := DirectThemeCheck.Checked;
      config.JsonEnabled := JsonEnableCheck.Checked;
      config.JsonScreens := JsonScreenCheck.Checked;
      config.JsonPersist := JsonPersistCheck.Checked;
      config.JsonThemes := JsonThemeCheck.Checked;
      config.MirrorRole := MirrorRoleCombo.ItemIndex;
      config.MirrorName := Trim(MirrorNameEdit.Text);
      if config.MirrorName = '' then config.MirrorName := GetEnvironmentVariable('COMPUTERNAME');
      config.MirrorPort := MirrorPortEdit.Value;
      config.MirrorLocalOnly := MirrorLocalCheck.Checked;
      config.MirrorFallback := MirrorFallbackCheck.Checked;
      if MirrorDraftCode <> '' then
      begin
        config.MirrorPairCode := MirrorDraftCode;
      end;
      config.EnableRemoteSend := EnableRemoteSendCheckBox.Checked;
      config.RemoteSendBindIP := RemoteSendBindIPEdit.Text;
      config.RemoteSendPort := RemoteSendPortEdit.Text;
      config.RemoteSendPassword := RemoteSendPasswordEdit.Text;
      config.RemoteSendUseSSL := RemoteSendUseSSLCheckBox.Checked;

      config.AppendConfigName := AppendConfigNameCheckBox.Checked;
      Config.MainFormCaption := CustomTitleTIEdit1.Text;
      CaptureWindowBounds(Self, config.SettingsFormPosLeft, config.SettingsFormPosTop,
        config.SettingsFormPosWidth, config.SettingsFormPosHeight);
      config.ActionsTimer := ActionsTimerSpinEdit.Value;

      config.ShowNetStats := ShowNetStatsCheckBox.Checked;
      config.ShowMisc := ShowMiscCheckBox.Checked;
      config.ShowLCDFeatures := ShowLCDFeaturesCheckBox.Checked;
      config.ShowPlugins := ShowPluginsCheckBox.Checked;
      config.ShowCharEditor := ShowCharEditorCheckBox.Checked;
      config.ShowPerf := ShowPerfCheckBox.Checked;
      config.ShowSysinfo := ShowSysinfoCheckBox.Checked;
      config.ShowWinamp := ShowWinampCheckBox.Checked;
      config.ShowRSS := ShowRssCheckBox.Checked;
      config.ShowGameStats := ShowGameStatsCheckBox.Checked;
      config.ShowBOINC := ShowBOINCCheckBox.Checked;
      config.ShowFoldingAtHome := ShowFoldingAtHomeCheckBox.Checked;
      config.ShowEmail := ShowEmailCheckBox.Checked;
      config.OneBySixteenFixup := OneBySixteenLCDFixupCheckBox.Checked;
      config.httpProxy := FProxyServer;
      config.httpProxyPort := FProxyPort;

      if ExceptOpt0RadioButton.Checked then config.ExceptionOption := 0;
      if ExceptOpt1RadioButton.Checked then config.ExceptionOption := 1;
      if ExceptOpt2RadioButton.Checked then config.ExceptionOption := 2;
      config.ExceptionText := ExceptionTextEdit.Text;

      config.save();
    except
      on E: Exception do
      begin
        CopyAppliedSettings(Previous, config);
        Move(PreviousTouched, FDraftEnabledTouched, SizeOf(PreviousTouched));
        ModalResult := mrNone;
        ShowMessage('Unable to save the configuration: ' + E.Message);
        Exit;
      end;
    end;
  finally
    Previous.Free;
  end;
  if MirrorDraftCode <> '' then
  begin
    MirrorPairPending := True;
    MirrorCodeNotice.Caption := 'Connection code submitted. Connecting...';
    MirrorCodeNotice.Font.Color := UiSuccessText;
    MirrorDraftCode := '';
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

  {$IFNDEF STANDALONESETUP}
  if ReloadSkin then
  begin
    LCDSmartieDisplayForm.LoadSkin();
    LCDSmartieDisplayForm.LoadColors();
  end;
  {$ENDIF}
  {$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.ReconcileActionOrder(PreviousActionRules);
  LCDSmartieDisplayForm.ScrollFlashTimer.interval := config.scrollPeriod;
  {$ENDIF}
  {$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.MarkConfigApplied;
  if AutoStartChanged then LCDSmartieDisplayForm.SetupAutoStart(True);
  FDisplayLevelsPreviewed := False;
  LCDSmartieDisplayForm.Data.RefreshDataThreads;
  if LCDSmartieDisplayForm.activeScreen = CurrentScreen then
    LCDSmartieDisplayForm.RespectManualScreenTheme(CurrentScreen);
  LCDSmartieDisplayForm.ApplyDirectSettings;
  LCDSmartieDisplayForm.ApplyMirrorSettings;
  RefreshDirectControls;
  MirrorTick(nil);
  if ReinitLcd then
    LCDSmartieDisplayForm.ReInitLCD();

  ReInitLCD := False;
  LCDSmartieDisplayForm.ShowTrueLCD := Config.EmulateLCD;
  if config.alwaysOnTop then LCDSmartieDisplayForm.FormStyle := fsSystemStayOnTop
  else LCDSmartieDisplayForm.FormStyle := fsNormal;
  LCDSmartieDisplayForm.UpdateMainWindowLayout;
  LCDSmartieDisplayForm.RefreshAppliedScreen;
  {$ENDIF}
  Result := True;
end;

// ok has been pressed.
procedure TSetupForm.OKButtonClick(Sender: TObject);
begin
  ApplySettings(False);
end;

procedure TSetupForm.SaveAsButtonClick(Sender: TObject);
var PreviousFile: String;
begin
  OpenDialog3.Filename := ExtractFileName(OpenDialog3.Filename);
  if not OpenDialog3.Execute then
    Exit;
  PreviousFile := config.filename;
  config.filename := ExpandFileName(OpenDialog3.Filename);
  if not ApplySettings(False) then
  begin
    config.filename := PreviousFile;
    Exit;
  end;
  SetupForm.Caption := config.filename;
end;

procedure TSetupForm.BuildQuickPicker;
begin
  ScreenNextButton := TButton.Create(Self);
  ScreenNextButton.Parent := GroupBox15;
  ScreenNextButton.SetBounds(194, 4, 33, 35);
  ScreenNextButton.Caption := '⌃';
  ScreenNextButton.Font.Name := 'Segoe UI Symbol';
  ScreenNextButton.Font.Size := 21;
  ScreenNextButton.Hint := 'Next screen. Scroll the mouse wheel here to navigate through screens.';
  ScreenNextButton.ShowHint := True;
  ScreenNextButton.Tag := 1;
  ScreenNextButton.OnClick := MoveScreenClick;
  ScreenNextButton.OnMouseWheel := MoveScreenWheel;
  ScreenPreviousButton := TButton.Create(Self);
  ScreenPreviousButton.Parent := GroupBox15;
  ScreenPreviousButton.SetBounds(194, 42, 33, 35);
  ScreenPreviousButton.Caption := '⌄';
  ScreenPreviousButton.Font.Assign(ScreenNextButton.Font);
  ScreenPreviousButton.Hint := 'Previous screen. Respects the selected screen filters.';
  ScreenPreviousButton.ShowHint := True;
  ScreenPreviousButton.Tag := -1;
  ScreenPreviousButton.OnClick := MoveScreenClick;
  ScreenPreviousButton.OnMouseWheel := MoveScreenWheel;
  QuickCommands := TStringList.Create;
  QuickPickerGroup := TGroupBox.Create(Self);
  QuickPickerGroup.Parent := WorkspacePanel;
  QuickPickerGroup.Caption := 'Quick command finder';
  QuickSearch := TEdit.Create(Self);
  QuickSearch.Parent := QuickPickerGroup;
  QuickSearch.TextHint := 'Find a command, e.g. fill, degree, CPU, weather…';
  QuickSearch.AccessibleName := 'Quick command search';
  QuickSearch.Hint := 'Search built-in commands, saved counters and available plugin descriptions or help examples. Use Up/Down to select, then Tab or Enter to insert.';
  QuickSearch.ShowHint := True;
  QuickSearch.OnChange := QuickSearchChanged;
  QuickSearch.OnKeyDown := QuickSearchKeyDown;
  QuickSearch.OnEnter := QuickSearchChanged;
  QuickTargetLabel := TLabel.Create(Self);
  QuickTargetLabel.Parent := QuickPickerGroup;
  QuickTargetLabel.Caption := 'Into line 1';
  QuickTargetLabel.AutoSize := False;
  QuickInsertButton := TButton.Create(Self);
  QuickInsertButton.Parent := QuickPickerGroup;
  QuickInsertButton.Caption := 'Insert →';
  QuickInsertButton.Hint := 'Insert the selected command (Tab or Enter).';
  QuickInsertButton.ShowHint := True;
  QuickInsertButton.Enabled := False;
  QuickInsertButton.OnClick := QuickInsertClick;
  QuickResults := TListBox.Create(Self);
  QuickResults.Parent := WorkspacePanel;
  QuickResults.Visible := False;
  QuickResults.AccessibleName := 'Matching commands';
  QuickResults.OnClick := QuickResultChanged;
  QuickResults.OnDblClick := QuickInsertClick;
  QuickResults.OnKeyDown := QuickSearchKeyDown;
  QuickResults.ShowHint := True;
  QuickResults.Hint := 'Choose a result, then press Tab, Enter or double-click to insert it.';
  UpdateQuickTarget;
  LayoutScreenSections;
end;

procedure TSetupForm.MoveScreenClick(Sender: TObject);
begin
  ScreenSpinEdit.Value := EnsureRange(ScreenSpinEdit.Value + TControl(Sender).Tag, 1, MaxScreens);
end;

procedure TSetupForm.MoveScreenWheel(Sender: TObject; Shift: TShiftState;
  WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
var Step, I: Integer;
begin
  Handled := True;
  if WheelDelta = 0 then Exit;
  if WheelDelta > 0 then Step := 1 else Step := -1;
  for I := 1 to Max(1, Abs(WheelDelta) div 120) do
    ScreenSpinEdit.Value := EnsureRange(ScreenSpinEdit.Value + Step, 1, MaxScreens);
end;

procedure TSetupForm.UpdateQuickTarget;
begin
  if Assigned(QuickTargetLabel) then
    QuickTargetLabel.Caption := 'Into line ' + IntToStr(Max(1, LastScreenLine));
end;

procedure TSetupForm.HideQuickResults;
begin
  if Assigned(QuickResults) then QuickResults.Visible := False;
  if Assigned(PreviewGroup) then PreviewGroup.Visible := True;
end;

procedure TSetupForm.CacheQuickPluginExamples(const Name: String);
var I, P, CatalogIndex: Integer; Entry: TPluginCatalogEntry; Example: String;
begin
  if not Assigned(FPluginKinds) then Exit;
  CatalogIndex := FPluginKinds.IndexOf(Name);
  if CatalogIndex < 0 then Exit;
  Entry := TPluginCatalogEntry(FPluginKinds.Objects[CatalogIndex]);
  Entry.Examples := nil;
  Entry.QuickExamplesLoaded := True;
  for I := 0 to PluginDemoListBox.Items.Count - 1 do
  begin
    Example := PluginDemoListBox.Items[I];
    P := Pos('$dll(', LowerCase(Example));
    if P = 0 then Continue;
    SetLength(Entry.Examples, Length(Entry.Examples) + 1);
    Entry.Examples[High(Entry.Examples)] := Example;
  end;
end;

procedure TSetupForm.CacheQuickFileExamples(Entry: TPluginCatalogEntry; const Name: String);
var FileName, Example: String; Stream: TFileStream; Lines: TStringList; I, A, B: Integer;
begin
  if Entry.QuickExamplesLoaded then Exit;
  Entry.QuickExamplesLoaded := True;
  FileName := ExtractFilePath(Application.ExeName) + 'plugins\' + ExtractFileNameOnly(Name) + '.txt';
  if not FileExists(FileName) then Exit;
  try
    Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
    try
      if Stream.Size > 262144 then Exit;
      Lines := TStringList.Create;
      try
        Lines.LoadFromStream(Stream);
        A := Lines.IndexOf('[[DEMO]]');
        if A < 0 then Exit;
        B := A + 1;
        while (B < Lines.Count) and not SameText(Lines[B], '[[END]]') do Inc(B);
        if B = Lines.Count then Exit;
        for I := A + 1 to B - 1 do
        begin
          Example := Lines[I];
          if Pos('$dll(', LowerCase(Example)) = 0 then Continue;
          SetLength(Entry.Examples, Length(Entry.Examples) + 1);
          Entry.Examples[High(Entry.Examples)] := Example;
        end;
      finally Lines.Free; end;
    finally Stream.Free; end;
  except
    // An inaccessible optional help file cannot prevent command searching.
  end;
end;

procedure TSetupForm.QuickSearchChanged(Sender: TObject);
var Query, Cmd, Name, LabelText, Arg: String;
    Words, Ranked: TStringList;
    I, J, K, P: Integer;
    Settings: TPerfSettingsArray;
    Entry: TPluginCatalogEntry;
    Info: TPluginFunctionDescription;
    Args: array[0..1] of String;
    Valid: Boolean;
  procedure Add(const Category, DisplayName, Command: String);
  var Haystack, NormalName, NormalCommand: String; N, Score: Integer;
  begin
    if (Command = '') or (Command = NoVariable) then Exit;
    NormalName := UTF8LowerCase(DisplayName);
    NormalCommand := UTF8LowerCase(Command);
    Haystack := NormalName + ' ' + NormalCommand + ' ' + UTF8LowerCase(Category);
    for N := 0 to Words.Count - 1 do
      if Pos(Words[N], Haystack) = 0 then Exit;
    Score := 3;
    if (NormalName = Query) or (NormalCommand = Query) then Score := 0
    else if (Pos(Query, NormalName) = 1) or (Pos('$' + Query, NormalCommand) = 1) then Score := 1
    else if Pos(Query, NormalName) > 0 then Score := 2;
    N := QuickCommands.Add(Command);
    Ranked.AddObject(IntToStr(Score) + ' ' + DisplayName + '   |   ' + Command + '   [' + Category + ']', TObject(PtrInt(N + 1)));
  end;
  procedure AddList(List: TListBox; const Category: String);
  var N: Integer;
  begin
    for N := 0 to List.Items.Count - 1 do
      Add(Category, List.Items[N], BuiltInCommand(List, N));
  end;
begin
  if not Assigned(QuickResults) or not Assigned(config) then Exit;
  Query := Trim(UTF8LowerCase(QuickSearch.Text));
  QuickResults.Items.Clear;
  QuickCommands.Clear;
  QuickInsertButton.Enabled := False;
  if Query = '' then begin HideQuickResults; Exit; end;
  EnsurePluginCatalog;
  Words := TStringList.Create;
  Ranked := TStringList.Create;
  try
    Words.Delimiter := ' ';
    Words.StrictDelimiter := True;
    Words.DelimitedText := Query;
    Ranked.Sorted := True;
    Ranked.Duplicates := dupAccept;
    AddList(SysInfoListBox, 'System');
    AddList(MiscListBox, 'Misc');
    AddList(NetworkStatsListBox, 'Network');
    AddList(WinampListBox, 'Winamp');
    AddList(ButtonsListBox, 'LCD Features');
    AddList(BOINCListBox, 'BOINC');
    AddList(FoldingAtHomeListBox, 'Folding@Home');
    for I := 0 to GameTypeComboBox.Items.Count - 1 do
      Add('Game stats', GameTypeComboBox.Items[I], BuiltInCommand(GameTypeComboBox, I));
    Add('Email', 'Message count', '$Email(' + IntToStr(Max(1, EmailAccountComboBox.ItemIndex + 1)) + ')');
    Add('Email', 'Last subject', '$EmailSub(' + IntToStr(Max(1, EmailAccountComboBox.ItemIndex + 1)) + ')');
    Add('Email', 'Last sender', '$EmailFrom(' + IntToStr(Max(1, EmailAccountComboBox.ItemIndex + 1)) + ')');
    for I := 0 to FDraftConfig.RSSList.Names.Count - 1 do
      Add('RSS', FDraftConfig.RSSList.Names[I], '$Rss(' + FDraftConfig.RSSList.Addresses[I] + ',t,1,1)');
    Config.GetPerfSettings(Settings);
    for I := 1 to MaxPerfCounters do
      if PerfSettingAssigned(Settings[I]) then
        Add('Perf', PerfSlotCaption(I, Settings[I]), PerfCommand(I, Settings[I]));
    if Assigned(FPluginKinds) then
      for I := 0 to FPluginKinds.Count - 1 do
      begin
        Entry := TPluginCatalogEntry(FPluginKinds.Objects[I]);
        if Entry.Info.Kind = pfSupport then Continue;
        CacheQuickFileExamples(Entry, FPluginKinds[I]);
        {$IFNDEF STANDALONESETUP}
        if (Length(Entry.Functions) = 0) and Assigned(LCDSmartieDisplayForm) then
          LCDSmartieDisplayForm.Data.TryCachedPluginDescriptions(FPluginKinds[I], Entry.Functions);
        {$ENDIF}
        Name := ExtractFileNameOnly(FPluginKinds[I]);
        for J := 0 to High(Entry.Functions) do
        begin
          Info := Entry.Functions[J];
          Args[0] := ''; Args[1] := '';
          Valid := True;
          for K := 0 to Min(High(Info.Parameters), 1) do
          begin
            Arg := Info.Parameters[K].DefaultValue;
            if (Arg = '') and Info.Parameters[K].Required and (Length(Info.Parameters[K].Choices) > 0) then
              Arg := Info.Parameters[K].Choices[0];
            if (Info.Parameters[K].Required and (Arg = '')) or not IsPluginArgumentSafe(Arg) then Valid := False;
            Args[K] := Arg;
          end;
          if Valid then Add('Plugin ' + Name, Info.Name + ' ' + Info.Alias,
            '$dll(' + Name + ',' + IntToStr(Info.Id) + ',' + Args[0] + ',' + Args[1] + ')');
        end;
        for J := 0 to High(Entry.Examples) do
        begin
          LabelText := Entry.Examples[J];
          P := Pos('$dll(', LowerCase(LabelText));
          if P > 0 then
          begin
            Cmd := Trim(Copy(LabelText, P, MaxInt));
            Add('Plugin ' + Name, Trim(Copy(LabelText, 1, P - 1)), Cmd);
          end;
        end;
      end;
    QuickResults.Items.BeginUpdate;
    try
      for I := 0 to Min(Ranked.Count - 1, 79) do
        QuickResults.Items.AddObject(Copy(Ranked[I], 3, MaxInt), Ranked.Objects[I]);
      if QuickResults.Items.Count = 0 then QuickResults.Items.Add('No matching commands')
      else
      begin
        QuickResults.ItemIndex := 0;
        QuickInsertButton.Enabled := True;
      end;
    finally QuickResults.Items.EndUpdate; end;
    QuickResults.Visible := True;
    if Assigned(PreviewGroup) then PreviewGroup.Visible := False;
    QuickResults.BringToFront;
  finally Ranked.Free; Words.Free; end;
end;

procedure TSetupForm.QuickResultChanged(Sender: TObject);
begin
  QuickInsertButton.Enabled := (QuickResults.ItemIndex >= 0) and
    (QuickResults.Items.Objects[QuickResults.ItemIndex] <> nil);
  if QuickInsertButton.Enabled then QuickResults.Hint := QuickResults.Items[QuickResults.ItemIndex]
  else QuickResults.Hint := 'No matching commands';
end;

procedure TSetupForm.QuickSearchKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  case Key of
    VK_ESCAPE: begin HideQuickResults; Key := 0; end;
    VK_UP, VK_DOWN:
      if QuickResults.Visible and (QuickResults.Items.Count > 0) then
      begin
        if Key = VK_UP then QuickResults.ItemIndex := Max(0, QuickResults.ItemIndex - 1)
        else QuickResults.ItemIndex := Min(QuickResults.Items.Count - 1, QuickResults.ItemIndex + 1);
        QuickResultChanged(nil);
        Key := 0;
      end;
    VK_TAB:
      if (Shift = []) and QuickResults.Visible and QuickInsertButton.Enabled then
      begin
        QuickInsertClick(nil);
        // Keep normal Tab navigation if the active line could not accept a command.
        if not QuickResults.Visible then Key := 0;
      end;
    VK_RETURN:
      begin QuickInsertClick(nil); Key := 0; end;
  end;
end;

procedure TSetupForm.QuickInsertClick(Sender: TObject);
var Index, Row, Position: Integer; Editor: TEdit; Command: String;
begin
  if (QuickResults.ItemIndex < 0) or (QuickResults.ItemIndex >= QuickResults.Items.Count) then Exit;
  Index := PtrInt(QuickResults.Items.Objects[QuickResults.ItemIndex]) - 1;
  if (Index < 0) or (Index >= QuickCommands.Count) then Exit;
  Row := LastScreenLine;
  if (Row < 1) or (Row > LineCount) then Exit;
  Editor := LineEditArray[Row];
  if not Editor.Enabled or not Editor.Visible then Exit;
  Command := QuickCommands[Index];
  Position := Editor.SelStart + Editor.SelLength;
  HideQuickResults;
  InsertGlyphAtPosition(Editor, Position, Command);
  Editor.SetFocus;
  QuickSearch.Clear;
end;

procedure TSetupForm.BuildScreenEditor;
var
  Line: Integer;
  Overflow: TLineOverflow;
  AlignChoice: TLineAlignment;
  Header: TLabel;
  EditorFontName: String;
const
  OverflowNames: array[TLineOverflow] of String = ('Scroll', 'Steady', 'Continue');
  AlignmentNames: array[TLineAlignment] of String = ('Left', 'Center');
begin
  // The legacy Modern/charset 4 request was mapped to Fixedsys by GDI.
  // Request the actual bitmap font directly and use a monospace fallback.
  if Forms.Screen.Fonts.IndexOf('Fixedsys') >= 0 then EditorFontName := 'Fixedsys'
  else EditorFontName := 'Consolas';
  WorkspacePanel := TPanel.Create(Self);
  WorkspacePanel.Parent := ScreensTabSheet;
  WorkspacePanel.BevelOuter := bvNone;
  WorkspacePanel.SetBounds(6, 144, ScreensTabSheet.ClientWidth - 12, 240);
  EditorPane := TPanel.Create(Self);
  EditorPane.Parent := WorkspacePanel;
  EditorPane.BevelOuter := bvNone;
  EditorPane.Align := alNone;
  EditorPane.Constraints.MinHeight := 64;
  LineHeader := TPanel.Create(Self);
  LineHeader.Parent := EditorPane;
  LineHeader.ParentColor := False;
  LineHeader.ParentBackground := False;
  LineHeader.Color := UiSectionSurface;
  LineHeader.BevelOuter := bvNone;
  LineHeader.Align := alTop;
  LineHeader.Height := 19;
  Header := TLabel.Create(Self);
  Header.Parent := LineHeader;
  Header.Caption := 'Screen lines';
  Header.Font.Style := [fsBold];
  Header.SetBounds(2, 1, 120, 17);
  MotionHeader := TLabel.Create(Self);
  MotionHeader.Parent := LineHeader;
  MotionHeader.Caption := 'Motion';
  MotionHeader.Font.Style := [fsBold];
  ContinueHeader := TLabel.Create(Self);
  ContinueHeader.Parent := LineHeader;
  ContinueHeader.Caption := 'Next';
  ContinueHeader.Font.Style := [fsBold];
  AlignHeader := TLabel.Create(Self);
  AlignHeader.Parent := LineHeader;
  AlignHeader.Caption := 'Align';
  AlignHeader.Font.Style := [fsBold];
  LineViewport := TScrollBox.Create(Self);
  LineViewport.Parent := EditorPane;
  LineViewport.Align := alClient;
  LineViewport.BorderStyle := bsNone;
  LineViewport.HorzScrollBar.Visible := False;
  LineViewport.VertScrollBar.Tracking := True;
  RowPanel := TPanel.Create(Self);
  RowPanel.Parent := LineViewport;
  RowPanel.BevelOuter := bvNone;
  RowPanel.SetBounds(0, 0, 500, MaxLines * 26);
  for Line := 1 to MaxLines do
  begin
    RowNumbers[Line] := TLabel.Create(Self);
    RowNumbers[Line].Parent := RowPanel;
    RowNumbers[Line].Caption := IntToStr(Line);
    LineEditArray[Line] := TEdit.Create(Self);
    with LineEditArray[Line] do
    begin
      Parent := RowPanel;
      AutoSize := False;
      AutoSelect := False;
      Font.Name := EditorFontName;
      Font.CharSet := DEFAULT_CHARSET;
      Font.Pitch := fpFixed;
      Font.Height := -Scale96ToForm(12);
      OnEnter := LineEditEnter;
      AccessibleName := 'Line ' + IntToStr(Line);
    end;
    LineEditButtonArray[Line] := TSpeedButton.Create(Self);
    with LineEditButtonArray[Line] do
    begin
      Parent := RowPanel;
      DrawEditActionIcon(Glyph, eaiPencil, Scale96ToForm(18));
      Hint := 'Open full editor for line ' + IntToStr(Line);
      ShowHint := True;
      OnClick := LineEditClick;
    end;
    LineClearButtonArray[Line] := TSpeedButton.Create(Self);
    with LineClearButtonArray[Line] do
    begin
      Parent := RowPanel;
      DrawEditActionIcon(Glyph, eaiEraser, Scale96ToForm(18));
      Hint := 'Clear line ' + IntToStr(Line);
      ShowHint := True;
      OnClick := LineClearButtonClick;
    end;
    LineUpDownArray[Line] := TUpDown.Create(Self);
    with LineUpDownArray[Line] do
    begin
      Parent := RowPanel;
      Min := 0;
      Max := 0;
      Position := 0;
      Hint := 'Move line ' + IntToStr(Line) + ' up or down. Right click to swap with any line.';
      ShowHint := True;
      PopupMenu := MoveLinePopupMenu;
      OnContextPopup := LineUpDownContextPopup;
      OnClick := LineUpDownClick;
    end;
    MoveLinePopupItems[Line] := TMenuItem.Create(MoveLinePopupMenu);
    MoveLinePopupItems[Line].Caption := 'Swap with line ' + IntToStr(Line);
    MoveLinePopupItems[Line].OnClick := MoveLineMenuItemClick;
    MoveLinePopupMenu.Items.Add(MoveLinePopupItems[Line]);
    for Overflow := Low(TLineOverflow) to High(TLineOverflow) do
    begin
      OverflowButtons[Line, Overflow] := TSpeedButton.Create(Self);
      with OverflowButtons[Line, Overflow] do
      begin
        Parent := RowPanel;
        GroupIndex := 100 + Line * 3;
        if Overflow = loContinue then
        begin
          GroupIndex := 101 + Line * 3;
          AllowAllUp := True;
          DrawEditActionIcon(Glyph, eaiContinue, Scale96ToForm(16));
        end
        else Caption := OverflowNames[Overflow];
        Tag := Line * 3 + Ord(Overflow);
        ShowHint := True;
        AccessibleName := 'Line ' + IntToStr(Line) + ' ' + OverflowNames[Overflow];
        if Overflow = loScroll then Hint := 'Scroll horizontally to show text longer than the LCD line.'
        else if Overflow = loSteady then Hint := 'Keep the line still. Text that does not fit is clipped or continued.';
        OnClick := LineOverflowClick;
      end;
    end;
    for AlignChoice := Low(TLineAlignment) to High(TLineAlignment) do
    begin
      AlignmentButtons[Line, AlignChoice] := TSpeedButton.Create(Self);
      with AlignmentButtons[Line, AlignChoice] do
      begin
        Parent := RowPanel;
        GroupIndex := 102 + Line * 3;
        Tag := Line * 2 + Ord(AlignChoice);
        Caption := AlignmentNames[AlignChoice];
        Hint := 'Align short text: ' + Caption;
        ShowHint := True;
        AccessibleName := 'Line ' + IntToStr(Line) + ' ' + Caption;
        OnClick := LineAlignmentClick;
      end;
    end;
    ContinuedLineLabel[Line] := TLabel.Create(Self);
    with ContinuedLineLabel[Line] do
    begin
      Parent := RowPanel;
      Caption := 'Continued from line ' + IntToStr(Line - 1);
      Font.Style := [fsItalic];
      Hint := 'The stored text returns when continuation is turned off.';
      ShowHint := True;
      Visible := False;
    end;
    ShutdownNumbers[Line] := TLabel.Create(Self);
    ShutdownNumbers[Line].Parent := ScrollBox2;
    ShutdownNumbers[Line].Caption := IntToStr(Line);
    ShutdownNumbers[Line].SetBounds(2, (Line - 1) * 24 + 4, 24, 16);
    ShutdownEditArray[Line] := TMemo.Create(Self);
    with ShutdownEditArray[Line] do
    begin
      Parent := ScrollBox2;
      SetBounds(26, (Line - 1) * 24, Max(100, ScrollBox2.ClientWidth - 44), 23);
      Anchors := [akTop, akLeft, akRight];
      Font.Assign(LineEditArray[Line].Font);
      OnEnter := ShutdownEditEnter;
      AccessibleName := 'Shutdown line ' + IntToStr(Line);
    end;
  end;
  LineViewport.OnResize := LayoutEditorRows;
  LayoutEditorRows(nil);
end;

procedure TSetupForm.FormCreate(Sender: TObject);
var
  pathssl: string;
  oviVersionInfo: windows.TOSVERSIONINFO;
  i, j, k: Integer;
begin
  {$IFDEF STANDALONESETUP}
  SetupForm.BorderStyle := bsSingle;
  {$ENDIF}
  if Assigned(config) then
  begin
    InitializeSetupDraft;
    LineCount := EnsureRange(config.Height, 1, MaxLines);
  end;
  BuildScreenEditor;
  // Hide unused rows before Windows creates their edit and memo handles.
  RefreshScreenLineControls;
  BuildQuickPicker;
  BuildMiscBarPreview;
  BuildPerfTab;
  BuildPluginManager;
  BuildMirrorControls;
  FToolsPanel := TToolsPanel.Create(Self);
  FToolsPanel.Parent := ToolsTabSheet;

  CCharSpeedButtonArray[1] := CChar1SpeedButton; CCharSpeedButtonArray[2] := CChar2SpeedButton;
  CCharSpeedButtonArray[3] := CChar3SpeedButton; CCharSpeedButtonArray[4] := CChar4SpeedButton;
  CCharSpeedButtonArray[5] := CChar5SpeedButton; CCharSpeedButtonArray[6] := CChar6SpeedButton;
  CCharSpeedButtonArray[7] := CChar7SpeedButton; CCharSpeedButtonArray[8] := CChar8SpeedButton;

  pathssl := ExtractFilePath(ParamStr(0)) + 'openssl\';
  // check if ssl dll exists , if not block the ssl edit !!!
  if not fileExists(pathssl + 'libeay32.dll') or not
    fileExists(pathssl + 'ssleay32.dll') then EmailSSLEdit.Enabled := False;

  // Initialize the plugin catalog when the Plugins tab or command finder needs it.
  ShowHiddenPlugins := false;

  DetectedOs := 'Unknown';
  oviVersionInfo.dwOSVersionInfoSize := SizeOf(oviVersionInfo);
  if windows.GetVersionEx(oviVersionInfo) then
    DetectedOs := inttostr(oviVersionInfo.dwMajorVersion)
    +'.'+ inttostr(oviVersionInfo.dwMinorVersion)
    +'.'+ inttostr(oviVersionInfo.dwBuildNumber);

  Caption := 'LCD Smartie ' + GetFmtFileVersion() + ' Setup';
  InfoCreditsVersion.Caption := 'v. ' + GetFmtFileVersion();
  try
    InfoCreditsLogo.Picture.LoadFromResourceName(HInstance, 'ABOUT LOGO RED');
  except
    // The program name is also available as the group caption if the resource is missing.
    InfoCreditsGroup.Caption := 'LCD Smartie';
  end;

  PixelEditor := TGlyphPixelEditor.Create(Self);
  PixelEditor.Parent := Panel2;
  PixelEditor.Align := alClient;
  PixelEditor.TabStop := True;
  PixelEditor.Hint := 'Click or drag to paint. Arrow keys move and Space toggles a pixel.';
  PixelEditor.ShowHint := True;
  PixelEditor.OnGlyphChange := CCharEditGridChange;

  for k := 0 to High(SavedCustomCharButtons) do
  begin
    SavedCustomCharButtons[k] := TSpeedButton.Create(Self);
    with SavedCustomCharButtons[k] do
    begin
      Parent := GlyphEditorScroll;
      SetBounds(8 + 23 * (k mod 8), 285 + 23 * (k div 8), 22, 22);
      GroupIndex := 1;
      Hint := 'Load saved char ' + IntToStr(k + 1) + '. Drop a char here to save it.';
      OnDragOver := GlyphDragOver;
      OnDragDrop := GlyphDragDrop;
      DragMode := dmAutomatic;
      ShowHint := True;
      Tag := k;
      OnClick := SavedCustomCharButtonClick;
    end;
    CustomCharToButtonGlyph(SavedCustomCharButtons[k], FDraftConfig.SavedCustomChars[k]);
  end;
  for k := 1 to 8 do
  begin
    GlobalGlyphButtons[k] := TSpeedButton.Create(Self);
    with GlobalGlyphButtons[k] do
    begin
      Parent := GlyphEditorScroll;
      SetBounds(8 + 23 * (k - 1), 399, 22, 33);
      Tag := k;
      GroupIndex := 1;
      Caption := IntToStr(k);
      Layout := blGlyphTop;
      Spacing := 1;
      ShowHint := True;
      OnClick := GlobalGlyphClick;
      OnDragOver := GlyphDragOver;
      OnDragDrop := GlyphDragDrop;
    end;
  end;
  RefreshGlobalGlyphs;
  CustomCharGridMirrorSpeedButton.DragMode := dmAutomatic;
  CustomCharGridMirrorSpeedButton.OnDragOver := GlyphDragOver;
  CustomCharGridMirrorSpeedButton.OnDragDrop := GlyphDragDrop;
  for k := 1 to 8 do
    with CCharSpeedButtonArray[k] do
    begin
      OnDragOver := GlyphDragOver;
      OnDragDrop := GlyphDragDrop;
    end;
  for k := 1 to MaxLines do
  begin
    LineEditArray[k].OnDragOver := GlyphDragOver;
    LineEditArray[k].OnDragDrop := GlyphDragDrop;
  end;
  SelectGlyphDestination(gdSaved, 1);
  PixelEditor.LoadGlyph(FDraftConfig.SavedCustomChars[0]);

  PreviewGroup := TGroupBox.Create(Self);
  PreviewGroup.Parent := WorkspacePanel;
  PreviewGroup.Caption := 'Live LCD preview';
  PreviewGroup.ParentBackground := False;
  PreviewGroup.SetBounds(0, WorkspacePanel.Height - 120, WorkspacePanel.ClientWidth, 120);
  PreviewGroup.Constraints.MinHeight := 76;
  PreviewSplitter := TPanel.Create(Self);
  PreviewSplitter.Name := 'PreviewSplitter';
  PreviewSplitter.Caption := '';
  PreviewSplitter.Parent := WorkspacePanel;
  PreviewSplitter.SetBounds(0, PreviewGroup.Top - 6, WorkspacePanel.ClientWidth, 6);
  PreviewSplitter.BevelOuter := bvNone;
  PreviewSplitter.ParentColor := False;
  PreviewSplitter.Color := UiSeparator;
  PreviewSplitter.Cursor := crVSplit;
  PreviewSplitter.Hint := 'Drag to resize the screen editor and live preview.';
  PreviewSplitter.ShowHint := True;
  PreviewSplitter.OnMouseDown := PreviewSplitterMouseDown;
  PreviewSplitter.OnMouseMove := PreviewSplitterMouseMove;
  PreviewSplitter.OnMouseUp := PreviewSplitterMouseUp;

  PreviewInfoLabel := TLabel.Create(Self);
  PreviewInfoLabel.Parent := PreviewGroup;
  PreviewInfoLabel.SetBounds(10, 4, Max(80, PreviewGroup.ClientWidth - 376), 17);
  PreviewInfoLabel.AutoSize := False;
  PreviewInfoLabel.Anchors := [akTop, akLeft, akRight];
  PreviewInfoLabel.Caption := 'Selected screen';
  PreviewInfoLabel.Font.Color := UiAccentText;
  PreviewInfoLabel.Font.Style := [fsBold];

  PreviewAnimate := TCheckBox.Create(Self);
  PreviewAnimate.Parent := PreviewGroup;
  PreviewAnimate.Caption := 'Animate scroll';
  PreviewAnimate.SetBounds(PreviewGroup.ClientWidth - 120, 2, 112, 19);
  PreviewAnimate.Anchors := [akTop, akRight];
  PreviewAnimate.Checked := True;
  PreviewAnimate.Hint := 'Animate scrolling and flashing. Uncheck to inspect text from its starting position.';
  PreviewAnimate.ShowHint := True;

  PreviewRefreshButton := TButton.Create(Self);
  PreviewRefreshButton.Parent := PreviewGroup;
  PreviewRefreshButton.Caption := '↻ Refresh plugins';
  PreviewRefreshButton.SetBounds(PreviewGroup.ClientWidth - 248, 0, 120, 24);
  PreviewRefreshButton.Anchors := [akTop, akRight];
  PreviewRefreshButton.Hint := 'Run the plugin functions used by this preview once, using the edited lines. The preview then keeps the returned values.';
  PreviewRefreshButton.ShowHint := True;
  PreviewRefreshButton.OnClick := PreviewRefreshPluginsClick;
  {$IFDEF STANDALONESETUP}
  PreviewRefreshButton.Enabled := False;
  {$ENDIF}

  PreviewZoom := TComboBox.Create(Self);
  PreviewZoom.Parent := PreviewGroup;
  PreviewZoom.Style := csDropDownList;
  PreviewZoom.Items.Add('Fit');
  PreviewZoom.Items.Add('1x');
  PreviewZoom.Items.Add('2x');
  PreviewZoom.Items.Add('3x');
  PreviewZoom.Items.Add('4x');
  PreviewZoom.ItemIndex := 0;
  PreviewZoom.SetBounds(PreviewGroup.ClientWidth - 316, 0, 60, 23);
  PreviewZoom.Anchors := [akTop, akRight];
  PreviewZoom.Hint := 'Fit the whole LCD or zoom to inspect individual pixels.';
  PreviewZoom.ShowHint := True;
  PreviewZoom.OnChange := PreviewZoomChanged;

  PreviewScroll := TScrollBox.Create(Self);
  PreviewScroll.Parent := PreviewGroup;
  PreviewScroll.SetBounds(4, 25, PreviewGroup.ClientWidth - 8,
    Max(10, PreviewGroup.ClientHeight - 29));
  PreviewScroll.Anchors := [akLeft, akTop, akRight, akBottom];
  PreviewScroll.BorderStyle := bsNone;
  PreviewScroll.ParentColor := False;
  PreviewScroll.Color := UiSectionSurface;
  PreviewScroll.HorzScrollBar.Tracking := True;
  PreviewScroll.VertScrollBar.Tracking := True;
  LCDPreview := TLCDPreview.Create(Self);
  LCDPreview.Parent := PreviewScroll;
  LCDPreview.Align := alClient;
  LCDPreview.Color := UiSectionSurface;
  LCDPreview.Hint := 'Uses the LCD pixel font and a separate char bank. No output is sent to the display.';
  LCDPreview.ShowHint := True;

  PreviewTimer := TTimer.Create(Self);
  PreviewTimer.Enabled := False;
  PreviewTimer.Interval := 200;
  PreviewTimer.OnTimer := PreviewTimerTick;

  ActionAddButton.Caption := '+ Add';
  ActionMoveUpButton.Caption := '↑ Move up';
  ActionMoveDownButton.Caption := '↓ Move down';
  StyleNativeSections(Self);
  LayoutScreenSections;
  LayoutOtherTabs;
  {$IF Defined(CPUX64)}

  Label80.Visible := false;
  PluginTypeLabel.Visible := false;
  {$IFEND}
end;

procedure TSetupForm.ShowTabsCheckBoxClick(Sender: TObject);
begin
  NetworkStatsTabSheet.TabVisible := ShowNetStatsCheckBox.Checked;
  MiscTabSheet.TabVisible := ShowMiscCheckBox.Checked;
  LCDFeaturesTabSheet.TabVisible := ShowLCDFeaturesCheckBox.Checked;
  PluginsTabSheet.TabVisible := ShowPluginsCheckBox.Checked;
  CCharTabSheet.TabVisible := ShowCharEditorCheckBox.Checked;
  PerfTabSheet.TabVisible := ShowPerfCheckBox.Checked;
  SysInfoTabSheet.TabVisible := ShowSysinfoCheckBox.Checked;
  WinampTabSheet.TabVisible := ShowWinampCheckBox.Checked;
  InternetTabSheet.TabVisible := ShowRssCheckBox.Checked;
  GameStatsTabSheet.TabVisible := ShowGameStatsCheckBox.Checked;
  BOINCTabSheet.TabVisible := ShowBOINCCheckBox.Checked;
  FoldingAtHomeTabSheet.TabVisible := ShowFoldingAtHomeCheckBox.Checked;
  EmailTabSheet.TabVisible := ShowEmailCheckBox.Checked;
end;

procedure TSetupForm.MainPageControlChange(Sender: TObject);
begin
  if FLoadingSetup then Exit;
  if (MainPageControl.ActivePage = TabSheet2) and FDriverHintPending then DisplayPluginListChange(nil);
  HideQuickResults;
  LayoutOtherTabs;
  if MainPageControl.ActivePage = TabSheet1 then RefreshDirectControls;
  if Assigned(FToolsPanel) then
    if MainPageControl.ActivePage = ToolsTabSheet then FToolsPanel.Activate
    else FToolsPanel.Deactivate;
  if MainPageControl.ActivePage = ScreensTabSheet then
  begin
    if LeftPageControl.ActivePage = LCDFeaturesTabSheet then
    begin
      if pos('$MObutton', VariableEdit.Text) <> 0 then VariableEdit.Text := NoVariable;
      LeftPageControl.ActivePage := WinampTabSheet;
    end;
    GameServerEdit.Text := FDraftConfig.gameServer[ScreenSpinEdit.Value, 1];
    setupbutton := 1;
    LineEditEnter(LineEditArray[1]);
  end;
end;

function TSetupForm.InsertActionRow: Integer;
begin
  Result := 0;
  if ActionsStringGrid.RowCount > MaxActions then Exit;
  Result := EnsureRange(ActionsStringGrid.Selection.Top + 1, 1, ActionsStringGrid.RowCount);
  ActionsStringGrid.InsertColRow(False, Result);
  ActionsStringGrid.Cells[ActionModeColumn, Result] := 'Auto';
  ActionsStringGrid.Cells[ActionEnabledColumn, Result] := 'True';
end;

procedure TSetupForm.UpdateActionMoveButtons;
var Row: Integer;
begin
  if not Assigned(ActionMoveUpButton) or not Assigned(ActionMoveDownButton) then Exit;
  Row := ActionsStringGrid.Row;
  ActionMoveUpButton.Enabled := Row > 1;
  ActionMoveDownButton.Enabled := (Row > 0) and (Row < ActionsStringGrid.RowCount - 1);
end;

function TSetupForm.MoveActionRow(Source, Destination: Integer): Boolean;
begin
  Result := (Source >= 1) and (Destination >= 1) and
    (Source < ActionsStringGrid.RowCount) and (Destination < ActionsStringGrid.RowCount) and
    (Source <> Destination);
  if not Result then Exit;
  ActionsStringGrid.EditorMode := False;
  ActionsStringGrid.MoveColRow(False, Source, Destination);
  ActionsStringGrid.Row := Destination;
  UpdateActionMoveButtons;
  UpdateActionDetails;
end;

procedure TSetupForm.ActionsStringGridRowMoved(Sender: TObject; IsColumn: Boolean;
  FromIndex, ToIndex: Integer);
var Row: Integer;
begin
  if IsColumn then Exit;
  ActionMonitor := Default(TActionEvaluations);
  for Row := 1 to ActionsStringGrid.RowCount - 1 do
  begin
    ActionsStringGrid.Cells[ActionLiveColumn, Row] := '';
    ActionsStringGrid.Cells[ActionStateColumn, Row] := '';
  end;
  UpdateActionMoveButtons;
  UpdateActionDetails;
end;

procedure TSetupForm.ActionMoveUpButtonClick(Sender: TObject);
begin
  MoveActionRow(ActionsStringGrid.Row, ActionsStringGrid.Row - 1);
end;

procedure TSetupForm.ActionMoveDownButtonClick(Sender: TObject);
begin
  MoveActionRow(ActionsStringGrid.Row, ActionsStringGrid.Row + 1);
end;

procedure TSetupForm.ActionAddButtonClick(Sender: TObject);
var Row: Integer;
begin
  Row := InsertActionRow;
  if Row > 0 then ActionsStringGrid.Row := Row;
  UpdateActionMoveButtons;
end;

procedure TSetupForm.DuplicateActionButtonClick(Sender: TObject);
var Source, Dest, Column: Integer;
begin
  Source := ActionsStringGrid.Selection.Top;
  if Source < 1 then Exit;
  Dest := InsertActionRow;
  if Dest = 0 then Exit;
  for Column in [ActionVariableColumn, ActionOperatorColumn, ActionTargetColumn,
    ActionModeColumn, ActionCommandColumn, ActionEnabledColumn] do
    ActionsStringGrid.Cells[Column, Dest] := ActionsStringGrid.Cells[Column, Source];
  ActionsStringGrid.Row := Dest;
  UpdateActionMoveButtons;
end;

procedure TSetupForm.ActionDeleteButtonClick(Sender: TObject);
begin
  if ActionsStringGrid.Selection.Top > 0 then ActionsStringGrid.DeleteRow(ActionsStringGrid.Selection.Top);
  ActionMonitor := Default(TActionEvaluations);
  UpdateActionMoveButtons;
end;

procedure TSetupForm.ButtonsListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := BuiltInCommand(ButtonsListBox, ButtonsListBox.ItemIndex);
end;

procedure TSetupForm.StickyCheckboxClick(Sender: TObject);
begin
  TimeToShowSpinEdit.Enabled := not StickyCheckbox.Checked;
end;

procedure TSetupForm.ColorSchemeComboBoxChange(Sender: TObject);
begin
  if ColorSchemeComboBox.ItemIndex < 0 then ColorSchemeComboBox.ItemIndex := 0;
  UpdateMiscBarPreview(Sender);
end;

procedure UpdateSetupForm(cKey: char);
begin
  if assigned(SetupForm) then
    SetupForm.LastKeyPressedEdit.Text := cKey;
end;

procedure TSetupForm.ContrastTrackBarChange(Sender: TObject);
begin
  {$IFNDEF STANDALONESETUP}
  if not FLoadingSetup and Assigned(FDraftConfig) and Assigned(LCDSmartieDisplayForm) and Assigned(LCDSmartieDisplayForm.Lcd) then
  begin
    FDisplayLevelsPreviewed := True;
    LCDSmartieDisplayForm.Lcd.setContrast(ContrastTrackBar.position);
  end;
  {$ENDIF}
end;

procedure TSetupForm.BrightnessTrackBarChange(Sender: TObject);
begin
  {$IFNDEF STANDALONESETUP}
  if not FLoadingSetup and Assigned(FDraftConfig) and Assigned(LCDSmartieDisplayForm) and Assigned(LCDSmartieDisplayForm.Lcd) then
  begin
    FDisplayLevelsPreviewed := True;
    LCDSmartieDisplayForm.Lcd.setBrightness(BrightnessTrackBar.position);
  end;
  {$ENDIF}
end;

/////// SHUTDOWN MESSAGE EDIT ///////////////

procedure TSetupForm.ShutdownEditEnter(Sender: TObject);
var
  oEdit: TMemo;
  loop: integer;
begin
  oEdit := Sender as TMemo;
  oEdit.Color := UiSelectedLine;

  for loop := 1 to MaxLines do
  if (ShutdownEditArray[loop] <> Sender) and ShutdownEditArray[loop].Enabled = True then
    ShutdownEditArray[loop].color := clWhite
  else
    shdownmessagebutton := loop;
end;

/////////////////////////////////////////////////////////////////
//////////////////// PLUGIN LIST BOX ////////////////////////////
/////////////////////////////////////////////////////////////////
// Deal with a right click in the list box
procedure TSetupForm.PluginListBoxMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var item:integer;
begin
  if Button <> mbRight then Exit;
  item := PluginListBox.ItemAtPos(Point(X,Y), true);
  if item < 0 then Exit;
  PluginListBox.ItemIndex := item;
  PluginListBoxClick(nil);
end;

// hide an item
procedure TSetupForm.HidePluginMenuItemClick(Sender: TObject);
var
  hiddenDllsIni: TIniFile;
begin
  if (SelectedPluginName = '') or (PluginFileKind(SelectedPluginName) = pfSupport) then Exit;
  hiddenDllsIni := TIniFile.Create('plugins\Hidden.ini');
  hiddenDllsIni.WriteString('HiddenDlls', SelectedPluginName, 'Hide');
  hiddenDllsIni.Free;
  Btn_PluginRefreshClick(nil);
end;

procedure TSetupForm.ScreenDestinationChanged(Sender: TObject);
  procedure ShowTarget(Spin: TSpinEdit; NameLabel: TLabel; const Action: String);
  var Number: Integer; NameText, ThemeText: String;
  begin
    Number := Spin.Value;
    NameText := '';
    ThemeText := '';
    if (Number >= 1) and (Number <= MaxScreens) then
    begin
      NameText := FDraftConfig.screen[Number].Name;
      if Number = CurrentScreen then NameText := ScreenNameEdit.Text;
      ThemeText := DraftThemeName(FDraftConfig.screen[Number].settings.theme + 1);
    end;
    Spin.Hint := Action + ' screen ' + IntToStr(Number);
    if NameText <> '' then Spin.Hint := Spin.Hint + ': ' + NameText;
    if ThemeText <> '' then Spin.Hint := Spin.Hint + ' (Theme: ' + ThemeText + ')';
    NameLabel.Caption := NameText;
    NameLabel.Hint := Spin.Hint;
    NameLabel.Visible := True;
  end;
begin
  if not Assigned(config) or not Assigned(CopyTargetName) or
     not Assigned(MoveTargetName) or not Assigned(SwapTargetName) then Exit;
  ShowTarget(CopyToScreenSpinEdit, CopyTargetName, 'Copy to');
  ShowTarget(MoveToScreenSpinEdit, MoveTargetName, 'Move to');
  ShowTarget(SwapWithScreenSpinEdit, SwapTargetName, 'Swap with');
end;

procedure TSetupForm.SaveThemeName;
begin
  if Assigned(FDraftConfig) and (FEditingThemeNumber >= 1) and (FEditingThemeNumber <= MaxThemes) then
    FDraftConfig.ThemeNames[FEditingThemeNumber] := Trim(ThemeNameEdit.Text);
end;

function TSetupForm.DraftThemeName(Number: Integer): String;
begin
  if Number = FEditingThemeNumber then Result := Trim(ThemeNameEdit.Text)
  else Result := FDraftConfig.ThemeName(Number);
end;

procedure TSetupForm.ThemeNumberChanged(Sender: TObject);
begin
  if FLoadingScreenNames or not Assigned(FDraftConfig) or not Assigned(ThemeNameEdit) then Exit;
  SaveThemeName;
  FEditingThemeNumber := ThemeNumberSpinEdit.Value;
  ThemeNameEdit.Text := FDraftConfig.ThemeName(FEditingThemeNumber);
end;

function TSetupForm.ScreenMatchesCurrentFilter(Number: Integer): Boolean;
var Rows: Integer;
begin
  Result := False;
  if not Assigned(FDraftConfig) or (Number < 1) or (Number > MaxScreens) then Exit;
  Rows := LineCount;
  if Rows < 1 then Rows := config.Height;
  Result := ScreenMatchesFilter(FDraftConfig.screen[Number], FDraftConfig.ScreenFilter, Rows,
    DraftThemeName(FDraftConfig.screen[Number].settings.theme + 1));
end;

procedure TSetupForm.UpdateScreenFilterIndicator;
var Active, Matches, HasPrevious, HasNext: Boolean; I, J, Count, Rows: Integer;
    Text: String; Draft: TScreen;
begin
  if not Assigned(FDraftConfig) then Exit;
  HideScreenNoTextMenuItem.Checked := FDraftConfig.ScreenFilter.Content = 1;
  HideScreensWithTextMenuItem.Checked := FDraftConfig.ScreenFilter.Content = 2;
  HideNotEnabledMenuItem.Checked := FDraftConfig.ScreenFilter.Status = 1;
  HideEnabledMenuItem.Checked := FDraftConfig.ScreenFilter.Status = 2;
  Active := (FDraftConfig.ScreenFilter.Status <> 0) or (FDraftConfig.ScreenFilter.Content <> 0) or (FDraftConfig.ScreenFilter.Theme <> 0) or (Trim(FDraftConfig.ScreenFilter.NameQuery) <> '');
  Count := 0;
  HasPrevious := False;
  HasNext := False;
  Rows := LineCount;
  if Rows < 1 then Rows := config.Height;
  for I := 1 to MaxScreens do
  begin
    if (I = CurrentScreen) and (ScreenSpinEdit.Value = CurrentScreen) and Assigned(LineEditArray[1]) then
    begin
      Draft := FDraftConfig.screen[I];
      Draft.Name := Trim(ScreenNameEdit.Text);
      Draft.settings.enabled := ScreenEnabledCheckBox.Checked;
      Draft.settings.theme := ThemeNumberSpinEdit.Value - 1;
      for J := 1 to EnsureRange(Rows, 1, MaxLines) do Draft.line[J].Text := LineEditArray[J].Text;
      Matches := ScreenMatchesFilter(Draft, FDraftConfig.ScreenFilter, Rows, DraftThemeName(Draft.settings.theme + 1));
    end
    else Matches := ScreenMatchesCurrentFilter(I);
    if not Matches then Continue;
    Inc(Count);
    if I < CurrentScreen then HasPrevious := True;
    if I > CurrentScreen then HasNext := True;
  end;
  Text := '';
  if FDraftConfig.ScreenFilter.Theme > 0 then Text := 'Theme ' + IntToStr(FDraftConfig.ScreenFilter.Theme);
  if FDraftConfig.ScreenFilter.Status <> 0 then
  begin
    if Text <> '' then Text := Text + ' / ';
    if FDraftConfig.ScreenFilter.Status = 1 then Text := Text + 'Enabled' else Text := Text + 'Disabled';
  end;
  if FDraftConfig.ScreenFilter.Content <> 0 then
  begin
    if Text <> '' then Text := Text + ' / ';
    if FDraftConfig.ScreenFilter.Content = 1 then Text := Text + 'With text' else Text := Text + 'Empty';
  end;
  if Trim(FDraftConfig.ScreenFilter.NameQuery) <> '' then
  begin
    if Text <> '' then Text := Text + ' / ';
    Text := Text + 'Name: ' + FDraftConfig.ScreenFilter.NameQuery;
  end;
  if Text = '' then Text := 'All screens';
  Label81.Hint := Text + ' (' + IntToStr(Count) + ' matching screens)';
  Label81.ShowHint := True;
  if Count = 0 then Label81.Caption := 'No matching screens'
  else if Active then
  begin
    if Count = 1 then Label81.Caption := '1 match | ' + Text
    else Label81.Caption := IntToStr(Count) + ' matches | ' + Text;
  end
  else Label81.Caption := Text;
  ClearScreenFilterButton.Enabled := Active;
  ClearScreenFilterMenuItem.Enabled := Active;
  if Assigned(ScreenNextButton) then ScreenNextButton.Enabled := HasNext;
  if Assigned(ScreenPreviousButton) then ScreenPreviousButton.Enabled := HasPrevious;
  if Active then
  begin
    Label82.Font.Style := [fsBold];
    Label81.Font.Style := [fsBold];
    Label81.Font.Color := clBlue;
    ScreenSpinEdit.Font.Style := [fsBold];
  end
  else
  begin
    Label82.Font.Style := [];
    Label81.Font.Style := [];
    Label81.Font.Color := clWindowText;
    ScreenSpinEdit.Font.Style := [];
  end;
end;

procedure TSetupForm.ApplyScreenFilter;
var I, Target: Integer;
begin
  if not Assigned(config) or (CurrentScreen < 1) then Exit;
  SaveScreen(CurrentScreen);
  if not ScreenMatchesCurrentFilter(CurrentScreen) then
  begin
    Target := 0;
    for I := CurrentScreen + 1 to MaxScreens do
      if ScreenMatchesCurrentFilter(I) then begin Target := I; Break; end;
    if Target = 0 then
      for I := 1 to CurrentScreen - 1 do
        if ScreenMatchesCurrentFilter(I) then begin Target := I; Break; end;
    if Target <> 0 then ScreenSpinEdit.Value := Target;
  end;
  UpdateScreenFilterIndicator;
end;

procedure TSetupForm.ScreenFilterButtonClick(Sender: TObject);
var Filter: TScreenFilter;
begin
  SaveScreen(CurrentScreen);
  Filter := FDraftConfig.ScreenFilter;
  if EditScreenFilter(Self, config, Max(1, LineCount), Filter) then
  begin
    FDraftConfig.ScreenFilter := Filter;
    ApplyScreenFilter;
  end;
end;

procedure TSetupForm.ClearScreenFilterClick(Sender: TObject);
begin
  FDraftConfig.ScreenFilter := Default(TScreenFilter);
  ApplyScreenFilter;
end;

procedure TSetupForm.HideScreenNoTextMenuItemClick(Sender: TObject);
begin
  if HideScreenNoTextMenuItem.Checked then FDraftConfig.ScreenFilter.Content := 1
  else FDraftConfig.ScreenFilter.Content := 0;
  ApplyScreenFilter;
end;

procedure TSetupForm.HideScreensWithTextMenuItemClick(Sender: TObject);
begin
  if HideScreensWithTextMenuItem.Checked then FDraftConfig.ScreenFilter.Content := 2
  else FDraftConfig.ScreenFilter.Content := 0;
  ApplyScreenFilter;
end;

procedure TSetupForm.HideNotEnabledMenuItemClick(Sender: TObject);
begin
  if HideNotEnabledMenuItem.Checked then FDraftConfig.ScreenFilter.Status := 1
  else FDraftConfig.ScreenFilter.Status := 0;
  ApplyScreenFilter;
end;

procedure TSetupForm.HideEnabledMenuItemClick(Sender: TObject);
begin
  if HideEnabledMenuItem.Checked then FDraftConfig.ScreenFilter.Status := 2
  else FDraftConfig.ScreenFilter.Status := 0;
  ApplyScreenFilter;
end;

procedure TSetupForm.UpdateProxySummary;
begin
  if Trim(FProxyServer) = '' then ProxySummaryLabel.Caption := 'Proxy: Direct connection'
  else ProxySummaryLabel.Caption := Format('Proxy: %s:%d', [FProxyServer, FProxyPort]);
  ProxySummaryLabel.Hint := ProxySummaryLabel.Caption;
  ProxySummaryLabel.ShowHint := True;
end;

procedure TSetupForm.AdvancedNetworkButtonClick(Sender: TObject);
begin
  if EditWebProxy(Self, FProxyServer, FProxyPort) then UpdateProxySummary;
end;

// unhide an item
procedure TSetupForm.UnHidePluginMenuItemClick(Sender: TObject);
var
  hiddenDllsIni: TIniFile;
begin
  if (SelectedPluginName = '') or (PluginFileKind(SelectedPluginName) = pfSupport) then Exit;
  hiddenDllsIni := TIniFile.Create('plugins\Hidden.ini');
  hiddenDllsIni.DeleteKey('HiddenDlls', SelectedPluginName);
  hiddenDllsIni.Free;
  Btn_PluginRefreshClick(nil);
end;

// Show all hidden items
procedure TSetupForm.ShowHiddenPluginsMenuItemClick(Sender: TObject);
begin
  if ShowHiddenPluginsMenuItem.Caption = 'Show Hidden Plugins' then
  begin
    ShowHiddenPlugins := true;
    ShowHiddenPluginsMenuItem.Caption := 'Hide Hidden Plugins'
  end
  else
  begin
    ShowHiddenPlugins := false;
    ShowHiddenPluginsMenuItem.Caption := 'Show Hidden Plugins'
  end;
  Btn_PluginRefreshClick(nil);
end;

procedure TSetupForm.ShowSupportingLibrariesClick(Sender: TObject);
begin
  ShowSupportingLibrariesMenuItem.Checked := not ShowSupportingLibrariesMenuItem.Checked;
  FilterPluginList;
end;

procedure TSetupForm.BuildPluginManager;
var I: Integer;
  function NewLabel(Parent: TWinControl; const Title: String): TLabel;
  begin
    Result := TLabel.Create(Self);
    Result.Parent := Parent;
    Result.AutoSize := False;
    Result.Layout := tlCenter;
    Result.Caption := Title;
  end;
begin
  FPluginLoading := True;
  try
    Label73.Visible := False;
    Label74.Visible := False;
    Label80.Visible := False;
    PluginDeveloperLabel.Visible := False;
    PluginVersionLabel.Visible := False;
    PluginTypeLabel.Visible := False;
    PluginSearchLabel := NewLabel(PluginsTabSheet, 'Search');
    PluginSearchEdit := TEdit.Create(Self);
    PluginSearchEdit.Parent := PluginsTabSheet;
    PluginSearchEdit.Name := 'PluginSearchEdit';
    PluginSearchEdit.Text := '';
    PluginSearchEdit.TextHint := 'Search plugins...';
    PluginSearchEdit.OnChange := PluginSearchChanged;
    PluginSearchEdit.AccessibleName := 'Search plugins';
    PluginV1Filter := TCheckBox.Create(Self);
    PluginV1Filter.Parent := PluginsTabSheet;
    PluginV1Filter.Name := 'PluginV1Filter';
    PluginV1Filter.Caption := 'V1';
    PluginV1Filter.Checked := True;
    PluginV1Filter.Hint := 'Show plugins using the original numbered-function API.';
    PluginV1Filter.ShowHint := True;
    PluginV1Filter.OnChange := PluginSearchChanged;
    PluginV2Filter := TCheckBox.Create(Self);
    PluginV2Filter.Parent := PluginsTabSheet;
    PluginV2Filter.Name := 'PluginV2Filter';
    PluginV2Filter.Caption := 'V2';
    PluginV2Filter.Checked := True;
    PluginV2Filter.Hint := 'Show plugins declaring V2 capabilities, including guided function and parameter descriptions.';
    PluginV2Filter.ShowHint := True;
    PluginV2Filter.OnChange := PluginSearchChanged;
    PluginStatusLabel := NewLabel(PluginsTabSheet, 'Select a plugin');
    PluginStatusLabel.Name := 'PluginHealthStatus';
    PluginStatusLabel.Font.Style := [fsBold];
    PluginStatusLabel.ShowHint := True;
    PluginMetadataLabel := NewLabel(PluginsTabSheet, '');
    PluginMetadataLabel.ShowHint := True;
    PluginExamplesLabel := NewLabel(PluginsTabSheet, 'Examples (click to load)');
    PluginExamplesLabel.Font.Style := [fsBold];
    PluginExamplesLabel.Font.Color := UiAccentText;
    PluginCommandLabel := NewLabel(PluginsTabSheet, 'Command to insert');
    PluginCommandLabel.Name := 'PluginCommandLabel';
    PluginCommandLabel.Font.Style := [fsBold];
    PluginCommandLabel.Font.Color := UiAccentText;
    PluginCommandPreview := TEdit.Create(Self);
    PluginCommandPreview.Parent := PluginsTabSheet;
    PluginCommandPreview.Name := 'PluginCommandPreview';
    PluginCommandPreview.ReadOnly := True;
    PluginCommandPreview.ShowHint := True;
    PluginCommandPreview.AccessibleName := 'Command to insert';
    PluginCommandPreview.OnChange := PluginRawCommandChanged;
    PluginEditFunctionButton := TButton.Create(Self);
    PluginEditFunctionButton.Parent := PluginsTabSheet;
    PluginEditFunctionButton.Name := 'PluginEditFunctionButton';
    PluginEditFunctionButton.Caption := 'Edit function';
    PluginEditFunctionButton.Hint := 'Return to the guided function editor.';
    PluginEditFunctionButton.ShowHint := True;
    PluginEditFunctionButton.Visible := False;
    PluginEditFunctionButton.OnClick := PluginEditFunctionClick;
    PluginSettingsButton := TButton.Create(Self);
    PluginSettingsButton.Parent := PluginsTabSheet;
    PluginSettingsButton.Name := 'PluginSettingsButton';
    PluginSettingsButton.Caption := 'Settings...';
    PluginSettingsLabel := NewLabel(PluginsTabSheet, '');
    PluginSettingsLabel.Name := 'PluginSettingsState';
    PluginSettingsLabel.ShowHint := True;
    PluginSettingsLabel.WordWrap := True;
    PluginSettingsButton.Enabled := False;
    PluginSettingsButton.Hint := 'Saved preferences for every call to this plugin in the active INI. Function arguments are entered below.';
    PluginSettingsButton.ShowHint := True;
    PluginSettingsButton.OnClick := PluginSettingsClick;
    PluginV2Panel := TPanel.Create(Self);
    PluginV2Panel.Parent := PluginsTabSheet;
    PluginV2Panel.Name := 'PluginV2Panel';
    PluginV2Panel.BevelOuter := bvNone;
    PluginV2Panel.ParentColor := False;
    PluginV2Panel.ParentBackground := False;
    PluginV2Panel.Color := UiSectionSurface;
    PluginV2Panel.Caption := '';
    PluginV2Panel.Visible := False;
    PluginFunctionLabel := NewLabel(PluginV2Panel, 'Function and arguments');
    PluginFunctionLabel.Font.Style := [fsBold];
    PluginFunctionLabel.Font.Color := UiAccentText;
    PluginFunctionCombo := TComboBox.Create(Self);
    PluginFunctionCombo.Parent := PluginV2Panel;
    PluginFunctionCombo.Name := 'PluginFunctionCombo';
    PluginFunctionCombo.Style := csDropDownList;
    PluginFunctionCombo.OnChange := PluginFunctionChanged;
    PluginFunctionCombo.AccessibleName := 'Plugin function';
    PluginAliasCheck := TCheckBox.Create(Self);
    PluginAliasCheck.Parent := PluginV2Panel;
    PluginAliasCheck.Name := 'PluginAliasCheck';
    PluginAliasCheck.Caption := 'Use name';
    PluginAliasCheck.ShowHint := True;
    PluginAliasCheck.Visible := False;
    PluginAliasCheck.OnChange := PluginParameterChanged;
    PluginFunctionDescription := NewLabel(PluginV2Panel, '');
    PluginFunctionDescription.WordWrap := True;
    PluginFunctionDescription.Layout := tlTop;
    PluginFunctionDescription.ShowHint := True;
    for I := 0 to 1 do
    begin
      PluginParameterLabels[I] := NewLabel(PluginV2Panel, '');
      PluginParameterLabels[I].ShowHint := True;
      PluginParameterStatus[I] := NewLabel(PluginV2Panel, '');
      PluginParameterStatus[I].Name := 'PluginParameterState' + IntToStr(I + 1);
      PluginParameterStatus[I].ShowHint := True;
      PluginParameterStatus[I].Visible := False;
      PluginParameterStatus[I].Font.Color := clGrayText;
      PluginParameterEdits[I] := TEdit.Create(Self);
      PluginParameterEdits[I].Parent := PluginV2Panel;
      PluginParameterEdits[I].Name := 'PluginParameterEdit' + IntToStr(I + 1);
      PluginParameterEdits[I].ShowHint := True;
      PluginParameterEdits[I].OnChange := PluginParameterChanged;
      PluginParameterChoices[I] := TComboBox.Create(Self);
      PluginParameterChoices[I].Parent := PluginV2Panel;
      PluginParameterChoices[I].Name := 'PluginParameterChoice' + IntToStr(I + 1);
      PluginParameterChoices[I].Style := csDropDown;
      PluginParameterChoices[I].ShowHint := True;
      PluginParameterChoices[I].OnChange := PluginParameterChanged;
      PluginParameterChoices[I].OnSelect := PluginParameterChanged;
    end;
    PluginNoArgumentsLabel := NewLabel(PluginV2Panel, 'No arguments required.');
    PluginNoArgumentsLabel.Font.Color := clGrayText;
    PluginNoArgumentsLabel.Visible := False;
    PluginCustomModeLabel := NewLabel(PluginsTabSheet, '');
    PluginCustomModeLabel.WordWrap := True;
    PluginCustomModeLabel.Layout := tlTop;
    PluginCustomModeLabel.Visible := False;
    PluginArgumentNotice := NewLabel(PluginV2Panel, '');
    PluginArgumentNotice.ShowHint := True;
    PluginArgumentNotice.WordWrap := True;
    PluginArgumentNotice.Font.Color := clGrayText;
    PluginDemoListBox.Parent := PluginsTabSheet;
    PluginDemoListBox.Align := alNone;
    PluginDemoListBox.Anchors := [akTop, akLeft];
    PluginDemoListBox.ExtendedSelect := False;
    PluginDemoListBox.MultiSelect := False;
    PluginDemoListBox.ScrollWidth := 0;
    PluginListBox.OnDblClick := InsertButtonClick;
    PluginsTabSheet.OnResize := LayoutPluginManager;
    PluginStatusTimer := TTimer.Create(Self);
    PluginStatusTimer.Enabled := False;
    PluginStatusTimer.Interval := 1000;
    PluginStatusTimer.OnTimer := PluginStatusTick;
    LayoutPluginManager(nil);
  finally FPluginLoading := False; end;
  ClearPluginDetails;
end;

procedure TSetupForm.LayoutPluginManager(Sender: TObject);
var W, H, ListHeight, Y, I, PW, X, BuilderHeight, FooterTop, ParameterCount,
    ParameterStep: Integer;
    StackParameters, HasBuilder: Boolean;
begin
  if not Assigned(PluginCommandPreview) or not Assigned(PluginArgumentNotice) or
    not Assigned(PluginEditFunctionButton) then Exit;
  W := Max(100, PluginsTabSheet.ClientWidth);
  H := PluginsTabSheet.ClientHeight;
  if W < 220 then
  begin
    Btn_PluginRefresh.Caption := 'Refresh';
    Btn_PluginRefresh.SetBounds(3, 2, 56, 27);
    PluginDiagnosticsButton.SetBounds(63, 2, 74, 27);
    OpenPluginFolderButton.SetBounds(W - 50, 2, 47, 27);
  end
  else
  begin
    Btn_PluginRefresh.Caption := '↻ Refresh';
    Btn_PluginRefresh.SetBounds(3, 2, 64, 27);
    PluginDiagnosticsButton.SetBounds(72, 2, 84, 27);
    OpenPluginFolderButton.SetBounds(W - 55, 2, 52, 27);
  end;
  PluginSearchLabel.SetBounds(5, 33, 42, 24);
  PluginSearchEdit.SetBounds(50, 33, Max(35, W - 146), 24);
  PluginV1Filter.SetBounds(W - 92, 33, 43, 24);
  PluginV2Filter.SetBounds(W - 48, 33, 43, 24);
  PluginListBox.Anchors := [akTop, akLeft];
  FooterTop := Max(0, H - 48);
  // Reserve the same space for every function and for compound examples.
  // Only resizing the window or changing to a different plugin changes this layout.
  HasBuilder := Length(FPluginDescriptions) > 0;
  ParameterCount := Ord(PluginParameterLabels[0].Visible) + Ord(PluginParameterLabels[1].Visible);
  ParameterStep := 61;
  StackParameters := (W < 230) and (H >= 620);
  BuilderHeight := 0;
  if HasBuilder then
  begin
    BuilderHeight := 174;
    if StackParameters then Inc(BuilderHeight, ParameterStep);
  end;
  ListHeight := EnsureRange(H div 4, 42, 150);
  if HasBuilder then
    // Keep at least several example rows visible at the minimum setup size.
    ListHeight := Min(ListHeight, Max(36, FooterTop - 63 - 40 -
      Ord(FPluginHasSettings) * 32 - BuilderHeight - 136))
  else
    ListHeight := Min(ListHeight, Max(36, FooterTop - 63 - 40 -
      Ord(FPluginHasSettings) * 32 - BuilderHeight - 74));
  PluginListBox.SetBounds(3, 60, W - 6, ListHeight);
  Y := 63 + ListHeight;
  PluginStatusLabel.SetBounds(5, Y, W - 10, 20);
  PluginMetadataLabel.SetBounds(5, Y + 20, W - 10, 19);
  Inc(Y, 40);
  PluginSettingsButton.Visible := FPluginHasSettings;
  PluginSettingsLabel.Visible := FPluginHasSettings;
  if FPluginHasSettings then
  begin
    PluginSettingsButton.SetBounds(5, Y, 87, 27);
    PluginSettingsLabel.SetBounds(99, Y, Max(40, W - 105), 28);
    Inc(Y, 32);
  end;
  PluginCustomModeLabel.Visible := HasBuilder and FPluginRawMode;
  if HasBuilder then
  begin
    PluginCustomModeLabel.SetBounds(7, Y + 8, W - 14, BuilderHeight - 16);
    PluginCustomModeLabel.Caption := 'Custom example' + LineEnding + LineEnding +
      'This example uses a complete Smartie expression. Edit the command below or choose Edit function to return to the guided editor.';
    PluginV2Panel.SetBounds(3, Y, W - 6, BuilderHeight);
    PluginNoArgumentsLabel.Visible := ParameterCount = 0;
    PluginNoArgumentsLabel.SetBounds(2, 88, W - 10, 28);
    PluginFunctionLabel.SetBounds(2, 0, Max(80, Min(135, W - 108)), 25);
    if W < 250 then PluginFunctionLabel.Caption := 'Function'
    else PluginFunctionLabel.Caption := 'Function and arguments';
    PluginFunctionCombo.SetBounds(2, 26, W - 10, 25);
    PluginAliasCheck.SetBounds(W - 102, 0, 92, 25);
    PluginFunctionDescription.SetBounds(2, 53, W - 10, 35);
    PW := (W - 16) div 2;
    if StackParameters then PW := W - 10;
    for I := 0 to 1 do
    begin
      if StackParameters then
      begin
        X := 2;
        PluginParameterLabels[I].SetBounds(X, 88 + I * ParameterStep, PW, 18);
        PluginParameterEdits[I].SetBounds(X, 106 + I * ParameterStep, PW, 24);
        PluginParameterChoices[I].SetBounds(X, 106 + I * ParameterStep, PW, 24);
        PluginParameterStatus[I].SetBounds(X, 130 + I * ParameterStep, PW, 18);
      end
      else
      begin
        X := 2 + I * (PW + 4);
        PluginParameterLabels[I].SetBounds(X, 88, PW, 18);
        PluginParameterEdits[I].SetBounds(X, 106, PW, 24);
        PluginParameterChoices[I].SetBounds(X, 106, PW, 24);
        PluginParameterStatus[I].SetBounds(X, 130, PW, 18);
      end;
    end;
    PluginArgumentNotice.SetBounds(2, BuilderHeight - 24, W - 10, 24);
    Inc(Y, BuilderHeight + 3);
  end;
  PluginExamplesLabel.SetBounds(5, Y, W - 10, 20);
  PluginDemoListBox.SetBounds(3, Y + 21, W - 6, Max(20, FooterTop - Y - 24));
  PluginEditFunctionButton.Visible := FPluginRawMode and (Length(FPluginDescriptions) > 0);
  if PluginEditFunctionButton.Visible then
  begin
    PluginEditFunctionButton.SetBounds(W - 101, FooterTop - 1, 98, 21);
    PluginCommandLabel.SetBounds(5, FooterTop, W - 109, 20);
  end
  else PluginCommandLabel.SetBounds(5, FooterTop, W - 10, 20);
  PluginCommandPreview.SetBounds(3, FooterTop + 21, W - 6, 24);
end;

function TSetupForm.SelectedPluginName: String;
begin
  Result := '';
  if (PluginListBox.ItemIndex >= 0) and (PluginListBox.ItemIndex < PluginListBox.Items.Count) then
    Result := ExtractFileName(PluginListBox.Items[PluginListBox.ItemIndex]);
end;

procedure TSetupForm.PluginListBoxDrawItem(Control: TWinControl; Index: Integer;
  Rect: TRect; State: TOwnerDrawState);
var Canvas: TCanvas; Status, Name, APIText: String; NameRect, StatusRect, APIRect: TRect;
    Catalog: TPluginFileInfo; PreviousStyle: TFontStyles;
begin
  if (Index < 0) or (Index >= PluginListBox.Items.Count) then Exit;
  Canvas := PluginListBox.Canvas;
  Canvas.FillRect(Rect);
  Name := PluginListBox.Items[Index];
  Catalog := PluginCatalogInfo(Name);
  if Catalog.Kind = pfSupport then Status := 'Library'
  else Status := LCDSmartieDisplayForm.Data.GetPluginStatus(Name);
  if Pos('Unavailable:', Status) = 1 then Status := 'Unavailable'
  else if Pos('Ready', Status) = 1 then
  begin
    if Pos('Last error: Plugin settings:', Status) > 0 then Status := 'Configure'
    else if Pos('Last error:', Status) > 0 then Status := 'Last error'
    else Status := 'Ready';
  end
  else if Status = 'Library' then Status := 'Library'
  else if Catalog.Kind = pfUnknown then Status := 'Unclassified'
  else Status := 'Not loaded';
  NameRect := Rect;
  NameRect.Right := Max(NameRect.Left, NameRect.Right - 127);
  APIRect := Rect;
  APIRect.Left := NameRect.Right + 3;
  APIRect.Right := Min(Rect.Right, APIRect.Left + 33);
  StatusRect := Rect;
  StatusRect.Left := APIRect.Right + 3;
  if odSelected in State then Canvas.Font.Color := clHighlightText
  else if Assigned(FHiddenPlugins) and (FHiddenPlugins.IndexOf(Name) >= 0) then Canvas.Font.Color := clGrayText
  else Canvas.Font.Color := clWindowText;
  Canvas.TextRect(NameRect, NameRect.Left + 2, Rect.Top, Name);
  APIText := '';
  if Catalog.Kind <> pfSupport then
    case Catalog.Protocol of
      ppV1: APIText := 'V1';
      ppV2: APIText := 'V2';
      ppUnknown: APIText := '?';
    end;
  PreviousStyle := Canvas.Font.Style;
  Canvas.Font.Style := PreviousStyle + [fsBold];
  if not (odSelected in State) then
    if Catalog.Protocol = ppV2 then Canvas.Font.Color := UiAccentText
    else Canvas.Font.Color := clGrayText;
  Canvas.TextRect(APIRect, APIRect.Left, Rect.Top, APIText);
  Canvas.Font.Style := PreviousStyle;
  if not (odSelected in State) then
  begin
    if Status = 'Ready' then Canvas.Font.Color := UiSuccessText
    else if (Status = 'Unavailable') or (Status = 'Last error') or (Status = 'Configure') then Canvas.Font.Color := clMaroon
    else Canvas.Font.Color := clGrayText;
  end;
  Canvas.TextRect(StatusRect, StatusRect.Left, Rect.Top, Status);
  if odFocused in State then Canvas.DrawFocusRect(Rect);
end;

function TSetupForm.PluginCatalogInfo(const Name: String): TPluginFileInfo;
var I: Integer; Entry: TPluginCatalogEntry;
begin
  Result.Kind := pfUnknown;
  Result.Protocol := ppUnknown;
  if not Assigned(FPluginKinds) or (Name = '') then Exit;
  I := FPluginKinds.IndexOf(Name);
  if I >= 0 then Exit(TPluginCatalogEntry(FPluginKinds.Objects[I]).Info);
  Result := InspectPluginFile(ExtractFilePath(Application.ExeName) + 'plugins\' + Name);
  Entry := TPluginCatalogEntry.Create;
  Entry.Info := Result;
  FPluginKinds.AddObject(Name, Entry);
end;

function TSetupForm.PluginFileKind(const Name: String): TPluginFileKind;
begin
  Result := PluginCatalogInfo(Name).Kind;
end;

function TSetupForm.PluginProtocolLabel(const Name: String): String;
var Info: TPluginFileInfo;
begin
  Info := PluginCatalogInfo(Name);
  if Info.Kind = pfSupport then Exit('');
  case Info.Protocol of
    ppV1: Result := 'V1';
    ppV2: Result := 'V2';
  else Result := 'API unknown';
  end;
end;

procedure TSetupForm.FilterPluginList;
var Previous, Search, Name: String; I, Row: Integer; Catalog: TPluginFileInfo;
    MatchesProtocol: Boolean;
begin
  Previous := SelectedPluginName;
  Search := UTF8LowerCase(Trim(PluginSearchEdit.Text));
  FPluginLoading := True;
  FHiddenLibraryCount := 0;
  PluginListBox.Items.BeginUpdate;
  try
    PluginListBox.Directory := '.';
    PluginListBox.Directory := ExtractFilePath(ParamStr(0)) + 'plugins\';
    PluginListBox.Refresh;
    for I := PluginListBox.Count - 1 downto 0 do
    begin
      Name := PluginListBox.Items[I];
      Catalog := PluginCatalogInfo(Name);
      case Catalog.Protocol of
        ppV1: MatchesProtocol := PluginV1Filter.Checked;
        ppV2: MatchesProtocol := PluginV2Filter.Checked;
      else MatchesProtocol := PluginV1Filter.Checked and PluginV2Filter.Checked;
      end;
      // The explicit supporting-library option is independent of the API filters.
      if Catalog.Kind = pfSupport then MatchesProtocol := True;
      if (Catalog.Kind = pfSupport) and not ShowSupportingLibrariesMenuItem.Checked then
      begin
        Inc(FHiddenLibraryCount);
        PluginListBox.Items.Delete(I);
      end
      else if not MatchesProtocol or
        ((Catalog.Kind <> pfSupport) and (not ShowHiddenPlugins) and (FHiddenPlugins.IndexOf(Name) >= 0)) or
        ((Search <> '') and (Pos(Search, UTF8LowerCase(Name)) = 0)) then
          PluginListBox.Items.Delete(I);
    end;
    Row := PluginListBox.Items.IndexOf(Previous);
    PluginListBox.ItemIndex := Row;
  finally
    PluginListBox.Items.EndUpdate;
    FPluginLoading := False;
  end;
  if Row < 0 then ClearPluginDetails
  else PluginStatusTick(nil);
  if FHiddenLibraryCount > 0 then
    PluginListBox.Hint := IntToStr(FHiddenLibraryCount) +
      ' supporting libraries hidden. Right-click and choose Show supporting libraries.';

end;

procedure TSetupForm.EnsurePluginCatalog;
begin
  if not Assigned(FPluginKinds) and Assigned(PluginSearchEdit) then Btn_PluginRefreshClick(nil);
end;

procedure TSetupForm.Btn_PluginRefreshClick(Sender: TObject);
var HiddenIni: TIniFile;
begin
  if not Assigned(FHiddenPlugins) then
  begin
    FHiddenPlugins := TStringList.Create;
    FHiddenPlugins.CaseSensitive := False;
  end;
  if not Assigned(FPluginKinds) then
  begin
    FPluginKinds := TStringList.Create;
    FPluginKinds.OwnsObjects := True;
    FPluginKinds.CaseSensitive := False;
    FPluginKinds.Sorted := True;
  end;
  FPluginKinds.Clear;
  HiddenIni := TIniFile.Create('plugins\Hidden.ini');
  try
    FHiddenPlugins.Clear;
    HiddenIni.ReadSection('HiddenDlls', FHiddenPlugins);
  finally HiddenIni.Free; end;
  FilterPluginList;
  if (Sender = Btn_PluginRefresh) and (SelectedPluginName <> '') then
  begin
    FPluginMetadataName := '';
    PluginListBoxClick(nil);
  end;
end;

procedure TSetupForm.PluginSearchChanged(Sender: TObject);
begin
  if not FPluginLoading and Assigned(FHiddenPlugins) then FilterPluginList;
end;

procedure TSetupForm.ClearPluginDetails;
begin
  FPluginLoading := True;
  try
    FPluginMetadataName := '';
    FPluginDescriptions := nil;
    FPluginRawMode := False;
    FPluginRawCommand := '';
    FPluginHasSettings := False;
    FPluginSettingsWarning := '';
    FPluginSettingDefinitions := nil;
    FPluginSettingValues := nil;
    if Assigned(PluginSettingsButton) then PluginSettingsButton.Enabled := False;
    if Assigned(PluginSettingsLabel) then PluginSettingsLabel.Caption := '';
    if Assigned(PluginCommandPreview) then
    begin
      PluginCommandPreview.ReadOnly := True;
      PluginCommandPreview.Text := '';
    end;
    if Assigned(PluginCommandLabel) then PluginCommandLabel.Caption := 'Command to insert';
    if Assigned(PluginV2Panel) then
    begin
      PluginV2Panel.Visible := False;
      PluginFunctionCombo.Clear;
      LayoutPluginManager(nil);
    end;
    PluginDemoListBox.Clear;
    PluginDemoListBox.ScrollWidth := 0;
    FPluginFunctionCount := 0;
    FPluginDefaultFunction := '1';
    RestartPluginMenuItem.Enabled := False;
    DirectPluginMenuItem.Enabled := False;
    HidePluginMenuItem.Enabled := False;
    UnHidePluginMenuItem.Enabled := False;
    PluginStatusLabel.Caption := 'Select a plugin';
    PluginStatusLabel.Font.Color := clWindowText;
    PluginMetadataLabel.Caption := '';
    if LeftPageControl.ActivePage = PluginsTabSheet then
    begin
      VariableEdit.Text := NoVariable;
      VariableEdit.Visible := False;
      InsertButton.Enabled := False;
    end;
  finally FPluginLoading := False; end;
end;

procedure TSetupForm.PluginStatusTick(Sender: TObject);
var Name, Status, ShortStatus: String; P: Integer;
begin
  if not Assigned(PluginStatusLabel) or not Assigned(LCDSmartieDisplayForm.Data) then Exit;
  PluginListBox.Invalidate;
  Name := SelectedPluginName;
  if Name = '' then Exit;
  if PluginFileKind(Name) = pfSupport then
  begin
    PluginStatusLabel.Caption := 'Supporting library';
    PluginStatusLabel.Font.Color := clGrayText;
    PluginStatusLabel.Hint := 'No supported Smartie function exports or managed LCDSmartie class.';
    PluginListBox.Hint := Name + LineEnding + PluginStatusLabel.Hint;
    Exit;
  end;
  Status := LCDSmartieDisplayForm.Data.GetPluginStatus(Name);
  ShortStatus := Status;
  if Pos('Unavailable:', Status) = 1 then
  begin
    ShortStatus := 'Unavailable - see diagnostics';
    PluginStatusLabel.Font.Color := UiErrorText;
  end
  else if Pos('Ready', Status) = 1 then
  begin
    if Pos('Last error: Plugin settings:', Status) > 0 then
    begin ShortStatus := 'Settings need attention'; PluginStatusLabel.Font.Color := UiErrorText; end
    else if Pos('Last error:', Status) > 0 then
    begin ShortStatus := 'Ready - last call reported an error'; PluginStatusLabel.Font.Color := UiErrorText; end
    else
    begin
      P := Pos(' | PID', Status);
      if P > 0 then ShortStatus := Copy(Status, 1, P - 1);
      if FPluginFunctionCount > 0 then
        ShortStatus := ShortStatus + ' | ' + IntToStr(FPluginFunctionCount) + ' functions';
      PluginStatusLabel.Font.Color := UiSuccessText;
    end;
  end
  else PluginStatusLabel.Font.Color := clGrayText;
  if PluginStatusLabel.Caption <> ShortStatus then PluginStatusLabel.Caption := ShortStatus;
  PluginStatusLabel.Hint := Status;
  PluginListBox.Hint := Name + LineEnding + Status;
  case PluginCatalogInfo(Name).Protocol of
    ppV1: PluginListBox.Hint := PluginListBox.Hint + LineEnding + 'V1 - original plugin API';
    ppV2: PluginListBox.Hint := PluginListBox.Hint + LineEnding + 'V2 - declares optional plugin capabilities';
  else PluginListBox.Hint := PluginListBox.Hint + LineEnding + 'API version could not be determined without loading.';
  end;
  if FHiddenLibraryCount > 0 then
    PluginListBox.Hint := PluginListBox.Hint + LineEnding +
      IntToStr(FHiddenLibraryCount) + ' supporting libraries hidden (right-click to show).';
end;

procedure TSetupForm.PluginListBoxClick(Sender: TObject);
var
  PluginName, Reply, TextFileName, tfcLine: string;
  GotInfo, GotDemo: boolean;
  ErrorText: String;
  TextFileContent: TStrings;
  i, indexStart, indexEnd, p: integer;
  InfoList, Functions: TStringList;
  infoType: string;
begin
  GotInfo := false;
  GotDemo := false;
  infoType := 'None';
  if FPluginLoading then Exit;
  PluginName := SelectedPluginName;
  if PluginName = '' then begin ClearPluginDetails; Exit; end;
  if SameText(FPluginMetadataName, PluginName) then begin PluginStatusTick(nil); Exit; end;
  ClearPluginDetails;
  FPluginMetadataName := PluginName;
  if PluginFileKind(PluginName) = pfSupport then
  begin
    PluginMetadataLabel.Caption := 'Dependency DLL';
    PluginDemoListBox.Items.Add('This is a supporting library.');
    PluginDemoListBox.Items.Add('No Smartie plugin functions detected.');
    RefreshPluginCommand;
    PluginStatusTick(nil);
    Exit;
  end;
  RestartPluginMenuItem.Enabled := True;
  DirectPluginMenuItem.Enabled := True;
  HidePluginMenuItem.Enabled := True;
  UnHidePluginMenuItem.Enabled := True;
  FPluginLoading := True;
  try
  ErrorText := '';
  PluginDemoListBox.Clear;
  DirectPluginMenuItem.Checked := LCDSmartieDisplayForm.Data.PluginDirect(PluginName);

  try
    LCDSmartieDisplayForm.Data.FindPlugin(PluginName);
  except
  end;

  PluginDeveloperLabel.Caption := 'N/A';
  PluginVersionLabel.Caption := 'N/A';

  VariableEdit.Text := '$dll('+ExtractFileNameOnly(PluginName)+',1,,)';

  try
    reply := LCDSmartieDisplayForm.Data.GetPluginInfo(PluginName);

    if not (reply = '') then begin
      InfoList := TStringList.Create;
      try
        InfoList.AddDelimitedText(reply, #10, true);

      for i := 0 to InfoList.Count - 1 do begin
        tfcLine := lowercase(InfoList[i]);
        p := pos('dev', tfcLine);
        if p > 0 then begin
          p := pos(':', tfcLine);
          reply := copy(InfoList[i], p+1, length(InfoList[i]) - p + 1);
          if (reply <> '') and (reply[1] = ' ') then
            delete(reply, 1, 1);
          PluginDeveloperLabel.Caption := Trim(reply);
        end;
        p := pos('ver', tfcLine);
        if p > 0 then begin
          p := pos(':', tfcLine);
          reply := copy(InfoList[i], p+1, length(InfoList[i]) - p + 1);
          if (reply <> '') and (reply[1] = ' ') then
            delete(reply, 1, 1);
          PluginVersionLabel.Caption := Trim(reply);
        end;
      end;
      finally InfoList.Free; end;
      GotInfo := true;
      infoType := 'Dll';
    end;
  except
      on E: Exception do
          ErrorText := E.Message;
  end;

  try
    reply := LCDSmartieDisplayForm.Data.GetPluginDemos(PluginName);
    if not (reply = '') then begin
      PluginDemoListBox.Items.AddDelimitedText(reply,#10,true);
      GotDemo := true;
      infoType := 'Dll';
    end;
  except
    on E: Exception do
      ErrorText := E.Message;
  end;

  if not GotInfo or not GotDemo then
  begin
    // we can try reading the info and demos from a .txt file
    TextFileName := 'plugins\'+ExtractFileNameOnly(PluginName)+'.txt';
    if FileExists(TextFileName, false) then
    begin
      TextFileContent := TStringlist.Create;
      try
        try
          TextFileContent.LoadFromFile(TextFileName);
        except on E: Exception do ErrorText := E.Message; end;
      indexStart := TextFileContent.IndexOf('[[INFO]]');
      indexEnd := -1;
      if indexStart >= 0 then indexEnd := TextFileContent.IndexOf('[[END]]', indexStart);

      if not GotInfo and not ((indexEnd < 0) or (indexStart < 0) or ( indexEnd < indexStart)) then
      begin
        for i := indexStart+1 to  indexEnd - 1 do
        begin
          tfcLine := lowercase(TextFileContent[i]);
          p := pos('dev', tfcLine);
          if p > 0 then begin
            p := pos(':', tfcLine);
            reply := copy(TextFileContent[i], p+1, length(TextFileContent[i]) - p + 1);
            if (reply <> '') and (reply[1] = ' ') then
               delete(reply, 1, 1);
            PluginDeveloperLabel.Caption := Trim(reply);
          end;
          p := pos('ver', tfcLine);
          if p > 0 then begin
            p := pos(':', tfcLine);
            reply := copy(TextFileContent[i], p+1, length(TextFileContent[i]) - p + 1);
            if (reply <> '') and (reply[1] = ' ') then
              delete(reply, 1, 1);
            PluginVersionLabel.Caption := Trim(reply);
          end;
        end;
        GotInfo := true;
        infoType := 'Text';
      end;

      indexStart := TextFileContent.IndexOf('[[DEMO]]', 0);
      indexEnd := -1;
      if indexStart >= 0 then indexEnd := TextFileContent.IndexOf('[[END]]', indexStart);
      if not GotDemo and not ((indexEnd < 0) or (indexStart < 0) or ( indexEnd < indexStart)) then
      begin
        for i := indexStart+1 to indexEnd - 1 do
        begin
          PluginDemoListBox.Items.Add(TextFileContent[i]);
        end;
        GotDemo := true;
        infoType := 'Text';
      end;
      finally TextFileContent.Free; end;
    end;
  end;

  // type label
  case LCDSmartieDisplayForm.Data.GetPluginArch(PluginName) of
    0: PluginTypeLabel.Caption := 'N/A';
    1: PluginTypeLabel.Caption := '64-bit';
    2: PluginTypeLabel.Caption := '32-bit';
    3: PluginTypeLabel.Caption := '.NET Framework';
    4: PluginTypeLabel.Caption := '.NET 10 host';
  end;

  PluginTypeLabel.Hint := LCDSmartieDisplayForm.Data.GetPluginStatus(PluginName);
  PluginTypeLabel.ShowHint := True;
  if (ErrorText <> '') and (PluginTypeLabel.Caption = 'N/A') then PluginTypeLabel.Caption := 'Unavailable';
  PluginListBox.Hint := 'Name: ' + PluginName + LineEnding + 'Type: ' +
    PluginTypeLabel.Caption + LineEnding + 'Info source: ' + infoType + LineEnding +
    PluginTypeLabel.Hint;
  if ErrorText <> '' then PluginListBox.Hint := PluginListBox.Hint + LineEnding + ErrorText;
  Functions := TStringList.Create;
  try
    Functions.Delimiter := ',';
    Functions.StrictDelimiter := True;
    try
      Functions.DelimitedText := LCDSmartieDisplayForm.Data.GetPluginFunctions(PluginName);
      FPluginFunctionCount := Functions.Count;
      if Functions.Count > 0 then
      begin
        FPluginDefaultFunction := Functions[0];
        LoadPluginDescriptions(PluginName);
      end;
    except
      on E: Exception do
      begin
        if FPluginFunctionCount = 0 then FPluginDefaultFunction := '1';
      end;
    end;
  finally Functions.Free; end;
  // Keep long plugin examples readable with the native horizontal scrollbar.
  PluginDemoListBox.Canvas.Font.Assign(PluginDemoListBox.Font);
  P := 0;
  for I := 0 to PluginDemoListBox.Items.Count - 1 do
    P := Max(P, PluginDemoListBox.Canvas.TextWidth(PluginDemoListBox.Items[I]) + 12);
  PluginDemoListBox.ScrollWidth := P;
  CacheQuickPluginExamples(PluginName);
  UpdatePluginSettingsButton(PluginName);
  PluginMetadataLabel.Caption := PluginProtocolLabel(PluginName) + ' | ' + PluginTypeLabel.Caption;
  if PluginVersionLabel.Caption <> 'N/A' then PluginMetadataLabel.Caption := PluginMetadataLabel.Caption + '  |  v' + PluginVersionLabel.Caption;
  if PluginDeveloperLabel.Caption <> 'N/A' then PluginMetadataLabel.Caption := PluginMetadataLabel.Caption + '  |  ' + PluginDeveloperLabel.Caption;
  PluginMetadataLabel.Hint := PluginMetadataLabel.Caption;
  finally FPluginLoading := False; end;
  PluginStatusTick(nil);
  if PluginV2Panel.Visible then PluginFunctionChanged(nil)
  else RefreshPluginCommand;
end;

procedure TSetupForm.LoadPluginDescriptions(const Name: String);
var I, CatalogIndex: Integer; CaptionText: String; Entry: TPluginCatalogEntry;
begin
  if not LCDSmartieDisplayForm.Data.GetPluginFunctionDescriptions(Name, FPluginDescriptions) then Exit;
  // A descriptor inherited from another assembly may be invisible to passive inspection.
  // Once a valid V2 descriptor is received, update the cached indicator.
  CatalogIndex := FPluginKinds.IndexOf(Name);
  if CatalogIndex >= 0 then
  begin
    Entry := TPluginCatalogEntry(FPluginKinds.Objects[CatalogIndex]);
    Entry.Info.Protocol := ppV2;
    Entry.Functions := Copy(FPluginDescriptions);
  end;
  PluginFunctionCombo.Items.BeginUpdate;
  try
    PluginFunctionCombo.Clear;
    for I := 0 to High(FPluginDescriptions) do
    begin
      CaptionText := IntToStr(FPluginDescriptions[I].Id) + ' - ' + FPluginDescriptions[I].Name;
      if FPluginDescriptions[I].Alias <> '' then
        CaptionText := CaptionText + ' (' + FPluginDescriptions[I].Alias + ')';
      PluginFunctionCombo.Items.Add(CaptionText);
    end;
    PluginFunctionCombo.ItemIndex := 0;
  finally PluginFunctionCombo.Items.EndUpdate; end;
  PluginV2Panel.Visible := True;
  LayoutPluginManager(nil);
end;

procedure TSetupForm.PluginFunctionChanged(Sender: TObject);
var I, J, Index: Integer; Info: TPluginFunctionDescription;
    Param: TPluginParameterDescription; HintText, DisplayName: String;
begin
  if FPluginLoading or not PluginV2Panel.Visible then Exit;
  Index := PluginFunctionCombo.ItemIndex;
  if (Index < 0) or (Index > High(FPluginDescriptions)) then Exit;
  Info := FPluginDescriptions[Index];
  FPluginLoading := True;
  try
    if Info.Description <> '' then PluginFunctionDescription.Caption := Info.Description
    else PluginFunctionDescription.Caption := Info.Name;
    PluginFunctionDescription.Hint := Info.Description;
    PluginAliasCheck.Visible := Info.Alias <> '';
    if Info.Alias <> '' then
      PluginAliasCheck.Hint := 'Insert function name "' + Info.Alias +
        '". Clear this to insert a numbered command compatible with older versions.';
    for I := 0 to 1 do
    begin
      PluginParameterLabels[I].Visible := I < Length(Info.Parameters);
      PluginParameterStatus[I].Visible := False;
      PluginParameterStatus[I].Caption := '';
      PluginParameterEdits[I].Visible := False;
      PluginParameterChoices[I].Visible := False;
      PluginParameterEdits[I].Text := '';
      PluginParameterChoices[I].Clear;
      PluginParameterChoices[I].TextHint := '';
      if I >= Length(Info.Parameters) then Continue;
      Param := Info.Parameters[I];
      PluginParameterStatus[I].Visible := (Param.DefaultSettingKey <> '') or (Param.DefaultValue <> '');
      DisplayName := Param.Name;
      if Param.UnitName <> '' then DisplayName := DisplayName + ' (' + Param.UnitName + ')';
      if Param.Required then DisplayName := DisplayName + ' *';
      HintText := Param.Name + ' - ' + Param.Kind;
      if Param.Required then HintText := HintText + ' (required)';
      if Param.Description <> '' then HintText := HintText + LineEnding + Param.Description;
      HintText := HintText + LineEnding + 'You can also enter a Smartie expression.';
      PluginParameterLabels[I].Caption := DisplayName;
      PluginParameterLabels[I].Hint := HintText;
      if Length(Param.Choices) > 0 then
      begin
        if Param.DefaultSettingKey <> '' then
          PluginParameterChoices[I].Items.Add('');
        for J := 0 to High(Param.Choices) do
          if (Param.Choices[J] <> '') or (Param.DefaultSettingKey = '') then
            PluginParameterChoices[I].Items.Add(Param.Choices[J]);
        PluginParameterChoices[I].Text := Param.DefaultValue;
        PluginParameterChoices[I].Hint := HintText;
        PluginParameterChoices[I].AccessibleName := Param.Name;
        PluginParameterChoices[I].Visible := True;
      end
      else
      begin
        PluginParameterEdits[I].Text := Param.DefaultValue;
        PluginParameterEdits[I].TextHint := Param.Kind;
        if not Param.Required and (Param.DefaultValue = '') then
          PluginParameterEdits[I].TextHint := 'Optional';
        PluginParameterEdits[I].Hint := HintText;
        PluginParameterEdits[I].AccessibleName := Param.Name;
        PluginParameterEdits[I].Visible := True;
      end;
    end;
  finally FPluginLoading := False; end;
  LayoutPluginManager(nil);
  PluginParameterChanged(nil);
end;

procedure TSetupForm.PluginParameterChanged(Sender: TObject);
begin
  if FPluginLoading or not PluginV2Panel.Visible then Exit;
  FPluginRawMode := False;
  FPluginRawCommand := '';
  FPluginLoading := True;
  try PluginDemoListBox.ItemIndex := -1;
  finally FPluginLoading := False; end;
  RefreshPluginCommand;
end;

procedure TSetupForm.UpdatePluginArgumentStatus(Index: Integer;
  const Parameter: TPluginParameterDescription; const Value: String);
var I: Integer; DefaultDisplay, FullHint, OverrideText: String; Found, ProtectedValue: Boolean;
begin
  if not PluginParameterStatus[Index].Visible then Exit;
  if Parameter.DefaultSettingKey = '' then
  begin
    DefaultDisplay := UTF8Copy(Parameter.DefaultValue, 1, 80);
    if Value = Parameter.DefaultValue then
      PluginParameterStatus[Index].Caption := 'Suggested: ' + DefaultDisplay
    else PluginParameterStatus[Index].Caption := 'Custom (suggested: ' + DefaultDisplay + ')';
    PluginParameterStatus[Index].Hint := 'Suggested argument: ' + Parameter.DefaultValue;
    Exit;
  end;
  Found := False;
  ProtectedValue := False;
  DefaultDisplay := '';
  for I := 0 to High(FPluginSettingDefinitions) do
    if SameText(FPluginSettingDefinitions[I].Key, Parameter.DefaultSettingKey) and
      (I <= High(FPluginSettingValues)) then
    begin
      Found := True;
      ProtectedValue := FPluginSettingDefinitions[I].Kind = 'password';
      if ProtectedValue then DefaultDisplay := '(protected)'
      else if FPluginSettingValues[I].Value = '' then DefaultDisplay := '(empty)'
      else DefaultDisplay := UTF8Copy(FPluginSettingValues[I].Value, 1, 80);
      Break;
    end;
  if FPluginSettingsWarning <> '' then
  begin
    DefaultDisplay := '(check Settings)';
    FullHint := 'The linked default setting is unavailable. Open Settings to check it.';
  end
  else if not Found then
  begin
    DefaultDisplay := '(unknown)';
    FullHint := 'The plugin did not expose a matching setting.';
  end
  else FullHint := 'Default from plugin Settings: ' + DefaultDisplay;
  if Trim(Value) = '' then PluginParameterStatus[Index].Caption := 'Default: ' + DefaultDisplay
  else
  begin
    if ProtectedValue then OverrideText := '(entered value)'
    else OverrideText := UTF8Copy(Value, 1, 80);
    PluginParameterStatus[Index].Caption := 'Override: ' + OverrideText;
    FullHint := 'This argument overrides the default for this call. ' + FullHint;
  end;
  if PluginParameterEdits[Index].Visible then
    PluginParameterEdits[Index].TextHint := 'Default: ' + DefaultDisplay
  else if PluginParameterChoices[Index].Visible then
  begin
    PluginParameterChoices[Index].TextHint := 'Default: ' + DefaultDisplay;
    FullHint := FullHint + ' Select the empty choice or clear the field to use the default.';
  end;
  PluginParameterStatus[Index].Hint := FullHint;
end;

procedure TSetupForm.RefreshPluginCommand;
var Index, I: Integer; Values: array[0..1] of String; Warning, FunctionToken: String;
    Info: TPluginFunctionDescription; CommandText: String;
begin
  if not Assigned(PluginCommandPreview) then Exit;
  CommandText := '';
  Warning := '';
  PluginCommandLabel.Caption := 'Command to insert';
  if FPluginRawMode then
  begin
    CommandText := FPluginRawCommand;
    PluginCommandLabel.Caption := 'Custom command';
  end
  else if PluginV2Panel.Visible then
  begin
    Index := PluginFunctionCombo.ItemIndex;
    if (Index >= 0) and (Index <= High(FPluginDescriptions)) then
    begin
      Info := FPluginDescriptions[Index];
      Values[0] := ''; Values[1] := '';
      for I := 0 to High(Info.Parameters) do
      begin
        if PluginParameterChoices[I].Visible then Values[I] := PluginParameterChoices[I].Text
        else Values[I] := PluginParameterEdits[I].Text;
        UpdatePluginArgumentStatus(I, Info.Parameters[I], Values[I]);
        if not IsPluginArgumentSafe(Values[I]) then
          Warning := 'Check commas or parentheses. Use $Chr(44) for a comma.'
        else if Info.Parameters[I].Required and (Trim(Values[I]) = '') and (Warning = '') then
          Warning := 'Fill in required arguments (*).';
      end;
      if Warning = '' then
      begin
        FunctionToken := IntToStr(Info.Id);
        if PluginAliasCheck.Checked and (Info.Alias <> '') then FunctionToken := Info.Alias;
        CommandText := '$dll(' + ExtractFileNameOnly(SelectedPluginName) + ',' +
          FunctionToken + ',' + Values[0] + ',' + Values[1] + ')';
      end;
    end;
    if Warning = '' then
      if (Index >= 0) and (Index <= High(FPluginDescriptions)) and
        (Length(FPluginDescriptions[Index].Parameters) = 0) then Warning := ''
      else Warning := 'Arguments apply to this command only.';
  end;
  if not FPluginRawMode and not PluginV2Panel.Visible and
    (SelectedPluginName <> '') and (PluginFileKind(SelectedPluginName) <> pfSupport) then
    CommandText := '$dll(' + ExtractFileNameOnly(SelectedPluginName) + ',' + FPluginDefaultFunction + ',,)';
  if FPluginHasSettings and (FPluginSettingsWarning <> '') then
  begin
    Warning := 'Save valid Settings before inserting.';
    CommandText := '';
  end;
  if CommandText <> '' then PluginArgumentNotice.Font.Color := clGrayText
  else PluginArgumentNotice.Font.Color := UiErrorText;
  PluginArgumentNotice.Caption := Warning;
  PluginArgumentNotice.Hint := Warning;
  if FPluginRawMode and (Length(FPluginDescriptions) > 0) then
  begin
    PluginCustomModeLabel.Caption := 'Custom example' + LineEnding + LineEnding +
      'Edit the complete expression below. Choose Edit function to return to the guided editor.';
    if Warning <> '' then PluginCustomModeLabel.Caption := PluginCustomModeLabel.Caption +
      LineEnding + LineEnding + Warning;
  end;
  FPluginUpdatingCommand := True;
  try
    PluginCommandPreview.ReadOnly := not FPluginRawMode or (FPluginHasSettings and (FPluginSettingsWarning <> ''));
    if PluginCommandPreview.Text <> CommandText then PluginCommandPreview.Text := CommandText;
  finally FPluginUpdatingCommand := False; end;
  PluginCommandPreview.Hint := CommandText;
  if LeftPageControl.ActivePage = PluginsTabSheet then
  begin
    VariableEdit.Visible := False;
    if CommandText = '' then VariableEdit.Text := NoVariable
    else VariableEdit.Text := CommandText;
    VariableEdit.Hint := VariableEdit.Text;
    InsertButton.Enabled := CommandText <> '';
  end;
end;

procedure TSetupForm.PluginRawCommandChanged(Sender: TObject);
begin
  if FPluginLoading or FPluginUpdatingCommand or not FPluginRawMode then Exit;
  FPluginRawCommand := PluginCommandPreview.Text;
  RefreshPluginCommand;
end;

procedure TSetupForm.PluginEditFunctionClick(Sender: TObject);
begin
  if Length(FPluginDescriptions) = 0 then Exit;
  FPluginRawMode := False;
  FPluginRawCommand := '';
  PluginV2Panel.Visible := True;
  PluginParameterChanged(nil);
  LayoutPluginManager(nil);
  PluginFunctionCombo.SetFocus;
end;

procedure TSetupForm.UpdatePluginSettingsButton(const Name: String);
var Definitions: TPluginSettingDefinitions; Values: TPluginSettingValues; Warning: String;
    CatalogIndex, Saved, I: Integer; PreviousHasSettings: Boolean;
begin
  PreviousHasSettings := FPluginHasSettings;
  FPluginSettingsWarning := '';
  FPluginSettingDefinitions := nil;
  FPluginSettingValues := nil;
  if (Name = '') or (PluginFileKind(Name) = pfSupport) then Exit;
  try
    if LCDSmartieDisplayForm.Data.GetPluginSettings(Name, Definitions, Values, Warning) then
    begin
      FPluginHasSettings := True;
      FPluginSettingsWarning := Warning;
      FPluginSettingDefinitions := Copy(Definitions);
      FPluginSettingValues := Copy(Values);
      for I := 0 to High(FPluginSettingDefinitions) do
        if FPluginSettingDefinitions[I].Kind = 'password' then
        begin
          FPluginSettingDefinitions[I].DefaultValue := '';
          if I <= High(FPluginSettingValues) then FPluginSettingValues[I].Value := '';
        end;
      CatalogIndex := FPluginKinds.IndexOf(Name);
      if CatalogIndex >= 0 then TPluginCatalogEntry(FPluginKinds.Objects[CatalogIndex]).Info.Protocol := ppV2;
      if Warning = '' then
      begin
        Saved := Config.PluginSettings.SavedCount(Name, Definitions);
        if Saved = Length(Definitions) then PluginSettingsLabel.Caption := 'Settings saved for this INI'
        else if Saved > 0 then PluginSettingsLabel.Caption := 'Saved settings and new defaults'
        else PluginSettingsLabel.Caption := 'Plugin defaults in use';
        PluginSettingsLabel.Font.Color := clGrayText;
        PluginSettingsLabel.Hint := Config.filename;
      end;
    end;
    if PreviousHasSettings and (Length(Definitions) = 0) then
      FPluginSettingsWarning := 'Plugin settings are currently unavailable.';
  except
    if PreviousHasSettings then FPluginSettingsWarning := 'Plugin settings are currently unavailable.';
  end;
  if FPluginHasSettings and (FPluginSettingsWarning <> '') then
  begin
    PluginSettingsLabel.Caption := 'Settings need attention';
    PluginSettingsLabel.Font.Color := UiErrorText;
    PluginSettingsLabel.Hint := FPluginSettingsWarning + LineEnding + Config.filename;
  end;
  PluginSettingsButton.Enabled := FPluginHasSettings;
  if PreviousHasSettings <> FPluginHasSettings then LayoutPluginManager(nil);
end;

procedure TSetupForm.RefreshPluginDescriptionAfterSettings(const Name: String);
var OldInfo: TPluginFunctionDescription; OldValues: array[0..1] of String;
    OldIndex, I, J, ExampleIndex: Integer; WasRaw: Boolean; RawText: String;
begin
  OldIndex := PluginFunctionCombo.ItemIndex;
  WasRaw := FPluginRawMode;
  RawText := FPluginRawCommand;
  ExampleIndex := PluginDemoListBox.ItemIndex;
  if (Length(FPluginDescriptions) > 0) and (OldIndex >= 0) and (OldIndex <= High(FPluginDescriptions)) then
  begin
    OldInfo := FPluginDescriptions[OldIndex];
    for I := 0 to High(OldInfo.Parameters) do
      if PluginParameterChoices[I].Visible then OldValues[I] := PluginParameterChoices[I].Text
      else OldValues[I] := PluginParameterEdits[I].Text;
  end
  else OldInfo := Default(TPluginFunctionDescription);
  FPluginLoading := True;
  try
    PluginV2Panel.Visible := False;
    PluginFunctionCombo.Clear;
    LoadPluginDescriptions(Name);
    if PluginV2Panel.Visible then
      for I := 0 to High(FPluginDescriptions) do
        if FPluginDescriptions[I].Id = OldInfo.Id then
        begin PluginFunctionCombo.ItemIndex := I; Break; end;
  finally FPluginLoading := False; end;
  if PluginV2Panel.Visible then
  begin
    PluginFunctionChanged(nil);
    J := PluginFunctionCombo.ItemIndex;
    if (J >= 0) and (J <= High(FPluginDescriptions)) and
      (FPluginDescriptions[J].Id = OldInfo.Id) then
    begin
      FPluginLoading := True;
      try
        for I := 0 to Min(High(OldInfo.Parameters), High(FPluginDescriptions[J].Parameters)) do
          if SameText(OldInfo.Parameters[I].Name, FPluginDescriptions[J].Parameters[I].Name) and
            SameText(OldInfo.Parameters[I].Kind, FPluginDescriptions[J].Parameters[I].Kind) then
          begin
            if PluginParameterChoices[I].Visible then PluginParameterChoices[I].Text := OldValues[I]
            else PluginParameterEdits[I].Text := OldValues[I];
          end;
      finally FPluginLoading := False; end;
    end;
  end;
  if WasRaw then
  begin
    FPluginLoading := True;
    try PluginDemoListBox.ItemIndex := ExampleIndex;
    finally FPluginLoading := False; end;
    FPluginRawMode := True;
    FPluginRawCommand := RawText;
    PluginV2Panel.Visible := False;
  end;
  LayoutPluginManager(nil);
  RefreshPluginCommand;
end;

procedure TSetupForm.PluginSettingsClick(Sender: TObject);
var Name, Warning: String; Definitions: TPluginSettingDefinitions;
    Values: TPluginSettingValues; Dialog: TPluginSettingsDialog;
begin
  Name := SelectedPluginName;
  if (Name = '') or not LCDSmartieDisplayForm.Data.GetPluginSettings(Name, Definitions, Values, Warning) then
  begin
    UpdatePluginSettingsButton(Name);
    RefreshPluginCommand;
    Exit;
  end;
  Dialog := TPluginSettingsDialog.CreateSettings(Self, Name, Definitions, Values, Warning, Config.filename);
  try
    Dialog.OnApplySettings := LCDSmartieDisplayForm.Data.ApplyPluginSettings;
    RestoreWindowBounds(Dialog, Self, UnsetWindowPosition, UnsetWindowPosition, Dialog.Width, Dialog.Height);
    StyleNativeSections(Dialog);
    if Dialog.ShowModal = mrOK then
    begin
      PreviewSignature := '';
      UpdatePluginSettingsButton(Name);
      RefreshPluginDescriptionAfterSettings(Name);
      PluginStatusTick(nil);
    end;
  finally Dialog.Free; end;
end;

procedure TSetupForm.PluginDiagnosticsClick(Sender: TObject);
var Dialog: TPluginDiagnosticsForm;
begin
  Dialog := TPluginDiagnosticsForm.CreateDiagnostics(Self, LCDSmartieDisplayForm.Data);
  try
    RestoreWindowBounds(Dialog, Self, UnsetWindowPosition, UnsetWindowPosition, Dialog.Width, Dialog.Height);
    StyleNativeSections(Dialog);
    Dialog.ShowModal;
  finally Dialog.Free; end;
end;

procedure TSetupForm.RestartPluginClick(Sender: TObject);
var Name: String;
begin
  Name := SelectedPluginName;
  if (Name = '') or (PluginFileKind(Name) = pfSupport) then Exit;
  LCDSmartieDisplayForm.Data.RestartPlugin(Name);
  FPluginMetadataName := '';
  PluginListBoxClick(nil);
end;

procedure TSetupForm.DirectPluginClick(Sender: TObject);
var Name: String; Direct: Boolean;
begin
  Name := SelectedPluginName;
  if (Name = '') or (PluginFileKind(Name) = pfSupport) then Exit;
  Direct := not LCDSmartieDisplayForm.Data.PluginDirect(Name);
  if Direct and (MessageDlg('Direct execution loads a native DLL into LCD Smartie itself. A faulty plugin can freeze or crash Smartie. Use this compatibility mode for a plugin that requires it?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes) then Exit;
  LCDSmartieDisplayForm.Data.SetPluginDirect(Name, Direct);
  FPluginMetadataName := '';
  PluginListBoxClick(nil);
end;

//// Colorize demo box items
procedure TSetupForm.PluginDemoListBoxDrawItem(Control: TWinControl;
  Index: Integer; ARect: TRect; State: TOwnerDrawState);
var
  ListBox: TListBox;
  Canvas: TCanvas;
begin
  ListBox := Control as TListBox;
  Canvas := PluginDemoListBox.Canvas;
  Canvas.Font.Color := clWindowText;
  Canvas.Font.Style := [];
  Canvas.Brush.Color := clWindow;

  if (Pos('$dll', lowercase(ListBox.Items[Index])) > 0) then
  begin
    Canvas.Brush.Color := FDraftConfig.demoColF;
  end
  else
  if ((Pos('http://', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('https://', lowercase(ListBox.Items[Index])) = 1)) then
    Canvas.Brush.Color := FDraftConfig.demoColE
  else
  if ((Pos('note', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('warn', lowercase(ListBox.Items[Index])) = 1)) then
    begin
      Canvas.Brush.Color := FDraftConfig.demoColD;
      Canvas.Font.Bold := true;
    end
  else
  if (pos('   ', lowercase(ListBox.Items[Index])) = 1) then
    Canvas.Font.Bold := true
  else
  if ((Pos('---', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('###', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('***', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('>>>', lowercase(ListBox.Items[Index])) = 1)) then
    begin
       Canvas.Brush.Color := FDraftConfig.demoColC;
      Canvas.Font.Bold := true;
    end
  else
  if ((Pos('--', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('##', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('**', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('>>', lowercase(ListBox.Items[Index])) = 1)) then
    Canvas.Brush.Color := FDraftConfig.demoColB
  else
  if ((Pos('-', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('#', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('*', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('>', lowercase(ListBox.Items[Index])) = 1)) then
    Canvas.Brush.Color := FDraftConfig.demoColA
  else
//  if ((Pos(':', lowercase(ListBox.Items[Index])) = 1) or
//    (Pos(';', lowercase(ListBox.Items[Index])) = 1)) then
//    Canvas.Brush.Color := $80bcfc;

  if odSelected in State then
  begin
    Canvas.Brush.Color := clHighlight;
    Canvas.Font.Color := clHighlightText;
  end;
  Canvas.FillRect(ARect);
  Canvas.TextOut(ARect.Left, ARect.Top, ListBox.Items[Index]);

end;

//// Plugins Demos Color Chooser
procedure TSetupForm.MenuItem1Click(Sender: TObject);
begin
  PluginsColorChooser(mouse.CursorPos.X, mouse.CursorPos.Y);
end;

procedure TSetupForm.PluginsColorChooser(X, Y: integer);
var
  f: TForm;
  colButton1: TColorButton; {-}
  colLabel1: TLabel;
  colButton2: TColorButton; {--}
  colLabel2: TLabel;
  colButton3: TColorButton; {---}
  colLabel3: TLabel;
  colButton4: TColorButton; {Note}
  colLabel4: TLabel;
  colButton5: TColorButton; {http://}
  colLabel5: TLabel;
  colButton6: TColorButton; {dll}
  colLabel6: TLabel;
begin
  f := TForm.Create(nil);
  f.BorderStyle := bsDialog;
  RestoreWindowBounds(f, Self, config.DemoColorsFormLeft, config.DemoColorsFormTop, 180, 190);
  colButton1 := TColorButton.Create(f);
  colButton1.Parent := f;
  colButton1.Top := 0;
  colButton1.ButtonColor := FDraftConfig.demoColA;
  colButton1.OnColorChanged := oncolButton1ColorChanged;
  colButton1.Name := 'A';
  colLabel1 := TLabel.Create(f);
  colLabel1.Parent := f;
  colLabel1.Top := 0;
  colLabel1.Left := 80;
  colLabel1.Caption := '-, #, *, >';
  colButton2 := TColorButton.Create(f);
  colButton2.Parent := f;
  colButton2.Top := 30;
  colButton2.ButtonColor := FDraftConfig.demoColB;
  colButton2.OnColorChanged := oncolButton1ColorChanged;
  colButton2.Name := 'B';
  colLabel2 := TLabel.Create(f);
  colLabel2.Parent := f;
  colLabel2.Top := 30;
  colLabel2.Left := 80;
  colLabel2.Caption := '--, ##, **, >>';
  colButton3 := TColorButton.Create(f);
  colButton3.Parent := f;
  colButton3.Top := 60;
  colButton3.ButtonColor := FDraftConfig.demoColC;
  colButton3.OnColorChanged := oncolButton1ColorChanged;
  colButton3.Name := 'C';
  colLabel3 := TLabel.Create(f);
  colLabel3.Parent := f;
  colLabel3.Top := 60;
  colLabel3.Left := 80;
  colLabel3.Caption := '---, ###, ***, >>>';
  colButton4 := TColorButton.Create(f);
  colButton4.Parent := f;
  colButton4.Top := 90;
  colButton4.ButtonColor := FDraftConfig.demoColD;
  colButton4.OnColorChanged := oncolButton1ColorChanged;
  colButton4.Name := 'D';
  colLabel4 := TLabel.Create(f);
  colLabel4.Parent := f;
  colLabel4.Top := 90;
  colLabel4.Left := 80;
  colLabel4.Caption := 'Note, Warn';
  colButton5 := TColorButton.Create(f);
  colButton5.Parent := f;
  colButton5.Top := 120;
  colButton5.ButtonColor := FDraftConfig.demoColE;
  colButton5.OnColorChanged := oncolButton1ColorChanged;
  colButton5.Name := 'E';
  colLabel5 := TLabel.Create(f);
  colLabel5.Parent := f;
  colLabel5.Top := 120;
  colLabel5.Left := 80;
  colLabel5.Caption := 'http://, https://';
  colButton6 := TColorButton.Create(f);
  colButton6.Parent := f;
  colButton6.Top := 150;
  colButton6.ButtonColor := FDraftConfig.demoColF;
  colButton6.OnColorChanged := oncolButton1ColorChanged;
  colButton6.Name := 'F';
  colLabel6 := TLabel.Create(f);
  colLabel6.Parent := f;
  colLabel6.Top := 150;
  colLabel6.Left := 80;
  colLabel6.Caption := '$dll';
  StyleNativeSections(f);
  f.ShowModal;
  CaptureWindowPosition(f, config.DemoColorsFormLeft, config.DemoColorsFormTop);
  FDraftConfig.demoColA:=colButton1.ButtonColor;
  FDraftConfig.demoColB:=colButton2.ButtonColor;
  FDraftConfig.demoColC:=colButton3.ButtonColor;
  FDraftConfig.demoColD:=colButton4.ButtonColor;
  FDraftConfig.demoColE:=colButton5.ButtonColor;
  FDraftConfig.demoColF:=colButton6.ButtonColor;
  f.Free;
end;

procedure TSetupForm.oncolButton1ColorChanged(Sender: TObject);
begin
  with Sender as TColorButton do
    case (Name[1]) of
      'A': FDraftConfig.demoColA := ButtonColor;
      'B': FDraftConfig.demoColB := ButtonColor;
      'C': FDraftConfig.demoColC := ButtonColor;
      'D': FDraftConfig.demoColD := ButtonColor;
      'E': FDraftConfig.demoColE := ButtonColor;
      'F': FDraftConfig.demoColF := ButtonColor;
    end;

  PluginDemoListBox.Invalidate;
end;

function TSetupForm.SelectPluginExample: Boolean;
var S, CommandText, Name, Prefix, Postfix: String;
    Args: array[0..MaxArgs - 1] of String;
    Count: Cardinal;
    P, I, Id, FunctionIndex, ExampleIndex, ExampleTop: Integer;
    Named, Compatible: Boolean;
begin
  Result := False;
  if FPluginLoading then Exit;
  ExampleIndex := PluginDemoListBox.ItemIndex;
  if (ExampleIndex < 0) or (ExampleIndex >= PluginDemoListBox.Items.Count) then Exit;
  ExampleTop := PluginDemoListBox.TopIndex;
  S := PluginDemoListBox.Items[ExampleIndex];
  P := Pos('$', S);
  if P <= 0 then Exit; // Help text does not replace the current command.
  CommandText := TrimRight(Copy(S, P, Length(S) - P + 1));
  Name := SelectedPluginName;
  FunctionIndex := -1;
  Named := False;
  // Use the same argument decoder as the runtime. Only a complete single
  // call to the selected plugin can be represented by the guided editor.
  if Length(FPluginDescriptions) > 0 then
  begin
    try
      if DecodeArgs(CommandText, '$dll', MaxArgs, Args, Prefix, Postfix, Count) and
        (Count = 4) and (Prefix = '') and (Postfix = '') and
        (SameText(Args[0], Name) or SameText(Args[0], ExtractFileNameOnly(Name))) then
      begin
        if TryStrToInt(Args[1], Id) then
        begin if Id = 0 then Id := 10; end
        else
        begin
          Named := FindPluginFunctionAlias(FPluginDescriptions, Args[1], Id);
          if not Named then Id := -1;
        end;
        for I := 0 to High(FPluginDescriptions) do
          if FPluginDescriptions[I].Id = Id then
          begin
            Compatible := True;
            if Length(FPluginDescriptions[I].Parameters) < 2 then
              for P := Length(FPluginDescriptions[I].Parameters) to 1 do
                if Args[P + 2] <> '' then Compatible := False;
            if Compatible then FunctionIndex := I;
            Break;
          end;
      end;
    except
      FunctionIndex := -1; // Preserve unusual legacy examples verbatim.
    end;
  end;
  if FunctionIndex >= 0 then
  begin
    FPluginRawMode := False;
    FPluginRawCommand := '';
    FPluginLoading := True;
    try
      PluginV2Panel.Visible := True;
      PluginFunctionCombo.ItemIndex := FunctionIndex;
    finally FPluginLoading := False; end;
    PluginFunctionChanged(nil);
    FPluginLoading := True;
    try
      PluginAliasCheck.Checked := Named;
      for I := 0 to High(FPluginDescriptions[FunctionIndex].Parameters) do
        if PluginParameterChoices[I].Visible then PluginParameterChoices[I].Text := Args[I + 2]
        else PluginParameterEdits[I].Text := Args[I + 2];
      PluginDemoListBox.ItemIndex := ExampleIndex;
    finally FPluginLoading := False; end;
  end
  else
  begin
    FPluginRawMode := True;
    FPluginRawCommand := CommandText;
    PluginV2Panel.Visible := False;
  end;
  LayoutPluginManager(nil);
  // Selecting a function clears the selection internally. Restore the user's
  // viewport so a long examples list never scrolls away from the clicked item.
  PluginDemoListBox.TopIndex := ExampleTop;
  RefreshPluginCommand;
  Result := True;
end;

procedure TSetupForm.PluginDemoListBoxClick(Sender: TObject);
var S: String;
begin
  if FPluginLoading or ((Sender <> nil) and not PluginDemoListBox.Focused) then Exit;
  if (PluginDemoListBox.ItemIndex < 0) or (PluginDemoListBox.ItemIndex >= PluginDemoListBox.Items.Count) then Exit;
  S := PluginDemoListBox.Items[PluginDemoListBox.ItemIndex];
  if ((Pos('http://', LowerCase(S)) = 1) or (Pos('https://', LowerCase(S)) = 1)) and
    (GetKeyState(VK_SHIFT) < 0) then
  begin
    ShellExecute(0, nil, PChar(S), nil, nil, SW_NORMAL);
    Exit;
  end;
  SelectPluginExample;
end;

/////////////////////////////////////////////////////////////////
////////////////////////// ICON PATH ////////////////////////////
/////////////////////////////////////////////////////////////////
procedure TSetupForm.DrawPreviewIcons(const sIconFileName: string);
var
  hIcon: tIcon;
  IconPathName: string;
begin
  hIcon := TIcon.Create;
  if sIconFileName = 'default for this skin' then
    IconPathName := extractfilepath(application.exename) + LCDSmartieDisplayForm.sSkinDir + SkinSelectComboBox.Text + '\smartie.ico'
  else
    IconPathName := extractfilepath(application.exename) + LCDSmartieDisplayForm.sSkinDir + sIconFileName;

  try
    if FileExists(IconPathName) then
    begin
      GetIconFromFile(IconPathName, hIcon, SHIL_SMALL);
      TrayIconPreview16.Picture.Icon.Assign(hIcon);
      GetIconFromFile(IconPathName, hIcon, SHIL_LARGE);
      TrayIconPreview32.Picture.Icon.Assign(hIcon);
    end
    else
      TrayIconPreview32.Picture.Icon.Assign(Application.Icon);

  except
    on E: Exception do
    begin
      ShowMessage('Error' + sLineBreak + 'Unable to load Tray Icon from Skin path, ' +
        LCDSmartieDisplayForm.sSkinDir + sIconFileName + ': ' + E.Message);
      TrayIconPreview32.Picture.Icon.Assign(Application.Icon)
    end;
  end;
  hIcon.Free;
end;

procedure TSetupForm.IconSelectComboBoxChange(Sender: TObject);
begin
  if not (FLoadingSetup or FAppearanceLoading) then DrawPreviewIcons(IconSelectComboBox.Text);
end;

procedure TSetupForm.IconSelectComboBoxGetItems(Sender: TObject);
var IconFiles: TStringList; Selected, Name: String; I, Index: Integer;
begin
  if FLoadingSetup or FAppearanceLoading then Exit;
  Selected := IconSelectComboBox.Text;
  IconFiles := TStringList.Create;
  FAppearanceLoading := True;
  IconSelectComboBox.Items.BeginUpdate;
  try
    FindAllFiles(IconFiles, LCDSmartieDisplayForm.sSkinDir, '*.ico', True);
    IconSelectComboBox.Items.Clear;
    IconSelectComboBox.Items.Add('default for this skin');
    for I := 0 to IconFiles.Count - 1 do
    begin
      Name := StringReplace(IconFiles[I], LCDSmartieDisplayForm.sSkinDir, '', [rfIgnoreCase]);
      IconSelectComboBox.Items.Add(Name);
    end;
    Index := IconSelectComboBox.Items.IndexOf(Selected);
    if Index < 0 then Index := IconSelectComboBox.Items.Add(Selected);
    IconSelectComboBox.ItemIndex := Index;
  finally
    IconSelectComboBox.Items.EndUpdate;
    FAppearanceLoading := False;
    IconFiles.Free;
  end;
end;

function MyFileExists(const FileName: string): boolean;
var
  Handle: THandle;
  FindData: TWin32FindData;
begin
  Handle := FindFirstFile(PChar(FileName), FindData);
  if Handle <> INVALID_HANDLE_VALUE then
  begin
    Windows.FindClose(Handle);
    if (FindData.dwFileAttributes and FILE_ATTRIBUTE_DIRECTORY) = 0 then
      Result := True
    else
      Result := False;
  end
  else
    Result := False;
end;

/////////////////////////////////////////////////////////////////
////////////////////////// SKIN PATH ////////////////////////////
/////////////////////////////////////////////////////////////////
procedure TSetupForm.SkinSelectComboBoxChange(Sender: TObject);
begin
  if FLoadingSetup or FAppearanceLoading then Exit;
  // The actual skin is applied with the other settings. Preview the selected icon.
  DrawPreviewIcons(IconSelectComboBox.Text);
end;

procedure TSetupForm.SkinSelectComboBoxGetItems(Sender: TObject);
var ColorsFiles: TStringList; Selected, Name: String; I, Index: Integer;
begin
  if FLoadingSetup or FAppearanceLoading then Exit;
  Selected := SkinSelectComboBox.Text;
  ColorsFiles := TStringList.Create;
  FAppearanceLoading := True;
  SkinSelectComboBox.Items.BeginUpdate;
  try
    FindAllFiles(ColorsFiles, LCDSmartieDisplayForm.sSkinDir, 'colors.cfg', True);
    SkinSelectComboBox.Items.Clear;
    for I := 0 to ColorsFiles.Count - 1 do
    begin
      Name := StringReplace(ColorsFiles[I], LCDSmartieDisplayForm.sSkinDir, '', [rfIgnoreCase]);
      Name := StringReplace(Name, '\colors.cfg', '', [rfIgnoreCase]);
      SkinSelectComboBox.Items.Add(Name);
    end;
    Index := SkinSelectComboBox.Items.IndexOf(Selected);
    if Index < 0 then Index := SkinSelectComboBox.Items.Add(Selected);
    SkinSelectComboBox.ItemIndex := Index;
  finally
    SkinSelectComboBox.Items.EndUpdate;
    FAppearanceLoading := False;
    ColorsFiles.Free;
  end;
end;

/////////////////////////////////////////////////////////////////
////////////// LINE EDIT FORM BUTTONS ///////////////////////////
/////////////////////////////////////////////////////////////////
procedure TSetupForm.LineEditClick(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
    if Sender = LineEditButtonArray[loop] then
    begin
      if not assigned(FormEditArray[Loop]) then
      begin
        FormEditArray[Loop] := TFormEdit.Create(self);
        FormEditArray[Loop].Apply.OnClick := FormEditApply;
        FormEditArray[Loop].OK.OnClick := FormEditOk;
        FormEditArray[Loop].Cancel.OnClick := FormEditCancel;
        FormEditArray[Loop].Memo1.OnEnter := FormEditMemoEnter;
        FormEditArray[Loop].Memo1.OnClick := FormEditMemoOnClick;
        FormEditArray[Loop].Memo1.Font.Assign(LineEditArray[loop].Font);
        FormEditArray[Loop].Memo1.Text := LineEditArray[loop].Text;
        FormEditArray[Loop].LineNumber := loop;
        FormEditArray[Loop].Caption := FormEditArray[Loop].Caption + ' ' + inttostr(loop);
        FormEditArray[Loop].PopupMode := pmExplicit;
        FormEditArray[Loop].PopupParent := Self;
        FormEditArray[Loop].OnClose := RememberLineWindow;

        if config.Snapping then
        begin
          FormEditArray[Loop].SnapOptions.SnapFormTarget := true;
          FormEditArray[Loop].SnapOptions.SnapToForms := true;
          FormEditArray[Loop].SnapOptions.SnapToMonitor := true;
        end
        else
        begin
          FormEditArray[Loop].SnapOptions.SnapFormTarget := false;
          FormEditArray[Loop].SnapOptions.SnapToForms := false;
          FormEditArray[Loop].SnapOptions.SnapToMonitor := false;
        end;

      end;
      if not FormEditArray[Loop].Visible then
      begin
        RestoreWindowBounds(FormEditArray[Loop], Self, config.EditFormPosLeft,
          config.EditFormPosTop, config.EditFormPosWidth, config.EditFormPosHeight);
        StyleNativeSections(FormEditArray[Loop]);
        FormEditArray[Loop].Show;
      end
      else
        FormEditArray[Loop].BringToFront;
    end;
end;

procedure TSetupForm.FormEditApply(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
    if assigned(FormEditArray[Loop]) then
      if Sender = FormEditArray[loop].Apply then
      begin
        FormEditArray[loop].Memo1.Text := StringReplace(FormEditArray[loop].Memo1.Text, #13#10, ' ', [rfReplaceAll]);
        LineEditArray[FormEditArray[loop].LineNumber].Text := FormEditArray[loop].Memo1.Text;
      end;
end;

procedure TSetupForm.FormEditOk(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
    if assigned(FormEditArray[Loop]) then
      if Sender = FormEditArray[loop].OK then
      begin
        FormEditArray[loop].Memo1.Text := StringReplace(FormEditArray[loop].Memo1.Text, #13#10, ' ', [rfReplaceAll]);
        LineEditArray[FormEditArray[loop].LineNumber].Text := FormEditArray[loop].Memo1.Text;
        CaptureWindowBounds(FormEditArray[loop], config.EditFormPosLeft, config.EditFormPosTop,
          config.EditFormPosWidth, config.EditFormPosHeight);
        FormEditArray[loop].Close;
        freeandnil(FormEditArray[loop]);
      end;
end;

procedure TSetupForm.FormEditCancel(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
    if assigned(FormEditArray[Loop]) then
      if Sender = FormEditArray[loop].Cancel then
      begin
        FormEditArray[loop].Close;
        freeandnil(FormEditArray[loop]);
      end;
end;

procedure TSetupForm.FormEditMemoEnter(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
    if assigned(FormEditArray[Loop]) then
      if Sender = FormEditArray[loop].Memo1 then
      begin
        setupbutton := loop + MaxLines;
      end;
end;

procedure TSetupForm.FormEditMemoOnClick(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
    if assigned(FormEditArray[Loop]) then
      if Sender = FormEditArray[loop].Memo1 then
      begin
        setupbutton := loop + MaxLines;
      end;
end;

/////////////////////////////////////////////////////////////////
////////////// CUSTOM CHAR SPEED BUTTONS ////////////////////////
/////////////////////////////////////////////////////////////////
procedure TSetupForm.CCharSpeedButtonClick(Sender: TObject);
begin
  SelectedScreenGlyph := TSpeedButton(Sender).Tag;
  SelectGlyphDestination(gdScreen, SelectedScreenGlyph);
  CreateCCharLocSpinEdit.Value := SelectedScreenGlyph;
  LoadCCharSpeedButtonGlyphs;
end;

procedure TSetupForm.LoadCCharSpeedButtonGlyphs;
var
  Slot: Integer;
  Glyphs: TGlyphBank;
  Sources: TGlyphSources;
begin
  FDraftConfig.ResolveScreenGlyphs(ScreenSpinEdit.Value, Glyphs, Sources);
  for Slot := 1 to 8 do
  begin
    with CCharSpeedButtonArray[Slot] do
    begin
      Down := SelectedScreenGlyph = Slot;
      Caption := IntToStr(Slot);
      Hint := 'Screen slot ' + IntToStr(Slot);
      DragMode := dmAutomatic;
      case Sources[Slot] of
        gsEmpty:
          begin
            DragMode := dmManual;
            Hint := Hint + ' is empty. Drop a draft or saved char here.';
          end;
        gsGlobal:
          begin
            Caption := Caption + 'G';
            Hint := Hint + ' inherits the global char. Edit pixels to create a screen override.';
          end;
        gsScreen:
          begin
            Caption := Caption + 'S';
            Hint := Hint + ' uses a screen override.';
          end;
      end;
    end;
    CustomCharToButtonGlyph(CCharSpeedButtonArray[Slot], Glyphs[Slot]);
  end;
  ScreenGlyphEditButton.Enabled := SelectedScreenGlyph > 0;
  ScreenGlyphInsertButton.Enabled := SelectedScreenGlyph > 0;
end;

procedure TSetupForm.RefreshGlobalGlyphs;
var
  Slot: Integer;
  Definition: String;
begin
  for Slot := 1 to 8 do
  begin
    Definition := FDraftConfig.GlobalCustomCharacters[Slot];
    with GlobalGlyphButtons[Slot] do
    begin
      Hint := 'Global slot ' + IntToStr(Slot) + '. Click to edit or drop a draft here.';
      if Definition <> '' then DragMode := dmAutomatic else DragMode := dmManual;
    end;
    CustomCharToButtonGlyph(GlobalGlyphButtons[Slot], CustomStringToCustomArray(Definition));
  end;
end;

procedure TSetupForm.EditGlyphSlot(Screen, Slot: Integer);
var
  Glyphs: TGlyphBank;
  Sources: TGlyphSources;
begin
  if Screen > 0 then
  begin
    SelectGlyphDestination(gdScreen, Slot);
    FDraftConfig.ResolveScreenGlyphs(Screen, Glyphs, Sources);
    PixelEditor.LoadGlyph(Glyphs[Slot], True);
  end
  else
  begin
    SelectGlyphDestination(gdGlobal, Slot);
    PixelEditor.LoadGlyph(CustomStringToCustomArray(FDraftConfig.GlobalCustomCharacters[Slot]), True);
  end;
  CCharTabSheet.PageControl.ActivePage := CCharTabSheet;
  PixelEditor.SetFocus;
end;

procedure TSetupForm.GlobalGlyphClick(Sender: TObject);
begin
  EditGlyphSlot(0, TSpeedButton(Sender).Tag);
end;

procedure TSetupForm.ScreenGlyphEditClick(Sender: TObject);
begin
  if SelectedScreenGlyph > 0 then
    EditGlyphSlot(ScreenSpinEdit.Value, SelectedScreenGlyph);
end;

procedure TSetupForm.ScreenGlyphInsertClick(Sender: TObject);
begin
  if (SelectedScreenGlyph = 0) or not CanInsertScreenGlyph then
    Exit;
  VariableEdit.Text := '$Chr(' + IntToStr(SelectedScreenGlyph - 1) + ')';
  InsertVariableText(nil, True);
end;

procedure TSetupForm.RememberGlyphWindow(Sender: TObject; var CloseAction: TCloseAction);
begin
  CaptureWindowPosition(TCustomForm(Sender), config.CCharFormLeft, config.CCharFormTop);
end;

procedure TSetupForm.RememberLineWindow(Sender: TObject; var CloseAction: TCloseAction);
begin
  CaptureWindowBounds(TCustomForm(Sender), config.EditFormPosLeft,
    config.EditFormPosTop, config.EditFormPosWidth, config.EditFormPosHeight);
end;

procedure TSetupForm.CCharDefFormApply(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to 8 do
    FDraftConfig.screen[ScreenSpinEdit.Value].CustomCharacters[loop] := CCharDefForm.EditArray[loop].Text;
  LoadCCharSpeedButtonGlyphs;
  CaptureWindowPosition(CCharDefForm, config.CCharFormLeft, config.CCharFormTop);
end;

procedure TSetupForm.CCharDefFormOK(Sender: TObject);
begin
  CCharDefFormApply(Self);
  CCharDefForm.Close;
  freeandnil(CCharDefForm);
  setupbutton := LastScreenLine;
end;

procedure TSetupForm.CCharDefFormCancel(Sender: TObject);
begin
  CCharDefForm.Close;
  freeandnil(CCharDefForm);
  setupbutton := LastScreenLine;
end;

procedure TSetupForm.CCharDefFormEditEnter(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to 8 do
    if Sender = CCharDefForm.EditArray[loop] then
      setupbutton := loop + MaxLines * 2;
end;

/////////////////////////////////////////////////////////////////
////////////// CUSTOM CHAR EDIT TAB /////////////////////////////
/////////////////////////////////////////////////////////////////
procedure TSetupForm.CustomCharToButtonGlyph(Button: TSpeedButton; CustomArray: TCustomArray);
var
  bitmap: TBitmap;
  x, y: integer;
begin
  bitmap := TBitmap.Create;
  bitmap.Width := 5;
  bitmap.Height := 8;
  with bitmap.Canvas do
  for X := 0 to 5-1 do begin
    for Y := 0 to 8-1 do begin
      if ((CustomArray[Y] and (1 shl X)) > 0) then
        Pixels[5-1-X,Y] := clBlack
      else
        Pixels[5-1-X,Y] := Button.Color;
    end;
  end ;
  Button.Glyph.Width := 10;
  Button.Glyph.Height := 16;
  Button.Glyph.Canvas.StretchDraw(Rect(0, 0, 10, 16), bitmap);
  bitmap.free;
end;

procedure TSetupForm.CustomCharClearButtonClick(Sender: TObject);
begin
  PixelEditor.Glyph := Default(TCustomArray);
end;

procedure TSetupForm.CustomCharCreateButtonClick(Sender: TObject);
begin
  VariableEdit.Text := CustomGlyphCommand(CreateCCharLocSpinEdit.Value, PixelEditor.Glyph);
  InsertVariableText(nil, True);
end;

procedure TSetupForm.CustomCharInvertButtonClick(Sender: TObject);
var
  Glyph: TCustomArray;
  Row: Integer;
begin
  Glyph := PixelEditor.Glyph;
  for Row := Low(Glyph) to High(Glyph) do
    Glyph[Row] := Glyph[Row] xor $1F;
  PixelEditor.Glyph := Glyph;
end;

procedure TSetupForm.CustomCharUseButtonClick(Sender: TObject);
begin
  VariableEdit.Text := '$Chr('+IntToStr(CreateCCharLocSpinEdit.Value -1)+')';
  InsertVariableText(nil, True);
end;

procedure TSetupForm.GlyphMirrorClick(Sender: TObject);
var
  Glyph: TCustomArray;
  Row, Column: Integer;
  Reversed: Byte;
begin
  Glyph := PixelEditor.Glyph;
  for Row := Low(Glyph) to High(Glyph) do
  begin
    Reversed := 0;
    for Column := 0 to 4 do
      Reversed := Reversed or (((Glyph[Row] shr Column) and 1) shl (4 - Column));
    Glyph[Row] := Reversed;
  end;
  PixelEditor.Glyph := Glyph;
end;

procedure TSetupForm.GlyphUndoClick(Sender: TObject);
begin
  if PixelEditor.HasPrevious then PixelEditor.UndoRedo;
end;

function TSetupForm.CanInsertScreenGlyph: Boolean;
var
  Line: Integer;
begin
  Result := False;
  if ScreensTabSheet.PageControl.ActivePage <> ScreensTabSheet then
  begin
    ShowMessage('Open the Screens tab and select a line first.');
    Exit;
  end;
  Line := setupbutton;
  if (Line > MaxLines) and (Line <= MaxLines * 2) then
  begin
    Result := Assigned(FormEditArray[Line - MaxLines]);
    if Result then Exit;
  end;
  if (Line >= 1) and (Line <= MaxLines) then
  begin
    Result := LineEditArray[Line].Enabled and LineEditArray[Line].Visible;
    if Result then Exit;
  end;
  ShowMessage('Select an editable screen line before inserting a char.');
end;

function TSetupForm.ScreenGlyphUsedInline(Slot: Integer; IncludeReferences: Boolean): Boolean;
var
  Line, StartPos, EndPos, Number: Integer;
  Template: String;

  function ContainsSlot(const Prefix, Delimiter: String; Expected: Integer): Boolean;
  begin
    StartPos := PosEx(Prefix, Template, 1);
    while StartPos > 0 do
    begin
      Inc(StartPos, Length(Prefix));
      EndPos := PosEx(Delimiter, Template, StartPos);
      if (EndPos > StartPos) and
        TryStrToInt(Trim(Copy(Template, StartPos, EndPos - StartPos)), Number) and
        (Number = Expected) then
        Exit(True);
      StartPos := PosEx(Prefix, Template, StartPos);
    end;
    Result := False;
  end;

begin
  for Line := 1 to MaxLines do
  begin
    if Assigned(FormEditArray[Line]) then
      Template := FormEditArray[Line].Memo1.Text
    else
      Template := LineEditArray[Line].Text;
    if ContainsSlot('$CustomChar(', ',', Slot) or
      (IncludeReferences and ContainsSlot('$Chr(', ')', Slot - 1)) then
      Exit(True);
  end;
  Result := False;
end;

procedure TSetupForm.WriteScreenGlyph(Screen, Slot: Integer; const Definition: String);
begin
  FDraftConfig.screen[Screen].CustomCharacters[Slot] := Definition;
  if Screen = ScreenSpinEdit.Value then
  begin
    if Assigned(CCharDefForm) then
      CCharDefForm.EditArray[Slot].Text := Definition;
    SelectedScreenGlyph := Slot;
    LoadCCharSpeedButtonGlyphs;
  end;
end;

procedure TSetupForm.WriteGlobalGlyph(Slot: Integer; const Definition: String);
begin
  FDraftConfig.GlobalCustomCharacters[Slot] := Definition;
  RefreshGlobalGlyphs;
  LoadCCharSpeedButtonGlyphs;
end;

function TSetupForm.CurrentGlyphDestination: TGlyphDestination;
begin
  if GlyphDestinationCombo.ItemIndex < 0 then
    Result := gdSaved
  else
    Result := TGlyphDestination(GlyphDestinationCombo.ItemIndex);
end;

function TSetupForm.CurrentGlyphSlot: Integer;
begin
  Result := GlyphSlotCombo.ItemIndex + 1;
  if CurrentGlyphDestination = gdScreen then Dec(Result);
end;

procedure TSetupForm.SelectGlyphDestination(Destination: TGlyphDestination; Slot: Integer);
begin
  GlyphDestinationCombo.ItemIndex := Ord(Destination);
  GlyphDestinationChange(GlyphDestinationCombo);
  if Destination = gdScreen then
    GlyphSlotCombo.ItemIndex := Slot
  else
    GlyphSlotCombo.ItemIndex := Slot - 1;
  UpdateGlyphDestination;
end;

procedure TSetupForm.GlyphDestinationChange(Sender: TObject);
var
  Destination: TGlyphDestination;
  Slot, Count: Integer;
begin
  Destination := CurrentGlyphDestination;
  GlyphSlotCombo.Items.BeginUpdate;
  try
    GlyphSlotCombo.Items.Clear;
    if Destination = gdScreen then
      GlyphSlotCombo.Items.Add('First free');
    if Destination = gdSaved then Count := MaxSavedCustoms else Count := 8;
    for Slot := 1 to Count do
      GlyphSlotCombo.Items.Add('Slot ' + IntToStr(Slot));
    GlyphSlotCombo.ItemIndex := 0;
  finally
    GlyphSlotCombo.Items.EndUpdate;
  end;
  UpdateGlyphDestination;
end;

procedure TSetupForm.GlyphSlotChange(Sender: TObject);
begin
  UpdateGlyphDestination;
end;

procedure TSetupForm.UpdateGlyphDestination;
var
  Destination: TGlyphDestination;
  Slot, Index: Integer;
  Empty: TCustomArray;
begin
  if not Assigned(PixelEditor) or not Assigned(GlobalGlyphButtons[8]) then Exit;
  Destination := CurrentGlyphDestination;
  Slot := CurrentGlyphSlot;
  GlyphAssignButton.Enabled := Destination = gdScreen;
  GlyphSaveButton.Enabled := Slot >= 0;
  GlyphClearSlotButton.Enabled := False;
  GlyphTargetLabel.Caption := '';
  for Index := Low(SavedCustomCharButtons) to High(SavedCustomCharButtons) do
    SavedCustomCharButtons[Index].Down := (Destination = gdSaved) and (Slot = Index + 1);
  for Index := Low(GlobalGlyphButtons) to High(GlobalGlyphButtons) do
    GlobalGlyphButtons[Index].Down := (Destination = gdGlobal) and (Slot = Index);
  if Slot <= 0 then Exit;

  case Destination of
    gdSaved:
      begin
        Empty := Default(TCustomArray);
        GlyphClearSlotButton.Enabled :=
          not CompareMem(@Empty, @FDraftConfig.SavedCustomChars[Slot - 1], SizeOf(Empty));
      end;
    gdGlobal: GlyphClearSlotButton.Enabled := FDraftConfig.GlobalCustomCharacters[Slot] <> '';
    gdScreen:
      begin
        GlyphClearSlotButton.Enabled :=
          FDraftConfig.screen[ScreenSpinEdit.Value].CustomCharacters[Slot] <> '';
        if SelectedScreenGlyph <> Slot then
        begin
          SelectedScreenGlyph := Slot;
          LoadCCharSpeedButtonGlyphs;
        end;
      end;
  end;
end;

function TSetupForm.GlyphDestinationName(Destination: TGlyphDestination; Slot: Integer): String;
begin
  case Destination of
    gdSaved: Result := 'Saved slot ';
    gdGlobal: Result := 'Global slot ';
    gdScreen: Result := 'Screen ' + IntToStr(ScreenSpinEdit.Value) + ', slot ';
  end;
  Result := Result + IntToStr(Slot);
end;

function TSetupForm.FindFreeScreenGlyphSlot: Integer;
var
  Slot: Integer;
begin
  for Slot := 1 to 8 do
    if (FDraftConfig.screen[ScreenSpinEdit.Value].CustomCharacters[Slot] = '') and
      (FDraftConfig.GlobalCustomCharacters[Slot] = '') and
      not ScreenGlyphUsedInline(Slot, True) then
      Exit(Slot);
  Result := 0;
end;

function TSetupForm.SaveGlyphTo(Destination: TGlyphDestination; Slot: Integer;
  const Glyph: TCustomArray): Boolean;
begin
  Result := False;
  if (Slot < 0) or ((Slot = 0) and (Destination <> gdScreen)) then Exit;
  if (Destination = gdScreen) and (Slot = 0) then
  begin
    Slot := FindFreeScreenGlyphSlot;
    if Slot = 0 then
    begin
      GlyphTargetLabel.Caption := 'No free slot. Choose one.';
      Exit;
    end;
  end;
  case Destination of
    gdSaved:
      begin
        FDraftConfig.SavedCustomChars[Slot - 1] := Glyph;
        CustomCharToButtonGlyph(SavedCustomCharButtons[Slot - 1], Glyph);
      end;
    gdGlobal: WriteGlobalGlyph(Slot, CustomGlyphCommand(Slot, Glyph));
    gdScreen:
      begin
        if ScreenGlyphUsedInline(Slot, False) then
        begin
          GlyphTargetLabel.Caption := 'Slot is defined inline.';
          Exit;
        end;
        WriteScreenGlyph(ScreenSpinEdit.Value, Slot, CustomGlyphCommand(Slot, Glyph));
      end;
  end;
  SelectGlyphDestination(Destination, Slot);
  GlyphTargetLabel.Caption := GlyphDestinationName(Destination, Slot) + ' saved.';
  Result := True;
end;

procedure TSetupForm.GlyphClearSlotClick(Sender: TObject);
var
  Slot: Integer;
  Destination: TGlyphDestination;
begin
  Slot := CurrentGlyphSlot;
  if Slot <= 0 then Exit;
  Destination := CurrentGlyphDestination;
  case Destination of
    gdSaved:
      begin
        FDraftConfig.SavedCustomChars[Slot - 1] := Default(TCustomArray);
        CustomCharToButtonGlyph(SavedCustomCharButtons[Slot - 1], FDraftConfig.SavedCustomChars[Slot - 1]);
      end;
    gdGlobal: WriteGlobalGlyph(Slot, '');
    gdScreen: WriteScreenGlyph(ScreenSpinEdit.Value, Slot, '');
  end;
  UpdateGlyphDestination;
  GlyphTargetLabel.Caption := GlyphDestinationName(Destination, Slot) + ' cleared.';
end;

procedure TSetupForm.GlyphAssignClick(Sender: TObject);
begin
  if not CanInsertScreenGlyph then Exit;
  if SaveGlyphTo(gdScreen, CurrentGlyphSlot, PixelEditor.Glyph) then
    ScreenGlyphInsertClick(Sender);
end;

function TSetupForm.GetDraggedGlyph(Source: TObject; out Glyph: TCustomArray;
  out DisplaySlot: Integer): Boolean;
var
  Slot: Integer;
  Glyphs: TGlyphBank;
  Sources: TGlyphSources;
begin
  Result := False;
  DisplaySlot := 0;
  if Source = CustomCharGridMirrorSpeedButton then
  begin
    Glyph := PixelEditor.Glyph;
    Exit(True);
  end;
  if not (Source is TSpeedButton) then Exit;
  Slot := TSpeedButton(Source).Tag;
  if (Slot >= Low(SavedCustomCharButtons)) and (Slot <= High(SavedCustomCharButtons)) and
    (Source = SavedCustomCharButtons[Slot]) then
  begin
    Glyph := FDraftConfig.SavedCustomChars[Slot];
    Exit(True);
  end;
  if (Slot < 1) or (Slot > 8) then Exit;
  if Source = GlobalGlyphButtons[Slot] then
  begin
    if FDraftConfig.GlobalCustomCharacters[Slot] = '' then Exit;
    Glyph := CustomStringToCustomArray(FDraftConfig.GlobalCustomCharacters[Slot]);
  end
  else if Source = CCharSpeedButtonArray[Slot] then
  begin
    FDraftConfig.ResolveScreenGlyphs(ScreenSpinEdit.Value, Glyphs, Sources);
    if Sources[Slot] = gsEmpty then Exit;
    Glyph := Glyphs[Slot];
  end
  else
    Exit;
  DisplaySlot := Slot;
  Result := True;
end;

procedure TSetupForm.InsertGlyphAtPosition(Editor: TCustomEdit; Position: Integer;
  const CommandText: String);
begin
  if not Editor.CanFocus or Editor.ReadOnly then Exit;
  Editor.SetFocus;
  // Focus can select all text. Collapse the selection only after focusing,
  // then use the native edit insertion so its undo history is retained.
  Editor.SelStart := Position;
  Editor.SelLength := 0;
  Editor.SelText := CommandText;
end;

function TSetupForm.GlyphDropPosition(Editor: TEdit; X, Y: Integer): Integer;
var
  Text: UnicodeString;
  Hit, CharLocation, NextLocation: LRESULT;
  Step, CharX, NextX: Integer;
  DC: HDC;
  FontHandle, PreviousFont: HGDIOBJ;
  Extent: Windows.TSize;
begin
  // Native edit indices use UTF-16, as do the Windows widgetset's selection
  // methods. Compute the hit before focusing, which can scroll the edit.
  Text := UTF8ToUTF16(Editor.Text);
  if Text = '' then Exit(0);
  X := EnsureRange(X, 0, Max(0, Editor.ClientWidth - 1));
  Y := EnsureRange(Y, 0, Max(0, Editor.ClientHeight - 1));
  Hit := SendMessageW(Editor.Handle, EM_CHARFROMPOS, 0, MakeLParam(X, Y));
  if Hit = -1 then Exit(Editor.SelStart);
  Result := Min(Integer(LoWord(Hit)), Length(Text));
  if Result >= Length(Text) then Exit;
  // Never split a Unicode surrogate pair.
  if (Result > 0) and (Ord(Text[Result + 1]) >= $DC00) and
    (Ord(Text[Result + 1]) <= $DFFF) then Dec(Result);
  Step := 1;
  if (Result + 1 < Length(Text)) and (Ord(Text[Result + 1]) >= $D800) and
    (Ord(Text[Result + 1]) <= $DBFF) and (Ord(Text[Result + 2]) >= $DC00) and
    (Ord(Text[Result + 2]) <= $DFFF) then Step := 2;
  CharLocation := SendMessageW(Editor.Handle, EM_POSFROMCHAR, Result, 0);
  if CharLocation = -1 then Exit;
  CharX := SmallInt(LoWord(CharLocation));
  NextLocation := SendMessageW(Editor.Handle, EM_POSFROMCHAR, Result + Step, 0);
  if NextLocation <> -1 then NextX := SmallInt(LoWord(NextLocation))
  else
  begin
    // EM_POSFROMCHAR cannot return the position beyond the last character.
    // Measure that character using the edit's own font to allow appending.
    NextX := CharX + 1;
    DC := GetDC(Editor.Handle);
    if DC <> 0 then
    try
      FontHandle := HGDIOBJ(SendMessageW(Editor.Handle, WM_GETFONT, 0, 0));
      PreviousFont := SelectObject(DC, FontHandle);
      try
        if GetTextExtentPoint32W(DC, PWideChar(Text) + Result, Step, Extent) then
          NextX := CharX + Extent.cx;
      finally
        if PreviousFont <> 0 then SelectObject(DC, PreviousFont);
      end;
    finally ReleaseDC(Editor.Handle, DC); end;
  end;
  if X >= CharX + (NextX - CharX + 1) div 2 then Inc(Result, Step);
end;

procedure TSetupForm.GlyphDragOver(Sender, Source: TObject; X, Y: Integer;
  State: TDragState; var Accept: Boolean);
var
  Slot: Integer;
  Glyph: TCustomArray;
begin
  Accept := (Sender <> Source) and GetDraggedGlyph(Source, Glyph, Slot);
  if Sender is TEdit then
    Accept := Accept and (Slot > 0) and TEdit(Sender).Enabled and not TEdit(Sender).ReadOnly;
end;

procedure TSetupForm.GlyphDragDrop(Sender, Source: TObject; X, Y: Integer);
var
  Slot, DisplaySlot: Integer;
  Glyph: TCustomArray;
begin
  if (Sender = Source) or not GetDraggedGlyph(Source, Glyph, DisplaySlot) then Exit;

  if Sender is TEdit then
  begin
    if DisplaySlot = 0 then Exit;
    InsertGlyphAtPosition(TEdit(Sender), GlyphDropPosition(TEdit(Sender), X, Y),
      '$Chr(' + IntToStr(DisplaySlot - 1) + ')');
  end
  else if Sender = CustomCharGridMirrorSpeedButton then
  begin
    if DisplaySlot = 0 then
      SavedCustomCharButtonClick(Source)
    else if Source = GlobalGlyphButtons[DisplaySlot] then
      EditGlyphSlot(0, DisplaySlot)
    else
      EditGlyphSlot(ScreenSpinEdit.Value, DisplaySlot);
  end
  else if Sender is TSpeedButton then
  begin
    Slot := TSpeedButton(Sender).Tag;
    if (Slot >= Low(SavedCustomCharButtons)) and (Slot <= High(SavedCustomCharButtons)) and
      (Sender = SavedCustomCharButtons[Slot]) then
      SaveGlyphTo(gdSaved, Slot + 1, Glyph)
    else if (Slot >= 1) and (Slot <= 8) then
    begin
      if Sender = GlobalGlyphButtons[Slot] then
        SaveGlyphTo(gdGlobal, Slot, Glyph)
      else if Sender = CCharSpeedButtonArray[Slot] then
        SaveGlyphTo(gdScreen, Slot, Glyph);
    end;
  end;
end;

function NormalizeActionEnabled(const Value: String; out Enabled: String): Boolean;
var Text: String;
begin
  Text := Trim(Value);
  Result := True;
  if (Text = '') or SameText(Text, 'True') or (Text = '1') or SameText(Text, 'Yes') or SameText(Text, 'Enabled') then Enabled := 'True'
  else if SameText(Text, 'False') or (Text = '0') or SameText(Text, 'No') or SameText(Text, 'Disabled') then Enabled := 'False'
  else Result := False;
end;

function UnquoteActionValue(const Value: String): String;
var Text: String;
begin
  Text := Trim(Value);
  if (Length(Text) >= 2) and (Text[1] = '"') and (Text[Length(Text)] = '"') then
    Result := Copy(Text, 2, Length(Text) - 2)
  else Result := Value;
end;

procedure TSetupForm.ExportActionLines(Row: Integer; Lines: TStrings);
var Code, Enabled: String;
begin
  Lines.Clear;
  if (Row < 1) or (Row >= ActionsStringGrid.RowCount) then Exit;
  Code := ActionOperatorCode(ActionsStringGrid.Cells[ActionOperatorColumn, Row]);
  if (Code = '') or (Trim(ActionsStringGrid.Cells[ActionVariableColumn, Row]) = '') or
    (Trim(ActionsStringGrid.Cells[ActionCommandColumn, Row]) = '') or
    not NormalizeActionEnabled(ActionsStringGrid.Cells[ActionEnabledColumn, Row], Enabled) then Exit;
  Lines.Add('Action01Variable=' + ActionsStringGrid.Cells[ActionVariableColumn, Row]);
  Lines.Add('Action01Condition=' + Code);
  Lines.Add('Action01ConditionValue=' + ActionsStringGrid.Cells[ActionTargetColumn, Row]);
  Lines.Add('Action01Action=' + ActionsStringGrid.Cells[ActionCommandColumn, Row]);
  Lines.Add('Action01Enabled=' + Enabled);
  Lines.Add('Action01CompareMode=' + ActionMode(ActionsStringGrid.Cells[ActionModeColumn, Row]));
end;

function TSetupForm.ImportActionLines(const Lines: TStrings): Boolean;
var
  Rules: TActionRuleArray;
  Seen: array[1..MaxActions, 1..6] of Boolean;
  Key, FieldName, Value, Code, Enabled, Mode: String;
  I, J, RuleIndex, FieldIndex, Count, Dest: Integer;
  IniSection, QuotedIni: Boolean;
begin
  Result := False;
  FillChar(Seen, SizeOf(Seen), 0);
  IniSection := False;
  for I := 0 to Lines.Count - 1 do
  begin
    if SameText(Trim(Lines[I]), '[Actions]') then IniSection := True;
    Key := Trim(Lines.Names[I]);
    if Copy(Key, 1, 3) = #239#187#191 then Delete(Key, 1, 3);
    if not SameText(Copy(Key, 1, 6), 'Action') then Continue;
    J := 7;
    while (J <= Length(Key)) and (Key[J] in ['0'..'9']) do Inc(J);
    if J = 7 then Continue;
    FieldName := LowerCase(Copy(Key, J, MaxInt));
    if FieldName = 'variable' then FieldIndex := 1
    else if FieldName = 'condition' then FieldIndex := 2
    else if FieldName = 'conditionvalue' then FieldIndex := 3
    else if FieldName = 'action' then FieldIndex := 4
    else if FieldName = 'enabled' then FieldIndex := 5
    else if FieldName = 'comparemode' then FieldIndex := 6
    else Continue; // Ignore display-only columns and unrelated INI keys.
    if not TryStrToInt(Copy(Key, 7, J - 7), RuleIndex) or
      (RuleIndex < 1) or (RuleIndex > MaxActions) then Exit;
    Rules[RuleIndex, FieldIndex] := Lines.ValueFromIndex[I];
    Seen[RuleIndex, FieldIndex] := True;
  end;
  Count := 0;
  // Validate the entire import before inserting anything. Numeric rule numbers establish the order.
  for I := 1 to MaxActions do
  begin
    if not Seen[I, 1] then
    begin
      // Older configurations can retain Enabled after deleting an action.
      for J := 2 to 4 do if Seen[I, J] then Exit;
      Continue;
    end;
    if not Seen[I, 2] or not Seen[I, 3] or not Seen[I, 4] then Exit;
    QuotedIni := IniSection or (not Seen[I, 6] and
      ((UnquoteActionValue(Rules[I, 1]) <> Rules[I, 1]) or (UnquoteActionValue(Rules[I, 4]) <> Rules[I, 4])));
    if QuotedIni then
    begin
      Rules[I, 1] := UnquoteActionValue(Rules[I, 1]);
      Rules[I, 3] := UnquoteActionValue(Rules[I, 3]);
      Rules[I, 4] := UnquoteActionValue(Rules[I, 4]);
    end;
    if (Trim(Rules[I, 1]) = '') or (Trim(Rules[I, 4]) = '') then Exit;
    Value := Trim(UnquoteActionValue(Rules[I, 2]));
    Code := ActionOperator(Value);
    if (Code = '') and (ActionOperatorCode(Value) <> '') then Code := Value;
    if Code = '' then Exit;
    if not NormalizeActionEnabled(UnquoteActionValue(Rules[I, 5]), Enabled) then Exit;
    Mode := Trim(UnquoteActionValue(Rules[I, 6]));
    if (Mode <> '') and not SameText(Mode, 'Auto') and not SameText(Mode, 'Number') and not SameText(Mode, 'Text') then Exit;
    Rules[I, 2] := Code;
    Rules[I, 5] := Enabled;
    Rules[I, 6] := ActionMode(Mode);
    Inc(Count);
  end;
  if (Count = 0) or (Count + ActionsStringGrid.RowCount - 1 > MaxActions) then Exit;
  Dest := EnsureRange(ActionsStringGrid.Selection.Top + 1, 1, ActionsStringGrid.RowCount);
  for I := 1 to MaxActions do
    if Seen[I, 1] then
    begin
      ActionsStringGrid.InsertColRow(False, Dest);
      ActionsStringGrid.Cells[ActionVariableColumn, Dest] := Rules[I, 1];
      ActionsStringGrid.Cells[ActionOperatorColumn, Dest] := Rules[I, 2];
      ActionsStringGrid.Cells[ActionTargetColumn, Dest] := Rules[I, 3];
      ActionsStringGrid.Cells[ActionCommandColumn, Dest] := Rules[I, 4];
      ActionsStringGrid.Cells[ActionEnabledColumn, Dest] := Rules[I, 5];
      ActionsStringGrid.Cells[ActionModeColumn, Dest] := Rules[I, 6];
      Inc(Dest);
    end;
  ActionsStringGrid.Row := Dest - 1;
  ActionMonitor := Default(TActionEvaluations);
  UpdateActionMoveButtons;
  Result := True;
end;

procedure TSetupForm.ExportClipboardClick(Sender: TObject);
var Clipboard: TClipboard; Lines: TStringList;
begin
  Clipboard := TClipboard.Create;
  Lines := TStringList.Create;
  try
    ExportActionLines(ActionsStringGrid.Row, Lines);
    if Lines.Count > 0 then Clipboard.AsText := Lines.Text;
  finally Lines.Free; Clipboard.Free; end;
end;

procedure TSetupForm.ExportFileClick(Sender: TObject);
var Lines: TStringList;
begin
  if not ExportFileSaveDialog.Execute then Exit;
  Lines := TStringList.Create;
  try
    ExportActionLines(ActionsStringGrid.Row, Lines);
    if Lines.Count > 0 then Lines.SaveToFile(ExportFileSaveDialog.FileName);
  finally Lines.Free; end;
end;

procedure TSetupForm.ImportClipboardClick(Sender: TObject);
var Clipboard: TClipboard; Lines: TStringList;
begin
  Clipboard := TClipboard.Create;
  Lines := TStringList.Create;
  try
    Lines.Text := Clipboard.AsText;
    if not ImportActionLines(Lines) then ShowMessage('Clipboard does not contain a valid action, or the action limit has been reached.');
  finally Lines.Free; Clipboard.Free; end;
end;

procedure TSetupForm.ImportFileClick(Sender: TObject);
var Lines: TStringList;
begin
  if not ImportFileOpenDialog.Execute then Exit;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(ImportFileOpenDialog.FileName);
    if not ImportActionLines(Lines) then ShowMessage('The file does not contain a valid action, or the action limit has been reached.');
  finally Lines.Free; end;
end;

procedure TSetupForm.SavedCustomCharButtonClick(Sender: TObject);
var
  Index: Integer;
begin
  Index := TSpeedButton(Sender).Tag;
  SelectGlyphDestination(gdSaved, Index + 1);
  PixelEditor.LoadGlyph(FDraftConfig.SavedCustomChars[Index], True);
end;

procedure TSetupForm.GlyphSaveClick(Sender: TObject);
begin
  SaveGlyphTo(CurrentGlyphDestination, CurrentGlyphSlot, PixelEditor.Glyph);
end;

procedure TSetupForm.CCharEditGridChange(Sender: TObject);
begin
  GlyphTargetLabel.Caption := '';
  GlyphUndoButton.Enabled := PixelEditor.HasPrevious;
  CustomCharToButtonGlyph(CustomCharGridMirrorSpeedButton, PixelEditor.Glyph);
end;

procedure TGlyphPixelEditor.GlyphChanged;
begin
  Invalidate;
  if Assigned(FOnGlyphChange) then FOnGlyphChange(Self);
end;

procedure TGlyphPixelEditor.SetGlyph(const Value: TCustomArray);
begin
  FPreviousGlyph := FGlyph;
  FHasPrevious := True;
  FGlyph := Value;
  GlyphChanged;
end;

procedure TGlyphPixelEditor.LoadGlyph(const Value: TCustomArray; KeepUndo: Boolean);
begin
  if KeepUndo then FPreviousGlyph := FGlyph;
  FGlyph := Value;
  FHasPrevious := KeepUndo;
  GlyphChanged;
end;

procedure TGlyphPixelEditor.UndoRedo;
var
  CurrentGlyph: TCustomArray;
begin
  CurrentGlyph := FGlyph;
  FGlyph := FPreviousGlyph;
  FPreviousGlyph := CurrentGlyph;
  GlyphChanged;
end;

procedure TGlyphPixelEditor.WMGetDlgCode(var Message: TLMNoParams);
begin
  Message.Result := DLGC_WANTARROWS;
end;

procedure TGlyphPixelEditor.DoEnter;
begin
  inherited DoEnter;
  Invalidate;
end;

procedure TGlyphPixelEditor.DoExit;
begin
  inherited DoExit;
  Invalidate;
end;

procedure TGlyphPixelEditor.Paint;
var
  Column, Row: Integer;
  Cell: TRect;
begin
  Canvas.Pen.Color := clBtnShadow;
  for Row := 0 to 7 do
    for Column := 0 to 4 do
    begin
      Cell := Rect(Column * Width div 5, Row * Height div 8,
        (Column + 1) * Width div 5, (Row + 1) * Height div 8);
      if (FGlyph[Row] and (1 shl (4 - Column))) <> 0 then
        Canvas.Brush.Color := clHighlight
      else
        Canvas.Brush.Color := clWindow;
      Canvas.Rectangle(Cell);
      if Focused and (Column = FColumn) and (Row = FRow) then
      begin
        InflateRect(Cell, -3, -3);
        Canvas.DrawFocusRect(Cell);
      end;
    end;
end;

procedure TGlyphPixelEditor.PaintPixel(Column, Row: Integer);
var
  Mask: Byte;
begin
  Mask := 1 shl (4 - Column);
  if FPaintPixel then
    FGlyph[Row] := FGlyph[Row] or Mask
  else
    FGlyph[Row] := FGlyph[Row] and not Mask;
end;

procedure TGlyphPixelEditor.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseDown(Button, Shift, X, Y);
  if (Button <> mbLeft) or not PtInRect(ClientRect, Point(X, Y)) then Exit;
  SetFocus;
  FColumn := X * 5 div Width;
  FRow := Y * 8 div Height;
  FPreviousGlyph := FGlyph;
  FHasPrevious := True;
  FPaintPixel := (FGlyph[FRow] and (1 shl (4 - FColumn))) = 0;
  FDrawing := True;
  MouseCapture := True;
  PaintPixel(FColumn, FRow);
  GlyphChanged;
end;

procedure TGlyphPixelEditor.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  Column, Row, Step, Steps, DeltaX, DeltaY: Integer;
begin
  inherited MouseMove(Shift, X, Y);
  if not FDrawing or not (ssLeft in Shift) or not PtInRect(ClientRect, Point(X, Y)) then Exit;
  Column := X * 5 div Width;
  Row := Y * 8 div Height;
  DeltaX := Column - FColumn;
  DeltaY := Row - FRow;
  Steps := Abs(DeltaX);
  if Abs(DeltaY) > Steps then Steps := Abs(DeltaY);
  if Steps = 0 then Exit;
  for Step := 1 to Steps do
    PaintPixel(FColumn + Round(DeltaX * Step / Steps), FRow + Round(DeltaY * Step / Steps));
  FColumn := Column;
  FRow := Row;
  GlyphChanged;
end;

procedure TGlyphPixelEditor.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if Button = mbLeft then
  begin
    FDrawing := False;
    MouseCapture := False;
  end;
  inherited MouseUp(Button, Shift, X, Y);
end;

procedure TGlyphPixelEditor.KeyDown(var Key: Word; Shift: TShiftState);
var
  GlyphValue: TCustomArray;
begin
  case Key of
    VK_LEFT: if FColumn > 0 then Dec(FColumn);
    VK_RIGHT: if FColumn < 4 then Inc(FColumn);
    VK_UP: if FRow > 0 then Dec(FRow);
    VK_DOWN: if FRow < 7 then Inc(FRow);
    VK_SPACE:
      begin
        GlyphValue := FGlyph;
        GlyphValue[FRow] := GlyphValue[FRow] xor (1 shl (4 - FColumn));
        SetGlyph(GlyphValue);
      end;
  else
    inherited KeyDown(Key, Shift);
    Exit;
  end;
  Key := 0;
  Invalidate;
end;

procedure TSetupForm.NetworkStatsAdapterListButtonClick(Sender: TObject);
var
  Number: Integer;
begin
  Number := NetworkAdapterNumberSpin.Value;
  if ManageNetworkAdapters(Self, config, Number) then
  begin
    NetworkAdapterNumberSpin.Value := Number;
    NetworkStatsListBoxClick(nil);
  end;
end;

////////////////////////////////////////////////////////
//               RE-ARRANGING SCREENS                 //
////////////////////////////////////////////////////////
procedure TSetupForm.CopyToScreenButtonClick(Sender: TObject);
begin
  if (CopyToScreenSpinEdit.Value > MaxScreens) or (CopyToScreenSpinEdit.Value < 1) then
  begin
    CopyToScreenSpinEdit.Value := 1;
    ShowMessage('Destination screen value should be between 0 and ' + inttostr(MaxScreens) +
      #13#10 + 'Choose another Value');
    exit;
  end;
  if ScreenSpinEdit.Value = CopyToScreenSpinEdit.Value then
  begin
    ShowMessage('Destination screen is the same as this screen' +
      #13#10 + 'Choose another destination');
    exit;
  end;
  if ScreenSpinEdit.Value = CopyToScreenSpinEdit.Value then
  begin
    ShowMessage('Destination screen is the same as this screen' +
      #13#10 + 'Choose another destination');
    exit;
  end;
  SaveScreen(CurrentScreen);
  FDraftConfig.screen[CopyToScreenSpinEdit.Value] := FDraftConfig.screen[screenspinedit.Value];
  FDraftConfig.gameServer[CopyToScreenSpinEdit.Value] := FDraftConfig.gameServer[ScreenSpinEdit.Value];
  FDraftEnabledTouched[CopyToScreenSpinEdit.Value] := True;
  UpdateScreenFilterIndicator;
end;

procedure TSetupForm.MoveToScreenButtonClick(Sender: TObject);
var Row: Integer;
begin
  if (MoveToScreenSpinEdit.Value > MaxScreens) or (MoveToScreenSpinEdit.Value < 1) then
  begin
    MoveToScreenSpinEdit.Value := 1;
    ShowMessage('Destination screen value should be between 0 and ' + inttostr(MaxScreens) +
      #13#10 + 'Choose another Value');
    exit;
  end;
  if ScreenSpinEdit.Value = MoveToScreenSpinEdit.Value then
  begin
    ShowMessage('Destination screen is the same as this screen' +
      #13#10 + 'Choose another destination');
    exit;
  end;
  SaveScreen(CurrentScreen);
  FDraftConfig.screen[MoveToScreenSpinEdit.Value] := FDraftConfig.screen[ScreenSpinEdit.Value];
  FDraftConfig.screen[ScreenSpinEdit.Value] := Default(TScreen);
  FDraftConfig.gameServer[MoveToScreenSpinEdit.Value] := FDraftConfig.gameServer[ScreenSpinEdit.Value];
  for Row := 1 to MaxLines do FDraftConfig.gameServer[ScreenSpinEdit.Value, Row] := '';
  FDraftEnabledTouched[MoveToScreenSpinEdit.Value] := True;
  FDraftEnabledTouched[ScreenSpinEdit.Value] := True;
  LoadScreen(ScreenSpinEdit.Value);
  UpdateScreenFilterIndicator;
end;

procedure TSetupForm.SwapWithScreenButtonClick(Sender: TObject);
var
  TempScreen: Tscreen;
  Row: Integer;
  TempServer: String;
begin
  if (SwapWithScreenSpinEdit.Value > MaxScreens) or (SwapWithScreenSpinEdit.Value < 1) then
  begin
    SwapWithScreenSpinEdit.Value := 1;
    ShowMessage('Destination screen value should be between 0 and ' + inttostr(MaxScreens) +
      #13#10 + 'Choose another Value');
    exit;
  end;
  if ScreenSpinEdit.Value = SwapWithScreenSpinEdit.Value then
  begin
    ShowMessage('Destination screen is the same as this screen' +
      #13#10 + 'Choose another destination');
    exit;
  end;
  SaveScreen(CurrentScreen);
  TempScreen := FDraftConfig.screen[ScreenSpinEdit.Value];
  FDraftConfig.screen[ScreenSpinEdit.Value] :=
    FDraftConfig.screen[SwapWithScreenSpinEdit.Value];
  FDraftConfig.screen[SwapWithScreenSpinEdit.Value] := TempScreen;
  for Row := 1 to MaxLines do
  begin
    TempServer := FDraftConfig.gameServer[ScreenSpinEdit.Value, Row];
    FDraftConfig.gameServer[ScreenSpinEdit.Value, Row] := FDraftConfig.gameServer[SwapWithScreenSpinEdit.Value, Row];
    FDraftConfig.gameServer[SwapWithScreenSpinEdit.Value, Row] := TempServer;
  end;
  FDraftEnabledTouched[SwapWithScreenSpinEdit.Value] := True;
  FDraftEnabledTouched[ScreenSpinEdit.Value] := True;
  LoadScreen(ScreenSpinEdit.Value);
  UpdateScreenFilterIndicator;
end;

////////////////////////////////////////////////////////
//               REMOTE SMARTIE SSL                   //
////////////////////////////////////////////////////////
procedure TSetupForm.RefreshDirectControls;
begin
  if MainPageControl.ActivePage = TabSheet1 then
    SetWindowLong(DirectPersistCheck.Handle, GWL_STYLE,
      GetWindowLong(DirectPersistCheck.Handle, GWL_STYLE) or BS_MULTILINE);
  if config.DirectEnabled then
  begin
    DirectStatusLabel.Caption := 'Enabled - receiving external values';
    DirectStatusLabel.Font.Color := UiSuccessText;
  end
  else
  begin
    DirectStatusLabel.Caption := 'Disabled - enable and Apply to receive values';
    DirectStatusLabel.Font.Color := clGrayText;
  end;
  if MainPageControl.ActivePage = TabSheet1 then
    SetWindowLong(JsonPersistCheck.Handle, GWL_STYLE,
      GetWindowLong(JsonPersistCheck.Handle, GWL_STYLE) or BS_MULTILINE);
  if config.JsonEnabled then
  begin
    JsonStatusLabel.Caption := JsonInputStatus;
    // The status text retains the underlying source or error information.
    if Pos('Ready', JsonStatusLabel.Caption) = 1 then JsonStatusLabel.Font.Color := UiSuccessText
    else JsonStatusLabel.Font.Color := UiWarningText;
  end
  else
  begin
    JsonStatusLabel.Caption := 'Disabled - enable and Apply to receive values';
    JsonStatusLabel.Font.Color := clGrayText;
  end;
end;

procedure TSetupForm.DirectPermissionChange(Sender: TObject);
begin
  if not Assigned(DirectThemeCheck) or not Assigned(DirectPersistCheck) then Exit;
  DirectScreenCheck.Enabled := DirectEnableCheck.Checked;
  DirectThemeCheck.Enabled := DirectEnableCheck.Checked;
  DirectPersistCheck.Enabled := DirectEnableCheck.Checked and DirectScreenCheck.Checked;
end;

procedure TSetupForm.JsonPermissionChange(Sender: TObject);
begin
  if not Assigned(JsonThemeCheck) or not Assigned(JsonPersistCheck) then Exit;
  JsonScreenCheck.Enabled := JsonEnableCheck.Checked;
  JsonThemeCheck.Enabled := JsonEnableCheck.Checked;
  JsonPersistCheck.Enabled := JsonEnableCheck.Checked and JsonScreenCheck.Checked;
end;

procedure TSetupForm.ExternalTransportPagesChange(Sender: TObject);
begin
  LayoutOtherTabs;
end;

procedure TSetupForm.JsonGuideButtonClick(Sender: TObject);
begin
  ShowExternalDialog(Self, False, True);
end;

procedure TSetupForm.JsonDiagnosticsButtonClick(Sender: TObject);
begin
  ShowExternalDialog(Self, True, True);
end;

procedure TSetupForm.DirectGuideButtonClick(Sender: TObject);
begin
  ShowExternalDialog(Self, False);
end;

procedure TSetupForm.DirectDiagnosticsButtonClick(Sender: TObject);
begin
  ShowExternalDialog(Self, True);
end;

procedure TSetupForm.BuildMirrorControls;
  function NewLabel(const CaptionText: String): TLabel;
  begin
    Result := TLabel.Create(Self);
    Result.Parent := MirrorGroup;
    Result.Caption := CaptionText;
    Result.AutoSize := False;
    Result.WordWrap := True;
  end;
  function NewButton(const CaptionText, HintText: String; Handler: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(Self);
    Result.Parent := MirrorGroup;
    Result.Caption := CaptionText;
    Result.Hint := HintText;
    Result.ShowHint := True;
    Result.OnClick := Handler;
  end;
begin
  MirrorGroup := TGroupBox.Create(Self);
  MirrorGroup.Parent := TabSheet1;
  MirrorGroup.Caption := 'Remote display sharing';
  MirrorRoleCombo := TComboBox.Create(Self);
  MirrorRoleCombo.Parent := MirrorGroup;
  MirrorRoleCombo.Style := csDropDownList;
  MirrorRoleCombo.Items.Add('Disabled');
  MirrorRoleCombo.Items.Add('Share my display');
  MirrorRoleCombo.Items.Add('Receive remote display');
  MirrorRoleCombo.ItemIndex := 0;
  MirrorRoleCombo.OnChange := MirrorRoleChanged;
  MirrorNameLabel := NewLabel('Source name');
  MirrorNameEdit := TEdit.Create(Self);
  MirrorNameEdit.Parent := MirrorGroup;
  MirrorNameEdit.MaxLength := 80;
  MirrorPortLabel := NewLabel('Listen port');
  MirrorPortEdit := TSpinEdit.Create(Self);
  MirrorPortEdit.Parent := MirrorGroup;
  MirrorPortEdit.MinValue := 1;
  MirrorPortEdit.MaxValue := 65535;
  MirrorPortEdit.Value := 6089;
  MirrorLocalCheck := TCheckBox.Create(Self);
  MirrorLocalCheck.Parent := MirrorGroup;
  MirrorLocalCheck.Caption := 'This computer only (instance testing)';
  MirrorLocalCheck.Hint := 'Limit incoming connections to this computer. For another PC, leave unchecked.';
  MirrorLocalCheck.ShowHint := True;
  MirrorFallbackCheck := TCheckBox.Create(Self);
  MirrorFallbackCheck.Parent := MirrorGroup;
  MirrorFallbackCheck.Caption := 'Show local screens if disconnected';
  MirrorSourcesLabel := NewLabel('Discovered sources (updates automatically)');
  MirrorSources := TListBox.Create(Self);
  MirrorSources.Parent := MirrorGroup;
  MirrorSources.Hint := 'Copy the connection code from the desired source, then paste it here.';
  MirrorSources.ShowHint := True;
  MirrorCodeNotice := NewLabel('');
  MirrorCopyButton := NewButton('Copy connection code', 'Copy the source address and secure pairing information after Apply.', MirrorCopy);
  MirrorPasteButton := NewButton('Paste connection code', 'Paste a code copied from the sharing instance, then Apply.', MirrorPaste);
  MirrorRenewButton := NewButton('Renew code', 'Revoke the current code and disconnect all receivers. They must pair using the new code.', MirrorRenew);
  MirrorSendLed := TShape.Create(Self);
  MirrorSendLed.Parent := MirrorGroup;
  MirrorSendLed.Shape := stCircle;
  MirrorSendLed.ShowHint := True;
  MirrorSendLabel := NewLabel('Sending: 0 frames');
  MirrorSendLabel.ShowHint := True;
  MirrorReceiveLed := TShape.Create(Self);
  MirrorReceiveLed.Parent := MirrorGroup;
  MirrorReceiveLed.Shape := stCircle;
  MirrorReceiveLed.ShowHint := True;
  MirrorReceiveLabel := NewLabel('Receiving: 0 frames');
  MirrorReceiveLabel.ShowHint := True;
  MirrorStatusLabel := NewLabel('Disabled');
  MirrorStatusLabel.Font.Style := [fsBold];
  MirrorDetailLabel := NewLabel('');
  MirrorDetailLabel.ShowHint := True;
  MirrorDiagnosticsButton := NewButton('Connection diagnostics', 'View connection status and firewall requirements.', MirrorDiagnostics);
  MirrorLegacyButton := NewButton('Legacy $Sender settings', 'Open the original remote display listener settings.', MirrorToggleLegacy);
  MirrorBackButton := TButton.Create(Self);
  MirrorBackButton.Parent := RemoteNoticeGroup;
  MirrorBackButton.Caption := 'Modern display sharing';
  MirrorBackButton.OnClick := MirrorToggleLegacy;
  MirrorTimer := TTimer.Create(Self);
  MirrorTimer.Interval := 500;
  MirrorTimer.OnTimer := MirrorTick;
  MirrorTimer.Enabled := True;
  MirrorRoleChanged(nil);
end;

procedure TSetupForm.LayoutMirrorControls;
var W, BW, Half: Integer; Sharing, Receiving: Boolean;
begin
  if not Assigned(MirrorGroup) or not Assigned(MirrorReceiveLabel) then Exit;
  W := MirrorGroup.ClientWidth;
  BW := Min(144, (W - 22) div 2);
  Half := (W - 16) div 2;
  Sharing := MirrorRoleCombo.ItemIndex = 1;
  Receiving := MirrorRoleCombo.ItemIndex = 2;
  MirrorGroup.Visible := not MirrorLegacyVisible;
  RemoteListenerGroup.Visible := MirrorLegacyVisible;
  RemoteSecurityGroup.Visible := MirrorLegacyVisible;
  RemoteNoticeGroup.Visible := MirrorLegacyVisible;
  MirrorRoleCombo.SetBounds(8, 8, W - 16, 25);
  MirrorNameLabel.SetBounds(8, 44, W - 16, 18);
  MirrorNameEdit.SetBounds(8, 63, W - 16, 24);
  MirrorPortLabel.SetBounds(8, 96, 95, 22);
  MirrorPortEdit.SetBounds(105, 94, 90, 24);
  MirrorLocalCheck.SetBounds(8, 128, W - 16, 24);
  MirrorCopyButton.SetBounds(8, 164, BW, 28);
  MirrorRenewButton.SetBounds(14 + BW, 164, BW, 28);
  MirrorSourcesLabel.SetBounds(8, 43, W - 16, 18);
  MirrorSources.SetBounds(8, 64, W - 16, 94);
  MirrorPasteButton.SetBounds(8, 164, BW, 28);
  MirrorCodeNotice.SetBounds(8, 199, W - 16, 33);
  if not (Sharing or Receiving) then MirrorCodeNotice.Top := 44;
  MirrorFallbackCheck.SetBounds(8, 236, W - 16, 22);
  MirrorStatusLabel.SetBounds(8, 260, W - 16, 21);
  MirrorDetailLabel.SetBounds(8, 282, W - 16, 42);
  MirrorSendLed.SetBounds(8, 331, 13, 13);
  MirrorSendLabel.SetBounds(26, 328, Half - 20, 32);
  MirrorReceiveLed.SetBounds(8 + Half, 331, 13, 13);
  MirrorReceiveLabel.SetBounds(26 + Half, 328, Half - 20, 32);
  MirrorDiagnosticsButton.SetBounds(8, MirrorGroup.ClientHeight - 36, BW, 28);
  MirrorLegacyButton.SetBounds(14 + BW, MirrorGroup.ClientHeight - 36, BW, 28);
  MirrorNameLabel.Visible := Sharing;
  MirrorNameEdit.Visible := Sharing;
  MirrorPortLabel.Visible := Sharing;
  MirrorPortEdit.Visible := Sharing;
  MirrorLocalCheck.Visible := Sharing;
  MirrorCopyButton.Visible := Sharing;
  MirrorRenewButton.Visible := Sharing;
  MirrorSourcesLabel.Visible := Receiving;
  MirrorSources.Visible := Receiving;
  MirrorPasteButton.Visible := Receiving;
  MirrorFallbackCheck.Visible := Receiving;
end;

procedure TSetupForm.MirrorRoleChanged(Sender: TObject);
begin
  LayoutMirrorControls;
  MirrorCodeNotice.Font.Color := clWindowText;
  if MirrorRoleCombo.ItemIndex = 0 then
    MirrorCodeNotice.Caption := 'Share your displayed screen with another Smartie instance, or receive a remote display.'
  else if MirrorDraftCode <> '' then MirrorCodeNotice.Caption := 'Connection code pasted. Apply to connect.'
  else if Assigned(config) and (config.MirrorRole = MirrorRoleCombo.ItemIndex) then
  begin
    if config.MirrorRole = 1 then MirrorCodeNotice.Caption := 'Copy the current code, or renew it to revoke previous access.'
    else MirrorCodeNotice.Caption := 'Paste a connection code to pair with a source.';
  end
  else MirrorCodeNotice.Caption := 'Choose the role and press Apply to start.';
  MirrorTick(nil);
end;

procedure TSetupForm.MirrorTick(Sender: TObject);
var Info: TJSONObject; Items: TJSONData; Obj: TJSONObject; I: Integer;
    State, Detail: String; NewItems: TStringList; Colour: TColor;
begin
  if not Assigned(MirrorStatusLabel) or not Assigned(config) then Exit;
  {$IFNDEF STANDALONESETUP}
  if not Assigned(LCDSmartieDisplayForm) then Exit;
  Info := LCDSmartieDisplayForm.MirrorStatus;
  try
    State := Info.Get('State', 'Disabled');
    Detail := Info.Get('Detail', '');
    if config.MirrorRole = 1 then Detail := Detail + ' | Receivers: ' + IntToStr(Info.Get('Clients', 0));
    if Info.Get('Width', 0) > 0 then Detail := Detail + Format(' | Source %dx%d, local %dx%d',
      [Info.Get('Width', 0), Info.Get('Height', 0), config.Width, config.Height]);
    MirrorStatusLabel.Caption := State;
    if (State = 'Connected') or (State = 'Sharing') then MirrorStatusLabel.Font.Color := UiSuccessText
    else if (State = 'Error') or (State = 'Reconnecting') or (State = 'Pairing rejected') then MirrorStatusLabel.Font.Color := UiErrorText
    else MirrorStatusLabel.Font.Color := clWindowText;
    MirrorDetailLabel.Caption := Detail;
    MirrorDetailLabel.Hint := Detail;
    MirrorCopyButton.Enabled := (config.MirrorRole = 1) and (State = 'Sharing') and (Info.Get('Code', '') <> '');
    MirrorRenewButton.Enabled := MirrorCopyButton.Enabled and not MirrorRenewPending;
    if MirrorRenewPending and MirrorCopyButton.Enabled then
    begin
      MirrorRenewPending := False;
      MirrorRenewButton.Enabled := True;
      MirrorCodeNotice.Caption := 'New code ready. Previous code revoked.';
      MirrorCodeNotice.Font.Color := UiSuccessText;
    end;
    if MirrorPairPending and (State = 'Connected') then
    begin
      MirrorPairPending := False;
      MirrorCodeNotice.Caption := 'Connected. Pairing saved.';
      MirrorCodeNotice.Font.Color := UiSuccessText;
    end
    else if MirrorPairPending and (State = 'Pairing rejected') then
    begin
      MirrorPairPending := False;
      MirrorCodeNotice.Caption := 'Pairing rejected. Copy the current code from the source.';
      MirrorCodeNotice.Font.Color := UiErrorText;
    end;
    Colour := MirrorFlowColor(Info, True, config.MirrorRole);
    StyleStatusLed(MirrorSendLed, Colour);
    MirrorSendLabel.Caption := 'Sending: ' + MirrorFlowText(Info, True);
    MirrorSendLabel.Hint := MirrorFlowDetail(Info, True);
    MirrorSendLed.Hint := MirrorSendLabel.Hint;
    Colour := MirrorFlowColor(Info, False, config.MirrorRole);
    StyleStatusLed(MirrorReceiveLed, Colour);
    MirrorReceiveLabel.Caption := 'Receiving: ' + MirrorFlowText(Info, False);
    MirrorReceiveLabel.Hint := MirrorFlowDetail(Info, False);
    MirrorReceiveLed.Hint := MirrorReceiveLabel.Hint;
    Items := Info.Find('Sources');
    NewItems := TStringList.Create;
    try
      if Items is TJSONArray then
        for I := 0 to Items.Count - 1 do
          if Items.Items[I] is TJSONObject then
          begin
            Obj := TJSONObject(Items.Items[I]);
            NewItems.Add(Obj.Get('Name', '') + '  |  ' + Obj.Get('Address', '') + ':' + IntToStr(Obj.Get('Port', 0)));
          end;
      if MirrorSources.Items.Text <> NewItems.Text then MirrorSources.Items.Assign(NewItems);
    finally NewItems.Free; end;
  finally Info.Free; end;
  {$ENDIF}
end;

procedure TSetupForm.MirrorCopy(Sender: TObject);
var Info: TJSONObject; Code: String;
begin
  {$IFNDEF STANDALONESETUP}
  Info := LCDSmartieDisplayForm.MirrorStatus;
  try
    Code := Info.Get('Code', '');
    if Code <> '' then
    begin
      try
        Clipboard.AsText := Code;
        MirrorCodeNotice.Caption := 'Connection code copied to clipboard.';
        MirrorCodeNotice.Font.Color := UiSuccessText;
      except
        MirrorCodeNotice.Caption := 'Clipboard unavailable. Try copying again.';
        MirrorCodeNotice.Font.Color := UiErrorText;
      end;
    end;
  finally Info.Free; end;
  {$ENDIF}
end;

procedure TSetupForm.MirrorPaste(Sender: TObject);
var Code: String;
begin
  try
    Code := Trim(Clipboard.AsText);
  except
    MirrorCodeNotice.Caption := 'Clipboard unavailable. Try pasting again.';
    MirrorCodeNotice.Font.Color := UiErrorText;
    Exit;
  end;
  if (Pos('SMARTIE1.', Code) <> 1) or (Length(Code) > 4096) then
  begin
    MirrorCodeNotice.Caption := 'No valid connection code in clipboard.';
    MirrorCodeNotice.Font.Color := UiErrorText;
    Exit;
  end;
  MirrorDraftCode := Code;
  MirrorCodeNotice.Caption := 'Connection code pasted. Apply to connect.';
  MirrorCodeNotice.Font.Color := UiSuccessText;
end;

procedure TSetupForm.MirrorRenew(Sender: TObject);
begin
  {$IFNDEF STANDALONESETUP}
  if (config.MirrorRole <> 1) or not MirrorRenewButton.Enabled then Exit;
  if MessageDlg('Renew connection code? Existing receivers will disconnect and must pair with the new code.',
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
  MirrorRenewPending := True;
  MirrorRenewButton.Enabled := False;
  MirrorCopyButton.Enabled := False;
  MirrorCodeNotice.Caption := 'Renewing connection code...';
  MirrorCodeNotice.Font.Color := clWindowText;
  LCDSmartieDisplayForm.RenewMirrorCode;
  MirrorTick(nil);
  {$ENDIF}
end;

procedure TSetupForm.MirrorDiagnostics(Sender: TObject);
begin
  ShowMessage('Remote display sharing' + LineEnding + MirrorStatusLabel.Caption + LineEnding +
    MirrorDetailLabel.Caption + LineEnding +
    MirrorSendLabel.Caption + ' | ' + MirrorReceiveLabel.Caption + LineEnding +
    MirrorSendLabel.Hint + LineEnding + MirrorReceiveLabel.Hint + LineEnding + LineEnding +
    'For two instances on the same PC, choose This computer only on the sharing instance.' + LineEnding +
    'For network sharing, allow SmartieRemoteDisplay.exe through Windows Firewall on the Private network. ' +
    'The source needs incoming TCP on its chosen port (default 6089). Discovery needs incoming UDP 6090 on receivers.' + LineEnding +
    'If discovery is blocked, copy and paste the connection code directly.' + LineEnding +
    'Support files: RemoteDisplay folder (portable helper with its own runtime). Pairing is saved for this INI and Windows user.');
end;

procedure TSetupForm.MirrorToggleLegacy(Sender: TObject);
begin
  MirrorLegacyVisible := not MirrorLegacyVisible;
  LayoutMirrorControls;
end;

procedure TSetupForm.RemoteSendUseSSLCheckBoxClick(Sender: TObject);
begin
  if FLoadingSetup then Exit;
  if RemoteSendUseSSLCheckBox.Checked then
    if fileExists(ExtractFilePath(application.exename) + 'openssl\cert.pem') and
      fileExists(ExtractFilePath(application.exename) + 'openssl\key.pem') then
      RemoteSendUseSSLCheckBox.Checked := True
    else
    begin
      RemoteSendUseSSLCheckBox.Checked := False;
      ShowMessage('Generate SSL certificate first');
    end
  else
  begin
    RemoteSendUseSSLCheckBox.Checked := False;
  end;
end;

procedure TSetupForm.RemoteSendGenerateCertKeyButtonClick(Sender: TObject);
var
  OSSLDirname: string;
begin
  OSSLDirname := ExtractFilePath(application.exename) + 'openssl\';

  if fileExists(OSSLDirname + 'openssl.exe') then
    ShellExecute(Handle, 'open', PChar(OSSLDirname + 'openssl.exe'),
      'req -x509 -nodes -days 365 -newkey rsa:1024 -keyout key.pem -out cert.pem -subj "/C=LC/ST=DSM/L=ART/O=Mon organisation/CN=IE" -config openssl.cfg',
      PChar(OSSLDirname), SW_SHOWNORMAL)
  else
    ShowMessage('openssl\openssl.exe is missing');
end;


////////////// FOLDING/BOINC ENABLE/DISABLE /////////////////
procedure TSetupForm.FoldEnableCheckBoxClick(Sender: TObject);
begin
  // Applied together with the other settings.
end;

procedure TSetupForm.BOINCEnableCheckBoxClick(Sender: TObject);
begin
  // Applied together with the other settings.
end;

end.
