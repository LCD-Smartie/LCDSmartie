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
  Windows, Types, LMessages, UConfig, UActionRules, ULCDPreview, UEditLine, LazFileUtils, Clipbrd, UxTheme, Graphics, UPerfCounters, UPluginCatalog, UPluginDescription;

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
    RemoteNoticeGroup, InfoStatusGroup: TGroupBox;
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
    ShowLegacyLoaderCheckbox: TCheckBox;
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
    Label7: TLabel;
    Label71: TLabel;
    Label77: TLabel;
    Label8: TLabel;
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
    WebProxyPortEdit: TEdit;
    WebProxyServerEdit: TEdit;
    WindowsVersionLabel: TLabel;
    GroupBox6: TGroupBox;
    Label69: TLabel;
    Label70: TLabel;
    RunTimeLabel: TLabel;
    PerfCountersListBox: TListBox;
    PerfTabSheet: TTabSheet;
    InfoTimer: TTimer;
    InfoTabSheet: TTabSheet;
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
    procedure CustomCharClearButtonClick(Sender: TObject);
    procedure CustomCharCreateButtonClick(Sender: TObject);
    procedure CustomCharInvertButtonClick(Sender: TObject);
    procedure CustomCharUseButtonClick(Sender: TObject);
    procedure ExportClipboardClick(Sender: TObject);
    procedure ExportFileClick(Sender: TObject);
    procedure ExportFileMenuItemClick(Sender: TObject);
    procedure ExportLinesButtonClick(Sender: TObject);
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
    FPluginFunctionCount: Integer;
    FPluginDefaultFunction: String;
    FPluginMetadataName: String;
    FPluginDescriptions: TPluginFunctionDescriptions;
    PluginV2Panel: TPanel;
    PluginFunctionLabel, PluginFunctionDescription, PluginArgumentNotice: TLabel;
    PluginFunctionCombo: TComboBox;
    PluginAliasCheck: TCheckBox;
    PluginParameterLabels: array[0..1] of TLabel;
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
    procedure LayoutEditorRows(Sender: TObject);
    procedure PreviewSplitterMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure PreviewSplitterMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure PreviewSplitterMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure LayoutPreviewSurface(Sender: TObject);
    procedure PreviewZoomChanged(Sender: TObject);
    procedure UpdateScreenFilterIndicator;
    procedure LayoutOtherTabs;
    procedure LayoutLCDConnection;
    procedure PreviewTimerTick(Sender: TObject);
    procedure BuildMiscBarPreview;
    procedure BuildPerfTab;
    procedure BuildPluginManager;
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
    procedure LoadPluginDescriptions(const Name: String);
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
    procedure ApplySettings(ForceDriverReconnect: Boolean);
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

uses
  ShellApi, SysUtils, dateutils, UCCharDef, UWindowPlacement,
{$IFNDEF STANDALONESETUP}
  UMain,
{$ELSE}
  JwaTlHelp32,
  strutils,
{$ENDIF}
   UDataNetwork, UNetworkAdapterManager, UDataWinamp, UData, UPerfExplorer, UPluginDiagnostics, Math,
  UIconUtils, UUtils, IpRtrMib, IpHlpApi, lazutf8, registry, IniFiles, StrUtils;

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
    PerfLiveValue.Font.Color := $00005014;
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
    BacklightBitBtn.Caption := 'Backlight' + #13#10 + 'On';
    LCDSmartieDisplayForm.backlit();
  end
  else
  begin
    BacklightBitBtn.Caption := 'Backlight' + #13#10 + 'Off';
    LCDSmartieDisplayForm.backlit();
  end;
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
      CCharDefForm.EditArray[loop].Text := config.screen[ScreenSpinEdit.Value].CustomCharacters[loop];
    end;

  end;

  if not CCharDefForm.Visible then
  begin
    RestoreWindowBounds(CCharDefForm, Self, config.CCharFormLeft,
      config.CCharFormTop, 0, 0);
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
        config.screen[ScreenSpinEdit.Value].CustomCharacters[Row] :=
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
      config.screen[ScreenSpinEdit.Value].CustomCharacters[Row]);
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
    for i := 0 to config.RSSList.Names.Count -1 do
      if RSSNameEdit.Text = config.RSSList.Names[i] then
      begin
        showmessage('Choose a name that doesn''t already exist or use Update instead');
        Exit;
      end;

    config.RSSList.Names.Add(RSSNameEdit.Text);
    config.RSSList.Addresses.Add(RSSAddressTMemoEdit.Text);
    InternetListBox.Items := config.RSSList.Names;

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
    config.RSSList.Names[InternetListBox.ItemIndex] := RSSNameEdit.Text;
    config.RSSList.Addresses[InternetListBox.ItemIndex] := RSSAddressTMemoEdit.Text;
    InternetListBox.Items := config.RSSList.Names;
  end;
end;

procedure TSetupForm.DeleteRSSButtonClick(Sender: TObject);
begin
  if (InternetListBox.ItemIndex >= 0) then
  begin
    config.RSSList.Names.Delete(InternetListBox.ItemIndex);
    config.RSSList.Addresses.Delete(InternetListBox.ItemIndex);
    InternetListBox.Items := config.RSSList.Names;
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
end;

procedure TSetupForm.LeftTabsPositionComboBoxChange(Sender: TObject);
begin
  config.TabsPosition := TTabPosition(LeftTabsPositionComboBox.ItemIndex);
  LeftPageControl.TabPosition := config.TabsPosition;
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
  GlyphTop, PageWidth, WorkspaceTop, DesiredPreview, EditorHeight: Integer;
begin
  if not Assigned(WorkspacePanel) or not Assigned(PreviewGroup) or not Assigned(PreviewSplitter) then Exit;
  PageWidth := ScreensTabSheet.ClientWidth;
  GroupBox15.SetBounds(6, 8, 238, 128);
  PlaybackGroup.SetBounds(252, 8, 270, 128);
  GlyphTop := ScreensTabSheet.ClientHeight - GroupBox3.Height - 6;
  GroupBox3.SetBounds(6, GlyphTop, GroupBox3.Width, GroupBox3.Height);
  if PageWidth >= 710 then
  begin
    ScreenToolsGroup.SetBounds(530, 8, PageWidth - 536, 128);
    CopyToScreenButton.SetBounds(8, 4, 90, 24);
    CopyToScreenSpinEdit.SetBounds(106, 5, 50, 23);
    MoveToScreenButton.SetBounds(8, 35, 90, 24);
    MoveToScreenSpinEdit.SetBounds(106, 36, 50, 23);
    SwapWithScreenButton.SetBounds(8, 66, 90, 24);
    SwapWithScreenSpinEdit.SetBounds(106, 67, 50, 23);
    LineExchangeGroup.SetBounds(497, GlyphTop, 166, 49);
    WorkspaceTop := 144;
  end
  else
  begin
    ScreenToolsGroup.SetBounds(6, 144, 398, 49);
    CopyToScreenButton.SetBounds(6, 4, 74, 24);
    CopyToScreenSpinEdit.SetBounds(84, 5, 43, 23);
    MoveToScreenButton.SetBounds(130, 4, 74, 24);
    MoveToScreenSpinEdit.SetBounds(208, 5, 43, 23);
    SwapWithScreenButton.SetBounds(254, 4, 74, 24);
    SwapWithScreenSpinEdit.SetBounds(332, 5, 43, 23);
    LineExchangeGroup.SetBounds(412, 144, 166, 49);
    WorkspaceTop := 199;
  end;
  WorkspacePanel.SetBounds(6, WorkspaceTop, PageWidth - 12,
    Max(152, GlyphTop - WorkspaceTop - 8));
  DesiredPreview := PreviewPreferredHeight;
  if DesiredPreview = 0 then
    DesiredPreview := Max(WorkspacePanel.Height div 2,
      WorkspacePanel.Height - 20 - Max(1, LineCount) * 26 - 6);
  DesiredPreview := EnsureRange(DesiredPreview, 76, Max(76, WorkspacePanel.Height - 76));
  EditorHeight := WorkspacePanel.ClientHeight - DesiredPreview - 6;
  EditorPane.SetBounds(0, 0, WorkspacePanel.ClientWidth, EditorHeight);
  PreviewSplitter.SetBounds(0, EditorHeight, WorkspacePanel.ClientWidth, 6);
  PreviewGroup.SetBounds(0, EditorHeight + 6, WorkspacePanel.ClientWidth, DesiredPreview);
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
    PreviewSplitter.ClientToScreen(Point(X, Y)).Y, 76, Max(76, WorkspacePanel.Height - 76));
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
  if not Assigned(RowPanel) or not Assigned(LineEditArray[MaxLines]) or
    not Assigned(AlignHeader) then Exit;
  VisibleLines := LineCount;
  if VisibleLines <= 0 then VisibleLines := MaxLines;
  RowWidth := Max(300, LineViewport.ClientWidth - 18);
  RowPanel.Width := RowWidth;
  RowPanel.Height := VisibleLines * 26;
  MotionHeader.Left := RowWidth - 218;
  ContinueHeader.Left := RowWidth - 122;
  AlignHeader.Left := RowWidth - 84;
  for Line := 1 to MaxLines do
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
  ScreenData := config.screen[ScreenNumber];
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

  config.ResolveGlyphsForScreen(ScreenData, Glyphs, Sources);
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
      Sender = PreviewRefreshButton, Glyphs, Lines, MissingData);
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
  if not Assigned(UsageLabel) or not Assigned(IDLabel) then Exit;
  Measure := TBitmap.Create;
  try
    IDLabel.Height := WrappedHeight(IDLabel);
    Label14.Top := IDLabel.Top + IDLabel.Height + 9;
    ComPortsButton.SetBounds(GroupBox5.ClientWidth - ComPortsButton.Width - 8,
      Label14.Top - 5, ComPortsButton.Width, ComPortsButton.Height);
    ParametersEdit.Top := Label14.Top + 23;
    UsageLabel.Top := ParametersEdit.Top + ParametersEdit.Height + 10;
    UsageLabel.Height := WrappedHeight(UsageLabel);
    GroupBox5.Height := UsageLabel.Top + UsageLabel.Height +
      (GroupBox5.Height - GroupBox5.ClientHeight) + 10;
  finally
    Measure.Free;
  end;
  if Assigned(GroupBox13) then
    GroupBox13.SetBounds(GroupBox5.Left, GroupBox5.Top + GroupBox5.Height + 8,
      GroupBox5.Width, 124);
end;

procedure TSetupForm.LayoutOtherTabs;
var
  LeftWidth, RightLeft, RightWidth, TotalWidth: Integer;

  procedure Columns(Page: TTabSheet);
  begin
    TotalWidth := Page.ClientWidth;
    LeftWidth := Max(290, (TotalWidth - 18) div 2);
    RightLeft := 12 + LeftWidth;
    RightWidth := Max(290, TotalWidth - RightLeft - 6);
  end;

begin
  if not Assigned(InfoStatusGroup) or not Assigned(StorageStringGrid) then Exit;

  Columns(TabSheet2);
  LeftWidth := Max(290, (TotalWidth - 18) * 55 div 100);
  RightLeft := 12 + LeftWidth;
  RightWidth := TotalWidth - RightLeft - 6;
  if RightWidth < 250 then
  begin
    RightWidth := 250;
    LeftWidth := TotalWidth - RightWidth - 18;
    RightLeft := 12 + LeftWidth;
  end;
  GroupBox5.SetBounds(6, 8, LeftWidth, GroupBox5.Height);
  LayoutLCDConnection;
  LCDOutputGroup.SetBounds(RightLeft, 8, RightWidth, 161);
  GroupBox1.SetBounds(RightLeft, 177, RightWidth, 58);

  Columns(MyTabSheet);
  ProgramSettingsGroupBox.SetBounds(6, 8, LeftWidth, 132);
  GroupBox2.SetBounds(6, 148, LeftWidth, 145);
  WindowBehaviorGroup.SetBounds(6, 301, LeftWidth, 164);
  GroupBox14.SetBounds(RightLeft, 8, RightWidth, 234);
  GroupBox4.SetBounds(RightLeft, 250, RightWidth, 100);
  GroupBox16.SetBounds(RightLeft, 358, RightWidth, 155);

  Columns(StartupTabSheet);
  GroupBox7.SetBounds(6, 8, LeftWidth, 138);
  GroupBox8.SetBounds(RightLeft, 8, RightWidth, 138);
  ShutdownMessageGroup.SetBounds(6, 154, TotalWidth - 12,
    Max(90, Min(60 + EnsureRange(LineCount, 1, MaxLines) * 24,
      StartupTabSheet.ClientHeight - 160)));

  Columns(TabSheet1);
  RemoteListenerGroup.SetBounds(6, 8, LeftWidth, 170);
  RemoteSecurityGroup.SetBounds(RightLeft, 8, RightWidth, 222);
  RemoteNoticeGroup.SetBounds(6, 238, TotalWidth - 12, 104);

  TotalWidth := InfoTabSheet.ClientWidth;
  LeftWidth := Max(346, (TotalWidth - 18) * 3 div 5);
  GroupBox6.SetBounds(6, 8, LeftWidth, Max(300, InfoTabSheet.ClientHeight - 16));
  InfoStatusGroup.SetBounds(12 + LeftWidth, 8, TotalWidth - LeftWidth - 18, 130);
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
  PerfLoading := True;
  if Assigned(PerfSampleTimer) then PerfSampleTimer.Enabled := False;
  FreeAndNil(PerfSampler);
  if Assigned(PluginStatusTimer) then PluginStatusTimer.Enabled := False;
  FreeAndNil(FHiddenPlugins);
  FreeAndNil(FPluginKinds);
  FreeAndNil(DraftDriverParameters);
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
  UpdateScreenFilterIndicator;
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
  Anchor := nil;
  if Owner is TCustomForm then Anchor := TCustomForm(Owner);
  RestoreWindowBounds(Self, Anchor, config.SettingsFormPosLeft,
    config.SettingsFormPosTop, config.SettingsFormPosWidth, config.SettingsFormPosHeight);
  LoadSettings(Sender);
  if Assigned(PluginStatusTimer) then PluginStatusTimer.Enabled := LeftPageControl.ActivePage = PluginsTabSheet;
  {$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.EnableActionLogDuringSetup;
  {$ENDIF}
  PreviewSignature := '';
  PreviewTimer.Enabled := True;
  PreviewTimerTick(PreviewTimer);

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
    Caption := ConfigFileName + ' - ' + LimboDevEdition;
    MiCurrentConfigLabel.Caption := ConfigFileName;
    if not config.load() then
    begin
      ShowMessage('Could not load ' + config.filename + LineEnding + config.LoadError);
      ExitProcess(1);
    end;
  {$ENDIF}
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

  GameServerEdit.Text := config.gameServer[1, 1];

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
  for i := 1 to config.totalactions do
  begin
    ActionsStringGrid.RowCount := ActionsStringGrid.RowCount + 1;
    ActionsStringGrid.Cells[ActionVariableColumn, i] := config.actionsArray[i, 1];
    ActionsStringGrid.Cells[ActionOperatorColumn, i] := ActionOperator(config.actionsArray[i, 2]);
    ActionsStringGrid.Cells[ActionTargetColumn, i] := config.actionsArray[i, 3];
    ActionsStringGrid.Cells[ActionModeColumn, i] := ActionMode(config.actionsArray[i, 6]);
    ActionsStringGrid.Cells[ActionCommandColumn, i] := config.actionsArray[i, 4];
    ActionsStringGrid.Cells[ActionEnabledColumn, i] := config.actionsArray[i, 5];
  end;
  UpdateActionMoveButtons;

  ScreenSpinEdit.MaxValue := MaxScreens;

  // Initialize the edited screen even if the spin edit already displays its number.
  ScreenSpinEdit.OnChange := nil;
  try
    {$IFNDEF STANDALONESETUP}
    CurrentScreen := EnsureRange(LCDSmartieDisplayForm.activeScreen, 1, MaxScreens);
    {$ELSE}
    CurrentScreen := 1;
    {$ENDIF}
    ScreenSpinEdit.Value := CurrentScreen;
    LoadScreen(CurrentScreen);
  finally
    ScreenSpinEdit.OnChange := ScreenSpinEditChange;
  end;
  ProgramRefreshIntervalSpinEdit.Value := config.refreshRate;
  WinampLocationEdit.Text := config.winampLocation;
  ColorSchemeComboBox.ItemIndex := config.colorOption;
  IconSelectComboBox.Text := config.sTrayIcon;
  SkinSelectComboBox.Text := config.sSkinPath;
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
  for Loop := 1 to MaxLines do
    ShutdownEditArray[Loop].Text := config.ShutdownMessage[Loop];

  WebProxyServerEdit.Text := config.httpProxy;
  WebProxyPortEdit.Text := IntToStr(config.httpProxyPort);

  EmailAccountComboBox.Clear;
  for i := 1 to MaxEmailAccounts do
  begin
    EmailAccountComboBox.Items.Add(IntToStr(i));
  end;
  EmailAccountComboBox.ItemIndex := 0;
  EmailServerEdit.Text := config.pop[1].server;
  EmailLoginEdit.Text := config.pop[1].user;
  EmailPasswordEdit.Text := config.pop[1].pword;
  EmailSSLEdit.Text := config.pop[1].port_ssl;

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

  EnableRemoteSendCheckBox.Checked := config.EnableRemoteSend;
  RemoteSendBindIPEdit.Text := config.RemoteSendBindIP;
  RemoteSendPortEdit.Text := config.RemoteSendPort;
  RemoteSendPasswordEdit.Text := config.RemoteSendPassword;

  if fileExists(ExtractFilePath(ParamStr(0)) + 'openssl\cert.pem') and
    fileExists(ExtractFilePath(ParamStr(0)) + 'openssl\key.pem') then
    RemoteSendUseSSLCheckBox.Checked := config.RemoteSendUseSSL
  else
    RemoteSendUseSSLCheckBox.Checked := False;

  for i :=1 to 20 do BoincServerIndexComboBox.Items.Add(inttostr(i));
  BoincServerIndexComboBox.ItemIndex := 0;
  BoincServerIndexComboBoxChange(Sender);

  FoldEnableCheckBox.Checked := config.foldEnabled;
  BOINCEnableCheckBox.Checked := config.boincEnabled;

  for i := 1 to 24 do ButtonsListBox.Items.Delete(1);
  LCDFeaturesTabSheet.Enabled := True;
  ButtonsListBox.Items.Add('FanSpeed(1,1) (nr,divider)');
  ButtonsListBox.Items.Add('Color(0,255,0) (R,G,B)');

  // Screen re-arrange populate SpinEdits
  CopyToScreenSpinEdit.Value := 1;
  MoveToScreenSpinEdit.Value := 1;
  SwapWithScreenSpinEdit.Value := 1;

  ActionsTimerSpinEdit.Value := config.ActionsTimer;

  for i := 0 to length(LCDSmartieDisplayForm.Data.storage) - 1 do
    StorageStringGrid.Cells[0,i+1] := inttostr(i);

  if LCDSmartieDisplayForm.Backlight then
    BacklightBitBtn.Caption := 'Backlight' + #13#10 + 'Off'
  else
    BacklightBitBtn.Caption := 'Backlight' + #13#10 + 'On';

  // Load RSS list
  InternetListBox.Items := config.RSSList.Names;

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
  LeftPageControl.ActivePageIndex := config.LastTabIndex;
  MainPageControl.ActivePageIndex := config.LastMainTabIndex;

  OneBySixteenLCDFixupCheckBox.Checked := config.OneBySixteenFixup;

  case (config.ExceptionOption) of
    0: ExceptOpt0RadioButton.Checked := true;
    1: ExceptOpt1RadioButton.Checked := true;
    2: ExceptOpt2RadioButton.Checked := true;
  end;
  ExceptionTextEdit.Text := config.ExceptionText;

  VariableEdit.Text := NoVariable;
  RefreshPerfSlots;
end;

procedure TSetupForm.ActionsStringGridSelectEditor(Sender: TObject;
  aCol, aRow: integer; var Editor: TWinControl);
var
  Items: array [0..38] of string = ('NextTheme', 'LastTheme',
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
    'ChangeColor(Red,Green,Blue)(0-255)');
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
  if aRow = 0 then Exit;
  if aCol = ActionLiveColumn then
  begin
    ActionsStringGrid.Canvas.Brush.Color := $00F5E9DD;
    ActionsStringGrid.Canvas.Font.Color := $00604010;
  end
  else if aCol = ActionStateColumn then
  begin
    StateText := ActionsStringGrid.Cells[aCol, aRow];
    if StateText = 'Met - just fired' then
    begin
      ActionsStringGrid.Canvas.Brush.Color := $0091E8AA;
      ActionsStringGrid.Canvas.Font.Color := $00005014;
      ActionsStringGrid.Canvas.Font.Style := [fsBold];
    end
    else if StateText = 'Cleared after firing' then
    begin
      ActionsStringGrid.Canvas.Brush.Color := $00D7EEFF;
      ActionsStringGrid.Canvas.Font.Color := $0000759A;
      ActionsStringGrid.Canvas.Font.Style := [fsBold];
    end
    else if Pos('Error', StateText) > 0 then
    begin
      ActionsStringGrid.Canvas.Brush.Color := $00E1D9FF;
      ActionsStringGrid.Canvas.Font.Color := clMaroon;
    end
    else if Pos('Met', StateText) > 0 then
    begin
      ActionsStringGrid.Canvas.Brush.Color := $00D8F3DE;
      ActionsStringGrid.Canvas.Font.Color := $00006020;
    end
    else
    begin
      ActionsStringGrid.Canvas.Brush.Color := $00EEEEEE;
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
  config.boincAccount[BoincServerIndexComboBox.ItemIndex+1].password := BoincPasswordEdit.Text;
end;

procedure TSetupForm.BoincServerEditChange(Sender: TObject);
begin
  config.boincAccount[BoincServerIndexComboBox.ItemIndex+1].server := BoincServerEdit.Text;
end;

procedure TSetupForm.BoincServerIndexComboBoxChange(Sender: TObject);
begin
  BoincServerEdit.Text := config.boincAccount[BoincServerIndexComboBox.ItemIndex+1].server;
  BoincUserNameEdit.Text := config.boincAccount[BoincServerIndexComboBox.ItemIndex+1].user;
  BoincPasswordEdit.Text := config.boincAccount[BoincServerIndexComboBox.ItemIndex+1].password;
end;

procedure TSetupForm.BoincUserNameEditChange(Sender: TObject);
begin
  config.boincAccount[BoincServerIndexComboBox.ItemIndex+1].user := BoincUserNameEdit.Text;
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
    LoadHint(DLLPath + EditingDriverName);
    Index := DraftDriverParameters.IndexOfName(EditingDriverName);
    if Index >= 0 then ParametersEdit.Text := DraftDriverParameters.ValueFromIndex[Index];
  end
  else
  begin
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
    ApplySettings(False);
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
  for loop := 1 to MaxLines do
  begin
    config.screen[scr].line[loop].Text := LineEditArray[loop].Text;
    config.screen[scr].line[loop].center := AlignmentMode[loop] = laCenter;
    config.screen[scr].line[loop].noscroll := OverflowMode[loop] <> loScroll;
    config.screen[scr].line[loop].contNextLine := OverflowMode[loop] = loContinue;
  end;

  config.screen[scr].settings.Enabled := ScreenEnabledCheckBox.Checked;
  try
    config.screen[scr].settings.theme := ThemeNumberSpinEdit.Value - 1;
  except
    config.screen[scr].settings.theme := 0;
  end;
  try
    config.screen[scr].settings.showTime := TimeToShowSpinEdit.Value;
  except
    config.screen[scr].settings.showTime := 10;
  end;
  config.screen[scr].settings.bSticky := StickyCheckbox.Checked;

{$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.ResetScrollPositions();
{$ENDIF}

  config.screen[scr].settings.TransitionStyle :=
    TTransitionStyle(TransitionStyleComboBox.ItemIndex);
  config.screen[scr].settings.TransitionTime := TransitionTimeSpinEdit.Value;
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
  ascreen := config.screen[scr];
  ScreenEnabledCheckBox.Checked := ascreen.settings.Enabled;
  ThemeNumberSpinEdit.Value := ascreen.settings.theme + 1;
  TimeToShowSpinEdit.Value := ascreen.settings.showTime;
  StickyCheckbox.Checked := ascreen.settings.bSticky;
  TimeToShowSpinEdit.Enabled := not ascreen.settings.bSticky;

  LastScreenLine := 1;
  setupbutton := LastScreenLine;
  GameServerEdit.Text := config.gameServer[scr, 1];

  ascreen := config.screen[scr];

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
var
  loop, i: integer;
  ScreenFound: boolean;
  direction: integer;
begin
  direction := -1;
  if CurrentScreen < ScreenSpinEdit.Value then
    direction := 1;

  loop := ScreenSpinEdit.Value;
  if HideScreenNoTextMenuItem.Checked or HideScreensWithTextMenuItem.Checked or
    HideNotEnabledMenuItem.Checked or HideEnabledMenuItem.Checked then
  begin
    ScreenFound := false;
    while not ScreenFound do
    begin
      if (loop > MaxScreens) or (loop < 1) then
      begin
        loop := CurrentScreen;
        break;
      end;

      for i := 1 to LineCount do
      begin
        if HideScreenNoTextMenuItem.Checked then
          if config.screen[loop].line[i].text <> '' then
          begin
            ScreenFound := true;
            break;
          end;

        if HideScreensWithTextMenuItem.Checked then
          if config.screen[loop].line[i].text = '' then
          begin
            ScreenFound := true;
          end
          else
          begin
            ScreenFound := false;
            break;
          end;
      end;
      if HideNotEnabledMenuItem.Checked and config.screen[loop].settings.enabled then
        ScreenFound := true;

      if HideEnabledMenuItem.Checked and not config.screen[loop].settings.enabled then
        ScreenFound := true;

      if ScreenFound then break;

      loop := loop+direction;
    end;
  end;
  ScreenSpinEdit.OnChange:=nil;
  ScreenSpinEdit.Value := loop;
  ScreenSpinEdit.OnChange := ScreenSpinEditChange;
  SaveScreen(CurrentScreen);

  try
    CurrentScreen := max(1, min(MaxScreens, loop));
  except
    CurrentScreen := CurrentScreen;
  end;
  LoadScreen(CurrentScreen);
{$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.ChangeScreen(CurrentScreen);
{$ENDIF}
end;

procedure TSetupForm.UseTaskSchedulerCheckBoxChange(Sender: TObject);
begin
  if not IsAdministrator then
    ShowMessage('Use task scheduler will not work Unless LCD Smartie is running as administrator');

end;

procedure TSetupForm.WinampListBoxClick(Sender: TObject);
var
  WinampStat: TWinampStat;
begin
  WinampStat := TWinampStat(WinampListBox.ItemIndex);
  if (WinampStat >= FirstWinampStat) and (WinampStat <= LastWinampStat) then
  begin
    VariableEdit.Text := WinampKeys[WinampStat];
    if (WinampStat = wsWinampPosition) then
      // special case, should be resolved elsewhere
      VariableEdit.Text := VariableEdit.Text + '(10)';
  end
  else
    VariableEdit.Text := NoVariable;
end;

procedure TSetupForm.InsertButtonClick(Sender: TObject);
var
  tempint, loop, Slot: integer;
  Glyph: TCustomArray;
begin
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
  case SysInfoListBox.ItemIndex of
    0: VariableEdit.Text := '$SysUsername';
    1: VariableEdit.Text := '$SysComputername';
    2: VariableEdit.Text := '$SysCPUType';
    3: VariableEdit.Text := '$SysCPUSpeedMhz';
    4: VariableEdit.Text := '$SysCPUSpeedGhz';
    5: VariableEdit.Text := '$SysCPUUsage';
    6: VariableEdit.Text := '$Bar($SysCPUUsage,100,10)';
    7: VariableEdit.Text := '$SysCPUCoreUsage(0, _Total)';
    8: VariableEdit.Text := '$SysCPUCoreSpeed(0, _Total)';
    9: VariableEdit.Text := '$SysUptime';
    10: VariableEdit.Text := '$SysUptims';
    11: VariableEdit.Text := '$MemFree';
    12: VariableEdit.Text := '$MemUsed';
    13: VariableEdit.Text := '$MemTotal';
    14: VariableEdit.Text := '$MemF%';
    15: VariableEdit.Text := '$MemU%';
    16: VariableEdit.Text := '$Bar($MemFree,$MemTotal,10)';
    17: VariableEdit.Text := '$Bar($MemUsed,$MemTotal,10)';
    18: VariableEdit.Text := '$PageFree';
    19: VariableEdit.Text := '$PageUsed';
    20: VariableEdit.Text := '$PageTotal';
    21: VariableEdit.Text := '$PageF%';
    22: VariableEdit.Text := '$PageU%';
    23: VariableEdit.Text := '$Bar($PageFree,$PageTotal,10)';
    24: VariableEdit.Text := '$Bar($PageUsed,$PageTotal,10)';
    25: VariableEdit.Text := '$HDFree(C)';
    26: VariableEdit.Text := '$HDUsed(C)';
    27: VariableEdit.Text := '$HDTotal(C)';
    28: VariableEdit.Text := '$HDFreg(C)';
    29: VariableEdit.Text := '$HDUseg(C)';
    30: VariableEdit.Text := '$HDTotag(C)';
    31: VariableEdit.Text := '$HDF%(C)';
    32: VariableEdit.Text := '$HDU%(C)';
    33: VariableEdit.Text := '$Bar($HDFree(C),$HDTotal(C),10)';
    34: VariableEdit.Text := '$Bar($HDUsed(C),$HDTotal(C),10)';
    35: VariableEdit.Text := '$ScreenReso';
    36: VariableEdit.Text := '$SysSSActive';
    37: VariableEdit.Text := '$SysFSGameActive';
    38: VariableEdit.Text := '$SysFSAppActive';
    39: VariableEdit.Text := '$SysAppActive(LCDSmartie.exe)';
    else
      VariableEdit.Text := NoVariable;
  end;
end;

procedure TSetupForm.InternetListBoxClick(Sender: TObject);
begin
  VariableEdit.Text := NoVariable;
  if InternetListBox.ItemIndex >= 0 then
  begin
    RSSNameEdit.Text := config.RSSList.Names[InternetListBox.ItemIndex];
    RSSAddressTMemoEdit.Text := config.RSSList.Addresses[InternetListBox.ItemIndex];
  end;
end;

procedure TSetupForm.QStatLabelClick(Sender: TObject);
begin
  ShellExecute(0, nil, PChar('www.qstat.org'), nil, nil, SW_NORMAL);
end;

procedure TSetupForm.MiscListBoxClick(Sender: TObject);
begin
  case MiscListBox.ItemIndex of
    0: VariableEdit.Text := '$DnetSpeed';
    1: VariableEdit.Text := '$DnetDone';
    2: VariableEdit.Text := '$Time(d mmmm yyyy hh: nn: ss)';
    3: VariableEdit.Text := '°';
    4: VariableEdit.Text := '█';
    5: VariableEdit.Text := '$Chr(20)';
    6: VariableEdit.Text := '$File(C:\file.txt,1)';
    7: VariableEdit.Text := '$LogFile(C:\file.log,0)';
    8: VariableEdit.Text := '$dll(demo.dll,5,param1,param2)';
    9: VariableEdit.Text := '$Count(101#$CPUSpeed#4)';
    10: VariableEdit.Text := '$Bar(30,100,20)';
    11: VariableEdit.Text := '$Bar1($SysCPUUsage,100,20)';
    12: VariableEdit.Text := '$Bar2($SysCPUUsage,100,20)';
    13: VariableEdit.Text := '$Bar3($SysCPUUsage,100,20)';
    14: VariableEdit.Text := '$Bar4($SysCPUUsage,100,20)';
    15: VariableEdit.Text := '$Bar5($SysCPUUsage,100,20)';
    16: VariableEdit.Text := '$Right(ins variable(s) here,$3%)';
    17: VariableEdit.Text := '$Fill(10)';
    18: VariableEdit.Text := '$Flash(insert text here$)$';
    19: VariableEdit.Text := '$CustomChar(1, 31, 31, 31, 31, 31, 31, 31, 31)';
    20: VariableEdit.Text := '$Rss(URL,t|d|b,ITEM#,MAXFREQHRS)';
    21: VariableEdit.Text := '$Center(text here,15)';
    22: VariableEdit.Text := '$ScreenChanged';
    23: VariableEdit.Text := '$Sender(127.0.0.10,6088,password1234,1,1)';
    24: VariableEdit.Text := '$Store(Some Text,0)';
    25: VariableEdit.Text := '$Fetch(0)';
    26: VariableEdit.Text := '$Round(3.14159265359,3)';
    27: VariableEdit.Text := '$Add(3,2)';
    28: VariableEdit.Text := '$Sub(5,3)';
    29: VariableEdit.Text := '$Mul(2,5)';
    30: VariableEdit.Text := '$Div(10,2)';
    31: VariableEdit.Text := '$ActionEnabled(1)';
    32: VariableEdit.Text := '$ActiveScreen';
    else
      VariableEdit.Text := NoVariable;
  end; // case
  UpdateMiscBarPreview(Sender);
end;

procedure TSetupForm.BOINCListBoxClick(Sender: TObject);
begin
  case BOINCListBox.ItemIndex of
    0: VariableEdit.Text := '$BOINCid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    1: VariableEdit.Text := '$BOINCcpid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    2: VariableEdit.Text := '$BOINCcreate_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    3: VariableEdit.Text := '$BOINCname('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    4: VariableEdit.Text := '$BOINCcountry('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    5: VariableEdit.Text := '$BOINCtotal_credit('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    6: VariableEdit.Text := '$BOINCexpavg_credit('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    7: VariableEdit.Text := '$BOINCexpavg_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    8: VariableEdit.Text := '$BOINCteamid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    9: VariableEdit.Text := '$BOINCurl('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+')';
    10: VariableEdit.Text := '$BOINCHostid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    11: VariableEdit.Text := '$BOINCHostcreate_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    12: VariableEdit.Text := '$BOINCHostrpc_seqno('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    13: VariableEdit.Text := '$BOINCHostrpc_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    14: VariableEdit.Text := '$BOINCHosthost_cpid('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    15: VariableEdit.Text := '$BOINCHosttotal_credit('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    16: VariableEdit.Text := '$BOINCHostexpavg_credit('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    17: VariableEdit.Text := '$BOINCHostexpavg_time('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    18: VariableEdit.Text := '$BOINCHostdomain_name('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    19: VariableEdit.Text := '$BOINCHostp_ncpus('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    20: VariableEdit.Text := '$BOINCHostp_vendor('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    21: VariableEdit.Text := '$BOINCHostp_model('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    22: VariableEdit.Text := '$BOINCHostp_fpops('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    23: VariableEdit.Text := '$BOINCHostp_iops('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    24: VariableEdit.Text := '$BOINCHostos_name('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    25: VariableEdit.Text := '$BOINCHostos_version('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    26: VariableEdit.Text := '$BOINCHostm_nbytes('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    27: VariableEdit.Text := '$BOINCHostd_free('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    28: VariableEdit.Text := '$BOINCHostd_total('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    29: VariableEdit.Text := '$BOINCHostvenue('+inttostr(BoincServerIndexComboBox.ItemIndex+1)+',host index)';
    else
      VariableEdit.Text := NoVariable;
  end; // case
end;

procedure TSetupForm.LeftPageControlChange(Sender: TObject);
begin
  if Assigned(PluginStatusTimer) then
  begin
    PluginStatusTimer.Enabled := LeftPageControl.ActivePage = PluginsTabSheet;
    if PluginStatusTimer.Enabled then
    begin
      PluginStatusTick(nil);
      if PluginDemoListBox.ItemIndex >= 0 then PluginDemoListBoxClick(nil)
      else if Assigned(PluginV2Panel) and PluginV2Panel.Visible then PluginParameterChanged(nil)
      else if (SelectedPluginName <> '') and (PluginFileKind(SelectedPluginName) <> pfSupport) then
        VariableEdit.Text := '$dll(' + ExtractFileNameOnly(SelectedPluginName) + ',' + FPluginDefaultFunction + ',,)'
      else VariableEdit.Text := NoVariable;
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
  if (setupbutton >= 1) and (setupbutton <= MaxLines) then
  begin
    config.gameServer[ScreenSpinEdit.Value, setupbutton] := GameServerEdit.Text;
  end;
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

procedure TSetupForm.EmailAccountComboBoxChange(Sender: TObject);
begin
  config.pop[CurrentlyShownEmailAccount + 1].server := EmailServerEdit.Text;
  config.pop[CurrentlyShownEmailAccount + 1].user := EmailLoginEdit.Text;
  config.pop[CurrentlyShownEmailAccount + 1].pword := EmailPasswordEdit.Text;
  config.pop[CurrentlyShownEmailAccount + 1].port_ssl := EmailSSLEdit.Text;

  if EmailAccountComboBox.ItemIndex < 0 then EmailAccountComboBox.ItemIndex := 0;

  CurrentlyShownEmailAccount := EmailAccountComboBox.ItemIndex;
  EmailServerEdit.Text := config.pop[CurrentlyShownEmailAccount + 1].server;
  EmailLoginEdit.Text := config.pop[CurrentlyShownEmailAccount + 1].user;
  EmailPasswordEdit.Text := config.pop[CurrentlyShownEmailAccount + 1].pword;
  EmailSSLEdit.Text := config.pop[CurrentlyShownEmailAccount + 1].port_ssl;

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
  if not Assigned(OverflowButtons[MaxLines, loContinue]) then Exit;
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
  for Line := 1 to MaxLines do
    if Line = LastScreenLine then
      LineEditArray[Line].Color := $00A1D7A4
    else
      LineEditArray[Line].Color := clWindow;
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
  case GameTypeComboBox.ItemIndex of
    0: VariableEdit.Text := '$Half-life';
    1: VariableEdit.Text := '$QuakeII';
    2: VariableEdit.Text := '$QuakeIII';
    3: VariableEdit.Text := '$Unreal';
    else
      VariableEdit.Text := NoVariable;
  end; // case
end;

procedure TSetupForm.LineEditEnter(Sender: TObject);
var
  loop: integer;
begin
  for loop := 1 to MaxLines do
  begin
    if (LineEditArray[loop] <> Sender) and LineEditArray[loop].Enabled = True then
      LineEditArray[loop].color := clWhite
    else
    if LineEditArray[loop].Enabled = True then
    begin
      LineEditArray[loop].color := $00A1D7A4;
      LastScreenLine := loop;
      setupbutton := loop;
      if Assigned(config) then GameServerEdit.Text := config.gameServer[ScreenSpinEdit.Value, loop];
      if Assigned(LineViewport) then LineViewport.ScrollInView(LineEditArray[loop]);
    end;
  end;
end;

procedure TSetupForm.NetworkStatsListBoxClick(Sender: TObject);
var
  NetStat: TNetworkStatistics;
begin
  NetStat := TNetworkStatistics(NetworkStatsListBox.ItemIndex);
  if (NetStat >= FirstNetworkStat) and (NetStat <= LastNetworkStat) then
  begin
    VariableEdit.Text := NetworkStatisticsKeys[NetStat] + '(' + IntToStr(NetworkAdapterNumberSpin.Value);
    if (NetStat = nsNetIPAddress) and (NetworkAddressNumberSpin.Value > 0) then
      VariableEdit.Text := VariableEdit.Text + ',' + IntToStr(NetworkAddressNumberSpin.Value);
    VariableEdit.Text := VariableEdit.Text + ')';
  end
  else
    VariableEdit.Text := NoVariable;
end;

procedure TSetupForm.FoldingAtHomeListBoxClick(Sender: TObject);
begin
  case FoldingAtHomeListBox.ItemIndex of
    0: VariableEdit.Text := '$FOLDUser';
    1: VariableEdit.Text := '$FOLDwu';
    2: VariableEdit.Text := '$FOLDlastwu';
    3: VariableEdit.Text := '$FOLDact50min';
    4: VariableEdit.Text := '$FOLDactweek';
    5: VariableEdit.Text := '$FOLDscore';
    6: VariableEdit.Text := '$FOLDrank';
    7: VariableEdit.Text := '$FOLDteamname';
    8: VariableEdit.Text := '$FOLDteamscore';
    9: VariableEdit.Text := '$FOLDteamwu';
    10: VariableEdit.Text := '$FOLDteamlastwu';
    else
      VariableEdit.Text := NoVariable;
  end; // case
end;

// for detecting Enter being pressed in a list box
procedure TSetupForm.ListBoxKeyUp(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if Key = VK_RETURN then
    InsertButtonClick(nil);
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

procedure TSetupForm.ApplySettings(ForceDriverReconnect: Boolean);
var
  ReInitLCD, ReloadSkin: boolean;
  x, y: integer;
  loop: integer;
  PreviousActionRules: TActionRuleArray;
begin
  // Save the screen currently being edited before saving or reconnecting the display.
  SaveScreen(CurrentScreen);
  ReInitLCD := ForceDriverReconnect and (SelectedDriverName <> '');

  config.Snapping := EnableSnappingCheckBox.Checked;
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
  config.colorOption := ColorSchemeComboBox.ItemIndex;
  config.EmulateLCD := EmulateLCDCheckbox.Checked;
  config.DoubleMainWindowSize := DoubleMainWindowCheckBox.Checked;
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
  {$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.ReconcileActionOrder(PreviousActionRules);
  {$ENDIF}

  {$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.ScrollFlashTimer.interval := config.scrollPeriod;
  LCDSmartieDisplayForm.Data.RefreshDataThreads;
  {$ENDIF}
  config.LastTabIndex := LeftPageControl.ActivePageIndex;
  config.LastMainTabIndex := MainPageControl.ActivePageIndex;
  if config.sSkinPath <> SkinSelectComboBox.Text then ReloadSkin := True;
  if config.sTrayIcon <> IconSelectComboBox.Text then ReloadSkin := True;
  config.sSkinPath := SkinSelectComboBox.Text;
  config.sTrayIcon := IconSelectComboBox.Text;
  {$IFNDEF STANDALONESETUP}
  if ReloadSkin then
  begin
    LCDSmartieDisplayForm.LoadSkin();
    LCDSmartieDisplayForm.LoadColors();
  end;
  {$ENDIF}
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
  config.ShowLegacyLoader := ShowLegacyLoaderCheckbox.Checked;

  if ExceptOpt0RadioButton.Checked then config.ExceptionOption := 0;
  if ExceptOpt1RadioButton.Checked then config.ExceptionOption := 1;
  if ExceptOpt2RadioButton.Checked then config.ExceptionOption := 2;
  config.ExceptionText := ExceptionTextEdit.Text;

  config.save();
  {$IFNDEF STANDALONESETUP}
  if ReinitLcd then
    LCDSmartieDisplayForm.ReInitLCD();

  ReInitLCD := False;
  LCDSmartieDisplayForm.ShowTrueLCD := Config.EmulateLCD;
  LCDSmartieDisplayForm.UpdateMainWindowLayout;
  LCDSmartieDisplayForm.RefreshAppliedScreen;
  {$ENDIF}
end;

// ok has been pressed.
procedure TSetupForm.OKButtonClick(Sender: TObject);
begin
  ApplySettings(False);
end;

procedure TSetupForm.SaveAsButtonClick(Sender: TObject);
begin
  OpenDialog3.Filename := ExtractFileName(OpenDialog3.Filename);
  if not OpenDialog3.Execute then
    Exit;
  config.filename := ExpandFileName(OpenDialog3.Filename);
  ApplySettings(False);
  SetupForm.Caption := config.filename + ' - ' + LimboDevEdition;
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
  BuildScreenEditor;
  BuildMiscBarPreview;
  BuildPerfTab;
  BuildPluginManager;

  CCharSpeedButtonArray[1] := CChar1SpeedButton; CCharSpeedButtonArray[2] := CChar2SpeedButton;
  CCharSpeedButtonArray[3] := CChar3SpeedButton; CCharSpeedButtonArray[4] := CChar4SpeedButton;
  CCharSpeedButtonArray[5] := CChar5SpeedButton; CCharSpeedButtonArray[6] := CChar6SpeedButton;
  CCharSpeedButtonArray[7] := CChar7SpeedButton; CCharSpeedButtonArray[8] := CChar8SpeedButton;

  pathssl := ExtractFilePath(ParamStr(0)) + 'openssl\';
  // check if ssl dll exists , if not block the ssl edit !!!
  if not fileExists(pathssl + 'libeay32.dll') or not
    fileExists(pathssl + 'ssleay32.dll') then EmailSSLEdit.Enabled := False;

  //point PluginListBox to the plugin dirs
  Btn_PluginRefreshClick(nil);
  ShowHiddenPlugins := false;

  DetectedOs := 'Unknown';
  oviVersionInfo.dwOSVersionInfoSize := SizeOf(oviVersionInfo);
  if windows.GetVersionEx(oviVersionInfo) then
    DetectedOs := inttostr(oviVersionInfo.dwMajorVersion)
    +'.'+ inttostr(oviVersionInfo.dwMinorVersion)
    +'.'+ inttostr(oviVersionInfo.dwBuildNumber);

  Caption := 'LCD Smartie ' + GetFmtFileVersion() + ' Setup - ' + LimboDevEdition;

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
    CustomCharToButtonGlyph(SavedCustomCharButtons[k], config.SavedCustomChars[k]);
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
  PixelEditor.LoadGlyph(config.SavedCustomChars[0]);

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
  PreviewSplitter.BevelOuter := bvLowered;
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
  PreviewRefreshButton.Caption := 'Refresh plugins';
  PreviewRefreshButton.SetBounds(PreviewGroup.ClientWidth - 236, 0, 108, 24);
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
  PreviewZoom.SetBounds(PreviewGroup.ClientWidth - 304, 0, 60, 23);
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
  PreviewScroll.HorzScrollBar.Tracking := True;
  PreviewScroll.VertScrollBar.Tracking := True;
  LCDPreview := TLCDPreview.Create(Self);
  LCDPreview.Parent := PreviewScroll;
  LCDPreview.Align := alClient;
  LCDPreview.Hint := 'Uses the LCD pixel font and a separate char bank. No output is sent to the display.';
  LCDPreview.ShowHint := True;

  PreviewTimer := TTimer.Create(Self);
  PreviewTimer.Enabled := False;
  PreviewTimer.Interval := 200;
  PreviewTimer.OnTimer := PreviewTimerTick;

  LayoutScreenSections;
  LayoutOtherTabs;
  SkinSelectComboBoxGetItems(nil);
  IconSelectComboBoxGetItems(nil);
  {$IF Defined(CPUX64)}
  ShowLegacyLoaderCheckbox.Visible := true;
  ShowLegacyLoaderCheckbox.Checked := config.ShowLegacyLoader;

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
  LayoutOtherTabs;
  if MainPageControl.ActivePage = ScreensTabSheet then
  begin
    if LeftPageControl.ActivePage = LCDFeaturesTabSheet then
    begin
      if pos('$MObutton', VariableEdit.Text) <> 0 then VariableEdit.Text := NoVariable;
      LeftPageControl.ActivePage := WinampTabSheet;
    end;
    GameServerEdit.Text := config.gameServer[ScreenSpinEdit.Value, 1];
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
  case ButtonsListBox.ItemIndex of
    0: VariableEdit.Text := '$MObutton';
    1: VariableEdit.Text := '$FanSpeed(1,1)';
    2: VariableEdit.Text := '$Color(0,255,0)';
    3: VariableEdit.Text := '$Sensor1';
    4: VariableEdit.Text := '$Sensor2';
    5: VariableEdit.Text := '$Sensor3';
    6: VariableEdit.Text := '$Sensor4';
    7: VariableEdit.Text := '$Sensor5';
    8: VariableEdit.Text := '$Sensor6';
    9: VariableEdit.Text := '$Sensor7';
    10: VariableEdit.Text := '$Sensor8';
    else
      VariableEdit.Text := NoVariable;
  end; // case

  //if not (VariableEdit.Text = NoVariable) then
  //  FocusToInputField();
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
  LCDSmartieDisplayForm.lcd.setContrast(ContrastTrackBar.position);
  {$ENDIF}
end;

procedure TSetupForm.BrightnessTrackBarChange(Sender: TObject);
begin
  {$IFNDEF STANDALONESETUP}
  LCDSmartieDisplayForm.lcd.setBrightness(BrightnessTrackBar.position);
  {$ENDIF}
end;

/////// SHUTDOWN MESSAGE EDIT ///////////////

procedure TSetupForm.ShutdownEditEnter(Sender: TObject);
var
  oEdit: TMemo;
  loop: integer;
begin
  oEdit := Sender as TMemo;
  oEdit.Color := $00A1D7A4;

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

procedure TSetupForm.UpdateScreenFilterIndicator;
var
  Active: Boolean;
begin
  Active := True;
  if HideScreenNoTextMenuItem.Checked then
    Label81.Caption := 'Configured screens'
  else if HideScreensWithTextMenuItem.Checked then
    Label81.Caption := 'Empty screens'
  else if HideNotEnabledMenuItem.Checked then
    Label81.Caption := 'Enabled screens'
  else if HideEnabledMenuItem.Checked then
    Label81.Caption := 'Disabled screens'
  else
  begin
    Label81.Caption := 'All screens';
    Active := False;
  end;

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

procedure TSetupForm.HideScreenNoTextMenuItemClick(Sender: TObject);
begin
  HideScreensWithTextMenuItem.Checked := false;
  HideNotEnabledMenuItem.Checked := false;
  HideEnabledMenuItem.Checked := false;
  UpdateScreenFilterIndicator;
end;

procedure TSetupForm.HideScreensWithTextMenuItemClick(Sender: TObject);
begin
  HideScreenNoTextMenuItem.Checked := false;
  HideNotEnabledMenuItem.Checked := false;
  HideEnabledMenuItem.Checked := false;
  UpdateScreenFilterIndicator;
end;

procedure TSetupForm.HideNotEnabledMenuItemClick(Sender: TObject);
begin
  HideScreensWithTextMenuItem.Checked := false;
  HideScreenNoTextMenuItem.Checked := false;
  HideEnabledMenuItem.Checked := false;
  UpdateScreenFilterIndicator;
end;

procedure TSetupForm.HideEnabledMenuItemClick(Sender: TObject);
begin
  HideScreensWithTextMenuItem.Checked := false;
  HideScreenNoTextMenuItem.Checked := false;
  HideNotEnabledMenuItem.Checked := false;
  UpdateScreenFilterIndicator;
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
    PluginExamplesLabel := NewLabel(PluginsTabSheet, 'Examples and usage');
    PluginExamplesLabel.Font.Style := [fsBold];
    PluginV2Panel := TPanel.Create(Self);
    PluginV2Panel.Parent := PluginsTabSheet;
    PluginV2Panel.Name := 'PluginV2Panel';
    PluginV2Panel.BevelOuter := bvNone;
    PluginV2Panel.Visible := False;
    PluginFunctionLabel := NewLabel(PluginV2Panel, 'Function');
    PluginFunctionLabel.Font.Style := [fsBold];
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
    PluginFunctionDescription.ShowHint := True;
    for I := 0 to 1 do
    begin
      PluginParameterLabels[I] := NewLabel(PluginV2Panel, '');
      PluginParameterLabels[I].ShowHint := True;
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
    end;
    PluginArgumentNotice := NewLabel(PluginV2Panel, '');
    PluginArgumentNotice.ShowHint := True;
    PluginArgumentNotice.Font.Color := clGrayText;
    PluginDemoListBox.Parent := PluginsTabSheet;
    PluginDemoListBox.Align := alNone;
    PluginDemoListBox.Anchors := [akTop, akLeft];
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
var W, H, ListHeight, Y, I, PW, X: Integer;
begin
  if not Assigned(PluginExamplesLabel) then Exit;
  W := Max(100, PluginsTabSheet.ClientWidth);
  H := PluginsTabSheet.ClientHeight;
  Btn_PluginRefresh.SetBounds(3, 2, 64, 29);
  PluginDiagnosticsButton.SetBounds(70, 2, 84, 29);
  OpenPluginFolderButton.SetBounds(W - 53, 2, 50, 29);
  PluginSearchLabel.SetBounds(5, 35, 44, 25);
  PluginSearchEdit.SetBounds(52, 35, Max(35, W - 151), 25);
  PluginV1Filter.SetBounds(W - 94, 35, 44, 25);
  PluginV2Filter.SetBounds(W - 48, 35, 44, 25);
  PluginListBox.Anchors := [akTop, akLeft];
  if PluginV2Panel.Visible then ListHeight := EnsureRange((H - 145) div 3, 65, 155)
  else ListHeight := EnsureRange(H div 3, 90, 205);
  PluginListBox.SetBounds(3, 63, W - 6, ListHeight);
  Y := 63 + ListHeight + 3;
  PluginStatusLabel.SetBounds(5, Y, W - 10, 21);
  PluginMetadataLabel.SetBounds(5, Y + 22, W - 10, 20);
  Inc(Y, 44);
  if PluginV2Panel.Visible then
  begin
    PluginV2Panel.SetBounds(3, Y, W - 6, 145);
    PluginFunctionLabel.SetBounds(2, 0, 62, 25);
    PluginFunctionCombo.SetBounds(68, 0, W - 77, 25);
    PluginFunctionDescription.SetBounds(2, 27, W - 10, 41);
    PW := (W - 16) div 2;
    for I := 0 to 1 do
    begin
      X := 2 + I * (PW + 4);
      PluginParameterLabels[I].SetBounds(X, 70, PW, 20);
      PluginParameterEdits[I].SetBounds(X, 91, PW, 25);
      PluginParameterChoices[I].SetBounds(X, 91, PW, 25);
    end;
    if PluginAliasCheck.Visible then
    begin
      PluginArgumentNotice.SetBounds(2, 118, W - 106, 23);
      PluginAliasCheck.SetBounds(W - 101, 118, 91, 23);
    end
    else PluginArgumentNotice.SetBounds(2, 118, W - 10, 23);
    Inc(Y, 145);
  end;
  PluginExamplesLabel.SetBounds(5, Y, W - 10, 20);
  PluginDemoListBox.SetBounds(3, Y + 22, W - 6, Max(30, H - Y - 25));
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
    if Pos('Last error:', Status) > 0 then Status := 'Last error'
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
    if Catalog.Protocol = ppV2 then Canvas.Font.Color := $00A05010
    else Canvas.Font.Color := clGrayText;
  Canvas.TextRect(APIRect, APIRect.Left, Rect.Top, APIText);
  Canvas.Font.Style := PreviousStyle;
  if not (odSelected in State) then
  begin
    if Status = 'Ready' then Canvas.Font.Color := $00006020
    else if (Status = 'Unavailable') or (Status = 'Last error') then Canvas.Font.Color := clMaroon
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
    if Assigned(PluginV2Panel) then
    begin
      PluginV2Panel.Visible := False;
      PluginFunctionCombo.Clear;
      LayoutPluginManager(nil);
    end;
    PluginDemoListBox.Clear;
    FPluginFunctionCount := 0;
    FPluginDefaultFunction := '1';
    RestartPluginMenuItem.Enabled := False;
    DirectPluginMenuItem.Enabled := False;
    HidePluginMenuItem.Enabled := False;
    UnHidePluginMenuItem.Enabled := False;
    PluginStatusLabel.Caption := 'Select a plugin';
    PluginStatusLabel.Font.Color := clWindowText;
    PluginMetadataLabel.Caption := '';
    if LeftPageControl.ActivePage = PluginsTabSheet then VariableEdit.Text := NoVariable;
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
    PluginStatusLabel.Font.Color := clMaroon;
  end
  else if Pos('Ready', Status) = 1 then
  begin
    if Pos('Last error:', Status) > 0 then
    begin ShortStatus := 'Ready - last call reported an error'; PluginStatusLabel.Font.Color := clMaroon; end
    else
    begin
      P := Pos(' | PID', Status);
      if P > 0 then ShortStatus := Copy(Status, 1, P - 1);
      if FPluginFunctionCount > 0 then
        ShortStatus := ShortStatus + ' | ' + IntToStr(FPluginFunctionCount) + ' functions';
      PluginStatusLabel.Font.Color := $00006020;
    end;
  end
  else PluginStatusLabel.Font.Color := clGrayText;
  if PluginStatusLabel.Caption <> ShortStatus then PluginStatusLabel.Caption := ShortStatus;
  PluginStatusLabel.Hint := Status;
  PluginListBox.Hint := Name + LineEnding + Status;
  case PluginCatalogInfo(Name).Protocol of
    ppV1: PluginListBox.Hint := PluginListBox.Hint + LineEnding + 'V1 - original plugin API';
    ppV2: PluginListBox.Hint := PluginListBox.Hint + LineEnding + 'V2 - declares structured plugin information';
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
    VariableEdit.Text := NoVariable;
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
  PluginMetadataLabel.Caption := PluginProtocolLabel(PluginName) + ' | ' + PluginTypeLabel.Caption;
  if PluginVersionLabel.Caption <> 'N/A' then PluginMetadataLabel.Caption := PluginMetadataLabel.Caption + '  |  v' + PluginVersionLabel.Caption;
  if PluginDeveloperLabel.Caption <> 'N/A' then PluginMetadataLabel.Caption := PluginMetadataLabel.Caption + '  |  ' + PluginDeveloperLabel.Caption;
  PluginMetadataLabel.Hint := PluginMetadataLabel.Caption;
  finally FPluginLoading := False; end;
  PluginStatusTick(nil);
  if PluginV2Panel.Visible then PluginFunctionChanged(nil)
  else VariableEdit.Text := '$dll(' + ExtractFileNameOnly(PluginName) + ',' + FPluginDefaultFunction + ',,)';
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
    PluginFunctionDescription.Caption := Info.Description;
    PluginFunctionDescription.Hint := Info.Description;
    PluginAliasCheck.Visible := Info.Alias <> '';
    if Info.Alias <> '' then
      PluginAliasCheck.Hint := 'Insert function name "' + Info.Alias +
        '". Clear this to insert a numbered command compatible with older versions.';
    for I := 0 to 1 do
    begin
      PluginParameterLabels[I].Visible := I < Length(Info.Parameters);
      PluginParameterEdits[I].Visible := False;
      PluginParameterChoices[I].Visible := False;
      PluginParameterEdits[I].Text := '';
      PluginParameterChoices[I].Clear;
      if I >= Length(Info.Parameters) then Continue;
      Param := Info.Parameters[I];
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
        for J := 0 to High(Param.Choices) do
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
var Index, I: Integer; Values: array[0..1] of String; Warning, FunctionToken: String;
    Info: TPluginFunctionDescription;
begin
  if FPluginLoading or not PluginV2Panel.Visible then Exit;
  Index := PluginFunctionCombo.ItemIndex;
  if (Index < 0) or (Index > High(FPluginDescriptions)) then Exit;
  Info := FPluginDescriptions[Index];
  PluginDemoListBox.ItemIndex := -1;
  Values[0] := ''; Values[1] := '';
  Warning := '';
  for I := 0 to High(Info.Parameters) do
  begin
    if PluginParameterChoices[I].Visible then Values[I] := PluginParameterChoices[I].Text
    else Values[I] := PluginParameterEdits[I].Text;
    if not IsPluginArgumentSafe(Values[I]) then
    begin
      PluginArgumentNotice.Caption := 'Check commas or unbalanced parentheses.';
      PluginArgumentNotice.Hint := 'A literal comma can be entered as $Chr(44). Nested Smartie expressions are supported.';
      PluginArgumentNotice.Font.Color := clMaroon;
      VariableEdit.Text := NoVariable;
      Exit;
    end;
    if Info.Parameters[I].Required and (Trim(Values[I]) = '') then
      Warning := 'Fill in required parameters (*).';
  end;
  PluginArgumentNotice.Font.Color := clGrayText;
  if Warning = '' then Warning := 'Use Insert below.';
  PluginArgumentNotice.Caption := Warning;
  PluginArgumentNotice.Hint := Warning;
  FunctionToken := IntToStr(Info.Id);
  if PluginAliasCheck.Checked and (Info.Alias <> '') then FunctionToken := Info.Alias;
  VariableEdit.Text := '$dll(' + ExtractFileNameOnly(SelectedPluginName) + ',' +
    FunctionToken + ',' + Values[0] + ',' + Values[1] + ')';
end;

procedure TSetupForm.PluginDiagnosticsClick(Sender: TObject);
var Dialog: TPluginDiagnosticsForm;
begin
  Dialog := TPluginDiagnosticsForm.CreateDiagnostics(Self, LCDSmartieDisplayForm.Data);
  try
    RestoreWindowBounds(Dialog, Self, UnsetWindowPosition, UnsetWindowPosition, Dialog.Width, Dialog.Height);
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
    Canvas.Brush.Color := config.demoColF;
  end
  else
  if ((Pos('http://', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('https://', lowercase(ListBox.Items[Index])) = 1)) then
    Canvas.Brush.Color := config.demoColE
  else
  if ((Pos('note', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('warn', lowercase(ListBox.Items[Index])) = 1)) then
    begin
      Canvas.Brush.Color := config.demoColD;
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
       Canvas.Brush.Color := config.demoColC;
      Canvas.Font.Bold := true;
    end
  else
  if ((Pos('--', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('##', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('**', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('>>', lowercase(ListBox.Items[Index])) = 1)) then
    Canvas.Brush.Color := config.demoColB
  else
  if ((Pos('-', lowercase(ListBox.Items[Index])) = 1) or
    (Pos('#', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('*', lowercase(ListBox.Items[Index])) = 1)  or
    (Pos('>', lowercase(ListBox.Items[Index])) = 1)) then
    Canvas.Brush.Color := config.demoColA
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
  colButton1.ButtonColor := config.demoColA;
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
  colButton2.ButtonColor := config.demoColB;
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
  colButton3.ButtonColor := config.demoColC;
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
  colButton4.ButtonColor := config.demoColD;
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
  colButton5.ButtonColor := config.demoColE;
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
  colButton6.ButtonColor := config.demoColF;
  colButton6.OnColorChanged := oncolButton1ColorChanged;
  colButton6.Name := 'F';
  colLabel6 := TLabel.Create(f);
  colLabel6.Parent := f;
  colLabel6.Top := 150;
  colLabel6.Left := 80;
  colLabel6.Caption := '$dll';
  f.ShowModal;
  CaptureWindowPosition(f, config.DemoColorsFormLeft, config.DemoColorsFormTop);
  config.demoColA:=colButton1.ButtonColor;
  config.demoColB:=colButton2.ButtonColor;
  config.demoColC:=colButton3.ButtonColor;
  config.demoColD:=colButton4.ButtonColor;
  config.demoColE:=colButton5.ButtonColor;
  config.demoColF:=colButton6.ButtonColor;
  f.Free;
end;

procedure TSetupForm.oncolButton1ColorChanged(Sender: TObject);
begin
  with Sender as TColorButton do
    case (Name[1]) of
      'A': config.demoColA := ButtonColor;
      'B': config.demoColB := ButtonColor;
      'C': config.demoColC := ButtonColor;
      'D': config.demoColD := ButtonColor;
      'E': config.demoColE := ButtonColor;
      'F': config.demoColF := ButtonColor;
    end;

  PluginDemoListBox.Invalidate;
end;

procedure TSetupForm.PluginDemoListBoxClick(Sender: TObject);
var
  S: String;
  P: integer;
begin
  VariableEdit.Text := NoVariable;
  if PluginDemoListBox.ItemIndex >= 0 then
  begin
    S := PluginDemoListBox.Items[PluginDemoListBox.ItemIndex];

    if ((Pos('http://', lowercase(S)) = 1) or
      (Pos('https://', lowercase(S)) = 1)) and (GetKeyState(VK_SHIFT) < 0) then
    Begin
      ShellExecute(0, Nil, pchar(S), Nil, Nil, SW_NORMAL);
      Exit;
    end;

    P := Pos('$', S);
    if P > 0 then
      VariableEdit.Text := TrimRight(Copy(S, P, Length(S) - P + 1));
  end;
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
    IconPathName := extractfilepath(application.exename) + LCDSmartieDisplayForm.sSkinDir + config.sSkinPath + '\smartie.ico'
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
  DrawPreviewIcons(IconSelectComboBox.Text);
end;

procedure TSetupForm.IconSelectComboBoxGetItems(Sender: TObject);
 var
   IconFiles: TStringList;
   s: string;
   i: integer;
begin
  IconFiles := TStringList.Create;
  FindAllFiles(IconFiles, LCDSmartieDisplayForm.sSkinDir, '*.ico', true);
  IconSelectComboBox.Items := IconFiles;

  s := IconSelectComboBox.Text;
  IconSelectComboBox.Clear;
  IconSelectComboBox.Text := s;
  for i := 0 to IconFiles.Count -1 do
  begin
    s := StringReplace(IconFiles[i], LCDSmartieDisplayForm.sSkinDir, '', [rfIgnoreCase]);
    IconSelectComboBox.Items.Add(s);
  end;
  IconSelectComboBox.Items.Insert(0, 'default for this skin');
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
  config.sSkinPath := SkinSelectComboBox.Text;
  LCDSmartieDisplayForm.LoadSkin();
  LCDSmartieDisplayForm.LoadColors();
end;

procedure TSetupForm.SkinSelectComboBoxGetItems(Sender: TObject);
var
  ColorsFiles: TStringList;
  s: string;
  i: integer;
begin
  ColorsFiles := TStringList.Create;
  FindAllFiles(ColorsFiles, LCDSmartieDisplayForm.sSkinDir, 'colors.cfg', true);
  s := SkinSelectComboBox.Text;
  SkinSelectComboBox.Clear;
  SkinSelectComboBox.Text := s;
  for i := 0 to ColorsFiles.Count -1 do
  begin
    s := StringReplace(ColorsFiles[i], LCDSmartieDisplayForm.sSkinDir, '', [rfIgnoreCase]);
    s := StringReplace(s, '\colors.cfg', '', [rfIgnoreCase]);
    SkinSelectComboBox.Items.Add(s);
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
        config.save();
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
  config.ResolveScreenGlyphs(ScreenSpinEdit.Value, Glyphs, Sources);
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
    Definition := config.GlobalCustomCharacters[Slot];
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
    config.ResolveScreenGlyphs(Screen, Glyphs, Sources);
    PixelEditor.LoadGlyph(Glyphs[Slot], True);
  end
  else
  begin
    SelectGlyphDestination(gdGlobal, Slot);
    PixelEditor.LoadGlyph(CustomStringToCustomArray(config.GlobalCustomCharacters[Slot]), True);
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
  InsertButtonClick(nil);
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
    config.screen[ScreenSpinEdit.Value].CustomCharacters[loop] := CCharDefForm.EditArray[loop].Text;
  LoadCCharSpeedButtonGlyphs;
  CaptureWindowPosition(CCharDefForm, config.CCharFormLeft, config.CCharFormTop);
  config.save;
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
  InsertButtonClick(nil);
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
  InsertButtonClick(nil);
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
  config.screen[Screen].CustomCharacters[Slot] := Definition;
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
  config.GlobalCustomCharacters[Slot] := Definition;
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
          not CompareMem(@Empty, @config.SavedCustomChars[Slot - 1], SizeOf(Empty));
      end;
    gdGlobal: GlyphClearSlotButton.Enabled := config.GlobalCustomCharacters[Slot] <> '';
    gdScreen:
      begin
        GlyphClearSlotButton.Enabled :=
          config.screen[ScreenSpinEdit.Value].CustomCharacters[Slot] <> '';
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
    if (config.screen[ScreenSpinEdit.Value].CustomCharacters[Slot] = '') and
      (config.GlobalCustomCharacters[Slot] = '') and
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
        config.SavedCustomChars[Slot - 1] := Glyph;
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
        config.SavedCustomChars[Slot - 1] := Default(TCustomArray);
        CustomCharToButtonGlyph(SavedCustomCharButtons[Slot - 1], config.SavedCustomChars[Slot - 1]);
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
    Glyph := config.SavedCustomChars[Slot];
    Exit(True);
  end;
  if (Slot < 1) or (Slot > 8) then Exit;
  if Source = GlobalGlyphButtons[Slot] then
  begin
    if config.GlobalCustomCharacters[Slot] = '' then Exit;
    Glyph := CustomStringToCustomArray(config.GlobalCustomCharacters[Slot]);
  end
  else if Source = CCharSpeedButtonArray[Slot] then
  begin
    config.ResolveScreenGlyphs(ScreenSpinEdit.Value, Glyphs, Sources);
    if Sources[Slot] = gsEmpty then Exit;
    Glyph := Glyphs[Slot];
  end
  else
    Exit;
  DisplaySlot := Slot;
  Result := True;
end;

procedure TSetupForm.GlyphDragOver(Sender, Source: TObject; X, Y: Integer;
  State: TDragState; var Accept: Boolean);
var
  Slot: Integer;
  Glyph: TCustomArray;
begin
  Accept := (Sender <> Source) and GetDraggedGlyph(Source, Glyph, Slot);
  if Sender is TEdit then Accept := Accept and (Slot > 0);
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
    TEdit(Sender).SetFocus;
    TEdit(Sender).SelText := '$Chr(' + IntToStr(DisplaySlot - 1) + ')';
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
  PixelEditor.LoadGlyph(config.SavedCustomChars[Index], True);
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
  if (CopyToScreenSpinEdit.Value > MaxScreens) or (CopyToScreenSpinEdit.Value < 0) then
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
  config.screen[CopyToScreenSpinEdit.Value] := config.screen[screenspinedit.Value];
end;

procedure TSetupForm.MoveToScreenButtonClick(Sender: TObject);
begin
  if (MoveToScreenSpinEdit.Value > MaxScreens) or (MoveToScreenSpinEdit.Value < 0) then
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
  config.screen[MoveToScreenSpinEdit.Value] := config.screen[ScreenSpinEdit.Value];
  config.screen[ScreenSpinEdit.Value] := Default(TScreen);
  LoadScreen(ScreenSpinEdit.Value);
end;

procedure TSetupForm.SwapWithScreenButtonClick(Sender: TObject);
var
  TempScreen: Tscreen;
begin
  if (SwapWithScreenSpinEdit.Value > MaxScreens) or (SwapWithScreenSpinEdit.Value < 0) then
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
  TempScreen := config.screen[ScreenSpinEdit.Value];
  config.screen[ScreenSpinEdit.Value] :=
    config.screen[SwapWithScreenSpinEdit.Value];
  config.screen[SwapWithScreenSpinEdit.Value] := TempScreen;
  LoadScreen(ScreenSpinEdit.Value);
end;

////////////////////////////////////////////////////////
//               REMOTE SMARTIE SSL                   //
////////////////////////////////////////////////////////
procedure TSetupForm.RemoteSendUseSSLCheckBoxClick(Sender: TObject);
begin
  if RemoteSendUseSSLCheckBox.Checked then
    if fileExists(ExtractFilePath(application.exename) + 'openssl\cert.pem') and
      fileExists(ExtractFilePath(application.exename) + 'openssl\key.pem') then
      config.RemoteSendUseSSL := True
    else
    begin
      config.RemoteSendUseSSL := False;
      RemoteSendUseSSLCheckBox.Checked := False;
      ShowMessage('Generate SSL certificate first');
    end
  else
  begin
    RemoteSendUseSSLCheckBox.Checked := False;
    config.RemoteSendUseSSL := False;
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
  config.foldEnabled := FoldEnableCheckBox.Checked;
end;

procedure TSetupForm.BOINCEnableCheckBoxClick(Sender: TObject);
begin
  config.boincEnabled := BOINCEnableCheckBox.Checked;
end;

end.
