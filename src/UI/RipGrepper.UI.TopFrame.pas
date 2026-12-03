unit RipGrepper.UI.TopFrame;

interface

uses
	Winapi.Windows,
	Winapi.Messages,
	System.Variants,
	System.Classes,
	Vcl.Graphics,
	Vcl.Controls,
	Vcl.Forms,
	Vcl.Dialogs,
	Vcl.ComCtrls,
	Vcl.ToolWin,
	System.ImageList,
	Vcl.ImgList,
	System.Actions,
	Vcl.ActnList,
	RipGrepper.UI.MiddleFrame,
	RipGrepper.UI.DpiScaler,
	Vcl.StdCtrls,
	Vcl.WinXCtrls,
	VirtualTrees,
	Vcl.ExtCtrls,
	Vcl.Menus,
	RipGrepper.Settings.RipGrepperSettings,
	RipGrepper.Common.Interfaces,
	RipGrepper.Common.SimpleTypes,
	RipGrepper.Tools.Replacer,
	RipGrepper.UI.IFrameEvents,
	RipGrepper.UI.Components.HistoryButtonedEdit,
	RipGrepper.UI.SVGIconDataModule,
	SVGIconVirtualImageList,
	Spring, 
	Vcl.VirtualImageList;

type

	TRipGrepperTopFrame = class(TFrame, IFrameEvents)
		ActionList : TActionList;
		ActionSearch : TAction;
		ActionConfig : TAction;
		ActionShowRelativePath : TAction;
		ActionCmdLineCopy : TAction;
		ActionShowSearchForm : TAction;
		ActionShowFileIcons : TAction;
		ActionAlternateRowColors : TAction;
		ActionAbortSearch : TAction;
		ActionRefreshSearch : TAction;
		ActionIndentLine : TAction;
		ActionShowDateColumns : TAction;
		ActionOpenWith : TAction;
		tbarSearch : TToolBar;
		tbShowSearchForm : TToolButton;
		tbRefreshSearch : TToolButton;
		ToolButton3 : TToolButton;
		tbAbortSearch : TToolButton;
		ToolButton1 : TToolButton;
		tbCopyCmdLine : TToolButton;
		tbAlternateRowColors : TToolButton;
		tbShowFileIcon : TToolButton;
		tbShowRelativePath : TToolButton;
		tbIndentLines : TToolButton;
		tbShowDateColumns : TToolButton;
		ToolButton4 : TToolButton;
		tbOpenWith : TToolButton;
		ToolButton6 : TToolButton;
		tbConfigure : TToolButton;
		tbExpandCollapse : TToolButton;
		ActionExpandCollapse : TAction;
		ToolButton7 : TToolButton;
		tbarResult : TToolBar;
		tbarConfig : TToolBar;
		PopupMenuToolBar : TPopupMenu;
		AlignToolbar1 : TMenuItem;
		PopupMenuDateColumns : TPopupMenu;
		miShowModifiedDate : TMenuItem;
		miShowCreationDate : TMenuItem;
		miShowLastAccessDate : TMenuItem;
		ToolButton2 : TToolButton;
		ToolButton5 : TToolButton;
		ToolButton8 : TToolButton;
		ActionSearchInResult : TAction;
		edtFilter : THistoryButtonedEdit;
		edtReplace : THistoryButtonedEdit;
		ToolButton9 : TToolButton;
		tbSaveReplacement : TToolButton;
		ActionSaveReplacement : TAction;
		ActionSaveAllReplacement : TAction;
		ActionSetFileFilterMode : TAction;
		ActionSetTextFilterMode : TAction;
		ActionSetDateFilterMode : TAction;
		ActionSetFilterModeCaseSensitive : TAction;
		ActionSetFilterModeRegex : TAction;
		miSetFileFilterMode : TMenuItem;
		miSetTextFilterMode : TMenuItem;
		miSetDateFilterMode : TMenuItem;
		N1 : TMenuItem;
		miFilterModeCaseSensitive : TMenuItem;
		miFilterModeUseRegex : TMenuItem;
		PopupMenuReplace : TPopupMenu;
		mniCaseSensitive : TMenuItem;
		mniUseRegex : TMenuItem;
		ActionReplaceCaseSensitive : TAction;
		ActionReplaceUseRegex : TAction;
		SvgImgLstTopFrame : TSVGIconVirtualImageList;
		pnlTop : TPanel;
		ToolButton10 : TToolButton;
		ActionCheckAllResults : TAction;
		tbCheckAllResults : TToolButton;
		procedure ActionAbortSearchExecute(Sender : TObject);
		procedure ActionAlignToolbarsExecute(Sender : TObject);
		procedure ActionAlternateRowColorsExecute(Sender : TObject);
		procedure ActionAlternateRowColorsUpdate;
		procedure ActionCheckAllResultsExecute(Sender : TObject);
		procedure ActionCheckAllResultsUpdate(Sender : TObject);
		procedure ActionCmdLineCopyExecute(Sender : TObject);
		procedure ActionConfigExecute(Sender : TObject);
		procedure ActionCopyFileNameExecute(Sender : TObject);
		procedure ActionCopyPathToClipboardExecute(Sender : TObject);
		procedure ActionExpandCollapseExecute(Sender : TObject);
		procedure ActionExpandCollapseUpdate;
		procedure ActionIndentLineExecute(Sender : TObject);
		procedure ActionIndentLineUpdate;
		procedure ActionOpenWithExecute(Sender : TObject);
		procedure ActionOpenWithUpdate(Sender : TObject);
		procedure ActionRefreshSearchExecute(Sender : TObject);
		procedure ActionRefreshSearchUpdate(Sender : TObject);
		procedure ActionReplaceCaseSensitiveExecute(Sender : TObject);
		procedure ActionReplaceUseRegexExecute(Sender : TObject);
		procedure ActionSaveReplacementExecute(Sender : TObject);
		procedure ActionSaveReplacementUpdate(Sender : TObject);
		procedure ActionSearchExecute(Sender : TObject);
		procedure ActionSearchInResultExecute(Sender : TObject);
		procedure ActionSetFileFilterModeExecute(Sender : TObject);
		procedure ActionSetFilterModeCaseSensitiveExecute(Sender : TObject);
		procedure ActionSetFilterModeRegexExecute(Sender : TObject);
		procedure ActionSetTextFilterModeExecute(Sender : TObject);
		procedure ActionSetDateFilterModeExecute(Sender : TObject);
		procedure ActionShowFileIconsExecute(Sender : TObject);
		procedure ActionShowFileIconsUpdate;
		procedure ActionShowDateColumnsExecute(Sender : TObject);
		procedure ActionShowDateColumnsUpdate;
		procedure miShowModifiedDateClick(Sender : TObject);
		procedure miShowCreationDateClick(Sender : TObject);
		procedure miShowLastAccessDateClick(Sender : TObject);
		procedure UpdateDateColumnsUI;
		procedure ActionShowRelativePathExecute(Sender : TObject);
		procedure ActionShowRelativePathUpdate;
		procedure ActionShowRelativePathOnUpdate(Sender : TObject);
		procedure ActionShowSearchFormExecute(Sender : TObject);
		procedure edtFilterChange(Sender : TObject);
		procedure edtFilterKeyDown(Sender : TObject; var Key : Word; Shift : TShiftState);
		procedure edtFilterRightButtonClick(Sender : TObject);
		procedure edtReplaceChange(Sender : TObject);
		procedure edtReplaceKeyDown(Sender : TObject; var Key : Word; Shift : TShiftState);
		procedure edtReplaceRightButtonClick(Sender : TObject);
		procedure SearchBox1Change(Sender : TObject);

		private
			FDpiScaler : TRipGrepperDpiScaler;
			FFilterMode : TFilterModes;
			FGuiReplaceModes : TGuiReplaceModes;
			FHistItemObj : IHistoryItemObject;
			FIsInitialized : Boolean;
			FPrevFoundNode : PVirtualNode;
			FSettings : TRipGrepperSettings;
			FSkipButtonEditChange : Boolean;
			FViewStyleIndex : integer;
			FReplaceList : IShared<TReplaceList>;
			procedure AddDisabledIconVariant(const _sIconName : string);
			function GetDisabledIconName(const _sIconName : string) : string;
			procedure ChangeButtonedEditTextButSkipChangeEvent(_edt : TButtonedEdit; const _txt : string);
			procedure GetCheckedReplaceList();
			function GetIsGuiReplaceMode : Boolean;
			function GetIsInitialized() : Boolean;
			function GetSettings : TRipGrepperSettings;
			function GetToolBarWidth(_tb : TToolBar) : Integer;
			procedure HandleReplaceErrors(const failReplaceData : TFailedReplaceData);
			function IsFilterOn : Boolean;
			function SaveSelectedReplacements() : ESaveReplacementResult;
			procedure SelectNextFoundNode(const _prevFoundNode : PVirtualNode; const _searchPattern : string);
			procedure SetFilterMode(const _fm : EFilterMode; const _bReset : Boolean = False);
			procedure SetGuiReplaceModes(const _bOn : Boolean = True);
			procedure SetReplaceModeOnGui;
			procedure SetReplaceModeOnToolBar;
			procedure SetReplaceTextInSettings(const _sReplText : string);
			class function ShowWarningBeforeSave(_list : TReplaceList) : Boolean;
			procedure StartNewSearch;
			procedure ToggleFilterMode(const _fm : EFilterMode);
			procedure ToggleGuiReplaceMode(const _grm : EGuiReplaceMode);
			procedure updateFilterEditHint(const _bIsDateMode : Boolean; const _sDateRange : string);
			procedure updateFilterEditTextHint(const _bIsDateMode : Boolean; const _sDateRange : string);
			procedure UpdateFilterEditMenuAndHint;
			procedure UpdateFilterEditForDateMode;
			function GetDateFilterDisplayText() : string;
			procedure UpdateReplaceMenu;
			procedure WMSettingChange(var Message : TWMSettingChange); message WM_SETTINGCHANGE;
			property Settings : TRipGrepperSettings read GetSettings write FSettings;

		protected
			procedure ChangeScale(M, D : Integer; isDpiChange : Boolean); override;

		public
			constructor Create(AOwner : TComponent); override;
			destructor Destroy; override;
			procedure AfterHistObjChange;
			procedure AfterSearch;
			procedure AlignToolBars(iTbResultLeft, iSearchMaxWidth, iResultMinWidth : integer);
			procedure BeforeSearch(var _bAbort : Boolean);
			function GetNextViewStyleIdx : integer;
			function GetReplaceMode : TReplaceModes;
			procedure Initialize();
			function IsRgReplaceMode : Boolean;
			procedure SearchForText(Sender : TBaseVirtualTree; Node : PVirtualNode; Data : Pointer; var Abort : Boolean);
			procedure SetFilterBtnImage(const _bOn : Boolean = True);
			procedure SetGuiReplaceMode(const _modes : TGuiReplaceModes; const _sReplaceText : string = '');
			procedure UpdateUIStyle(_sNewStyle : string = '');
			property IsGuiReplaceMode : Boolean read GetIsGuiReplaceMode;
			property IsInitialized : Boolean read GetIsInitialized;

	end;

var
	TopFrame : TRipGrepperTopFrame;

implementation

{$R *.dfm}

uses
	RipGrepper.UI.MainForm,
	RipGrepper.UI.ParentFrame,
	Vcl.Clipbrd,
	RipGrepper.Common.Constants,
	RipGrepper.OpenWith.ConfigForm,
	RipGrepper.OpenWith.Params,
	RipGrepper.OpenWith,
	RipGrepper.Helper.UI,
	RipGrepper.UI.SearchForm,
	System.Math,
	System.StrUtils,
	RipGrepper.Settings.RipGrepParameterSettings,
	RipGrepper.Tools.DebugUtils,
	RipGrepper.UI.RipGrepOptionsForm,
	RipGrepper.Common.ParsedObject,
	RipGrepper.Common.NodeData,
	System.IOUtils,
	RipGrepper.Helper.Types,
	System.SysUtils,
	RipGrepper.UI.Settings.ConfigForm,
	System.RegularExpressions,
	{$IF IS_EXTENSION}
	RipGrepper.Common.IOTAUtils,
	RipGrepper.Common.IOTAFileUtils,
	{$ENDIF}
	RipGrepper.Settings.NodeLook.FilterSettings,
	RipGrepper.UI.DateFilterForm,
	RipGrepper.Helper.UI.DarkMode,
	Winapi.UxTheme,
	System.TypInfo,
	Vcl.Themes,
	ArrayEx;

const
	DISABLED_ICON_SUFFIX = '-disabled';

constructor TRipGrepperTopFrame.Create(AOwner : TComponent);
begin
	inherited Create(AOwner);
	{ The color must be set before the list builds its images (first use, e.g. AddDisabledIconVariant), }
	{ a later change doesn't reach the already built images. The frame is recreated on theme change. }
	SvgImgLstTopFrame.FixedColor := TDarkModeHelper.GetIconColor();
	{ The shared items cache their rendered bitmaps, so the color of the list alone is not enough after a theme }
	{ change: the images rendered for the previous theme would be reused. Changing the color of the items }
	{ invalidates that cache. Items with 'icon-' prefix have their own fixed color. }
	if Assigned(SVGIconDataModule) then begin
		var
		items := SVGIconDataModule.SVGIconImageCollection1.SVGIconItems;
		for var i : Integer := 0 to items.Count - 1 do begin
			if not items[i].IconName.StartsWith('icon-') then begin
				items[i].FixedColor := SvgImgLstTopFrame.FixedColor;
			end;
		end;
	end;
	TDebugUtils.MsgFmt('TRipGrepperTopFrame.Create: icon color %s, theme "%s", mode %d, IDE window color $%.6x',
		{ } [ColorToString(SvgImgLstTopFrame.FixedColor), TDarkModeHelper.GetActualThemeName(),
		{ } Ord(TDarkModeHelper.GetActualThemeMode()), Integer(TDarkModeHelper.GetIdeSystemColor(clWindow))]);
	FDpiScaler := TRipGrepperDpiScaler.Create(self, False);
	TopFrame := self;
	FGuiReplaceModes := []; // [EGuiReplaceMode.grmEditEnabled];
	FFilterMode := [EFilterMode.fmFilterFile];
	FIsInitialized := False;
	FReplaceList := Shared.Make<TReplaceList>();
end;

destructor TRipGrepperTopFrame.Destroy;
begin
	FDpiScaler.Free;
	inherited Destroy;
end;

procedure TRipGrepperTopFrame.ActionAbortSearchExecute(Sender : TObject);
begin
	if MainFrame.IsSearchRunning then begin
		MainFrame.RipGrepTask.Cancel;
	end;
	MainFrame.AbortSearch := True;
end;

procedure TRipGrepperTopFrame.ActionAlignToolbarsExecute(Sender : TObject);
begin
	MainFrame.AlignToolBars;
end;

procedure TRipGrepperTopFrame.ActionAlternateRowColorsExecute(Sender : TObject);
begin
	Settings.NodeLookSettings.AlternateRowColors := (not Settings.NodeLookSettings.AlternateRowColors);
	Settings.StoreViewSettings('AlternateRowColors');
	MainFrame.VstResult.Repaint();
	ActionAlternateRowColorsUpdate;
end;

procedure TRipGrepperTopFrame.ActionAlternateRowColorsUpdate();
begin
	tbAlternateRowColors.Down := Settings.NodeLookSettings.AlternateRowColors;
end;

procedure TRipGrepperTopFrame.ActionCmdLineCopyExecute(Sender : TObject);
begin
	ClipBoard.AsText := Settings.RipGrepParameters.GetCommandLine(Settings.AppSettings.CopyToClipBoardShell);
end;

procedure TRipGrepperTopFrame.ActionConfigExecute(Sender : TObject);
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperTopFrame.ActionConfigExecute');
	var
	owSettings := Settings.OpenWithSettings;
	owSettings.TestFile := MainFrame.GetOpenWithParamsFromSelected();
	dbgMsg.Msg('TestFile: ' + owSettings.TestFile.GetRelativePath());

	// write ini file content
	Settings.UpdateFile(True);
	var
	owForm := TConfigForm.Create(Settings);
	try
		owForm.ShowModal;
	finally
		owForm.Free;
	end;

	// write ini file content after close config form
	Settings.UpdateFile(True);

	owSettings.TestFile := default (TOpenWithParams);
	MainFrame.ReloadColorSettings;
	UpdateDateColumnsUI;

	{$IFDEF STANDALONE}
	UpdateUIStyle;
	// TDarkModeHelper.BroadcastThemeChanged(Parent.Handle);
	{$ENDIF}
end;

procedure TRipGrepperTopFrame.ActionCopyFileNameExecute(Sender : TObject);
begin
	MainFrame.CopyToClipboardFileOfSelected();
end;

procedure TRipGrepperTopFrame.ActionCopyPathToClipboardExecute(Sender : TObject);
begin
	MainFrame.CopyToClipboardPathOfSelected();
end;

procedure TRipGrepperTopFrame.ActionExpandCollapseExecute(Sender : TObject);
begin
	Settings.NodeLookSettings.ExpandNodes := not Settings.NodeLookSettings.ExpandNodes;
	Settings.StoreViewSettings('ExpandNodes');

	if Settings.NodeLookSettings.ExpandNodes then begin
		MainFrame.VstResult.FullExpand();
	end else begin
		MainFrame.VstResult.FullCollapse();
	end;
	ActionExpandCollapseUpdate();
end;

procedure TRipGrepperTopFrame.ActionExpandCollapseUpdate;
begin
	ActionExpandCollapse.ImageName := 
		IfThen(Settings.NodeLookSettings.ExpandNodes, 'arrow-collapse-vertical', 'arrow-expand-vertical');
	ActionExpandCollapse.Hint := IfThen(Settings.NodeLookSettings.ExpandNodes, 'Collapse Nodes', 'Expand Nodes');
end;

procedure TRipGrepperTopFrame.ActionIndentLineExecute(Sender : TObject);
begin
	Settings.NodeLookSettings.IndentLines := not Settings.NodeLookSettings.IndentLines;
	Settings.StoreViewSettings('IndentLines');
	MainFrame.VstResult.Repaint();
	ActionIndentLineUpdate;
end;

procedure TRipGrepperTopFrame.ActionIndentLineUpdate();
begin
	tbIndentLines.ImageName :=
	{ } IfThen(Settings.NodeLookSettings.IndentLines, 'format-align-left', 'format-align-right');
end;

procedure TRipGrepperTopFrame.ActionOpenWithExecute(Sender : TObject);
begin
	MainFrame.ActionOpenWithExecute(Sender);
end;

procedure TRipGrepperTopFrame.ActionOpenWithUpdate(Sender : TObject);
begin
	ActionOpenWith.Enabled := MainFrame.VstResult.SelectedCount > 0;
end;

procedure TRipGrepperTopFrame.ActionRefreshSearchExecute(Sender : TObject);
var
	cursor : TCursorSaver;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperTopFrame.ActionRefreshSearchExecute');
	cursor.SetHourGlassCursor;
	MainFrame.RefreshSearch();
end;

procedure TRipGrepperTopFrame.ActionRefreshSearchUpdate(Sender : TObject);
begin
	ActionRefreshSearch.Enabled := // Settings.IsAlreadyRead and
	{ } (not MainFrame.IsSearchRunning)
	{ } and Assigned(MainFrame.HistItemObject);
end;

procedure TRipGrepperTopFrame.ActionReplaceCaseSensitiveExecute(Sender : TObject);
begin
	ToggleGuiReplaceMode(EGuiReplaceMode.grmCaseSensitive);
	UpdateReplaceMenu;
end;

procedure TRipGrepperTopFrame.ActionReplaceUseRegexExecute(Sender : TObject);
begin
	ToggleGuiReplaceMode(EGuiReplaceMode.grmUseRegex);
	UpdateReplaceMenu;
end;

procedure TRipGrepperTopFrame.ActionSaveReplacementExecute(Sender : TObject);
var
	saveResult : ESaveReplacementResult;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperTopFrame.ActionSaveReplacementExecute');

	GetCheckedReplaceList();

	{$IF IS_EXTENSION}
	repeat
		var
		arrModifiedFiles := IOTAUTils.GetOpenedEditorFiles(True);
		var
			replKeyArrEx : TArrayEx<string> := FReplaceList.Items.Keys.ToArray;
		var
			idx : integer := replKeyArrEx.GetFirstMatchIndex(arrModifiedFiles);
		if (idx <> -1) then begin
			case IOTAFileUtils.AskSaveModifiedFiles(arrModifiedFiles[idx]) of
				smfrActSaved : begin
					dbgMsg.Msg('smfrActSaved - file saved: ' + arrModifiedFiles[idx]);
					continue;
				end;
				smfrAllSaved : begin
					dbgMsg.Msg('smfrAllSaved - all files saved');
					break;
				end;
				smfrActNotSaved : begin
					dbgMsg.Msg('smfrActNotSaved - user chose not to save: ' + arrModifiedFiles[idx]);
					Exit;
				end;
				smfrCancel : begin
					dbgMsg.Msg('smfrCancel - user cancel');
					Exit;
				end;
				smfrError : begin
					dbgMsg.ErrorMsg('smfrError - error occured');
					Exit;
				end;
				else begin
					dbgMsg.Msg('Unknown result, exiting');
					Exit;
				end;
			end;
		end else begin
			break;
		end;
	until True;
	{$ENDIF}
	saveResult := SaveSelectedReplacements();
	case saveResult of
		srrDone : begin
			dbgMsg.Msg('srrDone');
			ActionRefreshSearchExecute(self);
		end;
		srrError : begin
			dbgMsg.ErrorMsg('srrError - error occured');
			Exit;
		end;
		srrCancel : begin
			dbgMsg.Msg('srrCancel - user cancel');
			Exit;
		end;
	end;
	if IsRGReplaceMode then begin
		// nothing to do?
	end else if IsGuiReplaceMode then begin
		SetGuiReplaceMode([EGuiReplaceMode.grmEditEnabled], '');
	end;
end;

procedure TRipGrepperTopFrame.ActionSaveReplacementUpdate(Sender : TObject);
begin
	ActionSaveReplacement.Visible := (EGuiReplaceMode.grmActive in FGuiReplaceModes) or IsRgReplaceMode;
	ActionSaveReplacement.Enabled := (EGuiReplaceMode.grmSaveEnabled in FGuiReplaceModes)
	{ } and (MainFrame.VstResult.CheckedCount > 0);

	ActionSaveReplacement.ImageName :=
	{ } IfThen(ActionSaveReplacement.Enabled, 'content-save-all-outline',
	{ } GetDisabledIconName('content-save-all-outline'));
end;

procedure TRipGrepperTopFrame.ActionCheckAllResultsExecute(Sender : TObject);
begin
	MainFrame.ActionCheckAllResultsExecute(Sender);
end;

procedure TRipGrepperTopFrame.ActionCheckAllResultsUpdate(Sender : TObject);
var
	sCaption, sHint : string;
	bIsReplaceModeActive : Boolean;
begin
	bIsReplaceModeActive := (EGuiReplaceMode.grmActive in FGuiReplaceModes) or IsRgReplaceMode;
	ActionCheckAllResults.Visible := bIsReplaceModeActive;
	ActionCheckAllResults.Enabled := bIsReplaceModeActive;

	if not bIsReplaceModeActive then begin
		Exit;
	end;

	if MainFrame.GetCheckAllResultsState(sCaption, sHint) then begin
		ActionCheckAllResults.ImageName := 'checkbox-multiple-blank-outline';
	end else begin
		ActionCheckAllResults.ImageName := 'checkbox-multiple-marked-outline';
	end;
	ActionCheckAllResults.Caption := sCaption;
	ActionCheckAllResults.Hint := sHint;
end;

procedure TRipGrepperTopFrame.ActionSearchExecute(Sender : TObject);
var
	cursor : TCursorSaver;
begin
	cursor.SetHourGlassCursor;
	MainFrame.PrepareAndDoSearch();
end;

procedure TRipGrepperTopFrame.ActionSearchInResultExecute(Sender : TObject);
begin
	SelectNextFoundNode(FPrevFoundNode, edtFilter.Text);
end;

procedure TRipGrepperTopFrame.ActionSetFileFilterModeExecute(Sender : TObject);
begin
	// If switching from date mode, clear the filter text and deactivate filter
	if EFilterMode.fmFilterDate in FFilterMode then begin
		ChangeButtonedEditTextButSkipChangeEvent(edtFilter, '');
		SetFilterBtnImage(False);
		MainFrame.ClearFilter();
	end;
	SetFilterMode(EFilterMode.fmFilterText, True);
	SetFilterMode(EFilterMode.fmFilterDate, True);
	SetFilterMode(EFilterMode.fmFilterFile);
	UpdateFilterEditMenuAndHint;
	Settings.StoreViewSettings(TFilterSettings.SETTING_FILTERMODE);
end;

procedure TRipGrepperTopFrame.ActionSetFilterModeCaseSensitiveExecute(Sender : TObject);
begin
	ToggleFilterMode(EFilterMode.fmCaseSensitive);
	ActionSetFilterModeCaseSensitive.Checked := EFilterMode.fmCaseSensitive in FFilterMode;
	Settings.StoreViewSettings(TFilterSettings.SETTING_CASE_SENSITIVE);
end;

procedure TRipGrepperTopFrame.ActionSetFilterModeRegexExecute(Sender : TObject);
begin
	ToggleFilterMode(EFilterMode.fmUseRegex);
	ActionSetFilterModeRegex.Checked := EFilterMode.fmUseRegex in FFilterMode;
	Settings.StoreViewSettings(TFilterSettings.SETTING_USE_REGEX);
end;

procedure TRipGrepperTopFrame.ActionSetTextFilterModeExecute(Sender : TObject);
begin
	// If switching from date mode, clear the filter text and deactivate filter
	if EFilterMode.fmFilterDate in FFilterMode then begin
		ChangeButtonedEditTextButSkipChangeEvent(edtFilter, '');
		SetFilterBtnImage(False);
		MainFrame.ClearFilter();
	end;
	SetFilterMode(EFilterMode.fmFilterFile, True);
	SetFilterMode(EFilterMode.fmFilterDate, True);
	SetFilterMode(EFilterMode.fmFilterText);
	UpdateFilterEditMenuAndHint;
	Settings.StoreViewSettings(TFilterSettings.SETTING_FILTERMODE);
end;

procedure TRipGrepperTopFrame.ActionSetDateFilterModeExecute(Sender : TObject);
var
	form : TDateFilterForm;
begin
	// Switch to date filter mode (exclusive with File/Text)
	SetFilterMode(EFilterMode.fmFilterFile, True);
	SetFilterMode(EFilterMode.fmFilterText, True);
	SetFilterMode(EFilterMode.fmFilterDate);

	form := TDateFilterForm.Create(Settings.NodeLookSettings.FilterSettings, Settings.AppSettings.ColorTheme);
	try
		if form.ShowModal = mrOk then begin
			if form.ClearRequested then begin
				// Clear filter was clicked — deactivate date filter
				Exclude(FFilterMode, EFilterMode.fmFilterDate);
				SetFilterBtnImage(False);
				MainFrame.ClearFilter();
			end else begin
				// Apply date filter
				UpdateFilterEditForDateMode();
				SetFilterBtnImage(True);
				MainFrame.FilterNodes(edtFilter.Text, FFilterMode);
			end;
		end;
	finally
		form.Free;
	end;

	UpdateFilterEditMenuAndHint;
	Settings.StoreViewSettings(TFilterSettings.SETTING_FILTERMODE);
end;

procedure TRipGrepperTopFrame.ActionShowFileIconsExecute(Sender : TObject);
begin
	Settings.NodeLookSettings.ShowFileIcon := not Settings.NodeLookSettings.ShowFileIcon;
	Settings.StoreViewSettings('ShowFileIcon');
	MainFrame.VstResult.Repaint();
	ActionShowFileIconsUpdate;
end;

procedure TRipGrepperTopFrame.ActionShowFileIconsUpdate();
begin
	tbShowFileIcon.Down := Settings.NodeLookSettings.ShowFileIcon;
end;

procedure TRipGrepperTopFrame.ActionShowDateColumnsExecute(Sender : TObject);
var
	bAnyVisible : Boolean;
begin
	bAnyVisible := Settings.NodeLookSettings.ShowLastModifiedDateColumn
	{ } or Settings.NodeLookSettings.ShowCreationDateColumn
	{ } or Settings.NodeLookSettings.ShowLastAccessDateColumn;

	if bAnyVisible then begin
		// Hide all date columns
		Settings.NodeLookSettings.ShowLastModifiedDateColumn := False;
		Settings.NodeLookSettings.ShowCreationDateColumn := False;
		Settings.NodeLookSettings.ShowLastAccessDateColumn := False;
	end else begin
		// Show all date columns
		Settings.NodeLookSettings.ShowLastModifiedDateColumn := True;
		Settings.NodeLookSettings.ShowCreationDateColumn := True;
		Settings.NodeLookSettings.ShowLastAccessDateColumn := True;
	end;
	Settings.StoreViewSettings('ShowLastModifiedDateColumn');
	Settings.StoreViewSettings('ShowCreationDateColumn');
	Settings.StoreViewSettings('ShowLastAccessDateColumn');
	MainFrame.UpdateColumnVisibility;
	MainFrame.VstResult.Repaint();
	UpdateDateColumnsUI;
end;

procedure TRipGrepperTopFrame.ActionShowDateColumnsUpdate;
begin
	UpdateDateColumnsUI;
end;

procedure TRipGrepperTopFrame.miShowModifiedDateClick(Sender : TObject);
begin
	Settings.NodeLookSettings.ShowLastModifiedDateColumn := not Settings.NodeLookSettings.ShowLastModifiedDateColumn;
	Settings.StoreViewSettings('ShowLastModifiedDateColumn');
	MainFrame.UpdateColumnVisibility;
	MainFrame.VstResult.Repaint();
	UpdateDateColumnsUI;
end;

procedure TRipGrepperTopFrame.miShowCreationDateClick(Sender : TObject);
begin
	Settings.NodeLookSettings.ShowCreationDateColumn := not Settings.NodeLookSettings.ShowCreationDateColumn;
	Settings.StoreViewSettings('ShowCreationDateColumn');
	MainFrame.UpdateColumnVisibility;
	MainFrame.VstResult.Repaint();
	UpdateDateColumnsUI;
end;

procedure TRipGrepperTopFrame.miShowLastAccessDateClick(Sender : TObject);
begin
	Settings.NodeLookSettings.ShowLastAccessDateColumn := not Settings.NodeLookSettings.ShowLastAccessDateColumn;
	Settings.StoreViewSettings('ShowLastAccessDateColumn');
	MainFrame.UpdateColumnVisibility;
	MainFrame.VstResult.Repaint();
	UpdateDateColumnsUI;
end;

procedure TRipGrepperTopFrame.UpdateDateColumnsUI;
begin
	ActionShowDateColumns.Checked := Settings.NodeLookSettings.ShowLastModifiedDateColumn or
		Settings.NodeLookSettings.ShowCreationDateColumn or Settings.NodeLookSettings.ShowLastAccessDateColumn;
	miShowModifiedDate.Checked := Settings.NodeLookSettings.ShowLastModifiedDateColumn;
	miShowCreationDate.Checked := Settings.NodeLookSettings.ShowCreationDateColumn;
	miShowLastAccessDate.Checked := Settings.NodeLookSettings.ShowLastAccessDateColumn;
end;

procedure TRipGrepperTopFrame.ActionShowRelativePathExecute(Sender : TObject);
const
	PARSER_TYPES : TArray<TFileNameType> = [ftAbsolute, ftRelative];
begin
	Settings.NodeLookSettings.ShowRelativePath := not Settings.NodeLookSettings.ShowRelativePath;
	var
	idx := integer(Settings.NodeLookSettings.ShowRelativePath);
	MainFrame.FileNameType := PARSER_TYPES[idx mod Length(PARSER_TYPES)];

	Settings.StoreViewSettings('ShowRelativePath');
	MainFrame.VstResult.Repaint();

	ActionShowRelativePathUpdate;
end;

procedure TRipGrepperTopFrame.ActionShowRelativePathUpdate;
begin
	// tbShowRelativePath.Down := Settings.NodeLookSettings.ShowRelativePath;
	ActionShowRelativePath.ImageName := 
		{ } Ifthen(Settings.NodeLookSettings.ShowRelativePath, 'full-path', 'relative-path');
end;

procedure TRipGrepperTopFrame.ActionShowRelativePathOnUpdate(Sender : TObject);
begin
	// Relative path makes no sense without a base dir (active project / search dir)
	ActionShowRelativePath.Enabled := MainFrame.CanShowRelativePath();
	// Full paths are shown when disabled, so show the icon of that state
	ActionShowRelativePath.ImageName :=
		{ } Ifthen(ActionShowRelativePath.Enabled and Settings.NodeLookSettings.ShowRelativePath,
		{ } 'full-path', 'relative-path');
end;

procedure TRipGrepperTopFrame.ActionShowSearchFormExecute(Sender : TObject);
begin
	// try rg.exe
	if not Settings.RipGrepParameters.IsRgPathInitOk then begin
		TAsyncMsgBox.ShowError(Format(FORMAT_RIPGREP_EXE_NOT_FOUND, [Settings.PersisterFactory.FilePath]));
		ActionConfigExecute(self);
		Exit;
	end;

	TDebugUtils.DebugMessage('TRipGrepperTopFrame.ActionShowSearchFormExecute');
	SetFilterBtnImage(False);
	StartNewSearch;
end;

procedure TRipGrepperTopFrame.AfterHistObjChange;
begin
	UpdateFilterEditMenuAndHint;
end;

procedure TRipGrepperTopFrame.AfterSearch;
begin
	ActionAbortSearch.Enabled := False;
	ActionShowSearchForm.Enabled := True;
end;

procedure TRipGrepperTopFrame.AlignToolBars(iTbResultLeft, iSearchMaxWidth, iResultMinWidth : integer);
begin
	tbarSearch.Top := tbarSearch.Margins.Top;
	tbarResult.Top := tbarResult.Margins.Top;
	tbarConfig.Top := tbarConfig.Margins.Top;
	tbarSearch.Width := GetToolBarWidth(tbarSearch);
	tbarResult.Width := GetToolBarWidth(tbarResult);
	tbarConfig.Width := GetToolBarWidth(tbarConfig);

	tbarSearch.Left := tbarSearch.Margins.Left;
	if iSearchMaxWidth >= tbarSearch.Width then begin
		tbarResult.Left := iTbResultLeft;
	end else begin
		tbarResult.Left := tbarSearch.Width + 2 * tbarSearch.Margins.Right;
	end;

	if iResultMinWidth <= (tbarResult.Width + tbarConfig.Width + 2 * tbarConfig.Margins.Left) then begin
		tbarResult.Left := tbarConfig.Left - tbarResult.Width - 2 * tbarConfig.Margins.Left;
	end;
end;

procedure TRipGrepperTopFrame.BeforeSearch(var _bAbort : Boolean);
begin
	ActionAbortSearch.Enabled := True;
	ActionShowSearchForm.Enabled := False;
end;

procedure TRipGrepperTopFrame.ChangeButtonedEditTextButSkipChangeEvent(_edt : TButtonedEdit; const _txt : string);
begin
	FSkipButtonEditChange := True;
	try
		_edt.Text := _txt;
	finally
		FSkipButtonEditChange := False;
	end;
end;

procedure TRipGrepperTopFrame.ChangeScale(M, D : Integer; isDpiChange : Boolean);
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperTopFrame.ChangeScale');

	dbgMsg.MsgFmt('M(%d) / D(%d) = %d%%', [M, D, MulDiv(100, M, D)]);
	dbgMsg.MsgFmt('Orig edtFilter.Font %d edtReplace.Font %d', [edtFilter.Font.Height, edtReplace.Font.Height]);
	dbgMsg.MsgFmt('Orig tbarSearch.Width %d and tbarResult.Width %d', [tbarSearch.Width, tbarResult.Width]);
	inherited ChangeScale(M, D, isDpiChange);
	if isDpiChange then begin
		{$IFDEF STANDALONE}   // scaling is done by ide ?
		edtFilter.Font.Height := MulDiv(edtFilter.Font.Height, M, D);
		edtReplace.Font.Height := MulDiv(edtReplace.Font.Height, M, D);

		tbarSearch.Width := MulDiv(tbarSearch.Width, M, D);
		tbarResult.Width := MulDiv(tbarResult.Width, M, D);
		tbarConfig.Width := MulDiv(tbarConfig.Width, M, D);
		{$ENDIF}
	end;
	dbgMsg.MsgFmt('New edtFilter.Font %d and edtReplace.Font %d', [edtFilter.Font.Height, edtReplace.Font.Height]);
	dbgMsg.MsgFmt('New tbarSearch.Width %d and tbarResult.Width %d', [tbarSearch.Width, tbarResult.Width]);
end;

procedure TRipGrepperTopFrame.edtFilterChange(Sender : TObject);
begin
	if FSkipButtonEditChange then begin
		Exit;
	end;

	if IsFilterOn then begin
		MainFrame.FilterNodes(edtFilter.Text, FFilterMode);
	end;
end;

procedure TRipGrepperTopFrame.edtFilterKeyDown(Sender : TObject; var Key : Word; Shift : TShiftState);
begin
	if Key = VK_RETURN then begin
		// Enter key was pressed
		SetFilterBtnImage(True);
		MainFrame.FilterNodes(edtFilter.Text, FFilterMode);
	end;
end;

procedure TRipGrepperTopFrame.edtFilterRightButtonClick(Sender : TObject);
var
	form : TDateFilterForm;
begin
	if EFilterMode.fmFilterDate in FFilterMode then begin
		// In date mode, right-click re-opens the date filter dialog
		form := TDateFilterForm.Create(Settings.NodeLookSettings.FilterSettings, Settings.AppSettings.ColorTheme);
		try
			if form.ShowModal = mrOk then begin
				if form.ClearRequested then begin
					SetFilterBtnImage(False);
					MainFrame.ClearFilter();
				end else begin
					UpdateFilterEditForDateMode();
					SetFilterBtnImage(True);
					MainFrame.FilterNodes(edtFilter.Text, FFilterMode);
				end;
			end;
		finally
			form.Free;
		end;
	end else if IsFilterOn then begin
		SetFilterBtnImage(False);
		MainFrame.ClearFilter();
	end else begin
		SetFilterBtnImage(True);
		MainFrame.FilterNodes(edtFilter.Text, FFilterMode);
	end;
end;

procedure TRipGrepperTopFrame.edtReplaceChange(Sender : TObject);
begin
	if FSkipButtonEditChange then begin
		Exit;
	end;

	if IsGuiReplaceMode then begin
		SetReplaceTextInSettings(edtReplace.Text);
	end else begin
		if not string(edtReplace.Text).IsEmpty then begin
			edtReplaceRightButtonClick(self);
		end;
	end;
end;

procedure TRipGrepperTopFrame.edtReplaceKeyDown(Sender : TObject; var Key : Word; Shift : TShiftState);
begin
	if Key = VK_RETURN then begin
		if IsGuiReplaceMode then begin
			SetGuiReplaceModes(True);
		end;
		SetReplaceTextInSettings(edtReplace.Text);
		SetReplaceModeOnGui();
	end;
end;

procedure TRipGrepperTopFrame.edtReplaceRightButtonClick(Sender : TObject);
begin
	if IsGuiReplaceMode then begin
		SetReplaceTextInSettings('');
		SetGuiReplaceModes(False);
	end else begin
		SetGuiReplaceModes(True);
		SetReplaceTextInSettings(edtReplace.Text);
	end;
	SetReplaceModeOnGui();
end;

procedure TRipGrepperTopFrame.GetCheckedReplaceList();
var
	node : PVirtualNode;
	nodeData : PVSFileNodeData;
	parentData : PVSFileNodeData;
	replaceLine : string;
	fileName : string;
	lineNum : integer;
	rowNum : integer;
	rm : TReplaceModes;
begin
	node := MainFrame.VstResult.GetFirstChecked();
	rm := GetReplaceMode();
	var
	replaceText := Settings.RipGrepParameters.ReplaceText;
	var
	isJson := Settings.RipGrepParameters.RipGrepArguments.IsOptionSet(RG_PARAM_REGEX_JSON_OUTPUT);
	FReplaceList.Items.Clear;
	while Assigned(node) do begin
		if node.Parent <> MainFrame.VstResult.RootNode then begin
			nodeData := MainFrame.VstResult.GetNodeData(node);
			parentData := MainFrame.VstResult.GetNodeData(node.Parent);
			fileName := parentData.FilePath;
			if fileName = RG_STATS_LINE then begin
				continue;
			end;
			lineNum := nodeData.MatchData.Row;
			rowNum := nodeData.MatchData.ColBegin;
			var
			lineText := nodeData.MatchData.LineText;

			if IsRgReplaceMode then begin
				if not isJson then begin
					replaceLine := lineText; // ok every replacement is done by rg.exe if not --json
				end else begin
					replaceLine := TReplaceHelper.ReplaceString(lineText, Settings.LastSearchText, replaceText, rowNum, rm);
				end;
			end else if IsGuiReplaceMode then begin
				if FReplaceList.TryGet(fileName, lineNum, rowNum, lineText) then begin
					FReplaceList.Remove(fileName, lineNum, rowNum, lineText);
				end;
				// we should replace only from nodeData.MatchData.Col?
				replaceLine := TReplaceHelper.ReplaceString(lineText, Settings.LastSearchText, replaceText, rowNum, rm);
			end;

			FReplaceList.AddUnique(fileName, lineNum, rowNum, lineText, replaceLine);
		end;
		node := MainFrame.VstResult.GetNextChecked(Node);
	end;
end;

function TRipGrepperTopFrame.GetIsGuiReplaceMode : Boolean;
begin
	Result := EGuiReplaceMode.grmActive in FGuiReplaceModes;
end;

function TRipGrepperTopFrame.GetIsInitialized() : Boolean;
begin
	Result := FIsInitialized;
end;

function TRipGrepperTopFrame.GetNextViewStyleIdx : integer;
begin
	Result := IfThen(FViewStyleIndex < Length(LISTVIEW_TYPES) - 1, FViewStyleIndex + 1, 0);
	Result := (Result mod Length(LISTVIEW_TYPES));
end;

function TRipGrepperTopFrame.GetReplaceMode : TReplaceModes;
begin
	Result := [];
	if EGuiReplaceMode.grmUseRegex in FGuiReplaceModes then begin
		Include(Result, EReplaceMode.rmUseRegex);
	end;

	if not(EGuiReplaceMode.grmCaseSensitive in FGuiReplaceModes) then begin
		Include(Result, EReplaceMode.rmIgnoreCase);
	end;
end;

function TRipGrepperTopFrame.GetSettings : TRipGrepperSettings;
begin
	if not Assigned(FSettings) then begin
		FSettings := ParentFrame.Settings;
	end;
	Result := FSettings;
end;

function TRipGrepperTopFrame.GetToolBarWidth(_tb : TToolBar) : Integer;
begin
	Result := 0;
	// TDebugUtils.DebugMessage(Format('TRipGrepperTopFrame.GetToolBarWidth %s Width: %d BtnCnt:%d ', [_tb.Name, _tb.Width, _tb.ButtonCount]));

	for var i : integer := 0 to _tb.ButtonCount - 1 do begin
		Result := Result + _tb.Buttons[i].Width;
	end;
	// TDebugUtils.DebugMessage(Format('TRipGrepperTopFrame.GetToolBarWidth %s Width: %d', [_tb.Name, Result, _tb.ButtonCount]));
end;

procedure TRipGrepperTopFrame.HandleReplaceErrors(const failReplaceData : TFailedReplaceData);
var
	errMsg : TArrayEx<string>;
begin
	if failReplaceData.Count > 0 then begin
		errMsg.Add('Current line(s) in file(s) doesn''t match the line which was replaced:');
		for var p in failReplaceData do begin
			errMsg.Add(Format('%s(%d)', [p.Key, p.Value.Row]));
		end;

		TMsgBox.ShowWarning(string.Join(CRLF, errMsg.Items) + CRLF2 +
			{ } 'Please save the file, refresh search results, then try replacing again.');
	end;
end;

procedure TRipGrepperTopFrame.Initialize();
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperTopFrame.Initialize');

	if IsInitialized then begin
		dbgMsg.Msg('Already initialized');
		Exit;
	end;
	AddDisabledIconVariant('content-save-all-outline');

	FFilterMode := Settings.NodeLookSettings.FilterSettings.FilterModes;
	UpdateFilterEditMenuAndHint();
	// If date mode was persisted, restore the display text
	if EFilterMode.fmFilterDate in FFilterMode then begin
		UpdateFilterEditForDateMode();
	end;
	ActionExpandCollapseUpdate();
	ActionShowRelativePathUpdate();
	ActionAlternateRowColorsUpdate();
	ActionShowFileIconsUpdate();
	ActionShowDateColumnsUpdate();
	ActionIndentLineUpdate();

	ActionAbortSearch.Enabled := False;

	FIsInitialized := True;
end;

function TRipGrepperTopFrame.IsFilterOn : Boolean;
begin
	Result := edtFilter.RightButton.ImageName = 'filter';
end;

function TRipGrepperTopFrame.IsRgReplaceMode : Boolean;
begin
	Result := EGuiReplaceMode.grmRGReplace in FGuiReplaceModes;
end;

function TRipGrepperTopFrame.SaveSelectedReplacements() : ESaveReplacementResult;
var
	failReplaceData : TFailedReplaceData;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperTopFrame.SaveSelectedReplacements');
	Result := srrDone;

	if ShowWarningBeforeSave(FReplaceList) then begin
		TReplaceHelper.ReplaceLineInFiles(FReplaceList, failReplaceData, { _bCreateBackup } True, IsRgReplaceMode);
		HandleReplaceErrors(failReplaceData);
		if failReplaceData.Count > 0 then begin
			Result := srrError;
		end;
	end else begin
		Result := srrCancel;
	end;
end;

procedure TRipGrepperTopFrame.SearchBox1Change(Sender : TObject);
begin
	inherited; // OnChange(Sender);
	FPrevFoundNode := nil;
	// SelectNextFoundNode(FPrevFoundNode);
	MainFrame.FilterNodes(edtFilter.Text, FFilterMode);
end;

procedure TRipGrepperTopFrame.SearchForText(Sender : TBaseVirtualTree; Node : PVirtualNode; Data : Pointer; var Abort : Boolean);
var
	dataStr : string;
	NodeData : PVSFileNodeData;
begin
	NodeData := Sender.GetNodeData(Node);
	dataStr := NodeData.FilePath + ' ' + NodeData.MatchData.LineText;
	Abort := ContainsText(dataStr, string(Data));
	// abort the search if a node with the text is found.
	TDebugUtils.DebugMessage(Format('Search ''%s'' in %s', [string(Data), dataStr]));
end;

procedure TRipGrepperTopFrame.SelectNextFoundNode(const _prevFoundNode : PVirtualNode; const _searchPattern : string);
var
	bLast : Boolean;
	nextNode, lastNode, foundNode : PVirtualNode;
begin
	if _searchPattern.IsEmpty then begin
		Exit;
	end;
	lastNode := MainFrame.VstResult.GetLast(nil, true);
	nextNode := _prevFoundNode;
	repeat
		if not Assigned(nextNode) then begin
			nextNode := MainFrame.VstResult.GetFirst;
		end else begin
			nextNode := MainFrame.VstResult.GetNext(nextNode, true);
		end;
		bLast := (nextNode = lastNode);
		Assert(nextNode <> MainFrame.VstResult.RootNode);
		// first param is your starting point. nil starts at top of tree. if you want to implement findnext
		// functionality you will need to supply the previous found node to continue from that point.
		// be sure to set the IncrementalSearchTimeout to allow users to type a few characters before starting a search.
		foundNode := MainFrame.VstResult.IterateSubtree(nextNode, SearchForText, Pointer(_searchPattern));
	until Assigned(foundNode) or bLast;

	if Assigned(foundNode) then begin
		MainFrame.VstResult.FocusedNode := foundNode;
		MainFrame.VstResult.Selected[foundNode] := True;
		FPrevFoundNode := foundNode;
	end;
	if bLast then begin
		FPrevFoundNode := nil;
	end;
end;

procedure TRipGrepperTopFrame.SetFilterBtnImage(const _bOn : Boolean = True);
begin
	edtFilter.RightButton.ImageName :=
	{ } IfThen(_bOn and (edtFilter.Text <> ''), 'filter', 'filter-outline');
end;

procedure TRipGrepperTopFrame.AddDisabledIconVariant(const _sIconName : string);
begin
	{ Both the style-hook-based ToolBar.DisabledImages and the SVGIconImageList's own }
	{ DisabledOpacity/DisabledGrayScale blending depend on the VCL style hook actually }
	{ painting this toolbar - which it does not here, since StyleServices(tbarResult) }
	{ resolves to the system style while hosted as an IDE extension. So instead, add a }
	{ pre-colored "disabled" clone of the icon right into the central SVG icon collection }
	{ and switch ImageName to it manually - the same pattern ActionCheckAllResultsUpdate }
	{ already uses, which is known to render correctly regardless of styling. }
	var
	srcItem := SVGIconDataModule.SVGIconImageCollection1.SVGIconItems.GetIconByName(_sIconName);
	if not Assigned(srcItem) then begin
		Exit;
	end;
	var
	disabledIconName := GetDisabledIconName(_sIconName);
	{ The collection is shared via SVGIconDataModule, so a previously created TopFrame instance }
	{ (e.g. before the dockable IDE window was closed and reopened) may have already added this }
	{ item - reuse it instead of appending a duplicate every time Initialize() runs again. }
	var
	newItem := SVGIconDataModule.SVGIconImageCollection1.SVGIconItems.GetIconByName(disabledIconName);
	if not Assigned(newItem) then begin
		newItem := SVGIconDataModule.SVGIconImageCollection1.SVGIconItems.Add();
		newItem.Assign(srcItem);
		{ TDarkModeHelper.setFixedColorInSVGImgLists re-stamps every icon's FixedColor to the }
		{ current theme color on theme changes, except ones whose IconName starts with 'icon-' - }
		{ that prefix is required here so our own FixedColor below survives future theme changes. }
		newItem.IconName := disabledIconName;
		{ Derive the disabled shade from the icon's actual current enabled color rather than }
		{ TDarkModeHelper.GetActualThemeMode - the IDE's active style name ("Mountain_Mist" etc.) }
		{ does not match the hardcoded 'Carbon'/'Dark'/'Windows'/'Light' names that function looks }
		{ for, so it does not reliably reflect what color TDarkModeHelper actually applied here. }
		var
		enabledColor := srcItem.FixedColor;
		if enabledColor = clDefault then begin
			enabledColor := SvgImgLstTopFrame.FixedColor;
		end;
		var
		enabledRGB := ColorToRGB(enabledColor);
		var
		luminance := (GetRValue(enabledRGB) * 299 + GetGValue(enabledRGB) * 587 + GetBValue(enabledRGB) * 114) div 1000;
		if luminance < 128 then begin
			newItem.FixedColor := TColor($00D4D4D4); // enabled is dark (light theme) - fade toward a pale gray
		end else begin
			newItem.FixedColor := TColor($00404040); // enabled is light (dark theme) - fade toward a dark gray
		end;
	end;
	{ Register the new collection item as a named entry in the local virtual image list, }
	{ so Action.ImageName can resolve it - CollectionName-only items aren't auto-visible. }
	SvgImgLstTopFrame.Add(newItem.IconName, newItem.IconName);
end;

function TRipGrepperTopFrame.GetDisabledIconName(const _sIconName : string) : string;
begin
	Result := 'icon-' + _sIconName + DISABLED_ICON_SUFFIX;
end;

procedure TRipGrepperTopFrame.SetFilterMode(const _fm : EFilterMode; const _bReset : Boolean = False);
begin
	if _bReset then begin
		Exclude(FFilterMode, _fm);
	end else begin
		Include(FFilterMode, _fm);
	end;
	Settings.NodeLookSettings.FilterSettings.FilterModes := FFilterMode;
end;

procedure TRipGrepperTopFrame.SetGuiReplaceMode(const _modes : TGuiReplaceModes; const _sReplaceText : string = '');
begin
	FGuiReplaceModes := _modes;
	edtReplace.Text := _sReplaceText;
	SetReplaceModeOnGui();
end;

procedure TRipGrepperTopFrame.SetGuiReplaceModes(const _bOn : Boolean = True);
begin
	if _bOn then begin
		Include(FGuiReplaceModes, EGuiReplaceMode.grmActive);
		Include(FGuiReplaceModes, EGuiReplaceMode.grmSaveEnabled);
	end else begin
		Exclude(FGuiReplaceModes, EGuiReplaceMode.grmActive);
		Exclude(FGuiReplaceModes, EGuiReplaceMode.grmSaveEnabled);
	end;
end;

procedure TRipGrepperTopFrame.SetReplaceModeOnGui();
begin
	SetReplaceModeOnToolBar();
	ParentFrame.MainFrame.SetReplaceModeOnGrid(EGuiReplaceMode.grmActive in FGuiReplaceModes);
end;

procedure TRipGrepperTopFrame.SetReplaceModeOnToolBar;

begin
	ActionSaveReplacementUpdate(self);
	// ActionSaveAllReplacement.Enabled := EGuiReplaceMode.grmSaveEnabled in FGuiReplaceModes;
	ActionCheckAllResultsUpdate(self);
	edtReplace.Enabled := EGuiReplaceMode.grmEditEnabled in FGuiReplaceModes;
	edtReplace.RightButton.ImageName := IfThen(
		{ } (EGuiReplaceMode.grmActive in FGuiReplaceModes), 'file-replace', 'file-replace-outline');

	if (not edtReplace.Enabled) and (edtReplace.Text = '') then begin
		ChangeButtonedEditTextButSkipChangeEvent(edtReplace, edtReplace.TextHint);
	end;

	MainFrame.AlignToolBars();
end;

procedure TRipGrepperTopFrame.SetReplaceTextInSettings(const _sReplText : string);
begin
	if Assigned(FSettings) then begin
		FSettings.RipGrepParameters.ReplaceText := _sReplText;
		MainFrame.VstResult.Repaint();
	end;
end;

class function TRipGrepperTopFrame.ShowWarningBeforeSave(_list : TReplaceList) : Boolean;
begin
	var
	cnt := _list.GetCounters();
	Result := mrYes =
	{ } TMsgBox.ShowQuestion(Format('Are you sure to change %d line(s) in %d file(s)?',
		{ } [cnt.LineCount, cnt.FileCount]),
		{ } 'Replace',
		{ } [mbYes, mbNo]
		{$IF IS_EXTENSION}
		{ } ,
		{ } 'Warning',
		{ } 'The files already opened in the editor should be saved after replace.'
		{$ENDIF}
		);
end;

procedure TRipGrepperTopFrame.StartNewSearch;
var
	formResult : Integer;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperTopFrame.StartNewSearch');
	FHistItemObj := MainFrame.CreateNewHistObject;
	formResult := TRipGrepperSearchDialogForm.ShowSearchForm(self, Settings, FHistItemObj);
	if (mrOk = formResult) then begin
		dbgMsg.Msg('after showmodal gui params: ' + Settings.RipGrepParameters.GuiSearchTextParams.ToLogString);
		ActionSearchExecute(self);
	end else begin
		ParentFrame.MainFrame.MiddleLeftFrame1.DeleteCurrentHistoryItemFromList;
		FHistItemObj := nil;
	end;
	ParentFrame.MainFrame.MiddleLeftFrame1.SetReplaceMode();
end;

procedure TRipGrepperTopFrame.ToggleFilterMode(const _fm : EFilterMode);
begin
	if _fm in FFilterMode then begin
		Exclude(FFilterMode, _fm);
	end else begin
		Include(FFilterMode, _fm);
	end;
	Settings.NodeLookSettings.FilterSettings.FilterModes := FFilterMode;
end;

procedure TRipGrepperTopFrame.ToggleGuiReplaceMode(const _grm : EGuiReplaceMode);
begin
	if _grm in FGuiReplaceModes then begin
		Exclude(FGuiReplaceModes, _grm);
	end else begin
		Include(FGuiReplaceModes, _grm);
	end;
	// Settings.NodeLookSettings. := FFilterMode;
end;

procedure TRipGrepperTopFrame.updateFilterEditHint(const _bIsDateMode : Boolean; const _sDateRange : string);
begin
	if _bIsDateMode then begin
		edtFilter.Hint := 'Date Filter: ' + _sDateRange + ' (right-click to change)';
	end else begin
		if (ActionSetFileFilterMode.Checked) then begin
			edtFilter.Hint := 'File Filter';
		end else if ActionSetTextFilterMode.Checked then begin
			edtFilter.Hint := 'Text Filter';
		end else begin
			edtFilter.Hint := 'Filter';
		end;
		edtFilter.Hint := edtFilter.Hint + ' (right-click to change)';
	end;
end;

procedure TRipGrepperTopFrame.updateFilterEditTextHint(const _bIsDateMode : Boolean; const _sDateRange : string);
begin
	if _bIsDateMode then begin
		edtFilter.ReadOnly := True;
		edtFilter.Color := TDarkModeHelper.GetIdeOrSystemColor(clBtnFace);
		edtFilter.TextHint := 'Date Filter';
	end else begin
		edtFilter.ReadOnly := False;
		edtFilter.Color := TDarkModeHelper.GetIdeOrSystemColor(clWindow);
		edtFilter.TextHint := 'Filter...';
		edtFilter.Enabled := Assigned(MainFrame.HistItemObject) and MainFrame.HistItemObject.HasResult;
		if (not edtFilter.Enabled) and (edtFilter.Text = '') then begin
			ChangeButtonedEditTextButSkipChangeEvent(edtFilter, edtFilter.TextHint);
		end else if edtFilter.Enabled and (edtFilter.Text = edtFilter.TextHint) then begin
			ChangeButtonedEditTextButSkipChangeEvent(edtFilter, '');
		end;
	end;
end;

procedure TRipGrepperTopFrame.UpdateFilterEditMenuAndHint;
var
	bIsDateMode : Boolean;
	sDateRange : string;
begin
	bIsDateMode := EFilterMode.fmFilterDate in FFilterMode;
	sDateRange := GetDateFilterDisplayText();

	if bIsDateMode and sDateRange.IsEmpty then begin
		Exclude(FFilterMode, EFilterMode.fmFilterDate);
		bIsDateMode := False;
	end;

	ActionSetFileFilterMode.Checked := EFilterMode.fmFilterFile in FFilterMode;
	ActionSetTextFilterMode.Checked := EFilterMode.fmFilterText in FFilterMode;
	ActionSetDateFilterMode.Checked := bIsDateMode;
	ActionSetFilterModeCaseSensitive.Checked := EFilterMode.fmCaseSensitive in FFilterMode;
	ActionSetFilterModeRegex.Checked := EFilterMode.fmUseRegex in FFilterMode;

	updateFilterEditTextHint(bIsDateMode, sDateRange);
	updateFilterEditHint(bIsDateMode, sDateRange);

	// Disable case/regex options in date mode (irrelevant for dates)
	ActionSetFilterModeCaseSensitive.Enabled := not bIsDateMode;
	ActionSetFilterModeRegex.Enabled := not bIsDateMode;
end;

function TRipGrepperTopFrame.GetDateFilterDisplayText() : string;
var
	dateFrom, dateTo : TDateTime;
	dtt : EDateTimeType;
	sPrefix : string;
begin
	Result := '';
	dateFrom := Settings.NodeLookSettings.FilterSettings.DateFrom;
	dateTo := Settings.NodeLookSettings.FilterSettings.DateTo;
	dtt := Settings.NodeLookSettings.FilterSettings.DateTimeType;

	sPrefix := '[' + DATE_TIME_TYPE_NAMES[dtt] + ']';

	if (dateFrom > 0) and (dateTo > 0) then begin
		Result := sPrefix + ' ' + FormatDateTime(Settings.NodeLookSettings.DateFormat, dateFrom) + ' - ' +
			FormatDateTime(Settings.NodeLookSettings.DateFormat, dateTo);
	end else if (dateFrom > 0) then begin
		Result := sPrefix + ' >= ' + FormatDateTime(Settings.NodeLookSettings.DateFormat, dateFrom);
	end else if (dateTo > 0) then begin
		Result := sPrefix + ' <= ' + FormatDateTime(Settings.NodeLookSettings.DateFormat, dateTo);
	end;
end;

procedure TRipGrepperTopFrame.UpdateFilterEditForDateMode;
begin
	ChangeButtonedEditTextButSkipChangeEvent(edtFilter, GetDateFilterDisplayText());
end;

procedure TRipGrepperTopFrame.UpdateReplaceMenu;
begin
	ActionReplaceCaseSensitive.Checked := EGuiReplaceMode.grmCaseSensitive in FGuiReplaceModes;
	ActionReplaceUseRegex.Checked := EGuiReplaceMode.grmUseRegex in FGuiReplaceModes;
end;

procedure TRipGrepperTopFrame.UpdateUIStyle(_sNewStyle : string = '');
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperTopFrame.UpdateUIStyle');
	if _sNewStyle.IsEmpty then begin
		StyleName := TDarkModeHelper.GetActualThemeName();
	end else begin
		StyleName := _sNewStyle;
	end;

	MainFrame.UpdateUIStyle(styleName);
	{$IF IS_EXTENSION}
	// These embedded edit controls otherwise retain the DLL's light edit style.
	edtFilter.StyleElements := edtFilter.StyleElements - [seClient, seFont];
	edtReplace.StyleElements := edtReplace.StyleElements - [seClient, seFont];
	edtFilter.Font.Color := TDarkModeHelper.GetIdeOrSystemColor(clWindowText);
	edtReplace.Font.Color := TDarkModeHelper.GetIdeOrSystemColor(clWindowText);
	if EFilterMode.fmFilterDate in FFilterMode then
		edtFilter.Color := TDarkModeHelper.GetIdeOrSystemColor(clBtnFace)
	else
		edtFilter.Color := TDarkModeHelper.GetIdeOrSystemColor(clWindow);
	edtReplace.Color := TDarkModeHelper.GetIdeOrSystemColor(clWindow);
	{$ENDIF}

	// var
	// propi : PPropInfo := GetPropInfo(Self, 'StyleElements');

	// if Assigned(propi) then begin
	// var
	// v := GetPropValue(Self, propi, true);
	// dbgMsg.MsgFmt('TopFrame.StyleElements = %s', [VarToStrDef(v, 'n/a')]);
	// end;
	// dbgMsg.MsgFmt('StyleName of TopFrame = %s, pnlTop = %s, MainFrame = %s', [TopFrame.StyleName, pnlTop.StyleName, MainFrame.StyleName])
end;

procedure TRipGrepperTopFrame.WMSettingChange(var message : TWMSettingChange);
begin
	if SameText('ImmersiveColorSet', string(message.Section)) then begin
		{$IFDEF STANDALONE}
		UpdateUIStyle;
		// TDarkModeHelper.BroadcastThemeChanged(Parent.Handle);
		{$ENDIF}
	end;
end;

end.
