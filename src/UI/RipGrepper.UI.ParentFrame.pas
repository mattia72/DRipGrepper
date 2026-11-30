unit RipGrepper.UI.ParentFrame;

interface

uses
	Winapi.Windows,
	Winapi.Messages,
	System.SysUtils,
	System.Variants,
	System.Classes,
	Vcl.Graphics,
	Vcl.Controls,
	Vcl.Forms,
	Vcl.Dialogs,
	RipGrepper.UI.TopFrame,
	RipGrepper.UI.BottomFrame,
	RipGrepper.Settings.RipGrepperSettings,
	RipGrepper.UI.MiddleFrame,
	VirtualTrees,
	VirtualTrees.Header,
	VirtualTrees.Types,
	RipGrepper.UI.IFrameEvents;

type
	TParentFrame = class(TFrame, IFrameEvents)
		BottomFrame : TRipGrepperBottomFrame;
		MainFrame : TRipGrepperMiddleFrame;
		TopFrame : TRipGrepperTopFrame;

		private
			FbNewVersioMsgBoxAlreadyShown : Boolean;
			FHeaderBgColor : TColor;
			FHeaderBorderColor : TColor;
			FIsInitialized : Boolean;
			FSettings : TRipGrepperSettings;
			class var FLiveCount : Integer;
			function GetSettings : TRipGrepperSettings;
			procedure FrameOnShowHide(var M : TMessage); message CM_SHOWINGCHANGED;
			function GetIsInitialized() : Boolean;
			procedure LoadHistory;
			function GetSearchHistoryPath : string;
			procedure SaveLastSearchHistory;
			procedure WMSettingChange(var Message : TWMSettingChange); message WM_SETTINGCHANGE;
			procedure applyColorToContainers(_parent : TWinControl; _color : TColor);
			procedure applyColorsToEdits(_parent : TWinControl; _bgColor, _fgColor : TColor);
			procedure headerDrawQueryElements(_sender : TVTHeader; var _paintInfo : THeaderPaintInfo;
				var _elements : THeaderPaintElements);
			procedure advancedHeaderDraw(_sender : TVTHeader; var _paintInfo : THeaderPaintInfo;
				const _elements : THeaderPaintElements);

		public
			constructor Create(AOwner : TComponent); override;
			// True until the destructor of the last frame instance is completely finished
			class function HasLiveInstance : Boolean; static;
			destructor Destroy; override;
			procedure AfterConstruction; override;
			procedure BeforeDestruction; override;
			procedure AfterHistObjChange;
			procedure AfterSearch;
			procedure BeforeSearch(var _bAbort : Boolean);
			procedure Initialize();
			procedure OnClose(Sender : TObject; var Action : TCloseAction);
			procedure FrameOnShow(Sender : TObject);
			procedure UpdateUIStyle(_sNewStyle : string = '');
			procedure RefreshThemedControls();
			property IsInitialized : Boolean read GetIsInitialized;
			property Settings : TRipGrepperSettings read GetSettings write FSettings;
	end;

var
	ParentFrame : TParentFrame;

implementation

uses
	RipGrepper.Tools.DebugUtils,
	RipGrepper.Common.Constants,
	System.StrUtils,
	Vcl.StdCtrls,
	RipGrepper.Helper.UI.DarkMode,
	System.IOUtils,
	{$IFNDEF STANDALONE}
	RipGrepper.Common.IOTAUtils,
	{$ENDIF}
	RipGrepper.UI.MiddleLeftFrame,
	Spring.DesignPatterns,
	RipGrepper.Helper.UI,
	RipGrepper.Tools.ReleaseUtils,
	Vcl.ExtCtrls,
	Vcl.WinXCtrls;

{$R *.dfm}

type
	// Gives access to protected members of TControl / TWinControl
	TControlAccess = class(TWinControl);

constructor TParentFrame.Create(AOwner : TComponent);
begin
	// before inherited: the destructor is called also if the construction fails
	Inc(FLiveCount);
	inherited;
	ParentFrame := self;
	FIsInitialized := False;
	FbNewVersioMsgBoxAlreadyShown := False;
	Initialize();
end;

destructor TParentFrame.Destroy;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.Destroy');
	if ParentFrame = Self then begin
		ParentFrame := nil;
	end;
	inherited;
	Dec(FLiveCount);
end;

class function TParentFrame.HasLiveInstance : Boolean;
begin
	Result := FLiveCount > 0;
end;

procedure TParentFrame.AfterConstruction;
begin
	inherited;
	LoadHistory;
end;

procedure TParentFrame.AfterHistObjChange;
var
	frame : IFrameEvents;
begin
	for var i := 0 to ComponentCount - 1 do begin
		var
		comp := Components[i];
		if Supports(comp, IFrameEvents, frame) then
			frame.AfterHistObjChange();
	end;
end;

procedure TParentFrame.AfterSearch;
var
	frame : IFrameEvents;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.AfterSearch');

	for var i := 0 to ComponentCount - 1 do begin
		var
		comp := Components[i];
		if Supports(comp, IFrameEvents, frame) then begin
			frame.AfterSearch();
		end;
	end;
end;

{ TParentFrame }

procedure TParentFrame.BeforeDestruction();
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.BeforeDestruction');

	SaveLastSearchHistory();
end;

procedure TParentFrame.BeforeSearch(var _bAbort : Boolean);
var
	frame : IFrameEvents;
begin
	if _bAbort then begin
		Exit;
	end;

	for var i := 0 to ComponentCount - 1 do begin
		var
		comp := Components[i];
		if Supports(comp, IFrameEvents, frame) then begin
			frame.BeforeSearch(_bAbort);
		end;
		if _bAbort then
			break;
	end;
end;

procedure TParentFrame.OnClose(Sender : TObject; var Action : TCloseAction);
begin
	TDebugUtils.Msg('TParentFrame.OnClose - begin action:' + Integer(Action).ToString);
	Settings.StoreToPersister; // combo box histories can be StoreToPersisterd here
end;

procedure TParentFrame.FrameOnShow(Sender : TObject);
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.FrameOnShow');
	Settings.LoadInitialSettings;
	TopFrame.Initialize();
	BottomFrame.Initialize();
	MainFrame.UpdateColumnVisibility;
	if (not FbNewVersioMsgBoxAlreadyShown) and Settings.AppSettings.CheckNewVersionOnStartup then begin
		var
			ru : TReleaseUtils;
		ru.ShowVersionInfoMsgBox(True);
		FbNewVersioMsgBoxAlreadyShown := True;
	end;
end;

procedure TParentFrame.FrameOnShowHide(var M : TMessage);
begin
	inherited;
	if Showing then begin // onShow
		FrameOnShow(self);
	end else begin // onHide

	end;
end;

function TParentFrame.GetIsInitialized() : Boolean;
begin
	Result := FIsInitialized;
end;

function TParentFrame.GetSettings : TRipGrepperSettings;
begin
	if not Assigned(FSettings) then begin
		FSettings := TSingleton.GetInstance<TRipGrepperSettings>();
		FSettings.ReadFile;
	end;
	Result := FSettings;
end;

procedure TParentFrame.Initialize();
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.Initialize');

	if IsInitialized then begin
		dbgMsg.Msg('Already initialized');
		Exit;
	end;

	TDarkModeHelper.AllowThemes();

	MainFrame.Initialize();
	TopFrame.Initialize();
	BottomFrame.Initialize();

	{$IFDEF STANDALONE} // UpdateUIStyle doesn't work in dark Delphi.
	UpdateUIStyle;
	TDarkModeHelper.BroadcastThemeChanged(Handle);
	{$ENDIF}
	FIsInitialized := True;
end;

procedure TParentFrame.LoadHistory;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.LoadHistory');
	dbgMsg.Msg('from: ' + TPath.GetFullPath(GetSearchHistoryPath()));
	if Settings.AppSettings.LoadHistoryMode.IsSaveHistoryActive and TFile.Exists(GetSearchHistoryPath()) then begin
		dbgMsg.Msg('LoadHistory = True, FileExists');
		try
			MiddleLeftFrame.VstHistory.LoadFromFile(GetSearchHistoryPath());
		except
			on E : Exception do
				TMsgBox.ShowError('Error occurred while loading saved searches.');
		end;
	end;
end;

procedure TParentFrame.SaveLastSearchHistory;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.SaveLastSearchHistory');
	try
		dbgMsg.Msg('SaveToFile to: ' + TPath.GetFullPath(GetSearchHistoryPath()));
		if Settings.AppSettings.LoadHistoryMode.IsSaveHistoryActive then begin
			dbgMsg.Msg('LoadHistory = TRUE');
			MiddleLeftFrame.VstHistory.SaveToFile(GetSearchHistoryPath());
		end;
	except
		on E : Exception do
			dbgMsg.ErrorMsg(E.Message);
	end;
end;

procedure TParentFrame.UpdateUIStyle(_sNewStyle : string = '');
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.UpdateUIStyle');

	if _sNewStyle.IsEmpty then begin
		StyleName := TDarkModeHelper.GetActualThemeName();
	end else begin
		StyleName := _sNewStyle;
	end;

	TopFrame.UpdateUIStyle(StyleName);

	dbgMsg.Msg('Theme: ' + StyleName);
end;

procedure TParentFrame.applyColorToContainers(_parent : TWinControl; _color : TColor);
begin
	for var i : Integer := 0 to _parent.ControlCount - 1 do begin
		var
		ctrl := _parent.Controls[i];
		if (ctrl is TCustomPanel) or (ctrl is TCustomFrame) or (ctrl is TSplitView) or (ctrl is TSplitter) then begin
			var
			access := TControlAccess(ctrl);
			access.StyleElements := access.StyleElements - [seClient];
			if ctrl is TWinControl then begin
				access.ParentBackground := False;
			end;
			access.Color := _color;
		end;
		if ctrl is TWinControl then begin
			applyColorToContainers(TWinControl(ctrl), _color);
		end;
	end;
end;

procedure TParentFrame.applyColorsToEdits(_parent : TWinControl; _bgColor, _fgColor : TColor);
begin
	for var i : Integer := 0 to _parent.ControlCount - 1 do begin
		var
		ctrl := _parent.Controls[i];
		if ctrl is TCustomEdit then begin
			var
			access := TControlAccess(ctrl);
			access.StyleElements := access.StyleElements - [seClient, seFont];
			access.Color := _bgColor;
			access.Font.Color := _fgColor;
		end;
		if ctrl is TWinControl then begin
			applyColorsToEdits(TWinControl(ctrl), _bgColor, _fgColor);
		end;
	end;
end;

procedure TParentFrame.headerDrawQueryElements(_sender : TVTHeader; var _paintInfo : THeaderPaintInfo;
	var _elements : THeaderPaintElements);
begin
	// Only the background is painted here, text and sort glyph are drawn by the tree as usual.
	_elements := [hpeBackground];
end;

procedure TParentFrame.advancedHeaderDraw(_sender : TVTHeader; var _paintInfo : THeaderPaintInfo;
	const _elements : THeaderPaintElements);
begin
	// The default header background is drawn with DrawEdge in the light system button colors.
	if hpeBackground in _elements then begin
		_paintInfo.TargetCanvas.Brush.Color := FHeaderBgColor;
		_paintInfo.TargetCanvas.FillRect(_paintInfo.PaintRectangle);
		if Assigned(_paintInfo.Column) then begin
			_paintInfo.TargetCanvas.Pen.Color := FHeaderBorderColor;
			_paintInfo.TargetCanvas.MoveTo(_paintInfo.PaintRectangle.Right - 1, _paintInfo.PaintRectangle.Top);
			_paintInfo.TargetCanvas.LineTo(_paintInfo.PaintRectangle.Right - 1, _paintInfo.PaintRectangle.Bottom);
		end;
	end;
end;

procedure TParentFrame.RefreshThemedControls();
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.RefreshThemedControls');

	// Trees and status bar paint with the VCL style of this module (always light in the IDE),
	// so the IDE colors are applied explicitly. Colors are clNone in the standalone app: nothing to do there.
	var
	windowColor := TDarkModeHelper.GetIdeSystemColor(clWindow);
	var
	textColor := TDarkModeHelper.GetIdeSystemColor(clWindowText);
	var
	faceColor := TDarkModeHelper.GetIdeSystemColor(clBtnFace);
	var
	hasIdeColors := (windowColor <> clNone) and (textColor <> clNone) and (faceColor <> clNone);
	// clBtnShadow is too bright in the dark IDE theme, so borders are a mix of the face and text colors
	var
	borderColor := faceColor;
	if hasIdeColors then begin
		var
		face := ColorToRGB(faceColor);
		var
		text := ColorToRGB(textColor);
		borderColor := RGB((GetRValue(face) * 3 + GetRValue(text)) div 4, (GetGValue(face) * 3 + GetGValue(text)) div 4,
			{ } (GetBValue(face) * 3 + GetBValue(text)) div 4);
	end;
	FHeaderBgColor := faceColor;
	FHeaderBorderColor := borderColor;
	dbgMsg.MsgFmt('IDE colors: window=$%.6x text=$%.6x face=$%.6x, applied=%s', [windowColor, textColor, faceColor,
		BoolToStr(hasIdeColors, True)]);

	var
	trees : TArray<TVirtualStringTree> := [MainFrame.VstResult, MainFrame.MiddleLeftFrame1.VstHistory];

	if hasIdeColors then begin
		// Panels and frames are filled with clBtnFace via the (light) VCL style of this module.
		StyleElements := StyleElements - [seClient];
		ParentBackground := False;
		Color := faceColor;
		applyColorToContainers(self, faceColor);
		applyColorsToEdits(self, windowColor, textColor);
	end;

	// The Windows themed header/buttons of VirtualTrees are always light, so they are switched off for a dark IDE theme.
	var
	rgb := ColorToRGB(windowColor);
	var
	isDark := hasIdeColors and ((GetRValue(rgb) + GetGValue(rgb) + GetBValue(rgb)) div 3 < 128);

	for var tree : TVirtualStringTree in trees do begin
		if hasIdeColors then begin
			tree.StyleElements := tree.StyleElements - [seClient, seFont];
			tree.Color := windowColor;
			tree.Font.Color := textColor;
			tree.Header.Background := faceColor;
			if isDark then begin
				tree.TreeOptions.PaintOptions := tree.TreeOptions.PaintOptions - [toThemeAware];
				tree.Header.Options := tree.Header.Options + [hoOwnerDraw];
				tree.OnHeaderDrawQueryElements := headerDrawQueryElements;
				tree.OnAdvancedHeaderDraw := advancedHeaderDraw;
				// The native sunken window edge is always light. Without it the tree paints a 1px
				// border of its own in Colors.BorderColor.
				if tree.BorderStyle <> bsNone then begin
					tree.BorderStyle := bsNone;
				end;
				tree.BorderWidth := 1;
			end else begin
				tree.TreeOptions.PaintOptions := tree.TreeOptions.PaintOptions + [toThemeAware];
				tree.Header.Options := tree.Header.Options - [hoOwnerDraw];
				tree.OnHeaderDrawQueryElements := nil;
				tree.OnAdvancedHeaderDraw := nil;
				if tree.BorderStyle <> bsSingle then begin
					tree.BorderStyle := bsSingle;
				end;
				tree.BorderWidth := 0;
			end;
			tree.Header.ParentFont := False;
			tree.Header.Font.Color := textColor;
			tree.Colors.BorderColor := borderColor;
			tree.Colors.GridLineColor := borderColor;
			tree.Colors.HotColor := textColor;
			tree.Colors.HeaderHotColor := textColor;
		end;
		tree.Header.Invalidate(nil, True);
		RedrawWindow(tree.Handle, nil, 0, RDW_INVALIDATE or RDW_ERASE or RDW_FRAME or RDW_ALLCHILDREN);
	end;

	if hasIdeColors then begin
		BottomFrame.ApplyThemeColors(faceColor, textColor, borderColor, isDark);
	end;
	RedrawWindow(BottomFrame.StatusBar1.Handle, nil, 0, RDW_INVALIDATE or RDW_ERASE or RDW_FRAME or RDW_ALLCHILDREN);
end;

procedure TParentFrame.WMSettingChange(var Message : TWMSettingChange);
begin
	if SameText('ImmersiveColorSet', string(message.Section)) then begin
		UpdateUIStyle;
		// TDarkModeHelper.BroadcastThemeChanged(Handle);
	end;
end;

function TParentFrame.GetSearchHistoryPath : string;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TParentFrame.GetSearchHistoryPath');
	{$IFDEF STANDALONE}
	Result := TPath.Combine(TPath.GetDirectoryName(Application.ExeName), SEARCH_HISTORY_DRH);
	{$ELSE}
	Result := TPath.Combine(IOTAUTils.GetSettingFilePath, SEARCH_HISTORY_DRH);
	{$ENDIF}
	dbgMsg.Msg('Result: ' + Result);
end;

end.
