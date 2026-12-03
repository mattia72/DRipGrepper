unit RipGrepper.Helper.UI.DarkMode;

interface

uses
	RipGrepper.Common.Constants,
	{$IF IS_EXTENSION}
	ToolsAPI,
	{$ENDIF}
	Winapi.Windows,
	System.UITypes,
	Vcl.Themes,
	Vcl.Controls,
	System.Classes,
	Vcl.Forms,
	Spring;

type
	EThemeMode = (tmLight, tmDark, tmSystem);

	TThemeHandler = class(TComponent) // base is TComponent it will be freed by the Owner
		private
			FThemeName : string;
			FForm : TForm;
			FOnFormCreate : TNotifyEvent;

		protected
			procedure FormCreate(Sender : TObject);

		public
			constructor Create(_form : TForm; _theme : string = ''); reintroduce;
			/// Put it in TForm.OnCreate, NOT in OnShow
			procedure HandleThemes(const _theme : string);
			procedure Init(_themeName : string);
			property OnFormCreate : TNotifyEvent read FOnFormCreate write FOnFormCreate;
	end;

	TDarkModeHelper = class
		const
			DARK_THEME_NAME = 'Carbon'; // too dark 'Windows10 Dark';
			LIGHT_THEME_NAME = 'Windows';
			IDE_DARK_THEME_NAME = 'Dark';
			IDE_LIGHT_THEME_NAME = 'Light';
			SYSTEM_THEME = 'System';
			DARK_THEME_NAMES : array of string = [DARK_THEME_NAME, IDE_DARK_THEME_NAME];
			LIGHT_THEME_NAMES : array of string = [LIGHT_THEME_NAME, IDE_LIGHT_THEME_NAME];

		private
			class procedure applyTheme(const _style : string; _component : TComponent);
			class procedure setFixedColorInSVGImgLists(_ctrl : TWinControl; const _color : TColor);
			class procedure setDarkThemeMode(_component : TComponent);
			class procedure setLightThemeMode(_component : TComponent);
			class procedure applyThemeByName(const _themeName : string; _component : TComponent);
			class function getDarkThemeName() : string;
			class function getLightThemeName() : string;

		public
			class procedure AllowThemes;
			class function GetActualThemeName : string;
			class procedure BroadcastThemeChanged(_handle : HWND);

			class function GetActualThemeMode : EThemeMode;
			class function GetIdeSystemColor(const _color : TColor) : TColor;
			// IDE theme color in the extension, the unchanged system color in the standalone app
			class function GetIdeOrSystemColor(const _color : TColor) : TColor;
			class function GetIdeStyleColor(const _styleColor : TStyleColor) : TColor;
			// Color of the monochrome SVG icons: light gray on dark, black on light themes
			class function GetIconColor() : TColor;
			class function GetThemedTextColor : TColor;
			class function GetThemeNameByMode(const _tm : EThemeMode) : string;
			// Checks the Windows registry to see if Windows Dark Mode is enabled
			class function IsSystemDark : Boolean;
			class procedure SetIconTheme(_ctrl : TWinControl);
			class procedure SetThemeByMode(const _mode : EThemeMode; _component : TComponent); overload;
			class procedure SetThemeByName(const _themeName : string; _component : TComponent); overload;
	end;

type
	TThemeChangeEventSubscriber = class(TComponent)

		private
			FOnThemeChanged : Event<TNotifyEvent>; // Event record
			function GetOnThemeChanged() : IInvokableEvent<TNotifyEvent>;

		public
			constructor Create(AOwner : TComponent); override;
			procedure HandleThemeChangedEvent(Sender : TObject);
			property OnThemeChanged : IInvokableEvent<TNotifyEvent> read GetOnThemeChanged;
	end;

	{$IF IS_EXTENSION}

	TIDEThemeHelper = class // TODO: separate IDE functions in another unit...

		public
			class procedure AllowThemes(_formClass : TCustomFormClass = nil);
			class procedure ApplyTheme(_component : TComponent);
			class procedure ApplyPanelColors(_root : TWinControl);
			class procedure ApplyTreeBorders(_root : TWinControl);
			class procedure RegisterNotifier(const _notifier : INTAIDEThemingServicesNotifier);
	end;

	{$ENDIF}

implementation

uses
	{$IF IS_EXTENSION}
	VirtualTrees.StyleHooks,
	VirtualTrees.BaseTree,
	VirtualTrees,
	Vcl.ExtCtrls,
	System.Generics.Collections,
	{$ENDIF}
	{$IFDEF MSWINDOWS}
	// for the pre-defined registry key constants
	System.Win.Registry, // for the registry read access
	{$ENDIF}

	// Used for access to TStyleManager

	Winapi.UxTheme,
	Winapi.Messages,
	System.StrUtils,
	System.SysUtils,
	Vcl.Graphics,
	SVGIconImageCollection,
	SVGIconImageList,
	SVGIconVirtualImageList;

{$IF IS_EXTENSION}
type
	TThemeControlAccess = class(TControl);
	TThemeWinControlAccess = class(TWinControl);
	TThemeVirtualTreeAccess = class(TBaseVirtualTree);
	TIDEVirtualTreeScrollBarsHook = class(TVclStyleScrollBarsHook)
		strict protected
			procedure DrawBorder; override;
		public
			function StyleServices : TCustomStyleServices; override;
	end;

var
	GPreviousVTStyleServices : TVTStyleServicesFunc;

function getIDEVirtualTreeStyleServices(_control : TControl = nil) : TCustomStyleServices;
var
	themingServices : IOTAIDEThemingServices;
begin
	// VirtualTreeView paints itself and otherwise resolves to the DLL's system style,
	// even after ApplyTheme has styled its dockable host and standard controls.
	if Supports(BorlandIDEServices, IOTAIDEThemingServices, themingServices) and themingServices.IDEThemingEnabled then begin
		Result := themingServices.StyleServices;
		if Assigned(Result) then
			Exit;
	end;
	if Assigned(GPreviousVTStyleServices) then
		Result := GPreviousVTStyleServices(_control)
	else
		Result := Vcl.Themes.StyleServices(_control);
end;

function TIDEVirtualTreeScrollBarsHook.StyleServices : TCustomStyleServices;
begin
	// VCL scrollbar painting does not use VirtualTreeView's VTStyleServicesFunc.
	Result := getIDEVirtualTreeStyleServices(Control);
end;

procedure TIDEVirtualTreeScrollBarsHook.DrawBorder;
var
	dc : HDC;
begin
	// Let VCL paint the scrollbar corner, then restore the tree's thin themed border.
	inherited;
	dc := GetWindowDC(Control.Handle);
	if dc <> 0 then begin
		try
			TThemeVirtualTreeAccess(Control).OriginalWMNCPaint(dc);
		finally
			ReleaseDC(Control.Handle, dc);
		end;
	end;
end;
{$ENDIF}

class procedure TDarkModeHelper.AllowThemes;
begin
	SetThemeAppProperties(STAP_ALLOW_NONCLIENT or STAP_ALLOW_CONTROLS or STAP_ALLOW_WEBCONTENT);
end;

class procedure TDarkModeHelper.applyTheme(const _style : string; _component : TComponent);
const
	FNAME = 'TDarkModeHelper.applyTheme';
begin
	// Keep logging lightweight: this unit is used by GUI components, so avoid DebugUtils dependency.
	OutputDebugString(PChar(FNAME + ': Applying theme: ' + _style));
	{$IFDEF STANDALONE}
	if (not _style.IsEmpty) and TStyleManager.TrySetStyle(_style) then begin
		TStyleManager.FormBorderStyle := fbsCurrentStyle;
	end;
	{$ELSE}
	if Assigned(_component) then begin
		TIDEThemeHelper.ApplyTheme(_component);
	end else begin
		OutputDebugString(PChar(FNAME + ': _component is nil'));
	end;
	{$ENDIF}
end;

class function TDarkModeHelper.IsSystemDark : Boolean;
{$IFDEF MSWINDOWS}
const
	TheKey = 'Software\Microsoft\Windows\CurrentVersion\Themes\Personalize\';
	TheValue = 'AppsUseLightTheme';
var
	Reg : TRegistry;
	{$ENDIF}
begin

	Result := False; // There is no dark side - the Jedi are victorious!

	Reg := TRegistry.Create(KEY_READ);
	try
		Reg.RootKey := HKEY_CURRENT_USER;
		if Reg.KeyExists(TheKey) then
			if Reg.OpenKey(TheKey, False) then
				try
					if Reg.ValueExists(TheValue) then
						Result := Reg.ReadInteger(TheValue) = 0;
				finally
					Reg.CloseKey;
				end;
	finally
		Reg.Free;
	end;
end;

class function TDarkModeHelper.GetActualThemeName : string;
const
	FNAME = 'TDarkModeHelper.GetActualThemeName';
begin
	{$IFDEF STANDALONE}
	Result := '';
	if Assigned(TStyleManager.ActiveStyle) then begin
		Result := TStyleManager.ActiveStyle.Name;
	end;
	{$ELSE}
	var
		themingServices : IOTAIDEThemingServices;

	if Supports(BorlandIDEServices, IOTAIDEThemingServices, ThemingServices) then begin
		Result := themingServices.ActiveTheme;
	end;
	{$ENDIF}
	OutputDebugString(PChar(FNAME + ': Thema: ' + Result));
end;

class procedure TDarkModeHelper.BroadcastThemeChanged(_handle : HWND);
begin
	SendMessage(Application.Handle, WM_THEMECHANGED, 0, 0);
	// SendMessage(Application.MainForm.Handle, CM_RECREATEWND, 0, 0);
	// InvalidateRect(_handle, nil, True); ??
end;

class function TDarkModeHelper.GetActualThemeMode : EThemeMode;
const
	FNAME = 'TDarkModeHelper.GetActualThemeMode';
begin
	Result := tmSystem;
	var
	themeName := GetActualThemeName;
	if (MatchStr(themeName, DARK_THEME_NAMES)) then begin
		Result := tmDark;
		OutputDebugString(PChar(FNAME + ': Mode: Dark'));
	end else if (MatchStr(themeName, LIGHT_THEME_NAMES)) then begin
		Result := tmLight;
		OutputDebugString(PChar(FNAME + ': Mode: Light'));
	end else begin
		OutputDebugString(PChar(FNAME + ': Mode: System'));
	end;;
end;

class function TDarkModeHelper.GetIconColor() : TColor;
begin
	Result := clBlack;
	case GetActualThemeMode of
		tmDark : begin
			Result := TColor($00A0A0A0);
		end;
		tmSystem : begin
			// Custom styles may have any name; use the active style's window color.
			var
			{$IFDEF STANDALONE}
			rgb := ColorToRGB(TStyleManager.ActiveStyle.GetSystemColor(clWindow));
			{$ELSE}
			rgb := ColorToRGB(GetIdeOrSystemColor(clWindow));
			{$ENDIF}
			if (GetRValue(rgb) + GetGValue(rgb) + GetBValue(rgb)) div 3 < 128 then begin
				Result := TColor($00A0A0A0);
			end;
		end;
	end;
end;

class function TDarkModeHelper.GetIdeSystemColor(const _color : TColor) : TColor;
begin
	Result := clNone;
	{$IF IS_EXTENSION}
	var
		themingServices : IOTAIDEThemingServices;
	if Supports(BorlandIDEServices, IOTAIDEThemingServices, ThemingServices) then begin
		Result := ThemingServices.StyleServices.GetSystemColor(_color);
	end;
	{$ENDIF}
end;

class function TDarkModeHelper.GetIdeOrSystemColor(const _color : TColor) : TColor;
begin
	Result := GetIdeSystemColor(_color);
	if Result = clNone then begin
		Result := _color;
	end;
end;

class function TDarkModeHelper.GetIdeStyleColor(const _styleColor : TStyleColor) : TColor;
begin
	Result := clNone;
	{$IF IS_EXTENSION}
	var
		themingServices : IOTAIDEThemingServices;
	if Supports(BorlandIDEServices, IOTAIDEThemingServices, ThemingServices) then begin
		Result := ThemingServices.StyleServices.GetStyleColor(_styleColor);
	end;
	{$ENDIF}
end;

class function TDarkModeHelper.GetThemedTextColor : TColor;
begin
	{$IFDEF STANDALONE}
	if TStyleManager.IsCustomStyleActive then begin
		Result := TStyleManager.ActiveStyle.GetSystemColor(clWindowText)
	end else begin
		Result := clWindowText;
	end;
	{$ELSE}
	var
		themingServices : IOTAIDEThemingServices;
	if Supports(BorlandIDEServices, IOTAIDEThemingServices, ThemingServices) then begin
		Result := ThemingServices.StyleServices.GetSystemColor(clWindowText);
	end else begin
		Result := clWindowText;
	end;
	{$ENDIF}
end;

class function TDarkModeHelper.GetThemeNameByMode(const _tm : EThemeMode) : string;
begin
	case _tm of
		tmLight :
		Result := getLightThemeName;
		tmDark :
		Result := getDarkThemeName;
		else
		Result := SYSTEM_THEME;
	end;
end;

class procedure TDarkModeHelper.setFixedColorInSVGImgLists(_ctrl : TWinControl; const _color : TColor);
var
	subImgList : TSVGIconImageList;
	collection : TSVGIconImageCollection;
begin
	for var i := 0 to _ctrl.ComponentCount - 1 do begin
		var
		subCmp := _ctrl.Components[i];
		if subCmp is TSVGIconImageList then begin
			subImgList := subCmp as TSVGIconImageList;
			subImgList.FixedColor := clDefault;
			for var j := 0 to subImgList.Count - 1 do begin
				if subImgList.SVGIconItems[j].IconName.StartsWith('icon-') then begin
					subImgList.SVGIconItems[j].FixedColor := clDefault;
				end else begin
					subImgList.SVGIconItems[j].FixedColor := _color;
				end;
				subImgList.SVGIconItems[j].GrayScale := False;
			end;
		end else if (subCmp is TSVGIconVirtualImageList) and (TSVGIconVirtualImageList(subCmp).ImageCollection is TSVGIconImageCollection) then begin
			// Use the item colors, including the original colors of multicolor icons.
			TSVGIconVirtualImageList(subCmp).FixedColor := clDefault;
			TSVGIconVirtualImageList(subCmp).GrayScale := False;
			collection := TSVGIconImageCollection(TSVGIconVirtualImageList(subCmp).ImageCollection);
			for var j := 0 to collection.SVGIconItems.Count - 1 do begin
				// Special icons retain their own colors; their owners refresh themed variants.
				if not collection.SVGIconItems[j].IconName.StartsWith('icon-') then begin
					collection.SVGIconItems[j].FixedColor := _color;
					collection.SVGIconItems[j].GrayScale := False;
				end;
			end;
			// Rebuild cached images too; standalone frames survive theme changes.
			TSVGIconVirtualImageList(subCmp).UpdateImageList;
		end else if subCmp is TWinControl then begin
			setFixedColorInSVGImgLists(TWinControl(subCmp), _color);
		end;
	end;
end;

class procedure TDarkModeHelper.SetIconTheme(_ctrl : TWinControl);
begin
	setFixedColorInSVGImgLists(_ctrl, GetIconColor());
end;

class procedure TDarkModeHelper.setDarkThemeMode(_component : TComponent);
begin
	applyThemeByName(getDarkThemeName(), _component);
end;

class procedure TDarkModeHelper.setLightThemeMode(_component : TComponent);
begin
	applyThemeByName(getLightThemeName(), _component);
end;

class procedure TDarkModeHelper.SetThemeByMode(const _mode : EThemeMode; _component : TComponent);
const
	FNAME = 'TDarkModeHelper.SetThemeByMode';
begin
	OutputDebugString(PChar(FNAME));
	case _mode of
		tmDark : begin
			setDarkThemeMode(_component);
		end;
		tmLight : begin
			setLightThemeMode(_component);
		end;
		tmSystem : begin
			applyThemeByName(GetActualThemeName(), _component);
		end;
	end;
end;

class procedure TDarkModeHelper.SetThemeByName(const _themeName : string; _component : TComponent);
const
	FNAME = 'TDarkModeHelper.SetThemeByName';
var
	mode : EThemeMode;
begin
	OutputDebugString(PChar(FNAME));

	if (_themeName = getDarkThemeName()) then begin
		mode := tmDark;
	end else if (_themeName = getLightThemeName()) then begin
		mode := tmLight;
	end else begin
		mode := tmSystem;
	end;
	SetThemeByMode(mode, _component);
end;

class procedure TDarkModeHelper.applyThemeByName(const _themeName : string; _component : TComponent);
const
	FNAME = 'TDarkModeHelper.applyThemeByName';
begin
	OutputDebugString(PChar(Format('%s: Theme name: %s', [FNAME, _themeName])));
	if Assigned(_component) then begin
		OutputDebugString(PChar(Format('%s: Component name: %s', [FNAME, _component.Name])));
	end else begin
		OutputDebugString(PChar(FNAME + ': Component is nil'));
	end;
	TDarkModeHelper.applyTheme(_themeName, _component);
end;

class function TDarkModeHelper.getDarkThemeName() : string;
begin
	{$IFDEF STANDALONE}
	Result := DARK_THEME_NAME;
	{$ELSE}
	Result := IDE_DARK_THEME_NAME;
	{$ENDIF}
end;

class function TDarkModeHelper.getLightThemeName() : string;
begin
	{$IFDEF STANDALONE}
	Result := LIGHT_THEME_NAME;
	{$ELSE}
	Result := IDE_LIGHT_THEME_NAME;
	{$ENDIF}
end;

{$IF IS_EXTENSION}

class procedure TIDEThemeHelper.AllowThemes(_formClass : TCustomFormClass = nil);
begin
	var
		themingServices : IOTAIDEThemingServices;

	if Supports(BorlandIDEServices, IOTAIDEThemingServices, themingServices) and Assigned(_formClass) then begin
		themingServices.RegisterFormClass(_formClass);
	end;

end;

class procedure TIDEThemeHelper.ApplyTheme(_component : TComponent);
const
	FNAME = 'TIDEThemeHelper.ApplyTheme';
var
	themingServices : IOTAIDEThemingServices;
	fonts : TObjectList<TFontRecall>;

	procedure preserveTreeFonts(_control : TControl);
	begin
		if _control is TBaseVirtualTree then begin
			var
			tree := TThemeVirtualTreeAccess(_control);
			tree.ParentFont := False;
			fonts.Add(TFontRecall.Create(tree.Font));
			fonts.Add(TFontRecall.Create(tree.Header.Font));
		end;
		if _control is TWinControl then begin
			for var i := 0 to TWinControl(_control).ControlCount - 1 do
				preserveTreeFonts(TWinControl(_control).Controls[i]);
		end;
	end;

begin
	if Supports(BorlandIDEServices, IOTAIDEThemingServices, ThemingServices) then begin
		if Assigned(_component) then begin
			OutputDebugString(PChar(Format('%s: Component name: %s', [FNAME, _component.Name])));
			fonts := TObjectList<TFontRecall>.Create(True);
			try
				// Theme the colors without adopting the IDE's larger inherited UI font.
				if _component is TControl then
					preserveTreeFonts(TControl(_component));
				themingServices.ApplyTheme(_component);
			finally
				// Each recall restores the original font family, size, and style when freed.
				fonts.Free;
			end;
		end else begin
			raise Exception.Create('TIDEThemeHelper.ApplyTheme on component nil')
		end;
	end;
end;

class procedure TIDEThemeHelper.RegisterNotifier(const _notifier : INTAIDEThemingServicesNotifier);
var
	themingServices : IOTAIDEThemingServices;
begin
	if Supports(BorlandIDEServices, IOTAIDEThemingServices, ThemingServices) then begin
		themingServices.AddNotifier(_notifier);
	end;
end;

class procedure TIDEThemeHelper.ApplyPanelColors(_root : TWinControl);
var
	panelColor : TColor;
	textColor : TColor;

	procedure applyColors(_control : TControl);
	begin
		if (_control is TCustomPanel) or (_control is TCustomFrame) or (_control is TSplitter) then begin
			// These containers can resolve StyleServices to the DLL's light system style.
			// Paint their explicit IDE color instead of allowing seClient to override it.
			_control.StyleElements := _control.StyleElements - [seClient];
			if _control is TWinControl then
				TThemeWinControlAccess(_control).ParentBackground := False;
			TThemeControlAccess(_control).ParentColor := False;
			TThemeControlAccess(_control).Color := panelColor;
			TThemeControlAccess(_control).Font.Color := textColor;
		end;
		if _control is TWinControl then begin
			for var i := 0 to TWinControl(_control).ControlCount - 1 do
				applyColors(TWinControl(_control).Controls[i]);
		end;
	end;

begin
	if not Assigned(_root) then
		Exit;
	panelColor := TDarkModeHelper.GetIdeOrSystemColor(clBtnFace);
	textColor := TDarkModeHelper.GetIdeOrSystemColor(clBtnText);
	applyColors(_root);
end;

class procedure TIDEThemeHelper.ApplyTreeBorders(_root : TWinControl);
var
	borderColor : TColor;

	procedure applyBorder(_control : TWinControl);
	begin
		if _control is TBaseVirtualTree then begin
			var
			tree := TThemeVirtualTreeAccess(_control);
			// seBorder also enables styled scrollbars. The IDE hook restores the tree's
			// BorderWidth painting after VCL paints the non-client area.
			tree.StyleElements := tree.StyleElements + [seBorder];
			tree.ParentCtl3D := False;
			tree.Ctl3D := False;
			tree.BorderStyle := bsNone;
			tree.BevelKind := bkNone;
			tree.BorderWidth := MulDiv(1, tree.CurrentPPI, 96);
			tree.Colors.BorderColor := borderColor;
		end;
		for var i := 0 to _control.ControlCount - 1 do begin
			if _control.Controls[i] is TWinControl then
				applyBorder(TWinControl(_control.Controls[i]));
		end;
	end;

begin
	if not Assigned(_root) then
		Exit;
	borderColor := TDarkModeHelper.GetIdeOrSystemColor(clBtnShadow);
	applyBorder(_root);
end;

{$ENDIF}

constructor TThemeHandler.Create(_form : TForm; _theme : string = '');
begin
	inherited Create(_form);
	FForm := _form;
	FOnFormCreate := FForm.OnCreate;
	FForm.OnCreate := self.FormCreate;
	FThemeName := _theme;
end;

procedure TThemeHandler.FormCreate(Sender : TObject);
const
	FNAME = 'TThemeHandler.FormCreate';
begin
	OutputDebugString(PChar(FNAME));
	if Assigned(FOnFormCreate) then begin
		FOnFormCreate(Self);
	end;
	{$IF IS_EXTENSION}
	var
		formType : TCustomFormClass := PPointer(FForm)^; // see TObject.ClassType implementation
	OutputDebugString(PChar(FNAME + ': AllowThemes: ' + formType.ClassName));
	TIDEThemeHelper.AllowThemes(formType);
	{$ELSE}
	TDarkModeHelper.AllowThemes();
	{$ENDIF}
	HandleThemes(FThemeName);
end;

procedure TThemeHandler.HandleThemes(const _theme : string);
const
	FNAME = 'TThemeHandler.HandleThemes';
begin
	OutputDebugString(PChar(FNAME + ': Theme: ' + _theme));
	var
	theme := _theme;
	if _theme.IsEmpty then begin
		theme := TDarkModeHelper.GetThemeNameByMode(tmLight);
	end;
	OutputDebugString(PChar(Format('%s: SetThemeByName: %s on %s', [FNAME, theme, FForm.Name])));
	TDarkModeHelper.SetThemeByName(theme, FForm);
	TDarkModeHelper.SetIconTheme(FForm);
end;

procedure TThemeHandler.Init(_themeName : string);
const
	FNAME = 'TThemeHandler.Init';
begin
	OutputDebugString(PChar(Format('%s: themeName: %s', [FNAME, _themeName])));
	FThemeName := _themeName;
end;

constructor TThemeChangeEventSubscriber.Create(AOwner : TComponent);
begin
	inherited Create(AOwner);
end;

procedure TThemeChangeEventSubscriber.HandleThemeChangedEvent(Sender : TObject);
begin
	FOnThemeChanged.Invoke(self);
end;

function TThemeChangeEventSubscriber.GetOnThemeChanged() : IInvokableEvent<TNotifyEvent>;
begin
	Result := FOnThemeChanged;
end;

{$IF IS_EXTENSION}
initialization

// Install before any frame constructs its trees: they cache whether a VCL style is active.
GPreviousVTStyleServices := VTStyleServicesFunc;
VTStyleServicesFunc := getIDEVirtualTreeStyleServices;
// The last registered hook is used; unregistering it restores the library's hook.
TCustomStyleEngine.RegisterStyleHook(TVirtualStringTree, TIDEVirtualTreeScrollBarsHook);

finalization

TCustomStyleEngine.UnRegisterStyleHook(TVirtualStringTree, TIDEVirtualTreeScrollBarsHook);
// Do not leave a callback into this DLL behind when the extension is unloaded.
if @VTStyleServicesFunc = @getIDEVirtualTreeStyleServices then
	VTStyleServicesFunc := GPreviousVTStyleServices;
{$ENDIF}

end.
