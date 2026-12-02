unit DRipExtension.Menu;

interface

uses
	Vcl.Menus,
	Vcl.Graphics,
	System.Classes,
	Vcl.ActnList,
	RipGrepper.Settings.ExtensionSettings,
	RipGrepper.Settings.RipGrepperSettings,
	ArrayEx,
	Vcl.Controls;

type
	TDripExtensionMenu = class(TObject)
		const
			DRIP_EXTENSIONS = 'DRipExtensions';
			MENUITEM_POSTFIX = '_MenuItem';
			DRIP_MENUITEM_NAME = DRIP_EXTENSIONS + MENUITEM_POSTFIX;
			DRIP_MENUITEM_DRIPGREPPER_NAME = DRIP_EXTENSIONS + '_DripGrepper' + MENUITEM_POSTFIX;
			DRIP_MENUITEM_OPENWITH_NAME = DRIP_EXTENSIONS + '_OpenWith' + MENUITEM_POSTFIX;
			DRIP_MENUITEM_SETTINGS_NAME = DRIP_EXTENSIONS + '_Settings' + MENUITEM_POSTFIX;

			ACTION_PREFIX = DRIP_EXTENSIONS + '_';
			IDE_TOOLSMENU = 'ToolsMenu';
			IDE_TOOLS_TOOLS_ITEM = 'ToolsToolsItem';
			IDE_TOOLS_DEBUGGER_OPTIONS_ITEM = 'ToolsDebuggerOptionsItem';

			ACTION_POSTFIX = '_Action';
			ICON_POSTFIX = '_Icon';

		strict private
			class var FSettings : TRipGrepperSettings;
			class var FActions : TArrayEx<TAction>;
			class var FDripExtensionsMenuItems : TArrayEx<TMenuItem>;
			class destructor Destroy;
			class procedure doDripGrepperMenuClick(Sender : TObject);
			class procedure doOpenWithMenuClick(Sender : TObject);
			class procedure doOpenWithActionUpdate(Sender : TObject);
			class procedure doSettingsMenuClick(Sender : TObject);
			class procedure dripMenuClick(Sender : TObject);
			class procedure showDripGrepperForm();
			class procedure showSettingsForm();
			class function createActions() : TArrayEx<TAction>;
			class procedure updateShortcuts(_extSettings : TRipGrepperExtensionSettings);
			class function createMenuFromActions(_actions : TArrayEx<TAction>) : TArrayEx<TMenuItem>;
			class procedure insertIntoToolsMenu(_submenu : TMenuItem);
			class function addToImageList(const _resourceName : string; const _iconColor : TColor) : Integer;
			class function getImageName(const _resourceName : string; const _iconColor : TColor) : string;
			class procedure themeBitmap(_bitmap : Vcl.Graphics.TBitmap; const _iconColor : TColor);
			class procedure enableMenuItem(const _sName : string; const _bEnabled : Boolean);
			class function getMenuItemIdxByName(const _sName : string) : integer;

		public
			class procedure CreateMenu(const _sMenuText : string; settings : TRipGrepperSettings);
			class procedure DestroyMenu();
			class procedure UpdateImages();
	end;

implementation

uses
	System.SysUtils,
	Vcl.Forms,
	RipGrepper.Common.IOTAUtils,
	RipGrepper.Tools.DebugUtils,
	RipGrepper.Common.Constants,
	RipGrepper.OpenWith.Params,
	RipGrepper.OpenWith,
	DripExtension.UI.DockableForm,
	RipGrepper.UI.Settings.ConfigForm,
	ToolsAPI,
	Winapi.Windows,
	RipGrepper.Helper.UI.DarkMode;

var
	G_DripMenu : TMenuItem;

class destructor TDripExtensionMenu.Destroy;
var
	dbgMsg : TDebugMsgBeginEnd;
begin
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.Destroy');
	DestroyMenu();
	inherited;
end;

class function TDripExtensionMenu.getImageName(const _resourceName : string; const _iconColor : TColor) : string;
begin
	// The IDE caches images by name. Keep a separate image for each theme color.
	Result := 'DRipExtension_' + _resourceName + '_' + IntToHex(ColorToRGB(_iconColor), 6);
end;

class procedure TDripExtensionMenu.themeBitmap(_bitmap : Vcl.Graphics.TBitmap; const _iconColor : TColor);
var
	pixel : PRGBQuad;
	iconRGB : COLORREF;
	alpha : Byte;
begin
	iconRGB := ColorToRGB(_iconColor);
	_bitmap.PixelFormat := pf32bit;
	// Resources are monochrome black-on-white bitmaps with no alpha channel.
	// Convert their gray edge pixels to coverage, avoiding white halos on dark toolbars.
	for var y := 0 to _bitmap.Height - 1 do begin
		pixel := _bitmap.ScanLine[y];
		for var x := 0 to _bitmap.Width - 1 do begin
			alpha := 255 - (Integer(pixel.rgbRed) * 299 + Integer(pixel.rgbGreen) * 587 + Integer(pixel.rgbBlue) * 114) div 1000;
			pixel.rgbRed := GetRValue(iconRGB);
			pixel.rgbGreen := GetGValue(iconRGB);
			pixel.rgbBlue := GetBValue(iconRGB);
			pixel.rgbReserved := alpha;
			Inc(pixel);
		end;
	end;
	// Changing from afIgnored also premultiplies the RGB channels for the IDE's WIC images.
	_bitmap.AlphaFormat := afPremultiplied;
end;

class function TDripExtensionMenu.addToImageList(const _resourceName : string; const _iconColor : TColor) : Integer;
var
	IconBmp : Vcl.Graphics.TBitmap;
	Services : INTAServices;
	UniqueIdent : string;
	dbgMsg : TDebugMsgBeginEnd;
begin
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.addToImageList');
	Result := -1;
	if not Supports(BorlandIDEServices, INTAServices, Services) then begin
		dbgMsg.ErrorMsg('Could not get INTAServices');
		Exit;
	end;

	UniqueIdent := getImageName(_resourceName, _iconColor);
	if Assigned(Services.ImageList) and Services.ImageList.IsImageNameAvailable then begin
		Result := Services.ImageList.GetIndexByName(UniqueIdent);
		if Result >= 0 then
			Exit;
	end;

	IconBmp := Vcl.Graphics.TBitmap.Create;
	try
		IconBmp.LoadFromResourceName(hInstance, _resourceName);
		themeBitmap(IconBmp, _iconColor);

		// AddMasked can return incorrect images in the toolbar customizer on modern IDEs.
		// AddImage registers the bitmap by name in the IDE's DPI-aware image collection.
		Result := Services.AddImage(UniqueIdent, TGraphicArray.Create(IconBmp));
		dbgMsg.MsgFmt('Added %s to IDE ImageList with identifier %s, got index %d', [_resourceName, UniqueIdent, Result]);
	finally
		IconBmp.Free;
	end;
end;

class procedure TDripExtensionMenu.CreateMenu(const _sMenuText : string; settings : TRipGrepperSettings);
var
	extSettings : TRipGrepperExtensionSettings;
	dbgMsg : TDebugMsgBeginEnd;
begin
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.CreateMenu');

	FSettings := settings;
	extSettings := settings.SearchFormSettings.ExtensionSettings;
	extSettings.ReadFile();
	extSettings.LoadFromDict();

	// Toolbar buttons retain action references. Keep these objects (and their names)
	// for the whole wizard lifetime, including when settings are applied.
	if FActions.Count = 0 then
		FActions := createActions();
	updateShortcuts(extSettings);

	if Assigned(G_DripMenu) then begin
		G_DripMenu.Caption := _sMenuText;
		UpdateImages();
		Exit;
	end;

	// Create new menu items from actions
	FDripExtensionsMenuItems := createMenuFromActions(FActions);

	dbgMsg.MsgFmt('Vcl.Menus.NewSubMenu %s', [_sMenuText]);
	G_DripMenu := Vcl.Menus.NewSubMenu(_sMenuText, 0, DRIP_MENUITEM_NAME, FDripExtensionsMenuItems.Items);
	G_DripMenu.OnClick := dripMenuClick;
	insertIntoToolsMenu(G_DripMenu);
	UpdateImages();
	dbgMsg.MsgFmt('G_DripMenu Name %s ImageIndex %d', [G_DripMenu.Name, G_DripMenu.ImageIndex]);
end;

class procedure TDripExtensionMenu.UpdateImages();
const
	ACTION_ICONS : array [0 .. 2] of string = ('openwith_icon', 'dripgrepper_icon', 'settings_icon');
var
	iconColor : TColor;
begin
	// Theme notifications can arrive before the wizard has created its actions.
	if FActions.Count = 0 then
		Exit;
	iconColor := TDarkModeHelper.GetIconColor();
	for var i := 0 to FActions.Count - 1 do begin
		FActions[i].ImageIndex := addToImageList(ACTION_ICONS[i], iconColor);
		FActions[i].ImageName := getImageName(ACTION_ICONS[i], iconColor);
	end;
	if Assigned(G_DripMenu) then begin
		G_DripMenu.ImageIndex := addToImageList('splash_icon', iconColor);
		G_DripMenu.ImageName := getImageName('splash_icon', iconColor);
	end;
end;

class procedure TDripExtensionMenu.doDripGrepperMenuClick(Sender : TObject);
begin
	showDripGrepperForm;
end;

class procedure TDripExtensionMenu.doOpenWithMenuClick(Sender : TObject);
var
	owp : TOpenWithParams;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.doOpenWithMenuClick');
	owp := TOpenWithParams.GetParamsOfActiveFileInDelphiIde();

	if owp.IsEmpty then begin
		Exit;
	end;

	dbgMsg.MsgFmt('TDripExtensionMenu.doOpenWithMenuClick %s', [owp.ToString]);

	TOpenWith.Execute(owp);

end;

class procedure TDripExtensionMenu.doSettingsMenuClick(Sender : TObject);
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.doSettingsMenuClick');
	showSettingsForm;
end;

class procedure TDripExtensionMenu.doOpenWithActionUpdate(Sender : TObject);
var
	editBuffer : IOTAEditBuffer;
begin
	// A project module can remain current after its last editor tab is closed.
	// Require an open editor view, rather than a filename from the current module.
	editBuffer := IOTAUtils.GxOtaGetTopMostEditBuffer;
	TAction(Sender).Enabled := Assigned(editBuffer) and (editBuffer.EditViewCount > 0) and (editBuffer.FileName <> '');
end;

class procedure TDripExtensionMenu.dripMenuClick(Sender : TObject);
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.dripMenuClick');

	enableMenuItem(DRIP_MENUITEM_DRIPGREPPER_NAME, Assigned(IOTAUtils.GxOtaGetCurrentProject()));

	// Update the shared action so the menu and toolbar always use the same state.
	FActions[0].Update();

	// Settings menu item is always enabled
	enableMenuItem(DRIP_MENUITEM_SETTINGS_NAME, True);
end;

class procedure TDripExtensionMenu.DestroyMenu();
var
	action : TAction;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.DestroyMenu');

	// The submenu owns its child menu items and removes itself from its parent.
	FreeAndNil(G_DripMenu);
	FDripExtensionsMenuItems.Clear;

	// Detach toolbar clients before the DLL and its event handlers are unloaded.
	for action in FActions do begin
		if Assigned(action) then begin
			dbgMsg.MsgFmt('Removing action %s', [action.Name]);
			action.Free;
		end;
	end;
	FActions.Clear;
	FSettings := nil;
end;

class procedure TDripExtensionMenu.showDripGrepperForm();
begin
	TDebugUtils.DebugMessage('TDripExtensionMenu.showDripGrepperForm');
	TRipGrepperDockableForm.ShowDockableFormAndSearch();
end;

class procedure TDripExtensionMenu.showSettingsForm();
begin
	TDebugUtils.DebugMessage('TDripExtensionMenu.showSettingsForm');
	var
	settingsForm := TConfigForm.Create(FSettings);
	try
		settingsForm.ShowModal;
	finally
		settingsForm.Free;
	end;
end;

class function TDripExtensionMenu.createActions() : TArrayEx<TAction>;
var
	action : TAction;
	services : INTAServices;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.createActions');
	services := BorlandIDEServices as INTAServices;

	// Create Open With action
	action := TAction.Create(Application.MainForm);
	action.Name := ACTION_PREFIX + 'OpenWith' + ACTION_POSTFIX;
	action.ActionList := services.ActionList;
	action.Caption := 'Open With';
	action.Hint := 'Open With';
	action.Category := 'DRipExtensions';
	action.OnExecute := doOpenWithMenuClick;
	action.OnUpdate := doOpenWithActionUpdate;
	doOpenWithActionUpdate(action);
	Result.Add(action);
	dbgMsg.Msg('Created Open With action');

	// Create DripGrepper Search action
	action := TAction.Create(Application.MainForm);
	action.Name := ACTION_PREFIX + 'DRipGrepper' + ACTION_POSTFIX;
	action.ActionList := services.ActionList;
	action.Caption := 'Search with DRipGrepper';
	action.Hint := 'Search with DRipGrepper';
	action.Category := 'DRipExtensions';
	action.OnExecute := doDripGrepperMenuClick;
	Result.Add(action);
	dbgMsg.Msg('Created Search action');

	// Create Settings action
	action := TAction.Create(Application.MainForm);
	action.Name := ACTION_PREFIX + 'Settings' + ACTION_POSTFIX;
	action.ActionList := services.ActionList;
	action.Caption := 'Settings';
	action.Hint := 'DRipExtensions Settings...';
	action.Category := 'DRipExtensions';
	action.OnExecute := doSettingsMenuClick;
	Result.Add(action);
	dbgMsg.Msg('Created Settings action');
end;

class procedure TDripExtensionMenu.updateShortcuts(_extSettings : TRipGrepperExtensionSettings);
begin
	FActions[0].ShortCut := TextToShortcut(_extSettings.OpenWithShortcut);
	FActions[1].ShortCut := TextToShortcut(_extSettings.SearchSelectedShortcut);
	FActions[2].ShortCut := TextToShortcut(_extSettings.SettingsShortcut);
end;

class function TDripExtensionMenu.createMenuFromActions(_actions : TArrayEx<TAction>) : TArrayEx<TMenuItem>;
var
	action : TAction;
	menuItem : TMenuItem;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.createMenuFromActions');

	for var i := 0 to _actions.Count - 1 do begin
		action := _actions[i];

		// Create menu item from action
		menuItem := TMenuItem.Create(Application.MainForm);
		menuItem.Name := string(action.Name).Replace(ACTION_POSTFIX, MENUITEM_POSTFIX);
		// The IDE toolbar customizer needs the menu's action, not a copied OnClick.
		menuItem.Action := action;

		Result.Add(menuItem);
		dbgMsg.MsgFmt('Created menu item %s with ImageIndex %d', [menuItem.Caption, menuItem.ImageIndex]);

		// Add separator before last settings menu
		if i = _actions.Count - 2 then begin
			Result.Add(Vcl.Menus.NewLine);
			dbgMsg.Msg('Added separator after Open With');
		end;
	end;
end;

class procedure TDripExtensionMenu.enableMenuItem(const _sName : string; const _bEnabled : Boolean);
var
	idx : integer;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.enableMenuItem');

	idx := getMenuItemIdxByName(_sName);
	if (idx >= 0) and (idx < FDripExtensionsMenuItems.Count) then begin
		FDripExtensionsMenuItems[idx].Enabled := _bEnabled;
		dbgMsg.MsgFmt('%s idx=%d img=%d enabled=%s',
			{ } [FDripExtensionsMenuItems[idx].Caption, idx, FDripExtensionsMenuItems[idx].ImageIndex, BoolToStr(_bEnabled, True)]);
	end else begin
		dbgMsg.MsgFmt('%s not found idx=%d ', [_sName, idx]);
	end;
end;

class function TDripExtensionMenu.getMenuItemIdxByName(const _sName : string) : integer;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.getMenuItemIdxByName');
	Result := -1;

	for var i : Integer := 0 to FDripExtensionsMenuItems.Count - 1 do begin
			dbgMsg.MsgFmt('Check %s at index %d', [FDripExtensionsMenuItems[i].Name, i]);
		if SameText(FDripExtensionsMenuItems[i].Name, _sName) then begin
			Result := i;
			dbgMsg.MsgFmt('Found %s at index %d', [_sName, Result]);
			break;
		end;
	end;
	dbgMsg.MsgFmtIf(Result = -1, 'Item %s not found, Result := %d', [_sName, Result]);
end;

class procedure TDripExtensionMenu.insertIntoToolsMenu(_submenu : TMenuItem);
var
	menuItem : TMenuItem;
	iPos : integer;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TDripExtensionMenu.insertIntoToolsMenu');

	menuItem := IOTAUtils.FindMenuItem(IDE_TOOLSMENU);
	if menuItem <> nil then begin
		iPos := menuItem.IndexOf(IOTAUtils.FindMenuItem(IDE_TOOLS_DEBUGGER_OPTIONS_ITEM));
		dbgMsg.Msg('iPos ' + iPos.ToString);
		if iPos = -1 then
			iPos := menuItem.IndexOf(IOTAUtils.FindMenuItem(IDE_TOOLS_TOOLS_ITEM)) - 1;
		if iPos >= 0 then begin
			dbgMsg.Msg(IDE_TOOLS_TOOLS_ITEM + ' iPos ' + iPos.ToString);
			menuItem.Insert(iPos + 1, G_DripMenu);
		end else begin
			dbgMsg.Msg(IDE_TOOLS_TOOLS_ITEM + ' not found');
			menuItem.Insert(1, G_DripMenu);
		end;
	end;
end;

end.
