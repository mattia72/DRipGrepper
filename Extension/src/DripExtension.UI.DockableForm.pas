unit DripExtension.UI.DockableForm;

interface

uses
	System.Types,
	Vcl.Controls,
	Vcl.Forms,
	Vcl.ActnList,
	Vcl.ImgList,
	Vcl.Menus,
	Vcl.ComCtrls,
	System.IniFiles,
	DesignIntf,
	System.Classes,
	ToolsAPI,
	RipGrepper.UI.MainForm;

type
	/// <summary>
	/// Remembers a dock site and forgets it if the site is destroyed.
	/// </summary>
	TDockSiteWatcher = class(TComponent)
		private
			FSite : TWinControl;

		protected
			procedure Notification(AComponent : TComponent; Operation : TOperation); override;

		public
			procedure Watch(_site : TWinControl);
			property Site : TWinControl read FSite;
	end;

	TRipGrepperDockableForm = class(TInterfacedPersistent, INTACustomDockableForm, INTAIDEThemingServicesNotifier)
		private
			FCaption : string;
			FIdentifier : string;
			FDockSiteWatcher : TDockSiteWatcher;
			FFloatBounds : TRect;
			FIsRecreating : Boolean;
			FInitialThemePrepared : Boolean;
			FShowSearchAfterRecreate : Boolean;
			FWasDocked : Boolean;

			class var FInstance : TRipGrepperDockableForm;
			class function GetInstance : TRipGrepperDockableForm; static;
			procedure captureDockState(_form : TCustomForm);
			procedure createWindowWhenOldIsGone(_iAttempt : Integer);
			procedure restoreDockState(_form : TCustomForm);
			procedure recreateWindow();
			procedure refreshInPlace(_hostForm : TCustomForm = nil);

		public
			destructor Destroy; override;
			// Returns nil while recreation is queued; the search dialog opens when it finishes.
			class function ShowDockableFormAndSearch : TCustomForm;
			/// <summary>
			/// Creates an OleDockForm container for our Frame
			/// </summary>
			class procedure CreateInstance;
			/// <summary>
			/// Returns the Caption for the Dockable Form
			/// </summary>
			function GetCaption : string;
			/// <summary>
			/// Returns a unique identifier for this form.  This should not be translated.
			/// This identifier is used as the section name when saving information for
			/// this form in the desktop state file
			/// </summary>
			function GetIdentifier : string;
			/// <summary>
			/// Returns the class of the frame that you want embedded in the dockable form
			/// </summary>
			function GetFrameClass : TCustomFrameClass;
			/// <summary>
			/// Called when an instance of the specified frame class is created
			/// </summary>
			procedure FrameCreated(AFrame : TCustomFrame);
			/// <summary>
			/// Returns an action list that is used to populate the form's context menu.
			/// By default the context menu will have 2 items that are common to all
			/// dockable forms in the IDE: &quot;Stay on top&quot; and &quot;Dockable&quot;.  If the form
			/// has a toolbar, there will also be a &quot;Toolbar&quot; menu item.  If this
			/// function returns a non-nil action list, the items in the action list will
			/// be added to the menu (above the default items).  To specify sub-menus, use
			/// categories for the actions contained in the Action List.  Any action that
			/// has a Category set, will appear on a sub-menu in the context menu.  The
			/// Caption of the Parent menu will be the Category name.
			/// </summary>
			function GetMenuActionList : TCustomActionList;
			/// <summary>
			/// Returns an image list that contains the images associated with the action
			/// list returned by GetMenuActionList
			/// </summary>
			function GetMenuImageList : TCustomImageList;
			/// <summary>
			/// Called when the popup menu is about to be shown.  This allows further
			/// customization beyond just adding items from an Action List
			/// </summary>
			procedure CustomizePopupMenu(PopupMenu : TPopupMenu);
			/// <summary>
			/// Returns an action list that is used to populate a toolbar on the form.  If
			/// nil is returned, then the dockable form will not have a toolbar.  Items in
			/// the Action List that have '-' as the caption will be added to the toolbar
			/// as a separator
			/// </summary>
			function GetToolBarActionList : TCustomActionList;
			/// <summary>
			/// Returns an image list that contains the images associated with the action
			/// list returned by GetToolbarActionList
			/// </summary>
			function GetToolBarImageList : TCustomImageList;
			/// <summary>
			/// Called after the toolbar has been populated with the Action List returned
			/// from GetToolbarActionList.  This allows further customization beyond just
			/// adding items from an Action List
			/// </summary>
			procedure CustomizeToolBar(ToolBar : TToolBar);
			class procedure DestroyInstance;
			/// <summary>
			/// Called when state for this form is saved to a desktop file.  The Section
			/// paramter is passed in for convenience, but it should match the string
			/// returned by GetIdentifier.  This is only called for INTACustomDockableForm
			/// instances that have been registered using INTAServices.RegisterDockableForm.
			/// IsProject indicates whether the desktop being saved is a project desktop
			/// (as opposed to a dekstop state)
			/// </summary>
			procedure SaveWindowState(Desktop : TCustomIniFile; const Section : string; IsProject : Boolean);
			/// <summary>
			/// Called when state for this form is loaded from a desktop file.  The
			/// Section paramter is passed in for convenience, but it should match the
			/// string returned by GetIdentifier.  This is only called for
			/// INTACustomDockableForm instances that have been registered using
			/// INTAServices.RegisterDockableForm
			/// </summary>
			procedure LoadWindowState(Desktop : TCustomIniFile; const Section : string);
			/// <summary>
			/// Allows the form to control the enabled state of the clipboard commands on
			/// the IDE's &quot;Edit&quot; menu when this view is active
			/// </summary>
			function GetEditState : TEditState;
			/// <summary>
			/// Called when the user uses one of the clipboard commands on the IDE's &quot;Edit&quot;
			/// menu
			/// </summary>
			///
			{ IOTANotifier }
			/// <summary>
			/// This procedure is called immediately after the item is successfully saved.
			/// This is not called for IOTAWizards
			/// </summary>
			procedure AfterSave;
			/// <summary>
			/// This function is called immediately before the item is saved. This is not
			/// called for IOTAWizard
			/// </summary>
			procedure BeforeSave;
			/// <summary>
			/// The associated item is being destroyed so all references should be dropped.
			/// Exceptions are ignored.
			/// </summary>
			procedure Destroyed;
			/// <summary>
			/// This associated item was modified in some way. This is not called for
			/// IOTAWizards
			/// </summary>
			procedure Modified;
			{ INTAIDEThemingServicesNotifier }
			/// <summary>
			/// This notifier will be called immediately before the active IDE Theme changes.
			/// </summary>
			procedure ChangingTheme;
			/// <summary>
			/// This notifier will be called immediately after the active IDE Theme changes.
			/// </summary>
			procedure ChangedTheme;

			function EditAction(Action : TEditAction) : Boolean;
			property Caption : string read GetCaption write FCaption;
			property Identifier : string read GetIdentifier;
			property FrameClass : TCustomFrameClass read GetFrameClass;
			class property Instance : TRipGrepperDockableForm read GetInstance;
			property MenuActionList : TCustomActionList read GetMenuActionList;
			property MenuImageList : TCustomImageList read GetMenuImageList;
			property ToolbarActionList : TCustomActionList read GetToolbarActionList;
			property ToolbarImageList : TCustomImageList read GetToolbarImageList;

	end;

implementation

uses
	RipGrepper.Common.Constants,
	RipGrepper.Tools.DebugUtils,
	RipGrepper.UI.ParentFrame,
	System.StrUtils,
	System.SysUtils,
	Winapi.Windows,
	System.TypInfo,
	RipGrepper.Common.IOTAUtils,
	RipGrepper.Settings.AppSettings,
	RipGrepper.Settings.RipGrepperSettings,
	RipGrepper.Helper.UI.DarkMode,
	DRipExtension.Menu;

const
	RECREATE_DELAY_MS = 100;
	RECREATE_MAX_ATTEMPTS = 50;

procedure TDockSiteWatcher.Notification(AComponent : TComponent; Operation : TOperation);
begin
	inherited;
	if (Operation = opRemove) and (AComponent = FSite) then begin
		FSite := nil;
	end;
end;

procedure TDockSiteWatcher.Watch(_site : TWinControl);
begin
	if Assigned(FSite) then begin
		FSite.RemoveFreeNotification(Self);
	end;
	FSite := _site;
	if Assigned(FSite) then begin
		FSite.FreeNotification(Self);
	end;
end;

destructor TRipGrepperDockableForm.Destroy;
begin
	FDockSiteWatcher.Free;
	inherited;
end;

procedure TRipGrepperDockableForm.AfterSave;
begin

end;

procedure TRipGrepperDockableForm.BeforeSave;
begin

end;

procedure TRipGrepperDockableForm.ChangedTheme;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.ChangedTheme');
	TDripExtensionMenu.UpdateImages();
	// The notifier is registered at IDE start, but the frame is created only when the dockable form is first shown.
	if not Assigned(ParentFrame) then begin
		dbgMsg.Msg('ParentFrame not created yet, nothing to update');
		Exit;
	end;

	if FIsRecreating then begin
		dbgMsg.Msg('Window is being recreated already');
		Exit;
	end;

	// A running search would be lost with the window, the theme is refreshed in place then.
	if ParentFrame.MainFrame.IsSearchRunning() then begin
		dbgMsg.Msg('Search is running, refresh in place');
		refreshInPlace();
	end else begin
		recreateWindow();
	end;
end;

procedure TRipGrepperDockableForm.refreshInPlace(_hostForm : TCustomForm);
begin
	if not Assigned(ParentFrame) then
		Exit;
	if not Assigned(_hostForm) then
		_hostForm := GetParentForm(ParentFrame, False);

	// The IDE creates the dockable host, so it has no TThemeHandler of its own.
	// Register and theme it explicitly, including first use without a project desktop.
	if Assigned(_hostForm) and (_hostForm <> Application.MainForm) then
		TIDEThemeHelper.AllowThemes(TCustomFormClass(_hostForm.ClassType));
	if Assigned(_hostForm) and (_hostForm <> Application.MainForm) then
		TIDEThemeHelper.ApplyTheme(_hostForm);
	TIDEThemeHelper.ApplyTheme(ParentFrame);
	// Refresh explicit control colors after ApplyTheme has reset standard properties.
	ParentFrame.UpdateUIStyle();
	// ApplyTheme can reset panel backgrounds; apply the IDE palette after it.
	TIDEThemeHelper.ApplyPanelColors(ParentFrame);
	TIDEThemeHelper.ApplyTreeBorders(ParentFrame);
end;

procedure TRipGrepperDockableForm.recreateWindow();
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.recreateWindow');

	// The controls of a window created under the old theme can't be restyled reliably in place.
	// A window created under the new theme is styled by the IDE, as at the IDE start.
	// TopForm = False: the nearest form is the dockable form. The topmost one is the IDE main window if docked.
	var
	hostForm := GetParentForm(ParentFrame, False);
	if (not Assigned(hostForm)) or (hostForm = Application.MainForm) then begin
		dbgMsg.Msg('No host form, refresh in place');
		refreshInPlace();
		Exit;
	end;

	captureDockState(hostForm);
	FIsRecreating := True;
	try
		// The IDE only hides the closed dockable form, so it is released explicitly (asynchronously).
		// The frame stores its history in BeforeDestruction and ParentFrame is reset in its destructor.
		hostForm.Close();
		hostForm.Release();
	except
		on e : Exception do begin
			FIsRecreating := False;
			dbgMsg.ErrorMsg(e.Message);
			Exit;
		end;
	end;

	createWindowWhenOldIsGone(0);
end;

procedure TRipGrepperDockableForm.captureDockState(_form : TCustomForm);
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.captureDockState');

	if not Assigned(FDockSiteWatcher) then begin
		FDockSiteWatcher := TDockSiteWatcher.Create(nil);
	end;
	FDockSiteWatcher.Watch(_form.HostDockSite);
	FFloatBounds := _form.BoundsRect;
	FWasDocked := Assigned(_form.HostDockSite);

	if Assigned(_form.HostDockSite) then begin
		dbgMsg.MsgFmt('Docked in %s "%s", clients: %d, align: %d',
			{ } [_form.HostDockSite.ClassName, _form.HostDockSite.Name, _form.HostDockSite.DockClientCount,
			{ } Integer(_form.Align)]);
	end else begin
		dbgMsg.MsgFmt('Floating at (%d, %d, %d, %d)', [FFloatBounds.Left, FFloatBounds.Top, FFloatBounds.Right,
			{ } FFloatBounds.Bottom]);
	end;
end;

procedure TRipGrepperDockableForm.restoreDockState(_form : TCustomForm);
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.restoreDockState');

	if (not Assigned(_form)) or (not Assigned(FDockSiteWatcher)) then begin
		Exit;
	end;

	var
	site := FDockSiteWatcher.Site;
	if Assigned(site) then begin
		if _form.HostDockSite = site then begin
			dbgMsg.Msg('Already docked in the old site');
			Exit;
		end;
		// dock as a tab of an other client of the site, if there is one
		var
		neighbor : TControl := nil;
		for var i : Integer := 0 to site.DockClientCount - 1 do begin
			if site.DockClients[i] <> _form then begin
				neighbor := site.DockClients[i];
				break;
			end;
		end;
		dbgMsg.MsgFmt('Dock into %s "%s", neighbor: %s', [site.ClassName, site.Name, IfThen(Assigned(neighbor),
			{ } neighbor.ClassName, 'none')]);
		try
			_form.ManualDock(site, neighbor, alClient);
		except
			on e : Exception do begin
				dbgMsg.ErrorMsg(e.Message);
			end;
		end;
	end else if FWasDocked then begin
		dbgMsg.Msg('Old dock site is gone');
	end else begin
		dbgMsg.Msg('Floating, old bounds restored');
		_form.BoundsRect := FFloatBounds;
	end;
end;

procedure TRipGrepperDockableForm.createWindowWhenOldIsGone(_iAttempt : Integer);
begin
	// Not inside of the IDE notifier: the IDE still works with the old window there.
	// The destructor of the old frame pumps messages, so this can run before it is finished.
	// A new frame would share the singleton settings with the old one, which frees them.
	TThread.ForceQueue(nil,
		procedure
		begin
			var
			queuedMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.createWindowWhenOldIsGone');
			// The IDE can be shutting down meanwhile and the instance is already freed
			if FInstance <> Self then begin
				queuedMsg.Msg('Instance destroyed meanwhile');
				Exit;
			end;
			try
				if TParentFrame.HasLiveInstance() then begin
					if _iAttempt < RECREATE_MAX_ATTEMPTS then begin
						queuedMsg.MsgFmt('Old frame is not destroyed yet, attempt %d', [_iAttempt]);
						createWindowWhenOldIsGone(_iAttempt + 1);
						Exit;
					end;
					if Assigned(ParentFrame) then begin
						// The IDE only hid the form, the old frame is still alive
						queuedMsg.Msg('Frame survived the close, refresh in place');
						refreshInPlace();
					end else begin
						queuedMsg.ErrorMsg('Old frame is not destroyed, window is not recreated');
					end;
				end else begin
					var newForm := (BorlandIDEServices as INTAServices).CreateDockableForm(Self);
					refreshInPlace(newForm);
					restoreDockState(newForm);
					FInitialThemePrepared := True;
				end;
			except
				on e : Exception do begin
					queuedMsg.ErrorMsg(e.Message);
				end;
			end;
			FIsRecreating := False;
			if FShowSearchAfterRecreate then begin
				FShowSearchAfterRecreate := False;
				if Assigned(ParentFrame) and ParentFrame.IsInitialized then
					ShowDockableFormAndSearch();
			end;
		end, RECREATE_DELAY_MS);
end;

procedure TRipGrepperDockableForm.ChangingTheme;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.ChangingTheme');
end;

{ TRipGrepperDockableForm }

procedure TRipGrepperDockableForm.CustomizePopupMenu(PopupMenu : TPopupMenu);
begin
	PopupMenu := ParentFrame.MainFrame.PopupMenuResult;
	Assert(Assigned(PopupMenu));
end;

procedure TRipGrepperDockableForm.CustomizeToolBar(ToolBar : TToolBar);
begin

end;

function TRipGrepperDockableForm.EditAction(Action : TEditAction) : Boolean;
begin
	Result := False;
end;

procedure TRipGrepperDockableForm.FrameCreated(AFrame : TCustomFrame);
begin
	TDebugUtils.DebugMessage('TRipGrepperDockableForm.FrameCreated');
	ParentFrame.Initialize();
	if (ParentFrame.Settings.RipGrepParameters.SearchPath.IsEmpty) then begin
		var
			projPathGetter : IDelphiIDEContext := TDelphiIDEContextProvider.Create();
		ParentFrame.Settings.RipGrepParameters.SearchPath := projPathGetter.GetActiveProjectDirectory;
		TDebugUtils.DebugMessage('TRipGrepperDockableForm.FrameCreated SearchPath:' +
			{ } ParentFrame.Settings.RipGrepParameters.SearchPath);
	end;
	// Also covers frames restored by the IDE while loading a saved desktop.
	refreshInPlace();
end;

function TRipGrepperDockableForm.GetCaption : string;
begin
	Result := DRIPGREPPER_APPNAME;
end;

function TRipGrepperDockableForm.GetEditState : TEditState;
begin
	Result := [];
end;

function TRipGrepperDockableForm.GetIdentifier : string;
begin
	if FIdentifier.IsEmpty then
		FIdentifier := DRIPGREPPER_APPNAME; // + '.' + GetGuid;
	Result := FIdentifier;
end;

function TRipGrepperDockableForm.GetMenuActionList : TCustomActionList;
begin
	Result := nil;
end;

function TRipGrepperDockableForm.GetMenuImageList : TCustomImageList;
begin
	Result := ParentFrame.MainFrame.SVGIconImageList1;
end;

function TRipGrepperDockableForm.GetToolBarActionList : TCustomActionList;
begin
	Result := nil; // ParentFrame.TopFrame.ActionList;  //so we will have an other toolbar, over
end;

function TRipGrepperDockableForm.GetToolBarImageList : TCustomImageList;
begin
	Result := nil; // ParentFrame.TopFrame.ImageListButtons; //so we will have an other toolbar
end;

procedure TRipGrepperDockableForm.LoadWindowState(Desktop : TCustomIniFile; const Section : string);
begin
	TDebugUtils.DebugMessage('TRipGrepperDockableForm.LoadWindowState: ' + Desktop.FileName + '[' + Section + ']');
end;

procedure TRipGrepperDockableForm.SaveWindowState(Desktop : TCustomIniFile; const Section : string; IsProject : Boolean);
begin
	TDebugUtils.DebugMessage(Format('TRipGrepperDockableForm.SaveWindowState: %s [%s] IsProject:%s',
		[Desktop.FileName, Section, BoolToStr(IsProject, True)]));
end;

class procedure TRipGrepperDockableForm.CreateInstance;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.CreateInstance');

	FInstance := TRipGrepperDockableForm.Create();
	var
	services := (BorlandIDEServices as INTAServices);
	try
		services.RegisterDockableForm(FInstance);
		TIDEThemeHelper.RegisterNotifier(FInstance);
	except
		on e : Exception do
			dbgMsg.Msg(e.Message);
	end;
end;

procedure TRipGrepperDockableForm.Destroyed;
begin

end;

class procedure TRipGrepperDockableForm.DestroyInstance;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.DestroyInstance');

	try
		(BorlandIDEServices as INTAServices).UnregisterDockableForm(FInstance);
		FreeAndNil(FInstance);
	except
		on e : Exception do begin
			dbgMsg.ErrorMsg(e.Message);
		end;
	end
end;

class function TRipGrepperDockableForm.ShowDockableFormAndSearch : TCustomForm;
var
	themingServices : IOTAIDEThemingServices;
begin
	Result := nil;
	if FInstance.FIsRecreating then begin
		// Repeated toolbar clicks share the pending search request.
		FInstance.FShowSearchAfterRecreate := True;
		Exit;
	end;

	Result := (BorlandIDEServices as INTAServices).CreateDockableForm(FInstance);
	TDebugUtils.DebugMessage('TRipGrepperDockableForm.ShowDockableFormAndSearch Result.Visible=' + BoolToStr(Result.Visible, True));
	// Apply the IDE theme before the modal search dialog starts pumping messages.
	FInstance.refreshInPlace(Result);
	if not FInstance.FInitialThemePrepared then begin
		// RegisterFormClass above ran after the first host's controls were constructed.
		// Reuse the theme-change recreation so the next host is themed from construction.
		// Consume this once, even if closing the old window fails, to avoid a recreate loop.
		FInstance.FInitialThemePrepared := True;
		if Supports(BorlandIDEServices, IOTAIDEThemingServices, themingServices) and themingServices.IDEThemingEnabled and
			(not ParentFrame.MainFrame.IsSearchRunning()) then begin
			FInstance.FShowSearchAfterRecreate := True;
			FInstance.recreateWindow();
			if FInstance.FIsRecreating then begin
				// Do not open a modal dialog on a host which is about to be destroyed.
				Result := nil;
				Exit;
			end;
			FInstance.FShowSearchAfterRecreate := False;
		end;
	end;

	// Do search...
	ParentFrame.TopFrame.ActionShowSearchForm.Execute;
	if not Assigned(Result.HostDockSite) then begin
		var
		parent := IOTAUTils.GxOtaGetCurrentIDEEditControl();
		if Assigned(parent) then begin
			if not(PtInRect(parent.BoundsRect, Result.BoundsRect.TopLeft)
				{ } or PtInRect(parent.BoundsRect, Result.BoundsRect.BottomRight)) then begin
				TDebugUtils.DebugMessage('TRipGrepperDockableForm.ShowDockableFormAndSearch MakeFullyVisible');
				Result.MakeFullyVisible();
			end;
		end else begin
			Result.MakeFullyVisible();
		end;
	end;
end;

function TRipGrepperDockableForm.GetFrameClass : TCustomFrameClass;
begin
	Result := TParentFrame;
end;

class function TRipGrepperDockableForm.GetInstance : TRipGrepperDockableForm;
begin
	var
	dbgMsg := TDebugMsgBeginEnd.New('TRipGrepperDockableForm.GetInstance');
	if not Assigned(FInstance) then begin
		CreateInstance()
	end;
	Result := FInstance;
end;

procedure TRipGrepperDockableForm.Modified;
begin
end;

end.
