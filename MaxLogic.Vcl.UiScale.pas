unit MaxLogic.Vcl.UiScale;

{ Application-wide UI zoom for VCL applications that run PerMonitorV2.

  The zoom (user zoom x, optionally, the Windows text size from
  Settings > Accessibility > Text size) is applied as a virtual DPI: every
  top-level form is scaled with ScaleForPPI to MonitorPPI x Zoom. To the VCL,
  to third-party controls and to code that uses PixelsPerInch, ScaleValue or
  ScaleFactor, a zoomed window looks exactly like a window on a higher-DPI
  monitor, a state a PerMonitorV2 application already has to support.

  How it works
  - A thread CBT hook sees every VCL top-level form when its window is created
    and subclasses it once (WindowProc). Forms that exist when Enable is called
    are subclassed by Enable.
  - CM_SHOWINGCHANGED: a form that becomes visible is brought to the target PPI
    before OnShow, its positioning and ShowWindow run. Restored placements
    (for example JvFormStorage in OnShow) and centering therefore already use
    the zoomed size, and a stored zoomed size is not zoomed a second time.
  - CM_CONTROLLISTCHANGING: a TCustomForm that is embedded at runtime
    (Parent := ...) is scaled to the PPI of its host first. Plain controls and
    frames are already scaled by TControl.SetParent.
  - WM_DPICHANGED: the physical DPI reported by Windows is multiplied by the
    zoom, so moving a window to another monitor keeps the zoom.
  - Explicit fonts keep a 96-DPI baseline, so repeated zoom changes do not
    accumulate rounding errors.
  - Scaling a top-level form fires its OnBeforeMonitorDpiChanged/
    OnAfterMonitorDpiChanged (NotifyAsDpiChange), so existing handlers that
    reload DPI-dependent images also run for zoom changes. Like the VCL on a
    monitor change, embedded forms get no such event; they can subscribe to
    TChangeScaleMessage (sent with the form as Sender) instead.
  - OnFormShown fires after a hooked top-level or embedded form became visible,
    so per-form work also reaches embedded forms, which are never activated.
  - With UseWindowsTextScale, HKCU\Software\Microsoft\Accessibility\
    TextScaleFactor is read at Enable and watched for changes.

  Usage (main thread, once, e.g. in the main form's OnCreate):
    TUiScaleManager.Instance.UserZoom := lStoredZoomPercent;
    TUiScaleManager.Instance.Enable;

  The mechanism was validated with an automated spike (KFZMeister
  Tools\UiScaleSpike, MEC-354): virtual DPI kept the zoom for controls created
  at runtime and for code that assigns Font.Size, where a separate ScaleBy
  layer lost it. }

// window subclassing and hook callbacks need pointer casts by design
{$WARN UNSAFE_TYPE OFF}
{$WARN UNSAFE_CODE OFF}
{$WARN UNSAFE_CAST OFF}

interface

uses
  System.Classes, System.Generics.Collections, System.SysUtils,
  Winapi.Messages, Winapi.Windows,
  Vcl.Controls, Vcl.Forms, Vcl.Graphics;

const
  cUiZoomMin = 50;
  cUiZoomMax = 300;

type
  TUiScaleFormEvent = procedure(aForm: TCustomForm; aOldPpi, aNewPpi: Integer) of object;
  TUiScaleFormNotifyEvent = procedure(aForm: TCustomForm) of object;

  TUiScaleManager = class
  private
    class var fInstance: TUiScaleManager;
  private
    fEnabled: Boolean;
    fUserZoom: Integer;
    fTextScale: Integer;
    fUseWindowsTextScale: Boolean;
    fNotifyAsDpiChange: Boolean;
    fCbtHook: HHOOK;
    fHooks: TDictionary<TCustomForm, TObject>;
    fDeadHooks: TList<TObject>;
    fPurgeQueued: Boolean;
    fFormNotifier: TComponent;
    fFontBase: TDictionary<TFont, Integer>;
    fTextScaleWatcher: TThread;
    fOnScaleChanged: TNotifyEvent;
    fOnFormScaled: TUiScaleFormEvent;
    fOnFormShown: TUiScaleFormNotifyEvent;
    procedure SetUserZoom(aValue: Integer);
    procedure SetUseWindowsTextScale(aValue: Boolean);
    procedure StartTextScaleWatcher;
    procedure StopTextScaleWatcher;
    procedure TextScaleMayHaveChanged;
    procedure HookForm(aForm: TCustomForm);
    procedure FormGone(aForm: TCustomForm);
    // frees the hook from the message loop: it may still be on the call stack
    procedure QueueDeadHook(aHook: TObject);
    procedure PurgeDeadHooks;
    procedure WindowCreating(aCreate: PCBTCreateWnd);
    function IsRootForm(aForm: TCustomForm): Boolean;
    procedure RecordFontBase(aControl: TControl);
    procedure ApplyFontBase(aControl: TControl);
    procedure ScaleFormTo(aForm: TCustomForm; aNewPpi: Integer; aNotify: Boolean);
    procedure PrepareEmbedded(aChild: TControl; aHost: TCustomForm);
    procedure ReconcileEmbedded(aForm: TCustomForm);
    procedure HandleDpiChanged(aForm: TCustomForm; var aMessage: TMessage; const aOldProc: TWndMethod);
    procedure DoScaleChanged;
  public
    constructor Create;
    destructor Destroy; override;

    { The process-wide manager; created on first use, freed at unit finalization. }
    class function Instance: TUiScaleManager;
    { Reads the Windows text size (100..225 %); 100 when it is not set. }
    class function ReadWindowsTextScale: Integer;
    { The DPI of the monitor the form is on, without zoom. }
    class function PhysicalPpi(aForm: TCustomForm): Integer;

    { Installs the hooks and scales all visible top-level forms. Main thread only. }
    procedure Enable;
    { Removes the hooks. Forms keep their current scale. }
    procedure Disable;

    { User zoom x Windows text size, in permille (1000 = 100 %). }
    function ZoomPermille: Integer;
    { PhysicalPpi(aForm) x zoom. }
    function TargetPpi(aForm: TCustomForm): Integer;
    { Brings one top-level form to its target PPI. }
    procedure Reconcile(aForm: TCustomForm);
    { Brings all visible top-level forms to their target PPI. }
    procedure ReconcileAll;

    property Enabled: Boolean read fEnabled;
    { User zoom in percent, cUiZoomMin..cUiZoomMax. Default 100. }
    property UserZoom: Integer read fUserZoom write SetUserZoom;
    { Windows text size in percent that is currently applied; 100 when UseWindowsTextScale is False. }
    property TextScale: Integer read fTextScale;
    { Default True: multiply the zoom by the Windows text size and follow its changes. }
    property UseWindowsTextScale: Boolean read fUseWindowsTextScale write SetUseWindowsTextScale;
    { Default True: fire a top-level form's OnBefore/OnAfterMonitorDpiChanged when the manager scales it. }
    property NotifyAsDpiChange: Boolean read fNotifyAsDpiChange write fNotifyAsDpiChange;
    { Fired after UserZoom or the Windows text size changed and all forms were scaled. }
    property OnScaleChanged: TNotifyEvent read fOnScaleChanged write fOnScaleChanged;
    { Fired after a top-level or embedded form was scaled by the manager. }
    property OnFormScaled: TUiScaleFormEvent read fOnFormScaled write fOnFormScaled;
    { Fired each time a hooked top-level or embedded form became visible, after its OnShow and
      before it is painted. Embedded forms are never activated (Screen.OnActiveFormChange), so this
      is where per-form work such as converting legacy images can run for them. }
    property OnFormShown: TUiScaleFormNotifyEvent read fOnFormShown write fOnFormShown;
  end;

implementation

uses
  System.Win.Registry;

const
  cAccessibilityKey = 'Software\Microsoft\Accessibility';
  cTextScaleValue = 'TextScaleFactor';
  // fonts of destroyed controls stay in the baseline dictionary; losing all
  // baselines only costs a possible 1 px rounding step, so a simple cap is enough
  cMaxFontBaselines = 50000;

type
  TControlAccess = class(TControl);
  TWinControlAccess = class(TWinControl);
  TCustomFormAccess = class(TCustomForm);

  { Subclasses one form. A plain object owned by the manager, not by the form:
    whoever subclassed the form after us keeps a reference to HookedProc until
    the form is completely destroyed, so a hook is freed only later
    (PurgeDeadHooks), never during the form's destruction. }
  TUiScaleRootHook = class
  private
    fForm: TCustomForm;
    fOldProc: TWndMethod;
    fManager: TUiScaleManager;
    fFormGone: Boolean;
    procedure HookedProc(var aMessage: TMessage);
  public
    constructor CreateFor(aForm: TCustomForm; aManager: TUiScaleManager);
    { Restores the original WindowProc when it is still ours. }
    function TryUnhook: Boolean;
  end;

  { Receives the free notification of every hooked form. }
  TUiScaleFormNotifier = class(TComponent)
  private
    fManager: TUiScaleManager;
  protected
    procedure Notification(aComponent: TComponent; aOperation: TOperation); override;
  end;

  TTextScaleWatcher = class(TThread)
  private
    fStopEvent: THandle;
    fOnChange: TThreadMethod;
  protected
    procedure Execute; override;
  public
    constructor Create(aOnChange: TThreadMethod);
    destructor Destroy; override;
    procedure Stop;
  end;

var
  gCbtHook: HHOOK = 0;

// Frame and caption of a top-level window in its normal state (Windows draws
// them at the physical DPI, independent of the UI zoom).
function FrameSize(aForm: TCustomForm): TSize;
var
  lRect: TRect;
begin
  lRect := Rect(0, 0, 0, 0);
  if AdjustWindowRectExForDpi(lRect, DWORD(GetWindowLong(aForm.Handle, GWL_STYLE)),
    GetMenu(aForm.Handle) <> 0, DWORD(GetWindowLong(aForm.Handle, GWL_EXSTYLE)),
    GetDpiForWindow(aForm.Handle)) then
    Result := lRect.Size
  else
    Result := TSize.Create(0, 0); // falls back to scaling the outer rectangle
end;

function IsInsideWorkArea(aForm: TCustomForm): Boolean;
begin
  Result := Screen.MonitorFromRect(aForm.BoundsRect, mdNearest).WorkareaRect.Contains(aForm.BoundsRect);
end;

// A real DPI change comes with a rectangle suggested by Windows; a zoom does
// not. A normal top-level window that the zoom made larger than the work area
// of its monitor is reduced to it and moved inside. A window that was inside
// the work area before the zoom and now extends past its edge is moved back
// inside. A window that fits and was placed partly outside by the user stays.
procedure FitIntoWorkArea(aForm: TCustomForm; aWasInside: Boolean);
var
  lWorkArea, lRect: TRect;
begin
  if (aForm.Parent <> nil) or not aForm.HandleAllocated
    or IsZoomed(aForm.Handle) or IsIconic(aForm.Handle) then
    Exit;
  lWorkArea := Screen.MonitorFromRect(aForm.BoundsRect, mdNearest).WorkareaRect;
  lRect := aForm.BoundsRect;
  if lWorkArea.Contains(lRect) then
    Exit;
  if not aWasInside and (lRect.Width <= lWorkArea.Width) and (lRect.Height <= lWorkArea.Height) then
    Exit;
  if lRect.Width > lWorkArea.Width then
    lRect.Width := lWorkArea.Width;
  if lRect.Height > lWorkArea.Height then
    lRect.Height := lWorkArea.Height;
  if lRect.Right > lWorkArea.Right then
    lRect.Offset(lWorkArea.Right - lRect.Right, 0);
  if lRect.Bottom > lWorkArea.Bottom then
    lRect.Offset(0, lWorkArea.Bottom - lRect.Bottom);
  if lRect.Left < lWorkArea.Left then
    lRect.Offset(lWorkArea.Left - lRect.Left, 0);
  if lRect.Top < lWorkArea.Top then
    lRect.Offset(0, lWorkArea.Top - lRect.Top);
  aForm.BoundsRect := lRect;
end;

function CbtProc(aCode: Integer; aWParam: WPARAM; aLParam: LPARAM): LRESULT; stdcall;
begin
  if (aCode = HCBT_CREATEWND) and (TUiScaleManager.fInstance <> nil) then
  begin
    try
      TUiScaleManager.fInstance.WindowCreating(PCBTCreateWnd(aLParam));
    except
      on E: Exception do
        // an exception must not cross the OS hook boundary; the form then stays unzoomed
        OutputDebugString(PChar('MaxLogic.Vcl.UiScale: ' + E.ClassName + ': ' + E.Message));
    end;
  end;
  Result := CallNextHookEx(gCbtHook, aCode, aWParam, aLParam);
end;

{ TUiScaleRootHook }

constructor TUiScaleRootHook.CreateFor(aForm: TCustomForm; aManager: TUiScaleManager);
begin
  inherited Create;
  fForm := aForm;
  fManager := aManager;
  fOldProc := aForm.WindowProc;
  aForm.WindowProc := HookedProc;
end;

function TUiScaleRootHook.TryUnhook: Boolean;
begin
  Result := not fFormGone and (TMethod(fForm.WindowProc).Data = Self);
  if Result then
    fForm.WindowProc := fOldProc;
end;

procedure TUiScaleRootHook.HookedProc(var aMessage: TMessage);
var
  lShown: Boolean;
begin
  lShown := False;
  if (fManager <> nil) and not fFormGone then
    case aMessage.Msg of
      CM_SHOWINGCHANGED:
        // FShowing is already updated; OnShow, positioning and ShowWindow follow
        if fForm.Showing then
        begin
          lShown := True;
          if fForm.Parent = nil then
            fManager.Reconcile(fForm)
          else
            fManager.ReconcileEmbedded(fForm);
        end;
      CM_CONTROLLISTCHANGING:
        if LongBool(aMessage.LParam) then
          fManager.PrepareEmbedded(TControlListItem(Pointer(aMessage.WParam)^).Control, fForm);
      WM_DPICHANGED:
        begin
          fManager.HandleDpiChanged(fForm, aMessage, fOldProc);
          Exit;
        end;
    end;
  fOldProc(aMessage);
  // OnShow ran in fOldProc; it may have hidden or freed the form
  if lShown and (fManager <> nil) and not fFormGone and fForm.Showing
    and Assigned(fManager.fOnFormShown) then
    fManager.fOnFormShown(fForm);
end;

{ TUiScaleFormNotifier }

procedure TUiScaleFormNotifier.Notification(aComponent: TComponent; aOperation: TOperation);
begin
  inherited;
  if (aOperation = opRemove) and (fManager <> nil) and (aComponent is TCustomForm) then
    fManager.FormGone(TCustomForm(aComponent));
end;

{ TTextScaleWatcher }

constructor TTextScaleWatcher.Create(aOnChange: TThreadMethod);
begin
  fStopEvent := CreateEvent(nil, True, False, nil);
  fOnChange := aOnChange;
  inherited Create(False);
end;

destructor TTextScaleWatcher.Destroy;
begin
  Stop;
  inherited; // waits for Execute and removes our queued calls
  CloseHandle(fStopEvent);
end;

procedure TTextScaleWatcher.Stop;
begin
  Terminate;
  SetEvent(fStopEvent);
end;

procedure TTextScaleWatcher.Execute;
var
  lKey: HKEY;
  lRegEvent: THandle;
  lHandles: array[0..1] of THandle;
begin
  NameThreadForDebugging('UiScale.TextScaleWatcher');
  if RegOpenKeyEx(HKEY_CURRENT_USER, cAccessibilityKey, 0, KEY_NOTIFY, lKey) <> ERROR_SUCCESS then
    Exit; // no live updates; the value read at Enable stays in effect
  try
    lRegEvent := CreateEvent(nil, False, False, nil);
    try
      lHandles[0] := fStopEvent;
      lHandles[1] := lRegEvent;
      while not Terminated do
      begin
        if RegNotifyChangeKeyValue(lKey, False, REG_NOTIFY_CHANGE_LAST_SET, lRegEvent, True) <> ERROR_SUCCESS then
          Break;
        if WaitForMultipleObjects(2, @lHandles[0], False, INFINITE) <> WAIT_OBJECT_0 + 1 then
          Break;
        if not Terminated then
          Queue(fOnChange);
      end;
    finally
      CloseHandle(lRegEvent);
    end;
  finally
    RegCloseKey(lKey);
  end;
end;

{ TUiScaleManager }

constructor TUiScaleManager.Create;
begin
  inherited Create;
  fUserZoom := 100;
  fTextScale := 100;
  fUseWindowsTextScale := True;
  fNotifyAsDpiChange := True;
  fHooks := TDictionary<TCustomForm, TObject>.Create;
  fDeadHooks := TList<TObject>.Create;
  fFontBase := TDictionary<TFont, Integer>.Create;
  fFormNotifier := TUiScaleFormNotifier.Create(nil);
  TUiScaleFormNotifier(fFormNotifier).fManager := Self;
end;

destructor TUiScaleManager.Destroy;
begin
  Disable;
  TThread.RemoveQueuedEvents(PurgeDeadHooks);
  PurgeDeadHooks;
  // removes our free notification from every form that is still alive
  fFormNotifier.Free;
  fDeadHooks.Free;
  fFontBase.Free;
  fHooks.Free;
  if fInstance = Self then
    fInstance := nil;
  inherited;
end;

class function TUiScaleManager.Instance: TUiScaleManager;
begin
  if fInstance = nil then
    fInstance := TUiScaleManager.Create;
  Result := fInstance;
end;

class function TUiScaleManager.ReadWindowsTextScale: Integer;
var
  lReg: TRegistry;
begin
  Result := 100;
  lReg := TRegistry.Create(KEY_READ);
  try
    lReg.RootKey := HKEY_CURRENT_USER;
    if lReg.OpenKeyReadOnly(cAccessibilityKey) and lReg.ValueExists(cTextScaleValue)
      and (lReg.GetDataType(cTextScaleValue) = rdInteger) then
      Result := lReg.ReadInteger(cTextScaleValue);
  finally
    lReg.Free;
  end;
  // Windows offers 100..225 %
  if Result < 100 then
    Result := 100
  else if Result > 225 then
    Result := 225;
end;

class function TUiScaleManager.PhysicalPpi(aForm: TCustomForm): Integer;
begin
  Result := 0;
  if aForm.HandleAllocated then
    Result := Integer(GetDpiForWindow(aForm.Handle));
  if Result <= 0 then
    Result := Screen.MonitorFromRect(aForm.BoundsRect).PixelsPerInch;
  if Result <= 0 then
    Result := Screen.PixelsPerInch;
end;

function TUiScaleManager.ZoomPermille: Integer;
begin
  Result := MulDiv(fUserZoom * 10, fTextScale, 100);
end;

function TUiScaleManager.TargetPpi(aForm: TCustomForm): Integer;
begin
  Result := MulDiv(PhysicalPpi(aForm), ZoomPermille, 1000);
end;

procedure TUiScaleManager.SetUserZoom(aValue: Integer);
begin
  if aValue < cUiZoomMin then
    aValue := cUiZoomMin
  else if aValue > cUiZoomMax then
    aValue := cUiZoomMax;
  if aValue = fUserZoom then
    Exit;
  fUserZoom := aValue;
  if fEnabled then
  begin
    ReconcileAll;
    DoScaleChanged;
  end;
end;

procedure TUiScaleManager.SetUseWindowsTextScale(aValue: Boolean);
begin
  if aValue = fUseWindowsTextScale then
    Exit;
  fUseWindowsTextScale := aValue;
  if not fEnabled then
    Exit;
  if aValue then
    StartTextScaleWatcher
  else
    StopTextScaleWatcher;
  TextScaleMayHaveChanged;
end;

procedure TUiScaleManager.StartTextScaleWatcher;
begin
  if fTextScaleWatcher = nil then
    fTextScaleWatcher := TTextScaleWatcher.Create(TextScaleMayHaveChanged);
end;

procedure TUiScaleManager.StopTextScaleWatcher;
begin
  FreeAndNil(fTextScaleWatcher);
end;

procedure TUiScaleManager.TextScaleMayHaveChanged;
var
  lNew: Integer;
begin
  if fUseWindowsTextScale then
    lNew := ReadWindowsTextScale
  else
    lNew := 100;
  if lNew = fTextScale then
    Exit;
  fTextScale := lNew;
  if fEnabled then
  begin
    ReconcileAll;
    DoScaleChanged;
  end;
end;

procedure TUiScaleManager.DoScaleChanged;
begin
  if Assigned(fOnScaleChanged) then
    fOnScaleChanged(Self);
end;

procedure TUiScaleManager.Enable;
var
  i: Integer;
begin
  if fEnabled then
    Exit;
  if GetCurrentThreadId <> MainThreadID then
    raise EInvalidOperation.Create('TUiScaleManager.Enable must be called from the main thread');
  fCbtHook := SetWindowsHookEx(WH_CBT, @CbtProc, 0, GetCurrentThreadId);
  if fCbtHook = 0 then
    RaiseLastOSError;
  gCbtHook := fCbtHook;
  fEnabled := True;
  if fUseWindowsTextScale then
  begin
    fTextScale := ReadWindowsTextScale;
    StartTextScaleWatcher;
  end else
    fTextScale := 100;

  // embedded forms too: they were parented before, so PrepareEmbedded never sees them
  for i := 0 to Screen.CustomFormCount - 1 do
    if IsRootForm(Screen.CustomForms[i]) or ((Screen.CustomForms[i].Parent <> nil)
      and ([csLoading, csDestroying, csDesigning] * Screen.CustomForms[i].ComponentState = [])) then
      HookForm(Screen.CustomForms[i]);
  ReconcileAll;
end;

procedure TUiScaleManager.Disable;
var
  lPair: TPair<TCustomForm, TObject>;
  lHook: TUiScaleRootHook;
begin
  if not fEnabled then
    Exit;
  fEnabled := False;
  if fCbtHook <> 0 then
  begin
    UnhookWindowsHookEx(fCbtHook);
    fCbtHook := 0;
    gCbtHook := 0;
  end;
  StopTextScaleWatcher;

  for lPair in fHooks.ToArray do
  begin
    lHook := TUiScaleRootHook(lPair.Value);
    lHook.fManager := nil;
    lPair.Key.RemoveFreeNotification(fFormNotifier);
    // When someone subclassed the form after us, our hook must stay in their
    // chain: it only forwards messages from now on and is deliberately never
    // freed (a few bytes per such form, only after Disable).
    // Disable may run inside the hook (an OnShow handler), so it is freed later.
    if lHook.TryUnhook then
      QueueDeadHook(lHook);
  end;
  fHooks.Clear;
  fFontBase.Clear;
end;

function TUiScaleManager.IsRootForm(aForm: TCustomForm): Boolean;
begin
  Result := (aForm <> nil)
    and (aForm.Parent = nil)
    and (aForm.ParentWindow = 0)
    and TCustomFormAccess(aForm).Scaled
    and (TCustomFormAccess(aForm).FormStyle <> fsMDIChild)
    and ([csLoading, csDestroying, csDesigning] * aForm.ComponentState = []);
end;

procedure TUiScaleManager.HookForm(aForm: TCustomForm);
begin
  if fHooks.ContainsKey(aForm) then
    Exit;
  fHooks.Add(aForm, TUiScaleRootHook.CreateFor(aForm, Self));
  aForm.FreeNotification(fFormNotifier);
end;

procedure TUiScaleManager.FormGone(aForm: TCustomForm);
var
  lHook: TObject;
begin
  if not fHooks.TryGetValue(aForm, lHook) then
    Exit;
  fHooks.Remove(aForm);
  TUiScaleRootHook(lHook).fFormGone := True;
  // the form is still being destroyed and may still route messages through
  // the hook; free it from the message loop once the destruction is complete
  QueueDeadHook(lHook);
end;

procedure TUiScaleManager.QueueDeadHook(aHook: TObject);
begin
  fDeadHooks.Add(aHook);
  if not fPurgeQueued then
  begin
    fPurgeQueued := True;
    TThread.ForceQueue(nil, PurgeDeadHooks);
  end;
end;

procedure TUiScaleManager.PurgeDeadHooks;
var
  i: Integer;
begin
  fPurgeQueued := False;
  for i := 0 to fDeadHooks.Count - 1 do
    fDeadHooks[i].Free;
  fDeadHooks.Clear;
end;

procedure TUiScaleManager.WindowCreating(aCreate: PCBTCreateWnd);
var
  lControl: TWinControl;
begin
  // Vcl.Controls sets CreationControl right before CreateWindowEx and clears it
  // on the window's first message, so here it is the control being created.
  lControl := Vcl.Controls.CreationControl;
  if fEnabled and (lControl is TCustomForm)
    and ((aCreate.lpcs.style and WS_CHILD) = 0)
    and not (csDestroying in lControl.ComponentState) then
    HookForm(TCustomForm(lControl));
end;

procedure TUiScaleManager.RecordFontBase(aControl: TControl);
var
  i, lBase, lPpi: Integer;
  lFont: TFont;
begin
  // remember explicit fonts as 96-DPI heights, so repeated zoom changes are
  // computed from the design value instead of the last rounded value. When
  // code changed a font since, its current height becomes the new baseline.
  if (aControl is TCustomForm) or not TControlAccess(aControl).ParentFont then
  begin
    lFont := TControlAccess(aControl).Font;
    lPpi := lFont.PixelsPerInch;
    if lPpi <= 0 then
      lPpi := 96;
    if not fFontBase.TryGetValue(lFont, lBase) or (lFont.Height <> MulDiv(lBase, lPpi, 96)) then
    begin
      if fFontBase.Count >= cMaxFontBaselines then
        fFontBase.Clear;
      fFontBase.AddOrSetValue(lFont, MulDiv(lFont.Height, 96, lPpi));
    end;
  end;
  if aControl is TWinControl then
    for i := 0 to TWinControl(aControl).ControlCount - 1 do
      RecordFontBase(TWinControl(aControl).Controls[i]);
end;

procedure TUiScaleManager.ApplyFontBase(aControl: TControl);
var
  i, lBase, lHeight: Integer;
  lFont: TFont;
begin
  lFont := TControlAccess(aControl).Font;
  if (lFont.PixelsPerInch > 0) and fFontBase.TryGetValue(lFont, lBase) then
  begin
    lHeight := MulDiv(lBase, lFont.PixelsPerInch, 96);
    if lFont.Height <> lHeight then
      lFont.Height := lHeight;
  end;
  if aControl is TWinControl then
    for i := 0 to TWinControl(aControl).ControlCount - 1 do
      ApplyFontBase(TWinControl(aControl).Controls[i]);
end;

procedure TUiScaleManager.ScaleFormTo(aForm: TCustomForm; aNewPpi: Integer; aNotify: Boolean);
var
  lOldPpi: Integer;
  lPlacement: TWindowPlacement;
  lKeepPlacement: Boolean;
  lFrame: TSize;
  lWasInside: Boolean;
  lOldClient: TSize;
  lFlags: TScalingFlags;
  lScaleWidth, lScaleHeight: Boolean;
begin
  lOldPpi := aForm.PixelsPerInch;
  if lOldPpi = aNewPpi then
    Exit;

  // ScaleForPPI resizes through ClientWidth/ClientHeight. For a maximized or
  // minimized window (IsZoomed is also true for a hidden form whose
  // WindowState was set to wsMaximized before the first show) we scale the
  // restore rectangle instead and let Windows keep the maximized/minimized
  // geometry. Windows draws the frame at the physical DPI, so only the client
  // part grows; scaling the outer rectangle (as TCustomForm.ScaleNormalSize
  // does) would enlarge the restore size by a few pixels on every start.
  lKeepPlacement := (aForm.Parent = nil) and aForm.HandleAllocated
    and (IsZoomed(aForm.Handle) or IsIconic(aForm.Handle));
  if lKeepPlacement then
  begin
    lPlacement.length := SizeOf(lPlacement);
    lKeepPlacement := GetWindowPlacement(aForm.Handle, @lPlacement);
    lFrame := FrameSize(aForm);
  end;
  lWasInside := (aForm.Parent = nil) and IsInsideWorkArea(aForm);
  lOldClient := TSize.Create(aForm.ClientWidth, aForm.ClientHeight);
  // TCustomForm.ScaleForPPIRect resizes through the client size stored while
  // reading the DFM (sfWidth/sfHeight) or, without those flags, only when the
  // client size is what the form stores (no AutoScroll, no scroll range). A
  // CreateNew form keeps sfWidth/sfHeight without a stored size (0), so the
  // VCL scales its controls but not the window.
  lFlags := TControlAccess(aForm).ScalingFlags;
  if [sfWidth, sfHeight] * lFlags <> [] then
  begin
    lScaleWidth := sfWidth in lFlags;
    lScaleHeight := sfHeight in lFlags;
  end
  else
  begin
    lScaleWidth := TCustomFormAccess(aForm).AutoScroll
      or (TCustomFormAccess(aForm).HorzScrollBar.Range <> 0)
      or (TCustomFormAccess(aForm).VertScrollBar.Range <> 0);
    lScaleHeight := lScaleWidth;
  end;

  if aNotify and fNotifyAsDpiChange then
    TCustomFormAccess(aForm).DoBeforeMonitorDpiChanged(lOldPpi, aNewPpi);
  RecordFontBase(aForm);
  aForm.ScaleForPPI(aNewPpi);
  ApplyFontBase(aForm);

  // On a monitor DPI change Windows passes the new window rectangle for such
  // forms; for the zoom we scale the client size the VCL left alone (CreateMessageDialog,
  // for example). The anchor origins are already scaled, so anchored controls
  // do not move twice.
  if not lKeepPlacement and (aForm.Parent = nil) then
  begin
    if lScaleWidth and (lOldClient.cx > 0) then
      aForm.ClientWidth := MulDiv(lOldClient.cx, aNewPpi, lOldPpi);
    if lScaleHeight and (lOldClient.cy > 0) then
      aForm.ClientHeight := MulDiv(lOldClient.cy, aNewPpi, lOldPpi);
  end;

  if lKeepPlacement then
  begin
    lPlacement.rcNormalPosition.Right := lPlacement.rcNormalPosition.Left + lFrame.cx
      + MulDiv(lPlacement.rcNormalPosition.Width - lFrame.cx, aNewPpi, lOldPpi);
    lPlacement.rcNormalPosition.Bottom := lPlacement.rcNormalPosition.Top + lFrame.cy
      + MulDiv(lPlacement.rcNormalPosition.Height - lFrame.cy, aNewPpi, lOldPpi);
    lPlacement.flags := 0;
    // A window that is still hidden but already carries WS_MAXIMIZE (WindowState
    // set before the first show) reports SW_SHOWMAXIMIZED here. Applying it
    // maximizes the window now; SW_HIDE would leave it at its restore size,
    // because the VCL's later ShowWindow(SW_SHOWMAXIMIZED) does not resize a
    // window that already has WS_MAXIMIZE.
    if lPlacement.showCmd = SW_SHOWMINIMIZED then
      lPlacement.showCmd := SW_SHOWMINNOACTIVE;
    SetWindowPlacement(aForm.Handle, @lPlacement);
  end;

  if aNotify and fNotifyAsDpiChange then
    TCustomFormAccess(aForm).DoAfterMonitorDpiChanged(lOldPpi, aNewPpi);
  // after the handlers, which may lower size constraints
  if not lKeepPlacement then
    FitIntoWorkArea(aForm, lWasInside);
  if Assigned(fOnFormScaled) then
    fOnFormScaled(aForm, lOldPpi, aNewPpi);
end;

procedure TUiScaleManager.Reconcile(aForm: TCustomForm);
begin
  if not fEnabled or not IsRootForm(aForm) or not aForm.HandleAllocated then
    Exit;
  HookForm(aForm);
  ScaleFormTo(aForm, TargetPpi(aForm), True);
end;

procedure TUiScaleManager.ReconcileAll;
var
  i: Integer;
  lForm: TCustomForm;
begin
  if not fEnabled then
    Exit;
  // hidden forms are reconciled when they are shown (CM_SHOWINGCHANGED)
  for i := Screen.CustomFormCount - 1 downto 0 do
  begin
    lForm := Screen.CustomForms[i];
    if lForm.Showing then
      Reconcile(lForm);
  end;
end;

procedure TUiScaleManager.PrepareEmbedded(aChild: TControl; aHost: TCustomForm);
var
  lChild: TCustomForm;
  lHadHandle: Boolean;
begin
  // Plain controls and frames: TControl.SetParent already calls
  // ScaleForPPI(host PPI). A TCustomForm skips that once it is parented
  // (ScaleForPPIRect exits without a handle), so we scale it here first.
  if not (aChild is TCustomForm) then
    Exit;
  lChild := TCustomForm(aChild);
  // a form created inside its host never had a top-level window, so the CBT hook did not see it;
  // hook it now for ReconcileEmbedded, OnFormShown and forms embedded into it
  if fEnabled and not (csDestroying in lChild.ComponentState) then
    HookForm(lChild);
  if not TCustomFormAccess(lChild).Scaled or (lChild.PixelsPerInch = aHost.PixelsPerInch)
    or (csDestroying in lChild.ComponentState) then
    Exit;

  // We run inside TCustomForm.SetParent after it destroyed the form's handle.
  // Scaling may create a new top-level handle; destroy it again to leave the
  // state SetParent expects (otherwise "Cannot focus a disabled or invisible window").
  lHadHandle := lChild.HandleAllocated;
  try
    ScaleFormTo(lChild, aHost.PixelsPerInch, False);
  finally
    if not lHadHandle and lChild.HandleAllocated then
      TWinControlAccess(lChild).DestroyHandle;
  end;
end;

procedure TUiScaleManager.ReconcileEmbedded(aForm: TCustomForm);
var
  lHost: TCustomForm;
begin
  // The VCL scales an embedded form together with its host only while the
  // form has a handle (TCustomForm.ScaleForPPIRect exits otherwise), so a form
  // on a hidden tab page misses zoom and monitor changes. Catch up when it is
  // shown; it has a handle now.
  if not fEnabled or not TCustomFormAccess(aForm).Scaled
    or ([csLoading, csDestroying] * aForm.ComponentState <> []) then
    Exit;
  lHost := GetParentForm(aForm);
  if (lHost <> nil) and (lHost <> aForm) and (aForm.PixelsPerInch <> lHost.PixelsPerInch) then
    ScaleFormTo(aForm, lHost.PixelsPerInch, False);
end;

procedure TUiScaleManager.HandleDpiChanged(aForm: TCustomForm; var aMessage: TMessage;
  const aOldProc: TWndMethod);
var
  lDpi: Integer;
begin
  if not IsRootForm(aForm) then
  begin
    aOldProc(aMessage);
    Exit;
  end;
  // Windows reports the physical DPI of the new monitor; keep the zoom. The
  // suggested rectangle stays valid: its ratio is the same with and without zoom.
  lDpi := MulDiv(HiWord(aMessage.WParam), ZoomPermille, 1000);
  aMessage.WParam := MakeWParam(Word(lDpi), Word(lDpi));
  RecordFontBase(aForm);
  aOldProc(aMessage);
  ApplyFontBase(aForm);
end;

initialization

finalization
  // Forms outlive this unit (Vcl.Forms finalizes after us), so detach first.
  if TUiScaleManager.fInstance <> nil then
    TUiScaleManager.fInstance.Free;

end.
