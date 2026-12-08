unit MaxLogic.Vcl.ThemeMode;

{ Light or dark: the mode of a VCL style and of the Windows app setting.

  A style counts as dark when its form background (clBtnFace) is darker than
  its text (clBtnText). Styles with a dark or coloured form background and
  white input fields therefore count as dark: most images sit on toolbars,
  buttons and menus, which use the form background.

  TUiThemeWatcher
  - watches the Windows setting "Choose your app mode" (WM_SETTINGCHANGE with
    "ImmersiveColorSet") and fires OnWindowsModeChanged when it switched
    between light and dark. The program decides whether to change its style;
    VCL controls do not turn dark by themselves.
  - StyleChanged is called by the program after it changed the VCL style. It
    computes the mode of the active style and notifies the listeners once when
    the mode changed, for example to swap a light for a dark icon set.

  Usage (main thread):
    fWatcher := TUiThemeWatcher.Create;
    fWatcher.OnWindowsModeChanged := WindowsModeChanged;
    fWatcher.AddListener(ThemeModeChanged);
    ...
    TStyleManager.TrySetStyle(...);
    fWatcher.StyleChanged; }

interface

uses
  System.Classes, System.Generics.Collections, System.SysUtils,
  Vcl.AppEvnts, Vcl.Graphics, Vcl.Themes;

type
  TUiThemeMode = (utmLight, utmDark);

  TUiThemeModeChangedEvent = procedure(Sender: TObject; aMode: TUiThemeMode) of object;

// Relative luminance from 0 (black) to 1 (white); system colours are resolved first.
function ColorLuminance(aColor: TColor): Double;
// Dark when the background is darker than the text drawn on it.
function ThemeModeFromColors(aBackground, aText: TColor): TUiThemeMode;
// The mode of a style from its form background and button text; nil means the active style.
// The system style reads the Windows colours through GetSysColor. Where a hook answers GetSysColor with
// the colours of the active custom style (VCLStylesUtils' Vcl.Styles.Hooks), the system style is
// classified correctly only while it is the active style.
function StyleThemeMode(aStyle: TCustomStyleServices = nil): TUiThemeMode;
// True when Windows apps use the dark mode (Settings > Personalization > Colors).
function WindowsAppsUseDarkMode: Boolean;
// True for the WM_SETTINGCHANGE section Windows sends when the app mode or accent colour changes.
function IsWindowsThemeSettingChange(const aSection: string): Boolean;

type
  TUiThemeWatcher = class
  private
    fAppEvents: TApplicationEvents;
    fListeners: TList<TUiThemeModeChangedEvent>;
    fMode: TUiThemeMode;
    fWindowsDark: Boolean;
    fReadWindowsDark: TFunc<Boolean>;
    fReadStyleMode: TFunc<TUiThemeMode>;
    fOnWindowsModeChanged: TNotifyEvent;
    procedure AppSettingChange(Sender: TObject; aFlag: Integer; const aSection: string;
      var aResult: Longint);
  public
    // aReadWindowsDark and aReadStyleMode replace WindowsAppsUseDarkMode and StyleThemeMode (tests);
    // without aWatchApplication the watcher only reacts to SettingChanged calls.
    constructor Create(const aReadWindowsDark: TFunc<Boolean> = nil;
      const aReadStyleMode: TFunc<TUiThemeMode> = nil; aWatchApplication: Boolean = True);
    destructor Destroy; override;

    // Handles a WM_SETTINGCHANGE section; fires OnWindowsModeChanged when the Windows mode switched.
    procedure SettingChanged(const aSection: string);
    // Call after changing the VCL style; notifies the listeners when the mode of the active style changed.
    procedure StyleChanged;

    procedure AddListener(const aListener: TUiThemeModeChangedEvent);
    procedure RemoveListener(const aListener: TUiThemeModeChangedEvent);

    // mode of the active style as of the last StyleChanged
    property Mode: TUiThemeMode read fMode;
    // Windows app mode as of the last setting change
    property WindowsDark: Boolean read fWindowsDark;
    property OnWindowsModeChanged: TNotifyEvent read fOnWindowsModeChanged write fOnWindowsModeChanged;
  end;

implementation

uses
  Winapi.Windows,
  System.Win.Registry;

const
  cPersonalizeKey = 'Software\Microsoft\Windows\CurrentVersion\Themes\Personalize';
  cAppsUseLightTheme = 'AppsUseLightTheme';
  cThemeSettingSection = 'ImmersiveColorSet';

function ColorLuminance(aColor: TColor): Double;
var
  lRgb: Longint;
begin
  lRgb := ColorToRGB(aColor);
  Result := (0.2126 * GetRValue(lRgb) + 0.7152 * GetGValue(lRgb) + 0.0722 * GetBValue(lRgb)) / 255;
end;

function ThemeModeFromColors(aBackground, aText: TColor): TUiThemeMode;
begin
  if ColorLuminance(aBackground) < ColorLuminance(aText) then
    Result := utmDark
  else
    Result := utmLight;
end;

function StyleThemeMode(aStyle: TCustomStyleServices = nil): TUiThemeMode;
begin
  if aStyle = nil then
    aStyle := TStyleManager.ActiveStyle;
  // the system style returns the system colour constants, which ColorToRGB resolves
  Result := ThemeModeFromColors(aStyle.GetSystemColor(clBtnFace), aStyle.GetSystemColor(clBtnText));
end;

function WindowsAppsUseDarkMode: Boolean;
var
  lRegistry: TRegistry;
begin
  Result := False;
  lRegistry := TRegistry.Create(KEY_READ);
  try
    lRegistry.RootKey := HKEY_CURRENT_USER;
    if lRegistry.OpenKeyReadOnly(cPersonalizeKey) and lRegistry.ValueExists(cAppsUseLightTheme) then
      Result := lRegistry.ReadInteger(cAppsUseLightTheme) = 0;
  finally
    lRegistry.Free;
  end;
end;

function IsWindowsThemeSettingChange(const aSection: string): Boolean;
begin
  Result := SameText(aSection, cThemeSettingSection);
end;

{ TUiThemeWatcher }

constructor TUiThemeWatcher.Create(const aReadWindowsDark: TFunc<Boolean>;
  const aReadStyleMode: TFunc<TUiThemeMode>; aWatchApplication: Boolean);
begin
  inherited Create;
  fListeners := TList<TUiThemeModeChangedEvent>.Create;

  fReadWindowsDark := aReadWindowsDark;
  if not Assigned(fReadWindowsDark) then
    fReadWindowsDark := WindowsAppsUseDarkMode;
  fReadStyleMode := aReadStyleMode;
  if not Assigned(fReadStyleMode) then
    fReadStyleMode :=
      function: TUiThemeMode
      begin
        Result := StyleThemeMode(nil);
      end;

  fWindowsDark := fReadWindowsDark();
  fMode := fReadStyleMode();

  if aWatchApplication then
  begin
    // TApplicationEvents multicasts Application.OnSettingChange, so other handlers keep working
    fAppEvents := TApplicationEvents.Create(nil);
    fAppEvents.OnSettingChange := AppSettingChange;
  end;
end;

destructor TUiThemeWatcher.Destroy;
begin
  FreeAndNil(fAppEvents);
  FreeAndNil(fListeners);
  inherited;
end;

procedure TUiThemeWatcher.AppSettingChange(Sender: TObject; aFlag: Integer; const aSection: string;
  var aResult: Longint);
begin
  SettingChanged(aSection);
end;

procedure TUiThemeWatcher.SettingChanged(const aSection: string);
var
  lDark: Boolean;
begin
  if not IsWindowsThemeSettingChange(aSection) then
    Exit;

  // the same section arrives for accent colour changes; report only a switch of the mode
  lDark := fReadWindowsDark();
  if lDark <> fWindowsDark then
  begin
    fWindowsDark := lDark;
    if Assigned(fOnWindowsModeChanged) then
      fOnWindowsModeChanged(Self);
  end;
end;

procedure TUiThemeWatcher.StyleChanged;
var
  lMode: TUiThemeMode;
begin
  lMode := fReadStyleMode();
  if lMode = fMode then
    Exit;
  fMode := lMode;
  // a listener may remove itself while being notified
  for var lListener in fListeners.ToArray do
    lListener(Self, fMode);
end;

procedure TUiThemeWatcher.AddListener(const aListener: TUiThemeModeChangedEvent);
begin
  if not fListeners.Contains(aListener) then
    fListeners.Add(aListener);
end;

procedure TUiThemeWatcher.RemoveListener(const aListener: TUiThemeModeChangedEvent);
begin
  fListeners.Remove(aListener);
end;

end.
