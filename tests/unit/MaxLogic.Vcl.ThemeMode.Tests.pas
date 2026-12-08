unit MaxLogic.Vcl.ThemeMode.Tests;

{ Tests for MaxLogic.Vcl.ThemeMode. }

interface

uses
  System.SysUtils,
  DUnitX.TestFramework,
  MaxLogic.Vcl.ThemeMode;

type
  [TestFixture]
  TThemeModeTests = class
  private
    fWindowsDark: Boolean;
    fStyleMode: TUiThemeMode;
    fWindowsEvents: Integer;
    fModeEvents: TArray<TUiThemeMode>;
    function NewWatcher: TUiThemeWatcher;
    procedure WindowsModeChanged(Sender: TObject);
    procedure ModeChanged(Sender: TObject; aMode: TUiThemeMode);
  public
    [Setup]
    procedure Setup;

    [Test]
    [TestCase('White face, black text', '$F0F0F0,$000000,light')]
    [TestCase('Dark face, white text', '$222222,$FFFFFF,dark')]
    [TestCase('Blue face, white text (Windows10 Blue)', '$C8700C,$FFFFFF,dark')]
    [TestCase('Grey face, white text (Office Black)', '$525252,$FFFFFF,dark')]
    [TestCase('Light grey face, black text', '$C0C0C0,$000000,light')]
    procedure ModeFollowsFormBackgroundAgainstText(const aFace, aText, aExpected: string);
    [Test]
    procedure LuminanceRangeIsZeroToOne;
    [Test]
    procedure SystemStyleIsLightWithStandardColors;
    [Test]
    procedure OnlyImmersiveColorSetIsAThemeSettingChange;

    [Test]
    procedure WindowsSwitchToDarkIsReportedOnce;
    [Test]
    procedure AccentColorChangeWithoutModeChangeReportsNothing;
    [Test]
    procedure OtherSettingChangesAreIgnored;
    [Test]
    procedure StyleChangeNotifiesListenersOnlyWhenTheModeChanges;
    [Test]
    procedure RemovedListenerIsNotCalled;
    [Test]
    procedure SettingChangeMessageToTheApplicationReachesTheWatcher;
  end;

implementation

uses
  Winapi.Messages, Winapi.Windows,
  Vcl.Forms, Vcl.Graphics, Vcl.Themes,
  AutoFree;

const
  cThemeSection = 'ImmersiveColorSet';

procedure TThemeModeTests.Setup;
begin
  fWindowsDark := False;
  fStyleMode := utmLight;
  fWindowsEvents := 0;
  fModeEvents := nil;
end;

function TThemeModeTests.NewWatcher: TUiThemeWatcher;
begin
  Result := TUiThemeWatcher.Create(
    function: Boolean
    begin
      Result := fWindowsDark;
    end,
    function: TUiThemeMode
    begin
      Result := fStyleMode;
    end,
    False);
  Result.OnWindowsModeChanged := WindowsModeChanged;
  Result.AddListener(ModeChanged);
end;

procedure TThemeModeTests.WindowsModeChanged(Sender: TObject);
begin
  Inc(fWindowsEvents);
end;

procedure TThemeModeTests.ModeChanged(Sender: TObject; aMode: TUiThemeMode);
begin
  fModeEvents := fModeEvents + [aMode];
end;

procedure TThemeModeTests.ModeFollowsFormBackgroundAgainstText(const aFace, aText, aExpected: string);
var
  lExpected: TUiThemeMode;
begin
  if aExpected = 'dark' then
    lExpected := utmDark
  else
    lExpected := utmLight;
  Assert.AreEqual(lExpected, ThemeModeFromColors(TColor(StrToInt(aFace)), TColor(StrToInt(aText))));
end;

procedure TThemeModeTests.LuminanceRangeIsZeroToOne;
begin
  Assert.AreEqual(0.0, ColorLuminance(clBlack), 0.0001);
  Assert.AreEqual(1.0, ColorLuminance(clWhite), 0.0001);
  // green weighs more than blue
  Assert.IsTrue(ColorLuminance(clLime) > ColorLuminance(clBlue));
end;

procedure TThemeModeTests.SystemStyleIsLightWithStandardColors;
var
  lExpected: TUiThemeMode;
begin
  // the system style takes the Windows colours; a high-contrast black theme would be dark
  lExpected := ThemeModeFromColors(GetSysColor(COLOR_BTNFACE), GetSysColor(COLOR_BTNTEXT));
  Assert.AreEqual(lExpected, StyleThemeMode(TStyleManager.SystemStyle));
end;

procedure TThemeModeTests.OnlyImmersiveColorSetIsAThemeSettingChange;
begin
  Assert.IsTrue(IsWindowsThemeSettingChange('ImmersiveColorSet'));
  Assert.IsTrue(IsWindowsThemeSettingChange('immersivecolorset'));
  Assert.IsFalse(IsWindowsThemeSettingChange(''));
  Assert.IsFalse(IsWindowsThemeSettingChange('intl'));
  Assert.IsFalse(IsWindowsThemeSettingChange('WindowsThemeElement'));
end;

procedure TThemeModeTests.WindowsSwitchToDarkIsReportedOnce;
var
  lWatcher: TUiThemeWatcher;
begin
  gc(lWatcher, NewWatcher);
  Assert.IsFalse(lWatcher.WindowsDark);

  fWindowsDark := True;
  lWatcher.SettingChanged(cThemeSection);
  lWatcher.SettingChanged(cThemeSection);

  Assert.AreEqual(1, fWindowsEvents);
  Assert.IsTrue(lWatcher.WindowsDark);
end;

procedure TThemeModeTests.AccentColorChangeWithoutModeChangeReportsNothing;
var
  lWatcher: TUiThemeWatcher;
begin
  gc(lWatcher, NewWatcher);
  lWatcher.SettingChanged(cThemeSection);
  Assert.AreEqual(0, fWindowsEvents);
  Assert.AreEqual(0, Integer(Length(fModeEvents)));
end;

procedure TThemeModeTests.OtherSettingChangesAreIgnored;
var
  lWatcher: TUiThemeWatcher;
begin
  gc(lWatcher, NewWatcher);
  fWindowsDark := True;
  lWatcher.SettingChanged('intl');
  Assert.AreEqual(0, fWindowsEvents);
  Assert.IsFalse(lWatcher.WindowsDark);
end;

procedure TThemeModeTests.StyleChangeNotifiesListenersOnlyWhenTheModeChanges;
var
  lWatcher: TUiThemeWatcher;
begin
  gc(lWatcher, NewWatcher);
  Assert.AreEqual(utmLight, lWatcher.Mode);

  // another light style: no notification
  lWatcher.StyleChanged;
  Assert.AreEqual(0, Integer(Length(fModeEvents)));

  fStyleMode := utmDark;
  lWatcher.StyleChanged;
  lWatcher.StyleChanged;
  fStyleMode := utmLight;
  lWatcher.StyleChanged;

  Assert.AreEqual(2, Integer(Length(fModeEvents)));
  Assert.AreEqual(utmDark, fModeEvents[0]);
  Assert.AreEqual(utmLight, fModeEvents[1]);
  Assert.AreEqual(utmLight, lWatcher.Mode);
end;

procedure TThemeModeTests.RemovedListenerIsNotCalled;
var
  lWatcher: TUiThemeWatcher;
begin
  gc(lWatcher, NewWatcher);
  lWatcher.RemoveListener(ModeChanged);
  fStyleMode := utmDark;
  lWatcher.StyleChanged;
  Assert.AreEqual(0, Integer(Length(fModeEvents)));
  Assert.AreEqual(utmDark, lWatcher.Mode);
end;

procedure TThemeModeTests.SettingChangeMessageToTheApplicationReachesTheWatcher;
var
  lWatcher: TUiThemeWatcher;
begin
  gc(lWatcher, TUiThemeWatcher.Create(
    function: Boolean
    begin
      Result := fWindowsDark;
    end,
    function: TUiThemeMode
    begin
      Result := fStyleMode;
    end,
    True));
  lWatcher.OnWindowsModeChanged := WindowsModeChanged;

  fWindowsDark := True;
  SendMessage(Application.Handle, WM_SETTINGCHANGE, 0, LPARAM(PChar(cThemeSection)));

  Assert.AreEqual(1, fWindowsEvents);
  Assert.IsTrue(lWatcher.WindowsDark);
end;

initialization

TDUnitX.RegisterTestFixture(TThemeModeTests);

end.
