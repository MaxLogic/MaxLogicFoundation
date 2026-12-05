unit MaxLogic.Vcl.UiScale.Tests;

{ Tests for MaxLogic.Vcl.UiScale.TUiScaleManager. The forms are real windows;
  expectations are derived from the physical PPI of the test machine. }

interface

uses
  System.Classes,
  Vcl.Forms, Vcl.StdCtrls,
  DUnitX.TestFramework;

type
  [TestFixture]
  TUiScaleManagerTests = class
  private
    fForms: TList;
    fShowPpi: Integer;
    function NewForm(aWidth: Integer = 300): TForm;
    function AddButton(aParent: TForm): TButton;
    procedure RecordShowPpi(Sender: TObject);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure FormShownAfterZoomIsZoomedBeforeOnShow;
    [Test]
    procedure ZoomChangeScalesVisibleForm;
    [Test]
    procedure EmbeddedFormTakesHostPpi;
    [Test]
    procedure RepeatedZoomChangesKeepDesignFontHeight;
    [Test]
    procedure MonitorDpiChangeKeepsZoom;
    [Test]
    procedure ZoomIsClampedAndZoomPermilleCombinesFactors;
    [Test]
    procedure MaximizedFormScalesRestoreClientArea;
    [Test]
    procedure FormMaximizedBeforeFirstShowScalesRestoreClientArea;
    [Test]
    procedure ZoomKeepsNormalWindowInsideWorkArea;
    [Test]
    procedure ZoomMovesGrownWindowBackInsideWorkArea;
  end;

implementation

uses
  System.SysUtils, System.Types,
  Winapi.Messages, Winapi.Windows,
  Vcl.Controls, Vcl.Graphics,
  MaxLogic.Vcl.UiScale;

type
  TControlAccess = class(TControl);

function Manager: TUiScaleManager;
begin
  Result := TUiScaleManager.Instance;
end;

procedure TUiScaleManagerTests.Setup;
begin
  fForms := TList.Create;
  Manager.UseWindowsTextScale := False; // deterministic, independent of the machine setting
  Manager.UserZoom := 100;
  Manager.Enable;
end;

procedure TUiScaleManagerTests.TearDown;
var
  i: Integer;
begin
  for i := fForms.Count - 1 downto 0 do
    TObject(fForms[i]).Free;
  fForms.Free;
  Manager.Disable;
  Manager.UserZoom := 100;
end;

function TUiScaleManagerTests.NewForm(aWidth: Integer): TForm;
begin
  Result := TForm.CreateNew(nil);
  fForms.Add(Result);
  Result.Scaled := True;
  Result.Position := poDesigned;
  Result.SetBounds(20, 20, aWidth, 200);
  Result.Font.Height := -11;
end;

function TUiScaleManagerTests.AddButton(aParent: TForm): TButton;
begin
  Result := TButton.Create(aParent);
  Result.SetBounds(8, 8, 75, 25);
  Result.Parent := aParent;
end;

procedure TUiScaleManagerTests.RecordShowPpi(Sender: TObject);
begin
  fShowPpi := (Sender as TForm).PixelsPerInch;
end;

procedure TUiScaleManagerTests.FormShownAfterZoomIsZoomedBeforeOnShow;
var
  lForm: TForm;
  lButton: TButton;
  lPhysical: Integer;
begin
  Manager.UserZoom := 150;
  lForm := NewForm;
  lButton := AddButton(lForm);
  lForm.OnShow := RecordShowPpi;
  fShowPpi := 0;

  lForm.Show;
  Application.ProcessMessages;

  lPhysical := TUiScaleManager.PhysicalPpi(lForm);
  Assert.AreEqual(MulDiv(lPhysical, 150, 100), fShowPpi, 'PixelsPerInch seen in OnShow');
  Assert.AreEqual(MulDiv(75, lForm.PixelsPerInch, 96), lButton.Width, 'button width');
end;

procedure TUiScaleManagerTests.ZoomChangeScalesVisibleForm;
var
  lForm: TForm;
  lButton: TButton;
  lPhysical: Integer;
begin
  lForm := NewForm;
  lButton := AddButton(lForm);
  lForm.Show;
  Application.ProcessMessages;
  lPhysical := TUiScaleManager.PhysicalPpi(lForm);
  Assert.AreEqual(lPhysical, lForm.PixelsPerInch, 'at 100 %');

  Manager.UserZoom := 125;

  Assert.AreEqual(MulDiv(lPhysical, 125, 100), lForm.PixelsPerInch, 'form PPI at 125 %');
  Assert.AreEqual(MulDiv(75, lForm.PixelsPerInch, 96), lButton.Width, 'button width at 125 %');
  Assert.AreEqual(MulDiv(-11, lForm.PixelsPerInch, 96), lForm.Font.Height, 'font height at 125 %');
end;

procedure TUiScaleManagerTests.EmbeddedFormTakesHostPpi;
var
  lHost, lChild: TForm;
  lButton: TButton;
begin
  Manager.UserZoom := 125;
  lHost := NewForm(500);
  lHost.Show;
  Application.ProcessMessages;

  lChild := NewForm;
  lButton := AddButton(lChild);
  lChild.BorderStyle := bsNone;
  lChild.Parent := lHost;
  lChild.Align := alClient;
  lChild.Show;
  Application.ProcessMessages;

  Assert.AreEqual(lHost.PixelsPerInch, lChild.PixelsPerInch, 'embedded form PPI');
  Assert.AreEqual(MulDiv(75, lHost.PixelsPerInch, 96), lButton.Width, 'button width in embedded form');
end;

procedure TUiScaleManagerTests.RepeatedZoomChangesKeepDesignFontHeight;
const
  cCycle: array[0..5] of Integer = (150, 200, 110, 125, 175, 100);
var
  lForm: TForm;
  lLabel: TLabel;
  i, lRound: Integer;
  lPhysical: Integer;
begin
  lForm := NewForm;
  lLabel := TLabel.Create(lForm);
  lLabel.Parent := lForm;
  lLabel.ParentFont := False;
  lLabel.Font.Height := -13;
  lForm.Show;
  Application.ProcessMessages;
  lPhysical := TUiScaleManager.PhysicalPpi(lForm);

  for lRound := 1 to 3 do
    for i := Low(cCycle) to High(cCycle) do
      Manager.UserZoom := cCycle[i];

  Assert.AreEqual(lPhysical, lForm.PixelsPerInch, 'back at 100 %');
  Assert.AreEqual(MulDiv(-13, lPhysical, 96), lLabel.Font.Height, 'explicit font after 18 zoom changes');
  Assert.AreEqual(MulDiv(-11, lPhysical, 96), lForm.Font.Height, 'form font after 18 zoom changes');
end;

procedure TUiScaleManagerTests.MonitorDpiChangeKeepsZoom;
var
  lForm: TForm;
  lRect: TRect;
begin
  Manager.UserZoom := 125;
  lForm := NewForm;
  lForm.Show;
  Application.ProcessMessages;

  // what Windows sends when the window moves to a 144-DPI monitor
  lRect := lForm.BoundsRect;
  lForm.Perform(WM_DPICHANGED, MakeWParam(144, 144), LPARAM(@lRect));

  Assert.AreEqual(MulDiv(144, 125, 100), lForm.PixelsPerInch, 'zoom kept on the new monitor');
end;

procedure TUiScaleManagerTests.ZoomIsClampedAndZoomPermilleCombinesFactors;
begin
  Manager.UserZoom := 10;
  Assert.AreEqual(cUiZoomMin, Manager.UserZoom, 'lower bound');
  Manager.UserZoom := 1000;
  Assert.AreEqual(cUiZoomMax, Manager.UserZoom, 'upper bound');
  Manager.UserZoom := 125;
  Assert.AreEqual(1250, Manager.ZoomPermille, 'text scale off');
end;

// Windows draws the frame and caption at the physical DPI, so only the client
// part of the restore rectangle may grow with the zoom. Scaling the whole outer
// rectangle makes the restore size of a maximized window grow by a few pixels on
// every start (stored client size -> outer rectangle -> scaled again).
function NormalClientSize(aForm: TForm): TSize;
var
  lPlacement: TWindowPlacement;
  lFrame: TRect;
begin
  lPlacement.length := SizeOf(lPlacement);
  Win32Check(GetWindowPlacement(aForm.Handle, @lPlacement));
  lFrame := Rect(0, 0, 0, 0);
  Win32Check(AdjustWindowRectExForDpi(lFrame, GetWindowLong(aForm.Handle, GWL_STYLE),
    GetMenu(aForm.Handle) <> 0, GetWindowLong(aForm.Handle, GWL_EXSTYLE),
    GetDpiForWindow(aForm.Handle)));
  Result.cx := lPlacement.rcNormalPosition.Width - lFrame.Width;
  Result.cy := lPlacement.rcNormalPosition.Height - lFrame.Height;
end;

procedure TUiScaleManagerTests.MaximizedFormScalesRestoreClientArea;
var
  lForm: TForm;
  lBefore, lAfter: TSize;
begin
  lForm := NewForm(400);
  lForm.Show;
  Application.ProcessMessages;
  lForm.WindowState := wsMaximized;
  Application.ProcessMessages;
  lBefore := NormalClientSize(lForm);

  Manager.UserZoom := 200;

  lAfter := NormalClientSize(lForm);
  Assert.AreEqual(wsMaximized, lForm.WindowState, 'still maximized');
  Assert.IsTrue(lForm.Width >= lForm.Monitor.WorkareaRect.Width, 'window still covers the work area');
  Assert.AreEqual(lBefore.cx * 2, lAfter.cx, 'restore client width at 200 %');
  Assert.AreEqual(lBefore.cy * 2, lAfter.cy, 'restore client height at 200 %');
end;

procedure TUiScaleManagerTests.FormMaximizedBeforeFirstShowScalesRestoreClientArea;
var
  lForm: TForm;
  lAfter: TSize;
begin
  Manager.UserZoom := 200;
  lForm := NewForm(400);
  lForm.ClientWidth := 400;
  lForm.ClientHeight := 250;
  lForm.WindowState := wsMaximized; // as a stored placement does before the first show

  lForm.Show;
  Application.ProcessMessages;

  lAfter := NormalClientSize(lForm);
  Assert.AreEqual(wsMaximized, lForm.WindowState, 'still maximized');
  Assert.IsTrue(IsZoomed(lForm.Handle), 'window maximized');
  Assert.IsTrue(lForm.Width >= lForm.Monitor.WorkareaRect.Width, 'window covers the work area');
  Assert.AreEqual(800, lAfter.cx, 'restore client width at 200 %');
  Assert.AreEqual(500, lAfter.cy, 'restore client height at 200 %');
end;

procedure TUiScaleManagerTests.ZoomKeepsNormalWindowInsideWorkArea;
var
  lForm: TForm;
  lWorkArea: TRect;
begin
  lForm := NewForm;
  // as after loading a DFM (TCustomForm.Loaded); a CreateNew form keeps
  // sfWidth/sfHeight with no stored client size, and ScaleForPPI then does not
  // resize it at all
  TControlAccess(lForm).ScalingFlags := [];
  lForm.Show;
  Application.ProcessMessages;
  lWorkArea := lForm.Monitor.WorkareaRect;
  // larger than half the work area: at 200 % it would not fit any more
  lForm.SetBounds(lWorkArea.Left + 40, lWorkArea.Top + 30,
    lWorkArea.Width * 3 div 4, lWorkArea.Height * 3 div 4);
  Application.ProcessMessages;

  Manager.UserZoom := 200;

  Assert.IsTrue(lWorkArea.Contains(lForm.BoundsRect),
    Format('window %d,%d %dx%d inside work area %dx%d', [lForm.Left, lForm.Top,
      lForm.Width, lForm.Height, lWorkArea.Width, lWorkArea.Height]));
  Assert.AreEqual(lWorkArea.Width, lForm.Width,
    Format('width limited to the work area (ppi %d, client %d)', [lForm.PixelsPerInch, lForm.ClientWidth]));
end;

procedure TUiScaleManagerTests.ZoomMovesGrownWindowBackInsideWorkArea;
var
  lForm: TForm;
  lWorkArea: TRect;
  lExpectedWidth: Integer;
begin
  lForm := NewForm;
  TControlAccess(lForm).ScalingFlags := []; // as after loading a DFM
  lForm.Show;
  Application.ProcessMessages;
  lWorkArea := lForm.Monitor.WorkareaRect;
  // fully inside, close to the right edge; at 125 % it grows past the edge
  lForm.SetBounds(lWorkArea.Right - 620, lWorkArea.Top + 30, 600, 400);
  Application.ProcessMessages;
  lExpectedWidth := lForm.Width - lForm.ClientWidth + MulDiv(lForm.ClientWidth, 125, 100);

  Manager.UserZoom := 125;

  Assert.IsTrue(lWorkArea.Contains(lForm.BoundsRect),
    Format('window %d,%d %dx%d inside work area %d..%d', [lForm.Left, lForm.Top,
      lForm.Width, lForm.Height, lWorkArea.Left, lWorkArea.Right]));
  Assert.AreEqual(lExpectedWidth, lForm.Width, 'zoomed width kept');
end;

initialization
  TDUnitX.RegisterTestFixture(TUiScaleManagerTests);

end.
