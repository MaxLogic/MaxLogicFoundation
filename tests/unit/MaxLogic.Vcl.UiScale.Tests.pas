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
  end;

implementation

uses
  System.SysUtils, System.Types,
  Winapi.Messages, Winapi.Windows,
  Vcl.Controls, Vcl.Graphics,
  MaxLogic.Vcl.UiScale;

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

initialization
  TDUnitX.RegisterTestFixture(TUiScaleManagerTests);

end.
