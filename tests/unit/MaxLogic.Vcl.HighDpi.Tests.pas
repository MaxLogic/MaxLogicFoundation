unit MaxLogic.Vcl.HighDpi.Tests;

{$I fpc_delphimode.inc}

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  THighDpiImageTests = class
  public
    [Test]
    procedure FixedImageGraphicScalesWithoutChangingControlSemantics;
    [Test]
    procedure RepeatedDpiChangesAlwaysScaleFromOriginalGraphic;
    [Test]
    procedure ReplacedGraphicBecomesNewScalingSource;
    [Test]
    procedure ZeroSizedGraphicIsIgnored;
  end;

  [TestFixture]
  TRenderButtonImageTests = class
  public
    [Test]
    procedure LegacyGlyphIsRenderedAtTheButtonScale;
    [Test]
    procedure ConvertedButtonStillRenders;
    [Test]
    procedure RenderedBitmapIsAnIndependentCopy;
    [Test]
    procedure NonScalableButtonKeepsItsGlyph;
    [Test]
    procedure ButtonWithoutImageRendersNothing;
  end;

implementation

uses
  System.SysUtils, System.Types,
  Vcl.Buttons, Vcl.ExtCtrls, Vcl.Forms, Vcl.Graphics, Vcl.VirtualImageList,
  AutoFree, MaxLogic.vcl.highDpi;

const
  // the bottom-left pixel is the transparent colour of a legacy glyph
  cGlyphMask = clFuchsia;
  cGlyphColor = $1464C8;
  cBackground = clWhite;

// a 16x16 glyph: a filled square from 4 to 11 on the mask colour
procedure FillTestGlyph(aGlyph: TBitmap);
begin
  aGlyph.PixelFormat := pf24bit;
  aGlyph.SetSize(16, 16);
  aGlyph.Canvas.Brush.Color := cGlyphMask;
  aGlyph.Canvas.FillRect(Rect(0, 0, 16, 16));
  aGlyph.Canvas.Brush.Color := cGlyphColor;
  aGlyph.Canvas.FillRect(Rect(4, 4, 12, 12));
end;

// The image-list path (alpha premultiplication) can move a channel by one step.
procedure AssertNearColor(aExpected, aActual: TColor; const aMessage: string = '');
var
  lExpected, lActual: Integer;
begin
  lExpected := ColorToRGB(aExpected);
  lActual := ColorToRGB(aActual);
  for var lShift in [0, 8, 16] do
    Assert.IsTrue(Abs(((lExpected shr lShift) and $FF) - ((lActual shr lShift) and $FF)) <= 1,
      Format('%s: expected %.6x, got %.6x', [aMessage, lExpected, lActual]));
end;

function CreateScaledForm(aPpi: Integer; out aButton: TSpeedButton): TForm;
begin
  Result := TForm.CreateNew(nil);
  Result.Scaled := True;
  Result.PixelsPerInch := 96;
  aButton := TSpeedButton.Create(Result);
  aButton.Parent := Result;
  aButton.SetBounds(8, 8, 23, 22);
  FillTestGlyph(aButton.Glyph);
  if aPpi <> 96 then
    Result.ScaleForPPI(aPpi);
end;

procedure THighDpiImageTests.FixedImageGraphicScalesWithoutChangingControlSemantics;
const
  cDesignPpi = 96;
  cTargetPpi = 192;
  cSourceHeight = 10;
  cSourceWidth = 16;
var
  g: TGarbos;
  lBoundsAfterVclScaling: TRect;
  lForm: TForm;
  lImage: TImage;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  lForm.Scaled := True;
  lForm.PixelsPerInch := cDesignPpi;

  lImage := TImage.Create(lForm);
  lImage.Parent := lForm;
  lImage.AutoSize := False;
  lImage.Center := True;
  lImage.Proportional := False;
  lImage.Stretch := False;
  lImage.SetBounds(8, 12, 100, 60);
  lImage.Picture.Bitmap.SetSize(cSourceWidth, cSourceHeight);
  lImage.Picture.Bitmap.Canvas.Brush.Color := clRed;
  lImage.Picture.Bitmap.Canvas.FillRect(Rect(0, 0, cSourceWidth, cSourceHeight));

  lForm.ScaleForPPI(cTargetPpi);
  lBoundsAfterVclScaling := lImage.BoundsRect;

  THighDpiAdjuster.AdjustForm(lForm);

  Assert.AreEqual<Integer>(cSourceWidth * 2, lImage.Picture.Graphic.Width,
    'The fixed image graphic must be materialized at the current DPI');
  Assert.AreEqual<Integer>(cSourceHeight * 2, lImage.Picture.Graphic.Height,
    'The fixed image graphic must preserve its aspect ratio at the current DPI');
  Assert.AreEqual<TColor>(ColorToRGB(clRed),
    ColorToRGB(lImage.Picture.Bitmap.Canvas.Pixels[16, 10]),
    'DPI materialization must preserve the source image content');
  Assert.AreEqual<TRect>(lBoundsAfterVclScaling, lImage.BoundsRect,
    'Image scaling must not change the bounds already scaled by the VCL');
  Assert.IsFalse(lImage.AutoSize, 'Image scaling must preserve AutoSize');
  Assert.IsTrue(lImage.Center, 'Image scaling must preserve Center');
  Assert.IsFalse(lImage.Proportional, 'Image scaling must preserve Proportional');
  Assert.IsFalse(lImage.Stretch, 'Image scaling must preserve Stretch');
end;

procedure THighDpiImageTests.RepeatedDpiChangesAlwaysScaleFromOriginalGraphic;
const
  cDesignPpi = 96;
  cSourceHeight = 10;
  cSourceWidth = 16;
var
  g: TGarbos;
  lForm: TForm;
  lImage: TImage;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  lForm.Scaled := True;
  lForm.PixelsPerInch := cDesignPpi;

  lImage := TImage.Create(lForm);
  lImage.Parent := lForm;
  lImage.AutoSize := False;
  lImage.Stretch := False;
  lImage.Picture.Bitmap.SetSize(cSourceWidth, cSourceHeight);

  lForm.ScaleForPPI(192);
  THighDpiAdjuster.AdjustForm(lForm);
  Assert.AreEqual<Integer>(32, lImage.Picture.Graphic.Width);
  Assert.AreEqual<Integer>(20, lImage.Picture.Graphic.Height);

  lForm.ScaleForPPI(144);
  THighDpiAdjuster.AdjustForm(lForm);
  Assert.AreEqual<Integer>(24, lImage.Picture.Graphic.Width,
    'The second DPI change must use the original width');
  Assert.AreEqual<Integer>(15, lImage.Picture.Graphic.Height,
    'The second DPI change must use the original height');

  lForm.ScaleForPPI(cDesignPpi);
  THighDpiAdjuster.AdjustForm(lForm);
  Assert.AreEqual<Integer>(cSourceWidth, lImage.Picture.Graphic.Width);
  Assert.AreEqual<Integer>(cSourceHeight, lImage.Picture.Graphic.Height);
end;

procedure THighDpiImageTests.ReplacedGraphicBecomesNewScalingSource;
const
  cDesignPpi = 96;
  cTargetPpi = 192;
var
  g: TGarbos;
  lForm: TForm;
  lImage: TImage;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  lForm.Scaled := True;
  lForm.PixelsPerInch := cDesignPpi;

  lImage := TImage.Create(lForm);
  lImage.Parent := lForm;
  lImage.AutoSize := False;
  lImage.Stretch := False;
  lImage.Picture.Bitmap.SetSize(16, 10);

  lForm.ScaleForPPI(cTargetPpi);
  THighDpiAdjuster.AdjustForm(lForm);
  Assert.AreEqual<Integer>(32, lImage.Picture.Graphic.Width);
  Assert.AreEqual<Integer>(20, lImage.Picture.Graphic.Height);

  lImage.Picture.Bitmap.SetSize(12, 7);
  lImage.Picture.Bitmap.Canvas.Brush.Color := clBlue;
  lImage.Picture.Bitmap.Canvas.FillRect(Rect(0, 0, 12, 7));
  THighDpiAdjuster.AdjustForm(lForm);

  Assert.AreEqual<Integer>(24, lImage.Picture.Graphic.Width,
    'A replacement graphic must become the new unscaled source');
  Assert.AreEqual<Integer>(14, lImage.Picture.Graphic.Height,
    'The replacement graphic must use the current DPI');
end;

procedure THighDpiImageTests.ZeroSizedGraphicIsIgnored;
var
  g: TGarbos;
  lForm: TForm;
  lImage: TImage;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  lImage := TImage.Create(lForm);
  lImage.Parent := lForm;
  lImage.AutoSize := False;
  lImage.Stretch := False;
  lImage.Picture.Bitmap.PixelFormat := pf32bit;

  THighDpiAdjuster.AdjustForm(lForm);

  Assert.AreEqual<Integer>(0, lImage.Picture.Bitmap.Width);
  Assert.AreEqual<Integer>(0, lImage.Picture.Bitmap.Height);
end;

{ TRenderButtonImageTests }

procedure TRenderButtonImageTests.LegacyGlyphIsRenderedAtTheButtonScale;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TSpeedButton;
  lBitmap: TBitmap;
begin
  GC(lForm, CreateScaledForm(192, lButton), g);
  GC(lBitmap, TBitmap.Create, g);

  Assert.IsTrue(THighDpiAdjuster.RenderButtonImage(lButton, lBitmap, cBackground));

  Assert.AreEqual<Integer>(32, lBitmap.Width, 'the image must have the size of the button scale');
  Assert.AreEqual<Integer>(32, lBitmap.Height);
  AssertNearColor(cGlyphColor, lBitmap.Canvas.Pixels[16, 16], 'symbol');
  Assert.AreEqual<TColor>(cBackground, ColorToRGB(lBitmap.Canvas.Pixels[0, 31]),
    'the transparent glyph area must show the background');
  Assert.IsTrue(lButton.Images is TVirtualImageList, 'the legacy glyph must have been converted');
end;

procedure TRenderButtonImageTests.ConvertedButtonStillRenders;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TSpeedButton;
  lBitmap: TBitmap;
begin
  // the runtime adjuster converted the form before: Glyph is empty now
  GC(lForm, CreateScaledForm(96, lButton), g);
  GC(lBitmap, TBitmap.Create, g);
  THighDpiAdjuster.AdjustForm(lForm);
  Assert.IsTrue(lButton.Glyph.Empty, 'precondition: the adjuster empties the glyph');

  Assert.IsTrue(THighDpiAdjuster.RenderButtonImage(lButton, lBitmap, cBackground));

  Assert.AreEqual<Integer>(16, lBitmap.Width);
  AssertNearColor(cGlyphColor, lBitmap.Canvas.Pixels[8, 8], 'symbol');
  Assert.AreEqual<TColor>(cBackground, ColorToRGB(lBitmap.Canvas.Pixels[0, 15]));
end;

procedure TRenderButtonImageTests.RenderedBitmapIsAnIndependentCopy;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TSpeedButton;
  lBitmap: TBitmap;
begin
  GC(lForm, CreateScaledForm(96, lButton), g);
  GC(lBitmap, TBitmap.Create, g);
  THighDpiAdjuster.MarkAsNonScalable(lButton);
  Assert.IsTrue(THighDpiAdjuster.RenderButtonImage(lButton, lBitmap, cBackground));

  lButton.Glyph := nil;

  Assert.AreEqual<Integer>(16, lBitmap.Width, 'clearing the glyph must not clear the rendered copy');
  Assert.AreEqual<TColor>(cGlyphColor, ColorToRGB(lBitmap.Canvas.Pixels[8, 8]));
end;

procedure TRenderButtonImageTests.NonScalableButtonKeepsItsGlyph;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TSpeedButton;
  lBitmap: TBitmap;
begin
  GC(lForm, CreateScaledForm(192, lButton), g);
  GC(lBitmap, TBitmap.Create, g);
  lButton.NumGlyphs := 1;
  THighDpiAdjuster.MarkAsNonScalable(lForm);

  Assert.IsTrue(THighDpiAdjuster.RenderButtonImage(lButton, lBitmap, cBackground));

  Assert.IsNull(lButton.Images, 'a button below a non scalable parent must not be converted');
  Assert.IsFalse(lButton.Glyph.Empty);
  Assert.AreEqual<Integer>(16, lBitmap.Width, 'the unconverted glyph is copied as it is');
  Assert.AreEqual<TColor>(cGlyphColor, ColorToRGB(lBitmap.Canvas.Pixels[8, 8]));
  Assert.AreEqual<TColor>(cBackground, ColorToRGB(lBitmap.Canvas.Pixels[0, 15]),
    'the transparent colour of the glyph becomes the requested background');
  Assert.AreEqual<TColor>(cBackground, ColorToRGB(lBitmap.Canvas.Pixels[15, 0]));
end;

procedure TRenderButtonImageTests.ButtonWithoutImageRendersNothing;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TBitBtn;
  lBitmap: TBitmap;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  GC(lBitmap, TBitmap.Create, g);
  lBitmap.SetSize(4, 4);
  lButton := TBitBtn.Create(lForm);
  lButton.Parent := lForm;

  Assert.IsFalse(THighDpiAdjuster.RenderButtonImage(lButton, lBitmap, cBackground));
  Assert.AreEqual<Integer>(0, lBitmap.Width);
  Assert.IsFalse(THighDpiAdjuster.RenderButtonImage(lForm, lBitmap, cBackground), 'not a button');
end;

initialization
  TDUnitX.RegisterTestFixture(THighDpiImageTests);
  TDUnitX.RegisterTestFixture(TRenderButtonImageTests);

end.
