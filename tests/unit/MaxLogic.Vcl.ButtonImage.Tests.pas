unit MaxLogic.Vcl.ButtonImage.Tests;

{ Tests for MaxLogic.Vcl.ButtonImage. }

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TButtonImageTests = class
  public
    [Test]
    procedure ImageListButtonIsRenderedAtTheScaledListSize;
    [Test]
    procedure LegacyGlyphGivesItsFirstSubGlyphOnTheBackground;
    [Test]
    procedure LegacyGlyphIsNotConverted;
    [Test]
    procedure RenderedBitmapIsAnIndependentCopy;
    [Test]
    procedure ButtonWithoutImageRendersNothing;
  end;

implementation

uses
  System.Classes, System.SysUtils, System.Types,
  Winapi.Windows,
  Vcl.Buttons, Vcl.Forms, Vcl.Graphics, Vcl.ImageCollection, Vcl.Imaging.pngimage, Vcl.VirtualImageList,
  AutoFree, MaxLogic.Vcl.ButtonImage;

const
  // the bottom-left pixel is the transparent colour of a legacy glyph
  cGlyphMask = clFuchsia;
  cGlyphColor = $1464C8;
  cSecondColor = clLime;
  // neither white nor black, so a hard-coded background fails the tests
  cBackground = $00B4C8DC;

// a 16x16 sub-glyph: a filled square from 4 to 11 on the mask colour; with two sub-glyphs the
// second one is filled with cSecondColor
procedure FillTestGlyph(aGlyph: TBitmap; aNumGlyphs: Integer);
begin
  aGlyph.PixelFormat := pf24bit;
  aGlyph.SetSize(16 * aNumGlyphs, 16);
  aGlyph.Canvas.Brush.Color := cGlyphMask;
  aGlyph.Canvas.FillRect(Rect(0, 0, aGlyph.Width, 16));
  aGlyph.Canvas.Brush.Color := cGlyphColor;
  aGlyph.Canvas.FillRect(Rect(4, 4, 12, 12));
  if aNumGlyphs > 1 then
  begin
    aGlyph.Canvas.Brush.Color := cSecondColor;
    aGlyph.Canvas.FillRect(Rect(16, 0, 32, 16));
  end;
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

// a 16x16 PNG with alpha: transparent, an aColor square from 4 to 11
procedure AddSymbol(aCollection: TImageCollection; const aName: string; aColor: TColor);
var
  lPng: TPngImage;
  lStream: TMemoryStream;
  lItem: TImageCollectionItem;
  x, y: Integer;
  lLine: pRGBLine;
begin
  lPng := TPngImage.CreateBlank(COLOR_RGBALPHA, 8, 16, 16);
  lStream := TMemoryStream.Create;
  try
    for y := 0 to 15 do
    begin
      lLine := lPng.Scanline[y];
      for x := 0 to 15 do
      begin
        lLine[x].rgbtRed := GetRValue(aColor);
        lLine[x].rgbtGreen := GetGValue(aColor);
        lLine[x].rgbtBlue := GetBValue(aColor);
        if (x >= 4) and (x < 12) and (y >= 4) and (y < 12) then
          lPng.AlphaScanline[y][x] := 255
        else
          lPng.AlphaScanline[y][x] := 0;
      end;
    end;
    lPng.SaveToStream(lStream);
    lStream.Position := 0;
    lItem := aCollection.Images.Add;
    lItem.Name := aName;
    lItem.SourceImages.Add.Image.LoadFromStream(lStream);
  finally
    lStream.Free;
    lPng.Free;
  end;
end;

function CreateLegacyButton(aOwner: TForm; aNumGlyphs: Integer): TSpeedButton;
begin
  Result := TSpeedButton.Create(aOwner);
  Result.Parent := aOwner;
  Result.SetBounds(8, 8, 23, 22);
  FillTestGlyph(Result.Glyph, aNumGlyphs);
  Result.NumGlyphs := aNumGlyphs;
end;

{ TButtonImageTests }

procedure TButtonImageTests.ImageListButtonIsRenderedAtTheScaledListSize;
var
  g: TGarbos;
  lForm: TForm;
  lCollection: TImageCollection;
  lList: TVirtualImageList;
  lButton: TBitBtn;
  lBitmap: Vcl.Graphics.TBitmap;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  GC(lBitmap, Vcl.Graphics.TBitmap.Create, g);
  lForm.Scaled := True;
  lForm.PixelsPerInch := 96;
  lCollection := TImageCollection.Create(lForm);
  // the button shows the second image; the first one has another colour
  AddSymbol(lCollection, 'other', cSecondColor);
  AddSymbol(lCollection, 'symbol', cGlyphColor);
  lList := TVirtualImageList.Create(lForm);
  lList.SetSize(16, 16);
  lList.ImageCollection := lCollection;
  lList.Add('other', 'other');
  lList.Add('symbol', 'symbol');
  lButton := TBitBtn.Create(lForm);
  lButton.Parent := lForm;
  lButton.Images := lList;
  lButton.ImageIndex := 1;
  lForm.ScaleForPPI(192);

  Assert.IsTrue(RenderButtonImage(lButton, lBitmap, cBackground));

  Assert.AreEqual<Integer>(32, lBitmap.Width, 'the image must have the size of the scaled list');
  Assert.AreEqual<Integer>(32, lBitmap.Height);
  AssertNearColor(cGlyphColor, lBitmap.Canvas.Pixels[16, 16], 'symbol');
  Assert.AreEqual<TColor>(cBackground, ColorToRGB(lBitmap.Canvas.Pixels[2, 2]), 'transparent area');
end;

procedure TButtonImageTests.LegacyGlyphGivesItsFirstSubGlyphOnTheBackground;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TSpeedButton;
  lBitmap: Vcl.Graphics.TBitmap;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  GC(lBitmap, Vcl.Graphics.TBitmap.Create, g);
  lButton := CreateLegacyButton(lForm, 2);

  Assert.IsTrue(RenderButtonImage(lButton, lBitmap, cBackground));

  Assert.AreEqual<Integer>(16, lBitmap.Width, 'only the first sub-glyph');
  Assert.AreEqual<Integer>(16, lBitmap.Height);
  Assert.AreEqual<TColor>(cGlyphColor, ColorToRGB(lBitmap.Canvas.Pixels[8, 8]));
  Assert.AreEqual<TColor>(cBackground, ColorToRGB(lBitmap.Canvas.Pixels[0, 15]),
    'the transparent colour of the glyph becomes the requested background');
  Assert.AreEqual<TColor>(cBackground, ColorToRGB(lBitmap.Canvas.Pixels[15, 0]));
end;

procedure TButtonImageTests.LegacyGlyphIsNotConverted;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TSpeedButton;
  lBitmap: Vcl.Graphics.TBitmap;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  GC(lBitmap, Vcl.Graphics.TBitmap.Create, g);
  lButton := CreateLegacyButton(lForm, 1);

  Assert.IsTrue(RenderButtonImage(lButton, lBitmap, cBackground));

  Assert.IsNull(lButton.Images, 'rendering must not change the button');
  Assert.IsFalse(lButton.Glyph.Empty);
end;

procedure TButtonImageTests.RenderedBitmapIsAnIndependentCopy;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TSpeedButton;
  lBitmap: Vcl.Graphics.TBitmap;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  GC(lBitmap, Vcl.Graphics.TBitmap.Create, g);
  lButton := CreateLegacyButton(lForm, 1);
  Assert.IsTrue(RenderButtonImage(lButton, lBitmap, cBackground));

  lButton.Glyph := nil;

  Assert.AreEqual<Integer>(16, lBitmap.Width, 'clearing the glyph must not clear the rendered copy');
  Assert.AreEqual<TColor>(cGlyphColor, ColorToRGB(lBitmap.Canvas.Pixels[8, 8]));
end;

procedure TButtonImageTests.ButtonWithoutImageRendersNothing;
var
  g: TGarbos;
  lForm: TForm;
  lButton: TBitBtn;
  lBitmap: Vcl.Graphics.TBitmap;
begin
  GC(lForm, TForm.CreateNew(nil), g);
  GC(lBitmap, Vcl.Graphics.TBitmap.Create, g);
  lBitmap.SetSize(4, 4);
  lButton := TBitBtn.Create(lForm);
  lButton.Parent := lForm;

  Assert.IsFalse(RenderButtonImage(lButton, lBitmap, cBackground));
  Assert.AreEqual<Integer>(0, lBitmap.Width);
  Assert.IsFalse(RenderButtonImage(lForm, lBitmap, cBackground), 'not a button');
end;

initialization
  TDUnitX.RegisterTestFixture(TButtonImageTests);

end.
