unit MaxLogic.Vcl.ButtonImage;

{ Renders the image a button shows into a bitmap, for code that needs a TBitmap
  (for example TAdvStringGrid.AddBitButton). }

interface

uses
  Vcl.Controls, Vcl.Graphics;

/// <summary>
/// Renders the image a TBitBtn or TSpeedButton shows when it is up and enabled into aBitmap
/// (pf24bit on aBackground). A button with Images and a valid ImageIndex gives the image at the
/// list's current size, so it follows the DPI and zoom of the form; render again after a scale
/// change. A button with a legacy Glyph gives its first sub-glyph unscaled; like the VCL, the
/// bottom-left pixel is the transparent colour. The button is not changed. aBitmap is an
/// independent copy. Returns False and leaves aBitmap empty when the control is not such a
/// button or shows no image.
/// </summary>
function RenderButtonImage(aButton: TControl; aBitmap: TBitmap; aBackground: TColor): Boolean;

implementation

uses
  System.Math, System.Types,
  Vcl.Buttons, Vcl.ImgList;

procedure ReadButton(aButton: TControl; out aImages: TCustomImageList; out aIndex: Integer;
  out aGlyph: TBitmap; out aNumGlyphs: Integer);
begin
  if aButton is TSpeedButton then
  begin
    aImages := TSpeedButton(aButton).Images;
    aIndex := TSpeedButton(aButton).ImageIndex;
    aGlyph := TSpeedButton(aButton).Glyph;
    aNumGlyphs := TSpeedButton(aButton).NumGlyphs;
  end else begin
    aImages := TBitBtn(aButton).Images;
    aIndex := TBitBtn(aButton).ImageIndex;
    aGlyph := TBitBtn(aButton).Glyph;
    aNumGlyphs := TBitBtn(aButton).NumGlyphs;
  end;
end;

function RenderButtonImage(aButton: TControl; aBitmap: TBitmap; aBackground: TColor): Boolean;
var
  lImages: TCustomImageList;
  lIndex, lNumGlyphs, w: Integer;
  lGlyph, lFirst: TBitmap;
begin
  Result := False;
  aBitmap.SetSize(0, 0);
  if not ((aButton is TSpeedButton) or (aButton is TBitBtn)) then
    Exit;

  ReadButton(aButton, lImages, lIndex, lGlyph, lNumGlyphs);
  aBitmap.PixelFormat := pf24bit;
  if (lImages <> nil) and (lIndex >= 0) and (lIndex < lImages.Count) then
  begin
    aBitmap.SetSize(lImages.Width, lImages.Height);
    aBitmap.Canvas.Brush.Color := aBackground;
    aBitmap.Canvas.FillRect(Rect(0, 0, aBitmap.Width, aBitmap.Height));
    lImages.Draw(aBitmap.Canvas, 0, 0, lIndex, True);
    Result := True;
  end else if not lGlyph.Empty then
  begin
    w := lGlyph.Width div Max(1, lNumGlyphs);
    aBitmap.SetSize(w, lGlyph.Height);
    aBitmap.Canvas.Brush.Color := aBackground;
    aBitmap.Canvas.FillRect(Rect(0, 0, w, lGlyph.Height));
    lFirst := TBitmap.Create;
    try
      lFirst.PixelFormat := pf24bit;
      lFirst.SetSize(w, lGlyph.Height);
      lFirst.Canvas.CopyRect(Rect(0, 0, w, lGlyph.Height), lGlyph.Canvas, Rect(0, 0, w, lGlyph.Height));
      lFirst.TransparentColor := lFirst.Canvas.Pixels[0, lFirst.Height - 1];
      lFirst.Transparent := True;
      aBitmap.Canvas.Draw(0, 0, lFirst);
    finally
      lFirst.Free;
    end;
    Result := True;
  end;
end;

end.
