unit MaxLogic.Vcl.ImageCollectionTools;

{ Helpers for TImageCollection items. }

interface

uses
  Vcl.Graphics, Vcl.ImageCollection;

/// <summary>
/// Gives a single-colour symbol a new colour: every pixel of every source image of the
/// item named aName gets the RGB value of aColor; the alpha channel stays as it is.
/// Use it for black line symbols that must follow the text colour (contrast themes,
/// dark styles). Sources that are not 8-bit-per-channel PNG images with alpha (other
/// PNG types, BMP, JPEG, ICO, empty sources) are left unchanged.
/// Returns False when the collection has no item of that name.
/// </summary>
function RecolorImageCollectionItem(aCollection: TImageCollection; const aName: string;
  aColor: TColor): Boolean;

implementation

uses
  Winapi.Windows,
  System.Classes,
  Vcl.Imaging.pngimage;

function RecolorImageCollectionItem(aCollection: TImageCollection; const aName: string;
  aColor: TColor): Boolean;
var
  lIndex, i, x, y: Integer;
  lItem: TImageCollectionItem;
  lSource: TImageCollectionSourceItem;
  lPng: TPngImage;
  lStream: TMemoryStream;
  lLine: pRGBLine;
  lRgb: Cardinal;
begin
  lIndex := aCollection.GetIndexByName(aName);
  Result := lIndex >= 0;
  if not Result then
    Exit;

  lRgb := Cardinal(ColorToRGB(aColor));
  lItem := aCollection.Images[lIndex];
  for i := 0 to lItem.SourceImages.Count - 1 do
  begin
    lSource := lItem.SourceImages[i];
    if lSource.Image.Empty or (lSource.Image.ImageFormat <> wifPng) then
      Continue;
    lPng := TPngImage.Create;
    lStream := TMemoryStream.Create;
    try
      lSource.Image.SaveToStream(lStream);
      lStream.Position := 0;
      lPng.LoadFromStream(lStream);
      if (lPng.Header.ColorType = COLOR_RGBALPHA) and (lPng.Header.BitDepth = 8) then
      begin
        for y := 0 to lPng.Height - 1 do
        begin
          lLine := lPng.Scanline[y];
          for x := 0 to lPng.Width - 1 do
          begin
            lLine[x].rgbtRed := GetRValue(lRgb);
            lLine[x].rgbtGreen := GetGValue(lRgb);
            lLine[x].rgbtBlue := GetBValue(lRgb);
          end;
        end;
        lStream.Clear;
        lPng.SaveToStream(lStream);
        lStream.Position := 0;
        lSource.Image.LoadFromStream(lStream);
      end;
    finally
      lStream.Free;
      lPng.Free;
    end;
  end;
  lItem.Change;
end;

end.
