unit MaxLogic.Vcl.ImageCollectionTools.Tests;

{ Tests for MaxLogic.Vcl.ImageCollectionTools. }

interface

uses
  System.Classes, System.SysUtils,
  Vcl.Graphics, Vcl.ImageCollection, Vcl.Imaging.pngimage,
  DUnitX.TestFramework;

type
  [TestFixture]
  TImageCollectionToolsTests = class
  private
    fCollection: TImageCollection;
    function MakeSymbolPng(aSize: Integer; aColorType: Byte): TPngImage;
    procedure AddSource(aItem: TImageCollectionItem; aPng: TPngImage);
    function SourcePng(aItem: TImageCollectionItem; aIndex: Integer): TPngImage;
    function SourceBytes(aItem: TImageCollectionItem; aIndex: Integer): TBytes;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure RecolorChangesEverySizeAndKeepsAlpha;
    [Test]
    procedure RecolorReachesTheVirtualImageList;
    [Test]
    procedure UnknownNameReturnsFalseAndChangesNothing;
    [Test]
    procedure SourceWithoutAlphaIsLeftUnchanged;
    [Test]
    procedure NonPngSourceIsLeftUnchanged;
  end;

implementation

uses
  Winapi.Windows,
  Vcl.VirtualImageList,
  MaxLogic.Vcl.ImageCollectionTools;

const
  cName = 'symbol';

{ TImageCollectionToolsTests }

procedure TImageCollectionToolsTests.Setup;
begin
  fCollection := TImageCollection.Create(nil);
end;

procedure TImageCollectionToolsTests.TearDown;
begin
  FreeAndNil(fCollection);
end;

// black symbol; alpha 255 on the left half, 0 on the right half, 128 in the first row
function TImageCollectionToolsTests.MakeSymbolPng(aSize: Integer; aColorType: Byte): TPngImage;
var
  x, y: Integer;
  lLine: pRGBLine;
begin
  Result := TPngImage.CreateBlank(aColorType, 8, aSize, aSize);
  for y := 0 to aSize - 1 do
  begin
    lLine := Result.Scanline[y];
    for x := 0 to aSize - 1 do
    begin
      lLine[x].rgbtRed := 0;
      lLine[x].rgbtGreen := 0;
      lLine[x].rgbtBlue := 0;
      if aColorType = COLOR_RGBALPHA then
      begin
        if y = 0 then
          Result.AlphaScanline[y][x] := 128
        else if x < aSize div 2 then
          Result.AlphaScanline[y][x] := 255
        else
          Result.AlphaScanline[y][x] := 0;
      end;
    end;
  end;
end;

procedure TImageCollectionToolsTests.AddSource(aItem: TImageCollectionItem; aPng: TPngImage);
var
  lStream: TMemoryStream;
begin
  lStream := TMemoryStream.Create;
  try
    aPng.SaveToStream(lStream);
    lStream.Position := 0;
    aItem.SourceImages.Add.Image.LoadFromStream(lStream);
  finally
    lStream.Free;
    aPng.Free;
  end;
end;

function TImageCollectionToolsTests.SourcePng(aItem: TImageCollectionItem; aIndex: Integer): TPngImage;
var
  lStream: TMemoryStream;
begin
  lStream := TMemoryStream.Create;
  try
    aItem.SourceImages[aIndex].Image.SaveToStream(lStream);
    lStream.Position := 0;
    Result := TPngImage.Create;
    Result.LoadFromStream(lStream);
  finally
    lStream.Free;
  end;
end;

function TImageCollectionToolsTests.SourceBytes(aItem: TImageCollectionItem; aIndex: Integer): TBytes;
var
  lStream: TBytesStream;
begin
  lStream := TBytesStream.Create;
  try
    aItem.SourceImages[aIndex].Image.SaveToStream(lStream);
    Result := Copy(lStream.Bytes, 0, lStream.Size);
  finally
    lStream.Free;
  end;
end;

procedure TImageCollectionToolsTests.RecolorChangesEverySizeAndKeepsAlpha;
var
  lItem: TImageCollectionItem;
  lPng: TPngImage;
  i, x, y: Integer;
  lLine: pRGBLine;
  lExpectedAlpha: Byte;
begin
  lItem := fCollection.Images.Add;
  lItem.Name := cName;
  AddSource(lItem, MakeSymbolPng(16, COLOR_RGBALPHA));
  AddSource(lItem, MakeSymbolPng(32, COLOR_RGBALPHA));

  Assert.IsTrue(RecolorImageCollectionItem(fCollection, cName, clRed));

  for i := 0 to 1 do
  begin
    lPng := SourcePng(lItem, i);
    try
      Assert.AreEqual(Integer(COLOR_RGBALPHA), Integer(lPng.Header.ColorType), 'colour type of source ' + i.ToString);
      for y := 0 to lPng.Height - 1 do
      begin
        lLine := lPng.Scanline[y];
        for x := 0 to lPng.Width - 1 do
        begin
          Assert.AreEqual(255, Integer(lLine[x].rgbtRed), Format('red at %d,%d of source %d', [x, y, i]));
          Assert.AreEqual(0, Integer(lLine[x].rgbtGreen), Format('green at %d,%d of source %d', [x, y, i]));
          Assert.AreEqual(0, Integer(lLine[x].rgbtBlue), Format('blue at %d,%d of source %d', [x, y, i]));
          if y = 0 then
            lExpectedAlpha := 128
          else if x < lPng.Width div 2 then
            lExpectedAlpha := 255
          else
            lExpectedAlpha := 0;
          Assert.AreEqual(Integer(lExpectedAlpha), Integer(lPng.AlphaScanline[y][x]),
            Format('alpha at %d,%d of source %d', [x, y, i]));
        end;
      end;
    finally
      lPng.Free;
    end;
  end;
end;

procedure TImageCollectionToolsTests.RecolorReachesTheVirtualImageList;
var
  lItem: TImageCollectionItem;
  lList: TVirtualImageList;
  lBmp: Vcl.Graphics.TBitmap;
  lPixel: TColor;
begin
  lItem := fCollection.Images.Add;
  lItem.Name := cName;
  AddSource(lItem, MakeSymbolPng(16, COLOR_RGBALPHA));
  lList := TVirtualImageList.Create(nil);
  lBmp := Vcl.Graphics.TBitmap.Create;
  try
    lList.SetSize(16, 16);
    lList.ImageCollection := fCollection;
    lList.Add(cName, cName);
    // build the list image once in black, so the test sees the update and not a first render
    lBmp.SetSize(16, 16);
    lBmp.Canvas.Brush.Color := clWhite;
    lBmp.Canvas.FillRect(Rect(0, 0, 16, 16));
    lList.Draw(lBmp.Canvas, 0, 0, 0);
    Assert.AreEqual(Integer(clBlack), Integer(ColorToRGB(lBmp.Canvas.Pixels[2, 8])), 'before');

    RecolorImageCollectionItem(fCollection, cName, clRed);

    lBmp.Canvas.FillRect(Rect(0, 0, 16, 16));
    lList.Draw(lBmp.Canvas, 0, 0, 0);
    lPixel := lBmp.Canvas.Pixels[2, 8];
    Assert.AreEqual(Integer(clRed), Integer(ColorToRGB(lPixel)), 'opaque pixel after recolour');
    Assert.AreEqual(Integer(clWhite), Integer(ColorToRGB(lBmp.Canvas.Pixels[12, 8])), 'transparent pixel');
  finally
    lBmp.Free;
    lList.Free;
  end;
end;

procedure TImageCollectionToolsTests.UnknownNameReturnsFalseAndChangesNothing;
var
  lItem: TImageCollectionItem;
  lBefore, lAfter: TBytes;
begin
  lItem := fCollection.Images.Add;
  lItem.Name := cName;
  AddSource(lItem, MakeSymbolPng(16, COLOR_RGBALPHA));
  lBefore := SourceBytes(lItem, 0);

  Assert.IsFalse(RecolorImageCollectionItem(fCollection, 'missing', clRed));
  lAfter := SourceBytes(lItem, 0);
  Assert.AreEqual(Length(lBefore), Length(lAfter), 'source size changed');
  Assert.IsTrue(CompareMem(@lBefore[0], @lAfter[0], Length(lBefore)), 'source changed');
end;

procedure TImageCollectionToolsTests.SourceWithoutAlphaIsLeftUnchanged;
var
  lItem: TImageCollectionItem;
  lPng: TPngImage;
begin
  lItem := fCollection.Images.Add;
  lItem.Name := cName;
  AddSource(lItem, MakeSymbolPng(16, COLOR_RGB));

  Assert.IsTrue(RecolorImageCollectionItem(fCollection, cName, clRed));

  lPng := SourcePng(lItem, 0);
  try
    Assert.AreEqual(0, Integer(pRGBLine(lPng.Scanline[4])[4].rgbtRed), 'a source without alpha must stay black');
  finally
    lPng.Free;
  end;
end;

procedure TImageCollectionToolsTests.NonPngSourceIsLeftUnchanged;
var
  lItem: TImageCollectionItem;
  lBmp: Vcl.Graphics.TBitmap;
  lStream: TMemoryStream;
  lBefore, lAfter: TBytes;
  lIndex: Integer;
begin
  lItem := fCollection.Images.Add;
  lItem.Name := cName;
  lBmp := Vcl.Graphics.TBitmap.Create;
  lStream := TMemoryStream.Create;
  try
    lBmp.SetSize(16, 16);
    lBmp.Canvas.Brush.Color := clBlack;
    lBmp.Canvas.FillRect(Rect(0, 0, 16, 16));
    lBmp.SaveToStream(lStream);
    lStream.Position := 0;
    lItem.SourceImages.Add.Image.LoadFromStream(lStream);
  finally
    lStream.Free;
    lBmp.Free;
  end;
  lItem.SourceImages.Add; // empty source
  Assert.AreEqual(Ord(wifBmp), Ord(lItem.SourceImages[0].Image.ImageFormat), 'test setup: BMP source');
  lBefore := SourceBytes(lItem, 0);

  Assert.IsTrue(RecolorImageCollectionItem(fCollection, cName, clRed));

  // Change sorts the sources by size, so find them by content
  Assert.AreEqual(2, lItem.SourceImages.Count, 'source count');
  if lItem.SourceImages[0].Image.Empty then
    lIndex := 1
  else
    lIndex := 0;
  Assert.IsTrue(lItem.SourceImages[1 - lIndex].Image.Empty, 'empty source changed');
  lAfter := SourceBytes(lItem, lIndex);
  Assert.AreEqual(Length(lBefore), Length(lAfter), 'BMP source size changed');
  Assert.IsTrue(CompareMem(@lBefore[0], @lAfter[0], Length(lBefore)), 'BMP source changed');
end;

initialization
  TDUnitX.RegisterTestFixture(TImageCollectionToolsTests);

end.
