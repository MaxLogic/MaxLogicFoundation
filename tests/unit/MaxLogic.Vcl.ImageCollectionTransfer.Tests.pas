unit MaxLogic.Vcl.ImageCollectionTransfer.Tests;

{ Tests for MaxLogic.Vcl.ImageCollectionTransfer: export of collection images and import from SVG/PNG masters.
  The fixtures are text DFMs written to a temporary folder; the test exe needs sk4d.dll next to it. }

interface

uses
  System.Classes, System.SysUtils, System.UITypes,
  Vcl.ImageCollection,
  DUnitX.TestFramework,
  MaxLogic.Vcl.ImageCollectionTransfer;

type
  [TestFixture]
  TImageCollectionTransferTests = class
  private
    fDir: string;
    function MakePng(aWidth, aHeight: Integer; aColor: TAlphaColor; aOpaque: Boolean = False): TBytes;
    function CollectionText(const aName: string; const aItemNames: array of string;
      const aPngs: array of TBytes): string;
    function WriteDfm(const aFileName, aCollectionText: string): string;
    function LoadCollectionFromDfm(const aFileName: string; aCollection: TImageCollection): Boolean;
    function SourceBytes(aItem: TImageCollectionItem; aIndex: Integer): TBytes;
    function PixelAt(const aPng: TBytes; x, y: Integer): Cardinal;
    function WriteMapping(const aText: string): string;
    procedure WriteSvgMaster(const aFileName: string);
    function ImportOptions(const aMapping: string; aApply: Boolean): TImageImportOptions;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure ExportWritesOnePngPerDistinctImageAndOneRowPerUse;
    [Test]
    procedure SameImageInFiveDfmsIsExportedOnceAndImportedByHashInAll;
    [Test]
    procedure SvgMasterGivesSixSourcesFromTheDesignSize;
    [Test]
    procedure PngMasterIsScaledToTheItemSizes;
    [Test]
    procedure DryRunReportsButDoesNotWrite;
    [Test]
    procedure MissingItemNameIsReportedAndDfmStaysUnchanged;
    [Test]
    procedure MasterWithOtherAspectRatioIsRejected;
  end;

implementation

uses
  System.IOUtils, System.Types, System.Skia;

const
  cRed = $FFFF0000;

function SameBytes(const aLeft, aRight: TBytes): Boolean;
begin
  Result := (Length(aLeft) = Length(aRight)) and
    ((Length(aLeft) = 0) or CompareMem(@aLeft[0], @aRight[0], Length(aLeft)));
end;

{ TImageCollectionTransferTests }

procedure TImageCollectionTransferTests.Setup;
begin
  fDir := TPath.Combine(TPath.GetTempPath, 'icimp-test-' + TGUID.NewGuid.ToString.Trim(['{', '}']));
  TDirectory.CreateDirectory(fDir);
end;

procedure TImageCollectionTransferTests.TearDown;
begin
  if (fDir <> '') and TDirectory.Exists(fDir) then
    TDirectory.Delete(fDir, True);
end;

// a square of aColor with a transparent 1 px border (or fully opaque)
function TImageCollectionTransferTests.MakePng(aWidth, aHeight: Integer; aColor: TAlphaColor;
  aOpaque: Boolean): TBytes;
var
  lSurface: ISkSurface;
  lPaint: ISkPaint;
  lImage: ISkImage;
begin
  if aOpaque then
  begin
    // without an alpha channel: encode opaque pixels only
    var lInfo := TSkImageInfo.Create(aWidth, aHeight, TSkColorType.BGRA8888, TSkAlphaType.Opaque);
    var lPixels: TArray<Cardinal>;
    SetLength(lPixels, aWidth * aHeight);
    for var i := 0 to High(lPixels) do
      lPixels[i] := aColor;
    Exit(TSkImageEncoder.Encode(lInfo, @lPixels[0], NativeUInt(aWidth * 4), TSkEncodedImageFormat.PNG));
  end;
  lSurface := TSkSurface.MakeRaster(aWidth, aHeight);
  lSurface.Canvas.Clear(TAlphaColors.Null);
  lPaint := TSkPaint.Create;
  lPaint.Color := aColor;
  lSurface.Canvas.DrawRect(RectF(1, 1, aWidth - 1, aHeight - 1), lPaint);
  lImage := lSurface.MakeImageSnapshot;
  Result := lImage.Encode(TSkEncodedImageFormat.PNG);
end;

// the DFM text of a collection with one source per item, as the IDE writes it
function TImageCollectionTransferTests.CollectionText(const aName: string; const aItemNames: array of string;
  const aPngs: array of TBytes): string;
var
  lCollection: TImageCollection;
  lItem: TImageCollectionItem;
  lPngStream: TBytesStream;
  lBinary, lText: TMemoryStream;
begin
  lCollection := TImageCollection.Create(nil);
  lBinary := TMemoryStream.Create;
  lText := TMemoryStream.Create;
  try
    lCollection.Name := aName;
    for var i := 0 to High(aItemNames) do
    begin
      lItem := lCollection.Images.Add;
      lItem.Name := aItemNames[i];
      lPngStream := TBytesStream.Create(aPngs[i]);
      try
        lItem.SourceImages.Add.Image.LoadFromStream(lPngStream);
      finally
        lPngStream.Free;
      end;
    end;
    lBinary.WriteComponent(lCollection);
    lBinary.Position := 0;
    ObjectBinaryToText(lBinary, lText);
    Result := TEncoding.UTF8.GetString(BytesOf(lText.Memory, lText.Size));
    if (Result <> '') and (Result[1] = #$FEFF) then
      Delete(Result, 1, 1);
    Result := Result.Replace(#13#10, #10).TrimRight;
  finally
    lText.Free;
    lBinary.Free;
    lCollection.Free;
  end;
end;

// a form with a button before and after the collection, CRLF, without BOM
function TImageCollectionTransferTests.WriteDfm(const aFileName, aCollectionText: string): string;
var
  lLines: TStringList;
begin
  Result := TPath.Combine(fDir, aFileName);
  lLines := TStringList.Create;
  try
    lLines.Add('object TestForm: TForm');
    lLines.Add('  Left = 0');
    lLines.Add('  Top = 0');
    lLines.Add('  Caption = ''Test''');
    lLines.Add('  object ButtonBefore: TButton');
    lLines.Add('    Left = 8');
    lLines.Add('    Caption = ''Before''');
    lLines.Add('  end');
    for var lLine in aCollectionText.Split([#10]) do
      lLines.Add('  ' + lLine);
    lLines.Add('  object ButtonAfter: TButton');
    lLines.Add('    Left = 8');
    lLines.Add('    Caption = ''After''');
    lLines.Add('  end');
    lLines.Add('end');
    TFile.WriteAllText(Result, lLines.Text, TEncoding.ANSI);
  finally
    lLines.Free;
  end;
end;

function TImageCollectionTransferTests.LoadCollectionFromDfm(const aFileName: string;
  aCollection: TImageCollection): Boolean;
var
  lLines: TArray<string>;
  lFirst, lLast: Integer;
  lInput: TBytesStream;
  lBinary: TMemoryStream;
begin
  lLines := TFile.ReadAllLines(aFileName);
  lFirst := -1;
  lLast := -1;
  for var i := 0 to High(lLines) do
    if lLines[i].EndsWith(': TImageCollection') then
      lFirst := i
    else if (lFirst >= 0) and (lLines[i] = '  end') then
    begin
      lLast := i;
      Break;
    end;
  Result := (lFirst >= 0) and (lLast > lFirst);
  if not Result then
    Exit;
  lInput := TBytesStream.Create(TEncoding.UTF8.GetBytes(string.Join(#13#10, lLines, lFirst, lLast - lFirst + 1)));
  lBinary := TMemoryStream.Create;
  try
    ObjectTextToBinary(lInput, lBinary);
    lBinary.Position := 0;
    lBinary.ReadComponent(aCollection);
  finally
    lBinary.Free;
    lInput.Free;
  end;
end;

function TImageCollectionTransferTests.SourceBytes(aItem: TImageCollectionItem; aIndex: Integer): TBytes;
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

// BGRA pixel as $AARRGGBB
function TImageCollectionTransferTests.PixelAt(const aPng: TBytes; x, y: Integer): Cardinal;
var
  lWidth, lHeight: Integer;
  lPixels: TBytes;
  lOffset: Integer;
begin
  Assert.IsTrue(DecodeImagePixels(aPng, lWidth, lHeight, lPixels), 'decode');
  lOffset := (y * lWidth + x) * 4;
  Result := lPixels[lOffset] or (Cardinal(lPixels[lOffset + 1]) shl 8) or (Cardinal(lPixels[lOffset + 2]) shl 16) or
    (Cardinal(lPixels[lOffset + 3]) shl 24);
end;

function TImageCollectionTransferTests.WriteMapping(const aText: string): string;
begin
  Result := TPath.Combine(fDir, 'mapping.csv');
  TFile.WriteAllText(Result, aText, TEncoding.UTF8);
end;

// red square from 2 to 14 in a 16x16 view box
procedure TImageCollectionTransferTests.WriteSvgMaster(const aFileName: string);
begin
  TFile.WriteAllText(TPath.Combine(fDir, aFileName), '<svg xmlns="http://www.w3.org/2000/svg" width="16" ' +
    'height="16" viewBox="0 0 16 16"><rect x="2" y="2" width="12" height="12" fill="#ff0000"/></svg>');
end;

function TImageCollectionTransferTests.ImportOptions(const aMapping: string;
  aApply: Boolean): TImageImportOptions;
begin
  Result := TImageImportOptions.Default;
  Result.MappingFile := aMapping;
  Result.MastersDir := fDir;
  Result.Apply := aApply;
end;

procedure TImageCollectionTransferTests.ExportWritesOnePngPerDistinctImageAndOneRowPerUse;
var
  lNames: TArray<string>;
  lPngs: TArray<TBytes>;
  lExporter: TImageCollectionExporter;
  lOut: string;
  lManifest: TArray<string>;
begin
  SetLength(lNames, 12);
  SetLength(lPngs, 12);
  for var i := 0 to 11 do
  begin
    lNames[i] := 'img' + i.ToString;
    lPngs[i] := MakePng(16, 16, $FF000000 or Cardinal(i * 20 + 10));
  end;
  WriteDfm('Twelve.dfm', CollectionText('TwelveImages', lNames, lPngs));
  lExporter := TImageCollectionExporter.Create(fDir);
  try
    lExporter.AddInput(fDir);
    lExporter.Execute;
    lOut := TPath.Combine(fDir, 'out');
    lExporter.WriteFiles(lOut);
    Assert.AreEqual(0, lExporter.ErrorCount, lExporter.Messages.Text);
    Assert.AreEqual(12, lExporter.Images.Count);
    Assert.AreEqual(12, lExporter.SourceCount);
    Assert.AreEqual(12, Length(TDirectory.GetFiles(TPath.Combine(lOut, 'images'), '*.png',
      TSearchOption.soAllDirectories)));
    lManifest := TFile.ReadAllLines(TPath.Combine(lOut, 'manifest.csv'));
    Assert.AreEqual(13, Length(lManifest));
    Assert.AreEqual('hash,file,width,height,state,dfm,collection,item', lManifest[0].Trim([#$FEFF]));
    Assert.IsTrue(lManifest[1].EndsWith(',16,16,normal,Twelve.dfm,TwelveImages,img0'), lManifest[1]);
    // the exported PNG has the pixels of the source
    Assert.AreEqual(Cardinal($FF00000A), PixelAt(TFile.ReadAllBytes(TPath.Combine(lOut,
      lExporter.Images[0].FileName)), 8, 8));
    Assert.Contains(lExporter.BuildContactSheet('Sheet'), 'data:image/png;base64,');
  finally
    lExporter.Free;
  end;
end;

procedure TImageCollectionTransferTests.SameImageInFiveDfmsIsExportedOnceAndImportedByHashInAll;
var
  lPng: TBytes;
  lExporter: TImageCollectionExporter;
  lImporter: TImageCollectionImporter;
  lHash: string;
  lCollection: TImageCollection;
begin
  lPng := MakePng(16, 16, $FF0000FF);
  for var i := 1 to 5 do
    WriteDfm(Format('Form%d.dfm', [i]), CollectionText('Images', ['save' + i.ToString], [lPng]));
  lExporter := TImageCollectionExporter.Create(fDir);
  try
    lExporter.AddInput(fDir);
    lExporter.Execute;
    Assert.AreEqual(1, lExporter.Images.Count);
    Assert.AreEqual(5, lExporter.Images[0].ImageUses.Count);
    lHash := lExporter.Images[0].Hash;
  finally
    lExporter.Free;
  end;
  WriteSvgMaster('save.svg');
  lImporter := TImageCollectionImporter.Create(ImportOptions(
    WriteMapping('item,master'#13#10'hash:' + lHash + ',save.svg'#13#10), True));
  try
    lImporter.AddInput(fDir);
    lImporter.Execute;
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(5, lImporter.ChangedFiles.Count);
    Assert.AreEqual(5, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  for var i := 1 to 5 do
  begin
    lCollection := TImageCollection.Create(nil);
    try
      Assert.IsTrue(LoadCollectionFromDfm(TPath.Combine(fDir, Format('Form%d.dfm', [i])), lCollection));
      Assert.AreEqual('save' + i.ToString, lCollection.Images[0].Name);
      Assert.AreEqual(6, lCollection.Images[0].SourceImages.Count);
    finally
      lCollection.Free;
    end;
  end;
end;

procedure TImageCollectionTransferTests.SvgMasterGivesSixSourcesFromTheDesignSize;
const
  cSizes: array [0 .. 5] of Integer = (16, 20, 24, 32, 40, 48);
var
  lFile: string;
  lOriginal, lUpdated: TArray<string>;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
  lItem: TImageCollectionItem;
  lReference: TBytes;
  lError: string;
  lWidth, lHeight: Integer;
  lPixels, lRefPixels: TBytes;
begin
  lFile := WriteDfm('Svg.dfm', CollectionText('SvgImages', ['print', 'other'], [MakePng(16, 16, $FF00FF00),
    MakePng(16, 16, $FF00FFFF)]));
  lOriginal := TFile.ReadAllLines(lFile);
  WriteSvgMaster('print.svg');
  lImporter := TImageCollectionImporter.Create(ImportOptions(
    WriteMapping('item,master'#13#10'print,print.svg'#13#10), True));
  try
    lImporter.AddInput(lFile);
    lImporter.Execute;
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;

  // the lines around the collection stay as they were
  lUpdated := TFile.ReadAllLines(lFile);
  for var i := 0 to 7 do
    Assert.AreEqual(lOriginal[i], lUpdated[i]);
  for var i := 1 to 5 do
    Assert.AreEqual(lOriginal[High(lOriginal) - i + 1], lUpdated[High(lUpdated) - i + 1]);

  lCollection := TImageCollection.Create(nil);
  try
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection));
    Assert.AreEqual(2, lCollection.Images.Count);
    lItem := lCollection.Images[0];
    Assert.AreEqual('print', lItem.Name);
    Assert.AreEqual(6, lItem.SourceImages.Count);
    for var i := 0 to 5 do
    begin
      Assert.AreEqual(cSizes[i], lItem.SourceImages[i].Image.Width);
      Assert.AreEqual(cSizes[i], lItem.SourceImages[i].Image.Height);
    end;
    // the 32 px source is the master rendered at 32 px: red square from 4 to 28, transparent outside
    Assert.AreEqual(cRed, PixelAt(SourceBytes(lItem, 3), 16, 16));
    Assert.AreEqual(Cardinal(0), PixelAt(SourceBytes(lItem, 3), 1, 1) shr 24);
    Assert.IsTrue(RenderMasterPng(TPath.Combine(fDir, 'print.svg'), 32, 32, lReference, lError), lError);
    Assert.IsTrue(DecodeImagePixels(lReference, lWidth, lHeight, lRefPixels));
    Assert.IsTrue(DecodeImagePixels(SourceBytes(lItem, 3), lWidth, lHeight, lPixels));
    Assert.AreEqual(ImagePixelHash(32, 32, lRefPixels), ImagePixelHash(lWidth, lHeight, lPixels));
    // a TVirtualImageList at 200 % (32 px) and 150 % (24 px) draws through GetSourceImage: it gets the exact source
    Assert.AreSame(lItem.SourceImages[3].Image, lCollection.GetSourceImage(0, 32, 32));
    Assert.AreSame(lItem.SourceImages[2].Image, lCollection.GetSourceImage(0, 24, 24));
    // the unmapped item keeps its single source
    Assert.AreEqual('other', lCollection.Images[1].Name);
    Assert.AreEqual(1, lCollection.Images[1].SourceImages.Count);
  finally
    lCollection.Free;
  end;
end;

procedure TImageCollectionTransferTests.PngMasterIsScaledToTheItemSizes;
var
  lFile: string;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
begin
  lFile := WriteDfm('Png.dfm', CollectionText('PngImages', ['open'], [MakePng(16, 16, $FF00FF00)]));
  TFile.WriteAllBytes(TPath.Combine(fDir, 'open.png'), MakePng(64, 64, cRed));
  lImporter := TImageCollectionImporter.Create(ImportOptions(
    WriteMapping('item,master,dfm'#13#10'open,open.png,Png.dfm'#13#10), True));
  try
    lImporter.AddInput(fDir);
    lImporter.Execute;
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  lCollection := TImageCollection.Create(nil);
  try
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection));
    Assert.AreEqual(6, lCollection.Images[0].SourceImages.Count);
    Assert.AreEqual(16, lCollection.Images[0].SourceImages[0].Image.Width);
    Assert.AreEqual(48, lCollection.Images[0].SourceImages[5].Image.Width);
    Assert.AreEqual(cRed, PixelAt(SourceBytes(lCollection.Images[0], 0), 8, 8));
  finally
    lCollection.Free;
  end;
end;

procedure TImageCollectionTransferTests.DryRunReportsButDoesNotWrite;
var
  lFile: string;
  lBefore: TBytes;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('Dry.dfm', CollectionText('DryImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  lBefore := TFile.ReadAllBytes(lFile);
  WriteSvgMaster('print.svg');
  lImporter := TImageCollectionImporter.Create(ImportOptions(
    WriteMapping('item,master'#13#10'print,print.svg'#13#10), False));
  try
    lImporter.AddInput(lFile);
    lImporter.Execute;
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.ChangedFiles.Count);
  finally
    lImporter.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'a dry run must not write');
end;

procedure TImageCollectionTransferTests.MissingItemNameIsReportedAndDfmStaysUnchanged;
var
  lFile: string;
  lBefore: TBytes;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('Miss.dfm', CollectionText('MissImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  lBefore := TFile.ReadAllBytes(lFile);
  WriteSvgMaster('print.svg');
  lImporter := TImageCollectionImporter.Create(ImportOptions(
    WriteMapping('item,master,dfm'#13#10'print,print.svg,Miss.dfm'#13#10 +
    'nosuchitem,print.svg,Miss.dfm'#13#10), True));
  try
    lImporter.AddInput(lFile);
    lImporter.Execute;
    Assert.AreEqual(1, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.Contains(lImporter.Messages.Text, 'nosuchitem');
    Assert.AreEqual(0, lImporter.ChangedFiles.Count);
  finally
    lImporter.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'the DFM must stay unchanged');
end;

procedure TImageCollectionTransferTests.MasterWithOtherAspectRatioIsRejected;
var
  lFile: string;
  lBefore: TBytes;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('Aspect.dfm', CollectionText('AspectImages', ['print', 'flat'], [MakePng(16, 16, $FF00FF00),
    MakePng(16, 16, $FF0000FF)]));
  lBefore := TFile.ReadAllBytes(lFile);
  TFile.WriteAllBytes(TPath.Combine(fDir, 'wide.png'), MakePng(24, 20, cRed));
  TFile.WriteAllBytes(TPath.Combine(fDir, 'flat.png'), MakePng(16, 16, cRed, True));
  lImporter := TImageCollectionImporter.Create(ImportOptions(
    WriteMapping('item,master'#13#10'print,wide.png'#13#10'flat,flat.png'#13#10), True));
  try
    lImporter.AddInput(lFile);
    lImporter.Execute;
    Assert.AreEqual(2, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.Contains(lImporter.Messages.Text, 'aspect ratio');
    Assert.Contains(lImporter.Messages.Text, 'no alpha channel');
    Assert.AreEqual(0, lImporter.ChangedFiles.Count);
  finally
    lImporter.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'the DFM must stay unchanged');
end;

initialization
  TDUnitX.RegisterTestFixture(TImageCollectionTransferTests);

end.
