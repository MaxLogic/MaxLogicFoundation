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
      const aPngs: array of TBytes; const aSecondSourceOfFirstItem: TBytes = nil): string;
    function WriteDfm(const aFileName, aCollectionText: string; const aSecondCollectionText: string = '';
      aEncoding: TEncoding = nil; const aLineBreak: string = #13#10; const aCaption: string = 'Test'): string;
    function LoadCollectionFromDfm(const aFileName: string; aCollection: TImageCollection;
      aIndex: Integer = 0): Boolean;
    function SourceBytes(aItem: TImageCollectionItem; aIndex: Integer): TBytes;
    function PixelAt(const aPng: TBytes; x, y: Integer): Cardinal;
    function WriteMapping(const aText: string): string;
    procedure WriteSvgMaster(const aFileName: string; const aColor: string = '#ff0000');
    function ImportOptions(const aMapping: string; aApply: Boolean): TImageImportOptions;
    function RunImport(const aOptions: TImageImportOptions; const aInput: string): TImageCollectionImporter;
    procedure CheckKeepsEncodingAndLines(aEncoding: TEncoding; const aLineBreak: string);
    procedure CheckBlockEndIsFound(const aOld, aNew: string; aEncoding: TEncoding = nil);
    procedure CheckBlockIsRejected(const aOld, aNew, aExpected: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure ExportWritesOnePngPerDistinctImageAndOneRowPerUse;
    [Test]
    procedure ExcludeMasksLeaveMatchingDfmsOutOfTheExport;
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
    [Test]
    procedure MisspelledRowBlocksEveryWrite;
    [Test]
    procedure HashOfTheLargerSourceSelectsTheItem;
    [Test]
    procedure RowsWithDifferentMastersForOneItemAreRejected;
    [Test]
    procedure SecondCollectionKeepsItsHeaderAndTheFirstStaysUnchanged;
    [Test]
    procedure VariantSelectsTheDarkMaster;
    [Test]
    procedure SizesReplaceTheScalesOfTheDesignSize;
    [Test]
    procedure CollectionOptionLeavesOtherCollectionsWithTheSameItemNames;
    [Test]
    procedure Utf8BomAndLfStayAsTheyWere;
    [Test]
    procedure AnsiTextWithUmlautsStaysAsItWas;
    [Test]
    procedure ClosingEndWithTrailingBlanksIsFound;
    [Test]
    procedure ClosingEndWithOtherIndentKeepsTheNextComponent;
    [Test]
    procedure TabIndentedDfmIsImported;
    [Test]
    procedure BlockWithoutEndIsReported;
    [Test]
    procedure SpacedListEndIsRead;
    [Test]
    procedure ItemOrderModifierIsRead;
    [Test]
    procedure DottedComponentReferenceIsRead;
    [Test]
    procedure ItemOrderModifierWithoutBlankIsRead;
    [Test]
    procedure NonAsciiIdentifierInAnsiDfmIsRead;
    [Test]
    procedure NonAsciiIdentifierInUtf8DfmIsRead;
    [Test]
    procedure CollectionAsRootOfTheDfmIsImported;
    [Test]
    procedure HeaderSharingItsLineIsRejected;
    [Test]
    procedure EndSharingItsLineWithTheNextComponentIsRejected;
    [Test]
    procedure CollectionWithAComponentInsideIsRejected;
    [Test]
    procedure InheritedBlockWithImagesOnTwoLinesIsRejected;
    [Test]
    procedure CollectionWithEventHandlerIsReportedAndKept;
    [Test]
    procedure ReadOnlyDfmIsReportedAndNotCounted;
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
  const aPngs: array of TBytes; const aSecondSourceOfFirstItem: TBytes): string;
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
      if (i = 0) and (Length(aSecondSourceOfFirstItem) > 0) then
      begin
        lPngStream := TBytesStream.Create(aSecondSourceOfFirstItem);
        try
          lItem.SourceImages.Add.Image.LoadFromStream(lPngStream);
        finally
          lPngStream.Free;
        end;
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

// a form with a button before and after the collection(s); ANSI and CRLF unless given otherwise
function TImageCollectionTransferTests.WriteDfm(const aFileName, aCollectionText: string;
  const aSecondCollectionText: string; aEncoding: TEncoding; const aLineBreak, aCaption: string): string;
var
  lLines: TStringList;
begin
  Result := TPath.Combine(fDir, aFileName);
  if aEncoding = nil then
    aEncoding := TEncoding.ANSI;
  lLines := TStringList.Create;
  try
    lLines.Add('object TestForm: TForm');
    lLines.Add('  Left = 0');
    lLines.Add('  Top = 0');
    lLines.Add('  Caption = ''' + aCaption + '''');
    lLines.Add('  object ButtonBefore: TButton');
    lLines.Add('    Left = 8');
    lLines.Add('    Caption = ''Before''');
    lLines.Add('  end');
    for var lLine in aCollectionText.Split([#10]) do
      lLines.Add('  ' + lLine);
    if aSecondCollectionText <> '' then
      for var lLine in aSecondCollectionText.Split([#10]) do
        lLines.Add('  ' + lLine);
    lLines.Add('  object ButtonAfter: TButton');
    lLines.Add('    Left = 8');
    lLines.Add('    Caption = ''After''');
    lLines.Add('  end');
    lLines.Add('end');
    lLines.LineBreak := aLineBreak;
    TFile.WriteAllText(Result, lLines.Text, aEncoding);
  finally
    lLines.Free;
  end;
end;

// loads the collection number aIndex (0-based) of the DFM
function TImageCollectionTransferTests.LoadCollectionFromDfm(const aFileName: string;
  aCollection: TImageCollection; aIndex: Integer): Boolean;
var
  lLines: TArray<string>;
  lFirst, lLast, lFound, lDepth: Integer;
  lLine: string;
  lInput: TBytesStream;
  lBinary: TMemoryStream;
begin
  lLines := TFile.ReadAllLines(aFileName);
  lFirst := -1;
  lLast := -1;
  lFound := -1;
  lDepth := 0;
  for var i := 0 to High(lLines) do
    if lLines[i].Contains(': TImageCollection') then
    begin
      Inc(lFound);
      if lFound = aIndex then
      begin
        lFirst := i;
        lDepth := 1;
      end;
    end else if lFirst >= 0 then
    begin
      // items open with "item" and close with "end" or "end>"; the collection closes with "end"
      lLine := lLines[i].Replace(' ', '').Replace(#9, '');
      if (lLine = 'item') or lLine.StartsWith('item[') then
        Inc(lDepth)
      else if (lLine = 'end') or lLine.StartsWith('end>') then
        Dec(lDepth);
      if lDepth = 0 then
      begin
        lLast := i;
        Break;
      end;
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

// a square (red by default) from 2 to 14 in a 16x16 view box
procedure TImageCollectionTransferTests.WriteSvgMaster(const aFileName, aColor: string);
begin
  TFile.WriteAllText(TPath.Combine(fDir, aFileName), '<svg xmlns="http://www.w3.org/2000/svg" width="16" ' +
    'height="16" viewBox="0 0 16 16"><rect x="2" y="2" width="12" height="12" fill="' + aColor + '"/></svg>');
end;

// the caller frees the result
function TImageCollectionTransferTests.RunImport(const aOptions: TImageImportOptions;
  const aInput: string): TImageCollectionImporter;
begin
  Result := TImageCollectionImporter.Create(aOptions);
  Result.AddInput(aInput);
  Result.Execute;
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

procedure TImageCollectionTransferTests.ExcludeMasksLeaveMatchingDfmsOutOfTheExport;
var
  lExporter: TImageCollectionExporter;
begin
  // a generated module (here Shared.dfm) is not part of the image map of the forms
  WriteDfm('Form.dfm', CollectionText('FormImages', ['save'], [MakePng(16, 16, $FF102030)]));
  WriteDfm('Shared.dfm', CollectionText('SharedImages', ['print', 'mail'], [MakePng(16, 16, $FF405060),
    MakePng(16, 16, $FF708090)]));
  lExporter := TImageCollectionExporter.Create(fDir);
  try
    lExporter.ExcludeMasks := ['shared.dfm'];
    lExporter.AddInput(fDir);
    lExporter.Execute;
    Assert.AreEqual(0, lExporter.ErrorCount, lExporter.Messages.Text);
    Assert.AreEqual(1, lExporter.DfmCount);
    Assert.AreEqual(1, lExporter.SourceCount);
    Assert.AreEqual(1, lExporter.Images.Count);
    Assert.DoesNotContain(lExporter.BuildManifestCsv, 'Shared.dfm');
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
    // the item is missing in Miss.dfm, and the row matched nothing at all
    Assert.AreEqual(2, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.Contains(lImporter.Messages.Text, 'no collection item "nosuchitem"');
    Assert.Contains(lImporter.Messages.Text, '(nosuchitem) matched no collection item');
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

procedure TImageCollectionTransferTests.MisspelledRowBlocksEveryWrite;
var
  lFile: string;
  lBefore: TBytes;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('Spell.dfm', CollectionText('SpellImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  lBefore := TFile.ReadAllBytes(lFile);
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10 +
    'prnit,print.svg'#13#10), True), lFile);
  try
    Assert.AreEqual(1, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.Contains(lImporter.Messages.Text, '(prnit) matched no collection item');
    Assert.Contains(lImporter.Messages.Text, 'nothing written');
    Assert.AreEqual(0, lImporter.ChangedFiles.Count);
    Assert.AreEqual(0, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'nothing may be written');
end;

procedure TImageCollectionTransferTests.HashOfTheLargerSourceSelectsTheItem;
var
  lFile, lHash: string;
  lExporter: TImageCollectionExporter;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
begin
  lFile := WriteDfm('Multi.dfm', CollectionText('MultiImages', ['print'], [MakePng(16, 16, $FF00FF00)],
    MakePng(32, 32, $FF0000FF)));
  lExporter := TImageCollectionExporter.Create(fDir);
  try
    lExporter.AddInput(lFile);
    lExporter.Execute;
    Assert.AreEqual(2, lExporter.Images.Count);
    Assert.AreEqual(32, lExporter.Images[1].Width);
    lHash := lExporter.Images[1].Hash;
  finally
    lExporter.Free;
  end;
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'hash:' + lHash + ',print.svg'#13#10),
    True), lFile);
  try
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  lCollection := TImageCollection.Create(nil);
  try
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection));
    // the design size still comes from the smallest source
    Assert.AreEqual(6, lCollection.Images[0].SourceImages.Count);
    Assert.AreEqual(16, lCollection.Images[0].SourceImages[0].Image.Width);
  finally
    lCollection.Free;
  end;
end;

procedure TImageCollectionTransferTests.RowsWithDifferentMastersForOneItemAreRejected;
var
  lFile: string;
  lPng, lBefore, lPixels: TBytes;
  lWidth, lHeight: Integer;
  lImporter: TImageCollectionImporter;
begin
  lPng := MakePng(16, 16, $FF00FF00);
  Assert.IsTrue(DecodeImagePixels(lPng, lWidth, lHeight, lPixels));
  lFile := WriteDfm('Conflict.dfm', CollectionText('ConflictImages', ['print'], [lPng]));
  lBefore := TFile.ReadAllBytes(lFile);
  WriteSvgMaster('print.svg');
  WriteSvgMaster('other.svg', '#0000ff');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10'hash:' +
    ImagePixelHash(lWidth, lHeight, lPixels) + ',other.svg'#13#10), True), lFile);
  try
    Assert.AreEqual(1, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.Contains(lImporter.Messages.Text, 'name different masters');
    Assert.AreEqual(0, lImporter.ChangedFiles.Count);
  finally
    lImporter.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'the DFM must stay unchanged');
end;

procedure TImageCollectionTransferTests.SecondCollectionKeepsItsHeaderAndTheFirstStaysUnchanged;
var
  lFile, lSecond: string;
  lOriginal, lUpdated: TArray<string>;
  lHeader: Integer;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
begin
  // a descendant form writes the child position after the class name
  lSecond := CollectionText('SecondImages', ['print'], [MakePng(16, 16, $FF0000FF)]).Replace(
    'object SecondImages: TImageCollection', 'object SecondImages: TImageCollection [1]');
  lFile := WriteDfm('Two.dfm', CollectionText('FirstImages', ['keep'], [MakePng(16, 16, $FF00FF00)]), lSecond);
  lOriginal := TFile.ReadAllLines(lFile);
  lHeader := -1;
  for var i := 0 to High(lOriginal) do
    if lOriginal[i].Contains('object SecondImages') then
      lHeader := i;
  Assert.IsTrue(lHeader > 0);
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
  try
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  lUpdated := TFile.ReadAllLines(lFile);
  // everything up to and including the second header is unchanged, the first collection too
  for var i := 0 to lHeader do
    Assert.AreEqual(lOriginal[i], lUpdated[i]);
  Assert.AreEqual('  object SecondImages: TImageCollection [1]', lUpdated[lHeader]);
  for var i := 1 to 5 do
    Assert.AreEqual(lOriginal[High(lOriginal) - i + 1], lUpdated[High(lUpdated) - i + 1]);
  lCollection := TImageCollection.Create(nil);
  try
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection, 1));
    Assert.AreEqual('print', lCollection.Images[0].Name);
    Assert.AreEqual(6, lCollection.Images[0].SourceImages.Count);
  finally
    lCollection.Free;
  end;
end;

procedure TImageCollectionTransferTests.SizesReplaceTheScalesOfTheDesignSize;
const
  cSizes: array [0 .. 3] of Integer = (16, 24, 64, 96);
var
  lFile: string;
  lOptions: TImageImportOptions;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
  lItem: TImageCollectionItem;
begin
  lFile := WriteDfm('Sizes.dfm', CollectionText('SizeImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  WriteSvgMaster('print.svg');
  lOptions := ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True);
  lOptions.Sizes := [96, 16, 64, 24];
  lImporter := RunImport(lOptions, lFile);
  try
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  lCollection := TImageCollection.Create(nil);
  try
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection));
    lItem := lCollection.Images[0];
    // the sources come in ascending size, as TImageCollection picks the first one large enough
    Assert.AreEqual(Length(cSizes), lItem.SourceImages.Count);
    for var i := 0 to High(cSizes) do
    begin
      Assert.AreEqual(cSizes[i], lItem.SourceImages[i].Image.Width);
      Assert.AreEqual(cSizes[i], lItem.SourceImages[i].Image.Height);
    end;
  finally
    lCollection.Free;
  end;
end;

procedure TImageCollectionTransferTests.CollectionOptionLeavesOtherCollectionsWithTheSameItemNames;
var
  lFile: string;
  lOptions: TImageImportOptions;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
begin
  // a light and a dark collection with the same item names in one DFM: each gets its own master set
  lFile := WriteDfm('LightDark.dfm', CollectionText('icLight', ['print'], [MakePng(16, 16, $FF00FF00)]),
    CollectionText('icDark', ['print'], [MakePng(16, 16, $FF00FF00)]));
  WriteSvgMaster('print.svg', 'red');
  WriteSvgMaster('print.dark.svg', 'blue');
  lOptions := ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True);
  lOptions.Collections := ['icDark'];
  lOptions.Variant := 'dark';
  lImporter := RunImport(lOptions, lFile);
  try
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  lCollection := TImageCollection.Create(nil);
  try
    // the light collection keeps its one green source
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection, 0));
    Assert.AreEqual(1, lCollection.Images[0].SourceImages.Count);
    Assert.AreEqual(Cardinal($FF00FF00), PixelAt(SourceBytes(lCollection.Images[0], 0), 8, 8));
  finally
    lCollection.Free;
  end;
  lCollection := TImageCollection.Create(nil);
  try
    // the dark one got the blue master in six sizes
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection, 1));
    Assert.AreEqual(6, lCollection.Images[0].SourceImages.Count);
    Assert.AreEqual(Cardinal($FF0000FF), PixelAt(SourceBytes(lCollection.Images[0], 0), 8, 8));
  finally
    lCollection.Free;
  end;
end;

procedure TImageCollectionTransferTests.VariantSelectsTheDarkMaster;
var
  lFile: string;
  lOptions: TImageImportOptions;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
begin
  lFile := WriteDfm('Dark.dfm', CollectionText('DarkImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  WriteSvgMaster('print.svg');
  WriteSvgMaster('print.dark.svg', '#0000ff');
  lOptions := ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True);
  lOptions.Variant := 'dark';
  lImporter := RunImport(lOptions, lFile);
  try
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
  finally
    lImporter.Free;
  end;
  lCollection := TImageCollection.Create(nil);
  try
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection));
    Assert.AreEqual(Cardinal($FF0000FF), PixelAt(SourceBytes(lCollection.Images[0], 0), 8, 8));
  finally
    lCollection.Free;
  end;
end;

// imports into a DFM with a non-ASCII caption and checks that encoding, preamble, line breaks and every line
// outside the collection stay as they were
procedure TImageCollectionTransferTests.CheckKeepsEncodingAndLines(aEncoding: TEncoding; const aLineBreak: string);
var
  lFile, lCaption, lBeforeText, lAfterText, lHead, lTail: string;
  lBefore, lAfter, lPreamble: TBytes;
  lImporter: TImageCollectionImporter;
begin
  lCaption := 'Pr' + #$00FC + 'fung';
  lFile := WriteDfm('Enc.dfm', CollectionText('EncImages', ['print'], [MakePng(16, 16, $FF00FF00)]), '', aEncoding,
    aLineBreak, lCaption);
  lBefore := TFile.ReadAllBytes(lFile);
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
  try
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  lAfter := TFile.ReadAllBytes(lFile);
  lPreamble := aEncoding.GetPreamble;
  Assert.IsTrue(SameBytes(Copy(lAfter, 0, Length(lPreamble)), lPreamble), 'preamble');
  lBeforeText := aEncoding.GetString(lBefore, Length(lPreamble), Length(lBefore) - Length(lPreamble));
  lAfterText := aEncoding.GetString(lAfter, Length(lPreamble), Length(lAfter) - Length(lPreamble));
  if aLineBreak = #10 then
    Assert.AreEqual(0, Pos(#13, lAfterText), 'no CR in an LF file')
  else
    Assert.AreEqual(0, Pos(#10, lAfterText.Replace(#13#10, '')), 'no bare LF in a CRLF file');
  lHead := Copy(lBeforeText, 1, Pos('  object EncImages', lBeforeText) - 1);
  lTail := Copy(lBeforeText, Pos('  object ButtonAfter', lBeforeText), MaxInt);
  Assert.Contains(lHead, lCaption);
  Assert.IsTrue(lAfterText.StartsWith(lHead), 'the text before the collection is unchanged');
  Assert.IsTrue(lAfterText.EndsWith(lTail), 'the text after the collection is unchanged');
  Assert.AreNotEqual(lBeforeText, lAfterText);
end;

procedure TImageCollectionTransferTests.Utf8BomAndLfStayAsTheyWere;
begin
  CheckKeepsEncodingAndLines(TEncoding.UTF8, #10);
end;

procedure TImageCollectionTransferTests.AnsiTextWithUmlautsStaysAsItWas;
begin
  CheckKeepsEncodingAndLines(TEncoding.ANSI, #13#10);
end;

procedure TImageCollectionTransferTests.ClosingEndWithTrailingBlanksIsFound;
begin
  CheckBlockEndIsFound('  end'#13#10'  object ButtonAfter', '  end   '#13#10'  object ButtonAfter');
end;

procedure TImageCollectionTransferTests.ClosingEndWithOtherIndentKeepsTheNextComponent;
begin
  // the collection's end and the following button are indented deeper than the collection header
  CheckBlockEndIsFound('  end'#13#10'  object ButtonAfter: TButton'#13#10'    Left = 8'#13#10 +
    '    Caption = ''After'''#13#10'  end'#13#10'end', '    end'#13#10'    object ButtonAfter: TButton'#13#10 +
    '      Left = 8'#13#10'      Caption = ''After'''#13#10'  end'#13#10'end');
end;

procedure TImageCollectionTransferTests.TabIndentedDfmIsImported;
begin
  CheckBlockEndIsFound(#13#10'  ', #13#10#9);
end;

// imports into a DFM whose text got aOld replaced by aNew; the collection must be updated and the button after
// it must survive
procedure TImageCollectionTransferTests.CheckBlockEndIsFound(const aOld, aNew: string; aEncoding: TEncoding);
var
  lFile, lText: string;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
begin
  if aEncoding = nil then
    aEncoding := TEncoding.ANSI;
  lFile := WriteDfm('Blanks.dfm', CollectionText('BlankImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  lText := TFile.ReadAllText(lFile);
  Assert.Contains(lText, aOld);
  TFile.WriteAllText(lFile, lText.Replace(aOld, aNew), aEncoding);
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
  try
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  // the block ends at its own "end", so the following button is still there
  lText := TFile.ReadAllText(lFile);
  Assert.Contains(lText, 'object ButtonAfter: TButton', 'the button after the collection is kept');
  Assert.Contains(lText, 'Caption = ''After''', 'the button after the collection is kept');
  lCollection := TImageCollection.Create(nil);
  try
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection));
    Assert.AreEqual(6, lCollection.Images[0].SourceImages.Count);
  finally
    lCollection.Free;
  end;
end;

procedure TImageCollectionTransferTests.BlockWithoutEndIsReported;
var
  lFile: string;
  lExporter: TImageCollectionExporter;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('NoEnd.dfm', CollectionText('NoEndImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  TFile.WriteAllText(lFile, TFile.ReadAllText(lFile).Replace('  end'#13#10'  object ButtonAfter',
    '  object ButtonAfter'), TEncoding.ANSI);
  lExporter := TImageCollectionExporter.Create(fDir);
  try
    lExporter.AddInput(lFile);
    lExporter.Execute;
    Assert.AreEqual(1, lExporter.ErrorCount, lExporter.Messages.Text);
    Assert.Contains(lExporter.Messages.Text, 'the DFM does not parse');
  finally
    lExporter.Free;
  end;
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
  try
    Assert.Contains(lImporter.Messages.Text, 'the DFM does not parse');
    Assert.AreEqual(0, lImporter.ChangedFiles.Count);
  finally
    lImporter.Free;
  end;
end;

procedure TImageCollectionTransferTests.CollectionWithEventHandlerIsReportedAndKept;
var
  lFile: string;
  lBefore: TBytes;
  lExporter: TImageCollectionExporter;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('Event.dfm', CollectionText('EventImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  TFile.WriteAllText(lFile, TFile.ReadAllText(lFile).Replace('  object EventImages: TImageCollection'#13#10,
    '  object EventImages: TImageCollection'#13#10'    OnDraw = EventImagesDraw'#13#10), TEncoding.ANSI);
  lBefore := TFile.ReadAllBytes(lFile);
  lExporter := TImageCollectionExporter.Create(fDir);
  try
    lExporter.AddInput(lFile);
    lExporter.Execute;
    Assert.AreEqual(1, lExporter.ErrorCount, lExporter.Messages.Text);
    Assert.AreEqual(0, lExporter.Images.Count);
  finally
    lExporter.Free;
  end;
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
  try
    Assert.IsTrue(lImporter.ErrorCount > 0, lImporter.Messages.Text);
    Assert.AreEqual(0, lImporter.ChangedFiles.Count);
  finally
    lImporter.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'the DFM must stay unchanged');
end;

procedure TImageCollectionTransferTests.SpacedListEndIsRead;
begin
  CheckBlockEndIsFound('end>', 'end >');
end;

procedure TImageCollectionTransferTests.ItemOrderModifierIsRead;
begin
  CheckBlockEndIsFound('item'#13#10, 'item [0]'#13#10);
end;

procedure TImageCollectionTransferTests.DottedComponentReferenceIsRead;
begin
  // as in an action list whose Images point into another form: Images = BasicMasterView.BasicImages
  CheckBlockEndIsFound('    Caption = ''Before''', '    Caption = ''Before'''#13#10'    Images = OtherForm.Images');
end;

procedure TImageCollectionTransferTests.ItemOrderModifierWithoutBlankIsRead;
begin
  CheckBlockEndIsFound('item'#13#10, 'item[0]'#13#10);
end;

procedure TImageCollectionTransferTests.NonAsciiIdentifierInAnsiDfmIsRead;
begin
  // Delphi identifiers may contain letters such as O-umlaut (#$00D6); the tokenizer must read them as one identifier
  CheckBlockEndIsFound('    Caption = ''Before''', '    Caption = ''Before'''#13#10'    OnClick = Btn'#$00D6'ffnenClick');
end;

procedure TImageCollectionTransferTests.NonAsciiIdentifierInUtf8DfmIsRead;
begin
  CheckBlockEndIsFound('    Caption = ''Before''', '    Caption = ''Before'''#13#10'    OnClick = Btn'#$00D6'ffnenClick',
    TEncoding.UTF8);
end;

procedure TImageCollectionTransferTests.CollectionAsRootOfTheDfmIsImported;
var
  lFile: string;
  lImporter: TImageCollectionImporter;
  lCollection: TImageCollection;
begin
  // the collection header is on line 1, where the parser's position includes the UTF-8 preamble
  lFile := TPath.Combine(fDir, 'Root.dfm');
  TFile.WriteAllText(lFile, CollectionText('RootImages', ['print'], [MakePng(16, 16, $FF00FF00)]).Replace(#10, #13#10) +
    #13#10, TEncoding.ANSI);
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
  try
    Assert.AreEqual(0, lImporter.ErrorCount, lImporter.Messages.Text);
    Assert.AreEqual(1, lImporter.UpdatedItemCount);
  finally
    lImporter.Free;
  end;
  lCollection := TImageCollection.Create(nil);
  try
    Assert.IsTrue(LoadCollectionFromDfm(lFile, lCollection));
    Assert.AreEqual(6, lCollection.Images[0].SourceImages.Count);
  finally
    lCollection.Free;
  end;
end;

procedure TImageCollectionTransferTests.HeaderSharingItsLineIsRejected;
begin
  // Delphi reads this, but replacing the block's lines would take the end of the button before it
  CheckBlockIsRejected('  end'#13#10'  object RejectImages', '  end object RejectImages', 'does not start its line');
end;

// exports and imports a DFM whose text got aOld replaced by aNew; both must report aExpected and change nothing
procedure TImageCollectionTransferTests.CheckBlockIsRejected(const aOld, aNew, aExpected: string);
var
  lFile, lText: string;
  lBefore: TBytes;
  lExporter: TImageCollectionExporter;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('Reject.dfm', CollectionText('RejectImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  lText := TFile.ReadAllText(lFile);
  Assert.Contains(lText, aOld);
  TFile.WriteAllText(lFile, lText.Replace(aOld, aNew), TEncoding.ANSI);
  lBefore := TFile.ReadAllBytes(lFile);
  lExporter := TImageCollectionExporter.Create(fDir);
  try
    lExporter.AddInput(lFile);
    lExporter.Execute;
    Assert.AreEqual(1, lExporter.ErrorCount, lExporter.Messages.Text);
    Assert.Contains(lExporter.Messages.Text, aExpected);
    Assert.AreEqual(0, lExporter.Images.Count);
  finally
    lExporter.Free;
  end;
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
  try
    Assert.Contains(lImporter.Messages.Text, aExpected);
    Assert.AreEqual(0, lImporter.ChangedFiles.Count);
  finally
    lImporter.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'the DFM must stay unchanged');
end;

procedure TImageCollectionTransferTests.EndSharingItsLineWithTheNextComponentIsRejected;
begin
  // Delphi reads this, but replacing the block's lines would take the button's header with it
  CheckBlockIsRejected('  end'#13#10'  object ButtonAfter', '  end object ButtonAfter', 'does not end its line');
end;

procedure TImageCollectionTransferTests.CollectionWithAComponentInsideIsRejected;
begin
  CheckBlockIsRejected('  end'#13#10'  object ButtonAfter', '    object Inner: TButton'#13#10'    end'#13#10 +
    '  end'#13#10'  object ButtonAfter', 'contains components');
end;

procedure TImageCollectionTransferTests.InheritedBlockWithImagesOnTwoLinesIsRejected;
var
  lFile, lText: string;
  lBefore: TBytes;
  lExporter: TImageCollectionExporter;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('Inh.dfm', CollectionText('InhImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  lText := TFile.ReadAllText(lFile).Replace('object InhImages', 'inherited InhImages').Replace('Images = <',
    'Images'#13#10'      = <');
  TFile.WriteAllText(lFile, lText, TEncoding.ANSI);
  lBefore := TFile.ReadAllBytes(lFile);
  lExporter := TImageCollectionExporter.Create(fDir);
  try
    lExporter.AddInput(lFile);
    lExporter.Execute;
    Assert.AreEqual(1, lExporter.ErrorCount, lExporter.Messages.Text);
    Assert.Contains(lExporter.Messages.Text, 'images of its own');
  finally
    lExporter.Free;
  end;
  WriteSvgMaster('print.svg');
  lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
  try
    Assert.Contains(lImporter.Messages.Text, 'images of its own');
    Assert.AreEqual(0, lImporter.ChangedFiles.Count);
  finally
    lImporter.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'the DFM must stay unchanged');
end;

procedure TImageCollectionTransferTests.ReadOnlyDfmIsReportedAndNotCounted;
var
  lFile: string;
  lBefore: TBytes;
  lImporter: TImageCollectionImporter;
begin
  lFile := WriteDfm('ReadOnly.dfm', CollectionText('ReadOnlyImages', ['print'], [MakePng(16, 16, $FF00FF00)]));
  lBefore := TFile.ReadAllBytes(lFile);
  WriteSvgMaster('print.svg');
  TFile.SetAttributes(lFile, TFile.GetAttributes(lFile) + [TFileAttribute.faReadOnly]);
  try
    lImporter := RunImport(ImportOptions(WriteMapping('item,master'#13#10'print,print.svg'#13#10), True), lFile);
    try
      Assert.AreEqual(1, lImporter.ErrorCount, lImporter.Messages.Text);
      Assert.Contains(lImporter.Messages.Text, 'cannot replace the file');
      Assert.AreEqual(0, lImporter.ChangedFiles.Count);
      Assert.AreEqual(0, lImporter.UpdatedItemCount);
      Assert.AreEqual(0, Length(TDirectory.GetFiles(fDir, '*.icimp.tmp')), 'the temporary file is removed');
    finally
      lImporter.Free;
    end;
  finally
    TFile.SetAttributes(lFile, TFile.GetAttributes(lFile) - [TFileAttribute.faReadOnly]);
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(lFile), lBefore), 'the DFM must stay unchanged');
end;

initialization
  TDUnitX.RegisterTestFixture(TImageCollectionTransferTests);

end.
