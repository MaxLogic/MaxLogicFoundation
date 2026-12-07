unit MaxLogic.Vcl.ImageListConverter.Tests;

{$I fpc_delphimode.inc}

interface

uses
  System.Classes, System.SysUtils,
  DUnitX.TestFramework,
  MaxLogic.Vcl.ImageListConverter;

type
  [TestFixture]
  TImageListConverterTests = class
  private
    fWorkDir: string;
    function FixtureDir: string;
    function WorkFile(const aName: string): string;
    function RunConverter(aApply: Boolean; aAllowUnknownRefs: Boolean = False): TImageListConverter;
    function FindFileResult(aConverter: TImageListConverter; const aFileName: string): TImageListFileResult;
    function FindFinding(aConverter: TImageListConverter; const aListName: string): TImageListFinding;
    function ExtractObjectBlock(const aDfmText, aObjectName: string): string;
    function SnapshotFolder: TStringList;
    function RunGlyphConverter(aApply: Boolean; aConvertLists: Boolean = False): TImageListConverter;
    function DfmText(aResult: TImageListFileResult): string;
    function ImageDir: string;
    procedure WriteImageForm(const aBlocks, aMembers, aImplementation: string);
    function RunImageConverter(aApply: Boolean; const aForced: TArray<string> = nil): TImageListConverter;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure ForcedGlyphsOverrideOnlyCodeFindings;
    [Test]
    procedure AlphaListKeepsAlphaAndRendersWithinRounding;
    [Test]
    procedure MaskedListTurnsMaskIntoAlpha;
    [Test]
    procedure IndexOrderIsPreservedForTwelveImages;
    [Test]
    procedure ListMutatedInCodeIsSkipped;
    [Test]
    procedure ListPassedToImageListParameterIsSkipped;
    [Test]
    procedure StrictImageListReferenceIsSkipped;
    [Test]
    procedure UnknownReferenceIsReportedAndSkipped;
    [Test]
    procedure UnknownReferenceConvertsWithAllowOption;
    [Test]
    procedure DataModuleListUsedElsewhereIsSkipped;
    [Test]
    procedure OtherImageListClassIsReportedNotConverted;
    [Test]
    procedure PasFieldAndUsesAreUpdated;
    [Test]
    procedure DfmOutsideConvertedBlockIsUnchanged;
    [Test]
    procedure DryRunWritesNothing;
    [Test]
    procedure KnownPropertyTypesAreVerifiedByRtti;
    [Test]
    procedure GlyphsMoveIntoOneVirtualListPerSize;
    [Test]
    procedure ConvertedButtonsDrawLikeTheOriginal;
    [Test]
    procedure GlyphFieldsAndUsesAreInserted;
    [Test]
    procedure GlyphFormWithConditionalHeaderConverts;
    [Test]
    procedure GlyphReferencesOutsideTheFormAreFound;
    [Test]
    procedure UsesInsideConditionalsAreLeftAlone;
    [Test]
    procedure ButtonStatesDrawLikeTheOriginal;
    [Test]
    procedure GlyphSkipRulesAreReported;
    [Test]
    procedure GlyphChangedThroughCastBlocksTheForm;
    [Test]
    procedure GlyphWaitsWhileTheFileConvertsImageLists;
    [Test]
    procedure GlyphsAreIgnoredByDefault;
    [Test]
    procedure ActionButtonsShareTheActionImageList;
    [Test]
    procedure ActionButtonsDrawLikeTheOriginal;
    [Test]
    procedure ButtonImageNameResolvesInTheActionList;
    [Test]
    procedure ActionListWithoutImageNamesIsSkipped;
    [Test]
    procedure ActionImageSetInCodeIsSkipped;
    [Test]
    procedure ExistingTwinIsReusedOnlyWhenItFitsOneList;
    [Test]
    procedure TransparentBitmapKeyColourBecomesAlpha;
    [Test]
    procedure PngPictureKeepsItsAlpha;
    [Test]
    procedure PngGammaIsAppliedLikeTheImage;
    [Test]
    procedure JpegPictureStaysOpaque;
    [Test]
    procedure JvGifTransparentIndexBecomesAlpha;
    [Test]
    procedure AutoSizeImageGetsThePictureBounds;
    [Test]
    procedure CenteredImageKeepsCenter;
    [Test]
    procedure StretchedImageIsNotACandidate;
    [Test]
    procedure PictureUsedInCodeIsSkipped;
    [Test]
    procedure HarmlessCodeUseStillConverts;
    [Test]
    procedure ForcedImageConvertsDespiteCodeUse;
    [Test]
    procedure EventSenderCastIsSkipped;
    [Test]
    procedure UnsupportedImagePropertyIsSkipped;
    [Test]
    procedure ProportionalShrinkIsSkipped;
    [Test]
    procedure AnimatedGifIsSkipped;
    [Test]
    procedure RedeclaredTFormDoesNotHideTheVclBase;
    [Test]
    procedure ImagePassedToCastingHandlerIsSkipped;
    [Test]
    procedure ProportionalImageMustKeepItsSize;
    [Test]
    procedure ImageOutsideItsParentIsStillCompared;
    [Test]
    procedure ColourKeyPngWithoutVisiblePixelsIsConverted;
    [Test]
    procedure InterposerTFormKeepsTheInheritance;
    [Test]
    procedure AutoSizeFollowsAlign;
    [Test]
    procedure ListGlyphAndImageOfOneFileConvertInTurn;
    [Test]
    procedure ImagePasFieldAndUsesAreUpdated;
    [Test]
    procedure SecondImageRunChangesNothing;
  end;

implementation

uses
  System.IOUtils, System.Math, System.StrUtils, System.ZLib,
  Winapi.Windows,
  Vcl.ActnList, Vcl.Buttons, Vcl.Controls, Vcl.Forms, Vcl.Graphics, Vcl.ImageCollection, Vcl.Imaging.GIFImg,
  Vcl.Imaging.jpeg, Vcl.Imaging.pngimage, Vcl.VirtualImageList;

const
  cFixtureFolder = 'fixtures\ImageListConverter';
  // alpha pattern used by the generator of AlphaForm.dfm: alpha = cAlphas[(x + y + index) mod 8]
  cAlphas: array [0 .. 7] of Byte = (0, 1, 64, 127, 128, 200, 254, 255);

{ TImageListConverterTests }

procedure TImageListConverterTests.Setup;
begin
  fWorkDir := TPath.Combine(TPath.GetTempPath, 'MaxLogic.ImageListConverter.Tests.' +
    TGUID.NewGuid.ToString.Trim(['{', '}']));
  TDirectory.CreateDirectory(fWorkDir);
  for var lFile in TDirectory.GetFiles(FixtureDir) do
    TFile.Copy(lFile, TPath.Combine(fWorkDir, ExtractFileName(lFile)));
end;

procedure TImageListConverterTests.TearDown;
begin
  if (fWorkDir <> '') and TDirectory.Exists(fWorkDir) then
    TDirectory.Delete(fWorkDir, True);
end;

function TImageListConverterTests.FixtureDir: string;
var
  lDir: string;
begin
  lDir := ExtractFilePath(ParamStr(0));
  for var i := 0 to 4 do
  begin
    Result := TPath.Combine(lDir, cFixtureFolder);
    if TDirectory.Exists(Result) then
      Exit;
    lDir := ExtractFilePath(ExcludeTrailingPathDelimiter(lDir));
  end;
  raise Exception.Create('fixture folder not found: ' + cFixtureFolder);
end;

function TImageListConverterTests.WorkFile(const aName: string): string;
begin
  Result := TPath.Combine(fWorkDir, aName);
end;

function TImageListConverterTests.RunConverter(aApply, aAllowUnknownRefs: Boolean): TImageListConverter;
var
  lOptions: TImageListConverterOptions;
begin
  lOptions := TImageListConverterOptions.Default;
  lOptions.Apply := aApply;
  lOptions.AllowUnknownRefs := aAllowUnknownRefs;
  Result := TImageListConverter.Create(lOptions);
  try
    Result.AddInput(fWorkDir);
    Result.Execute;
  except
    Result.Free;
    raise;
  end;
end;

function TImageListConverterTests.FindFileResult(aConverter: TImageListConverter;
  const aFileName: string): TImageListFileResult;
begin
  for var lResult in aConverter.Results do
    if SameText(ExtractFileName(lResult.DfmFile), aFileName) then
      Exit(lResult);
  raise Exception.Create('no result for ' + aFileName);
end;

function TImageListConverterTests.FindFinding(aConverter: TImageListConverter;
  const aListName: string): TImageListFinding;
begin
  for var lResult in aConverter.Results do
    for var lFinding in lResult.Findings do
      if SameText(lFinding.ListName, aListName) then
        Exit(lFinding);
  raise Exception.Create('no finding for ' + aListName);
end;

function TImageListConverterTests.ExtractObjectBlock(const aDfmText, aObjectName: string): string;
var
  lLines: TStringList;
  lStart: Integer;
  lIndent: string;
begin
  Result := '';
  lLines := TStringList.Create;
  try
    lLines.Text := aDfmText;
    lStart := -1;
    for var i := 0 to lLines.Count - 1 do
      if StartsText('object ' + aObjectName + ':', TrimLeft(lLines[i])) then
      begin
        lStart := i;
        Break;
      end;
    if lStart < 0 then
      raise Exception.Create('object not found: ' + aObjectName);
    lIndent := Copy(lLines[lStart], 1, Length(lLines[lStart]) - Length(TrimLeft(lLines[lStart])));
    for var i := lStart to lLines.Count - 1 do
    begin
      Result := Result + lLines[i] + sLineBreak;
      if (i > lStart) and (lLines[i] = lIndent + 'end') then
        Break;
    end;
  finally
    lLines.Free;
  end;
end;

function TImageListConverterTests.SnapshotFolder: TStringList;
var
  lBytes: TBytes;
begin
  Result := TStringList.Create;
  Result.Sorted := True;
  for var lFile in TDirectory.GetFiles(fWorkDir) do
  begin
    lBytes := TFile.ReadAllBytes(lFile);
    Result.Add(ExtractFileName(lFile) + '=' + TEncoding.ANSI.GetString(lBytes) + '|' +
      IntToStr(Length(lBytes)) + '|' + DateTimeToStr(TFile.GetLastWriteTime(lFile)));
  end;
end;

function LoadCollectionFromBlock(const aBlock: string): TImageCollection;
var
  lInput: TStringStream;
  lBinary: TMemoryStream;
begin
  Result := TImageCollection.Create(nil);
  lInput := TStringStream.Create(aBlock, TEncoding.UTF8);
  lBinary := TMemoryStream.Create;
  try
    ObjectTextToBinary(lInput, lBinary);
    lBinary.Position := 0;
    lBinary.ReadComponent(Result);
  finally
    lBinary.Free;
    lInput.Free;
  end;
end;

function LoadPng(aCollection: TImageCollection; aIndex: Integer): TPngImage;
var
  lStream: TMemoryStream;
begin
  lStream := TMemoryStream.Create;
  try
    aCollection.Images[aIndex].SourceImages[0].Image.SaveToStream(lStream);
    lStream.Position := 0;
    Result := TPngImage.Create;
    Result.LoadFromStream(lStream);
  finally
    lStream.Free;
  end;
end;

procedure TImageListConverterTests.AlphaListKeepsAlphaAndRendersWithinRounding;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
  lResult: TImageListFileResult;
  lCollection: TImageCollection;
  lPng: TPngImage;
  lText: string;
begin
  lConverter := RunConverter(False);
  try
    lFinding := FindFinding(lConverter, 'ImageList32');
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.ErrorMessage + lFinding.Details.Text);
    Assert.AreEqual('cd32Bit', lFinding.ColorDepth);
    Assert.AreEqual(3, lFinding.ImageCount);
    Assert.IsTrue((lFinding.MaxPixelDiff >= 0) and (lFinding.MaxPixelDiff <= 1),
      'rendering must match within premultiplied rounding, got ' + IntToStr(lFinding.MaxPixelDiff));
    lResult := FindFileResult(lConverter, 'AlphaForm.dfm');
    lText := TEncoding.UTF8.GetString(lResult.NewDfmBytes, 3, Length(lResult.NewDfmBytes) - 3);
  finally
    lConverter.Free;
  end;
  lCollection := LoadCollectionFromBlock(ExtractObjectBlock(lText, 'ImageList32Collection'));
  try
    Assert.AreEqual(3, lCollection.Count);
    for var i := 0 to lCollection.Count - 1 do
    begin
      lPng := LoadPng(lCollection, i);
      try
        Assert.AreEqual(COLOR_RGBALPHA, Integer(lPng.Header.ColorType), 'PNG must carry an alpha channel');
        Assert.AreEqual(16, lPng.Width);
        for var y := 0 to 15 do
          for var x := 0 to 15 do
            Assert.AreEqual(Integer(cAlphas[(x + y + i) mod 8]), Integer(lPng.AlphaScanline[y]^[x]),
              Format('alpha of image %d at (%d,%d)', [i, x, y]));
      finally
        lPng.Free;
      end;
    end;
  finally
    lCollection.Free;
  end;
end;

procedure TImageListConverterTests.MaskedListTurnsMaskIntoAlpha;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
  lCollection: TImageCollection;
  lPng: TPngImage;
  lText: string;
  lExpected: Integer;
begin
  lConverter := RunConverter(False);
  try
    lFinding := FindFinding(lConverter, 'ImageListMasked');
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.ErrorMessage + lFinding.Details.Text);
    Assert.AreEqual('cd24Bit', lFinding.ColorDepth);
    Assert.IsTrue((lFinding.MaxPixelDiff >= 0) and (lFinding.MaxPixelDiff <= 1));
    lText := TEncoding.ASCII.GetString(FindFileResult(lConverter, 'MaskedForm.dfm').NewDfmBytes);
  finally
    lConverter.Free;
  end;
  lCollection := LoadCollectionFromBlock(ExtractObjectBlock(lText, 'ImageListMaskedCollection'));
  try
    for var i := 0 to lCollection.Count - 1 do
    begin
      lPng := LoadPng(lCollection, i);
      try
        for var y := 0 to 15 do
          for var x := 0 to 15 do
          begin
            if (y < 3) and (x < 3 + (i mod 4)) then
              lExpected := 0
            else
              lExpected := 255;
            Assert.AreEqual(lExpected, Integer(lPng.AlphaScanline[y]^[x]),
              Format('alpha of image %d at (%d,%d)', [i, x, y]));
          end;
      finally
        lPng.Free;
      end;
    end;
  finally
    lCollection.Free;
  end;
end;

procedure TImageListConverterTests.IndexOrderIsPreservedForTwelveImages;
var
  lConverter: TImageListConverter;
  lCollection: TImageCollection;
  lPng: TPngImage;
  lText, lListBlock: string;
  lColor: TColor;
  lLastPos, lPos: Integer;
begin
  lConverter := RunConverter(False);
  try
    Assert.AreEqual(12, FindFinding(lConverter, 'ImageListMasked').ImageCount);
    lText := TEncoding.ASCII.GetString(FindFileResult(lConverter, 'MaskedForm.dfm').NewDfmBytes);
  finally
    lConverter.Free;
  end;
  lListBlock := ExtractObjectBlock(lText, 'ImageListMasked');
  Assert.IsTrue(ContainsText(lListBlock, 'object ImageListMasked: TVirtualImageList'));
  Assert.IsTrue(ContainsText(lListBlock, 'ImageCollection = ImageListMaskedCollection'));
  lLastPos := 0;
  for var i := 0 to 11 do
  begin
    lPos := Pos(Format('CollectionIndex = %d'#13#10'        CollectionName = ''ImageListMasked\%.3d''',
      [i, i]), lListBlock);
    Assert.IsTrue(lPos > lLastPos, Format('item %d must follow item %d', [i, i - 1]));
    lLastPos := lPos;
  end;
  lCollection := LoadCollectionFromBlock(ExtractObjectBlock(lText, 'ImageListMaskedCollection'));
  try
    Assert.AreEqual(12, lCollection.Count);
    for var i := 0 to 11 do
    begin
      lPng := LoadPng(lCollection, i);
      try
        lColor := lPng.Pixels[8, 8];
        // generator colour of image i: RGB(i * 20 + 10, 200 - i * 15, i * 7 + 50); export may add 1 level
        Assert.IsTrue(Abs(GetRValue(lColor) - (i * 20 + 10)) <= 1, Format('red of image %d', [i]));
        Assert.IsTrue(Abs(GetGValue(lColor) - (200 - i * 15)) <= 1, Format('green of image %d', [i]));
        Assert.IsTrue(Abs(GetBValue(lColor) - (i * 7 + 50)) <= 1, Format('blue of image %d', [i]));
      finally
        lPng.Free;
      end;
    end;
  finally
    lCollection.Free;
  end;
end;

procedure TImageListConverterTests.ListMutatedInCodeIsSkipped;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunConverter(False);
  try
    lFinding := FindFinding(lConverter, 'ImgMutated');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrMutatedInCode in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'SkipForm.pas(38): ImgMutated.Clear'), lFinding.Details.Text);
    Assert.AreEqual(icsConvertible, FindFinding(lConverter, 'ImgOk').Status,
      'an unrelated list in the same file still converts');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ListPassedToImageListParameterIsSkipped;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunConverter(False);
  try
    lFinding := FindFinding(lConverter, 'ImgPassed');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrPassedAsImageList in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'passed to UseList'), lFinding.Details.Text);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.StrictImageListReferenceIsSkipped;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunConverter(False);
  try
    lFinding := FindFinding(lConverter, 'ImgStrict');
    {$IF CompilerVersion >= 37.0}
    // Delphi 13 retyped TBalloonHint.Images to TCustomImageList; the RTTI check follows the compiled VCL.
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.Details.Text);
    Assert.IsFalse(isrStrictReference in lFinding.SkipReasons);
    {$ELSE}
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrStrictReference in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'TBalloonHint.Images is typed TImageList'),
      lFinding.Details.Text);
    {$IFEND}
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.UnknownReferenceIsReportedAndSkipped;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunConverter(False);
  try
    lFinding := FindFinding(lConverter, 'ImgUnknown');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrUnknownReference in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'Unknown1.Images = ImgUnknown'), lFinding.Details.Text);
    Assert.IsTrue(ContainsText(lConverter.BuildMarkdownReport, 'unknown-reference-needs-review'));
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.UnknownReferenceConvertsWithAllowOption;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunConverter(False, True);
  try
    lFinding := FindFinding(lConverter, 'ImgUnknown');
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.ErrorMessage + lFinding.Details.Text);
    Assert.IsTrue(ContainsText(lFinding.Notes.Text, 'allow-unknown-refs'), lFinding.Notes.Text);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.DataModuleListUsedElsewhereIsSkipped;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunConverter(False);
  try
    lFinding := FindFinding(lConverter, 'ImgShared');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrDataModuleShared in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'SkipHelper.pas'), lFinding.Details.Text);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.OtherImageListClassIsReportedNotConverted;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunConverter(False);
  try
    lFinding := FindFinding(lConverter, 'PngImageList1');
    Assert.AreEqual(icsNotConverted, lFinding.Status);
    Assert.AreEqual('TPngImageList', lFinding.ListClass);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.PasFieldAndUsesAreUpdated;
var
  lConverter: TImageListConverter;
  lBefore, lAfter: TBytes;
  lText: string;
begin
  lBefore := TFile.ReadAllBytes(WorkFile('AlphaForm.pas'));
  lConverter := RunConverter(True);
  try
    Assert.AreEqual(icsConverted, FindFinding(lConverter, 'ImageList32').Status);
    Assert.AreEqual(ifsWritten, FindFileResult(lConverter, 'AlphaForm.dfm').Status);
  finally
    lConverter.Free;
  end;
  lAfter := TFile.ReadAllBytes(WorkFile('AlphaForm.pas'));
  Assert.IsTrue((Length(lAfter) > 3) and (lAfter[0] = $EF) and (lAfter[1] = $BB) and (lAfter[2] = $BF),
    'UTF-8 BOM must be preserved');
  lText := TEncoding.UTF8.GetString(lAfter, 3, Length(lAfter) - 3);
  Assert.IsTrue(ContainsStr(lText, '    ImageList32Collection: TImageCollection;'#13#10 +
    '    ImageList32: TVirtualImageList;'#13#10), lText);
  Assert.IsTrue(ContainsStr(lText, 'Vcl.BaseImageCollection, Vcl.ImageCollection, Vcl.VirtualImageList'), lText);
  Assert.IsTrue(ContainsStr(lText, 'Größe'), 'non-ASCII text must survive');
  Assert.AreEqual(0, Length(StringReplace(lText, #13#10, '', [rfReplaceAll])) -
    Length(StringReplace(StringReplace(lText, #13#10, '', [rfReplaceAll]), #10, '', [rfReplaceAll])),
    'no bare LF line breaks');
  Assert.AreEqual(Length(TEncoding.UTF8.GetString(lBefore, 3, Length(lBefore) - 3)) +
    Length('    ImageList32Collection: TImageCollection;'#13#10) + Length('Virtual') +
    Length(','#13#10'  Vcl.BaseImageCollection, Vcl.ImageCollection, Vcl.VirtualImageList'), Length(lText),
    'only the field type, the collection field and the uses entries are added');
  // the second converted pair keeps its ANSI/no-BOM encoding
  lText := TFile.ReadAllText(WorkFile('MaskedForm.pas'));
  Assert.IsTrue(ContainsStr(lText, 'Vcl.Menus,'#13#10'  Vcl.BaseImageCollection, Vcl.ImageCollection, ' +
    'Vcl.VirtualImageList;') or ContainsStr(lText, 'Vcl.Menus, Vcl.BaseImageCollection'), lText);
end;

procedure TImageListConverterTests.DfmOutsideConvertedBlockIsUnchanged;
var
  lConverter: TImageListConverter;
  lBefore, lAfter: string;
  lOldBlock: string;
  lStart, lTailLength: Integer;
begin
  lBefore := TEncoding.UTF8.GetString(TFile.ReadAllBytes(WorkFile('AlphaForm.dfm')));
  lConverter := RunConverter(True);
  try
    Assert.AreEqual(ifsWritten, FindFileResult(lConverter, 'AlphaForm.dfm').Status);
  finally
    lConverter.Free;
  end;
  lAfter := TEncoding.UTF8.GetString(TFile.ReadAllBytes(WorkFile('AlphaForm.dfm')));
  lOldBlock := ExtractObjectBlock(lBefore, 'ImageList32');
  lStart := Pos('  object ImageList32: TImageList', lBefore);
  Assert.IsTrue(lStart > 0);
  lTailLength := Length(lBefore) - (lStart - 1) - Length(lOldBlock);
  Assert.AreEqual(Copy(lBefore, 1, lStart - 1), Copy(lAfter, 1, lStart - 1), 'text before the block');
  Assert.AreEqual(Copy(lBefore, Length(lBefore) - lTailLength + 1, MaxInt),
    Copy(lAfter, Length(lAfter) - lTailLength + 1, MaxInt), 'text after the block');
  Assert.IsTrue(StartsStr('  object ImageList32Collection: TImageCollection', Copy(lAfter, lStart, MaxInt)));
  Assert.IsTrue(ContainsStr(lAfter, 'Caption = ''Schöne Größe'''));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lAfter, 'ImageList32'), '    Left = 40'#13#10'    Top = 120'),
    'design position must be kept');
end;

procedure TImageListConverterTests.DryRunWritesNothing;
var
  lConverter: TImageListConverter;
  lBefore, lAfter: TStringList;
begin
  lBefore := SnapshotFolder;
  try
    lConverter := RunConverter(False);
    try
      Assert.AreEqual(ifsWouldChange, FindFileResult(lConverter, 'AlphaForm.dfm').Status);
      Assert.IsTrue(Length(FindFileResult(lConverter, 'AlphaForm.dfm').NewDfmBytes) > 0,
        'dry run keeps the converted output in memory');
      Assert.AreEqual(0, lConverter.ErrorCount);
    finally
      lConverter.Free;
    end;
    lAfter := SnapshotFolder;
    try
      Assert.AreEqual(lBefore.Text, lAfter.Text, 'dry run must not create or modify files');
    finally
      lAfter.Free;
    end;
  finally
    lBefore.Free;
  end;
end;

procedure TImageListConverterTests.KnownPropertyTypesAreVerifiedByRtti;
const
  cCompatible: array [0 .. 15] of string = ('TToolBar.Images', 'TToolBar.HotImages', 'TToolBar.DisabledImages',
    'TListView.LargeImages', 'TListView.SmallImages', 'TListView.StateImages', 'TListView.GroupHeaderImages',
    'TTreeView.Images', 'TTreeView.StateImages', 'TMainMenu.Images', 'TPopupMenu.Images', 'TMenuItem.SubMenuImages',
    'TActionList.Images', 'TPageControl.Images', 'TButton.Images', 'TActionManager.LargeDisabledImages');
var
  lDetail: string;
  lParts: TArray<string>;
begin
  for var lEntry in cCompatible do
  begin
    lParts := lEntry.Split(['.']);
    Assert.AreEqual(ircCompatible, CheckImageListPropertyType(lParts[0], lParts[1], lDetail), lEntry + ': ' +
      lDetail);
  end;
  {$IF CompilerVersion >= 37.0}
  Assert.AreEqual(ircCompatible, CheckImageListPropertyType('TBalloonHint', 'Images', lDetail), lDetail);
  {$ELSE}
  Assert.AreEqual(ircStrict, CheckImageListPropertyType('TBalloonHint', 'Images', lDetail), lDetail);
  {$IFEND}
  Assert.AreEqual(ircUnknown, CheckImageListPropertyType('TcxButton', 'Images', lDetail), lDetail);
  Assert.AreEqual(ircUnknown, CheckImageListPropertyType('TToolBar', 'NoSuchImages', lDetail), lDetail);
end;

{ Button glyphs }

const
  cGlyphButtons: array [0 .. 6] of string = ('btnOne', 'btnTwo', 'btnStrip2', 'btnStrip3', 'btn4bit', 'btnBig',
    'btnWide');
  // a colour each button's glyph paints (fixture generator), enabled and, for strips, disabled
  cGlyphColors: array [0 .. 6] of TColor = ($1E1EC8, $1E1EC8, $3C8C1E, $1464C8, $FF0000, $3CA028, $1464C8);
  cDisabledColors: array [0 .. 6] of TColor = (-1, -1, $781414, $6E1E3C, -1, -1, -1);

function TImageListConverterTests.RunGlyphConverter(aApply, aConvertLists: Boolean): TImageListConverter;
var
  lOptions: TImageListConverterOptions;
begin
  lOptions := TImageListConverterOptions.Default;
  lOptions.Apply := aApply;
  lOptions.ConvertGlyphs := True;
  lOptions.ConvertImageLists := aConvertLists;
  Result := TImageListConverter.Create(lOptions);
  try
    Result.AddInput(fWorkDir);
    Result.Execute;
  except
    Result.Free;
    raise;
  end;
end;

function TImageListConverterTests.DfmText(aResult: TImageListFileResult): string;
begin
  Result := TEncoding.UTF8.GetString(aResult.NewDfmBytes);
end;

function FindFindingIn(aResult: TImageListFileResult; const aName: string): TImageListFinding;
begin
  for var lFinding in aResult.Findings do
    if SameText(lFinding.ListName, aName) then
      Exit(lFinding);
  raise Exception.CreateFmt('no finding for %s in %s', [aName, aResult.DfmFile]);
end;

type
  // rsPressed: a TBitBtn drawn pressed; rsSelected: a TSpeedButton that is Down in a group
  TRenderState = (rsNormal, rsPressed, rsSelected);

function RenderButton(const aBlocks, aButtonName: string; aEnabled: Boolean;
  aState: TRenderState = rsNormal; const aPrepare: TProc<TForm> = nil): TBitmap;
var
  lForm: TForm;
  lInput: TStringStream;
  lBinary: TMemoryStream;
  lReader: TReader;
  lControl: TControl;
  lDraw: TDrawItemStruct;
begin
  // loads the button (and, for converted buttons, its image list) through the real streaming code onto a hidden
  // form and paints it with the VCL code that draws the glyph
  lForm := TForm.CreateNew(nil);
  try
    lInput := TStringStream.Create('object RenderHost: TForm'#13#10'  Left = 0'#13#10'  Top = 0'#13#10 +
      '  ClientHeight = 42'#13#10'  ClientWidth = 110'#13#10'  Color = clBtnFace'#13#10 + aBlocks + 'end'#13#10,
      TEncoding.UTF8);
    lBinary := TMemoryStream.Create;
    try
      ObjectTextToBinary(lInput, lBinary);
      lBinary.Position := 0;
      lReader := TReader.Create(lBinary, 4096);
      try
        lReader.ReadRootComponent(lForm);
      finally
        lReader.Free;
      end;
    finally
      lBinary.Free;
      lInput.Free;
    end;
    // aPrepare runs on the loaded form, e.g. to change actions the way the running application does
    if Assigned(aPrepare) then
      aPrepare(lForm);
    lControl := lForm.FindComponent(aButtonName) as TControl;
    lControl.SetBounds(8, 8, 90, 26);
    lControl.Enabled := aEnabled;
    if aState = rsSelected then
    begin
      (lControl as TSpeedButton).GroupIndex := 1;
      (lControl as TSpeedButton).Down := True;
    end;
    lForm.HandleNeeded;
    for var i := 0 to lForm.ControlCount - 1 do
      if lForm.Controls[i] is TWinControl then
        TWinControl(lForm.Controls[i]).HandleNeeded;
    Result := TBitmap.Create;
    try
      Result.PixelFormat := pf32bit;
      if lControl is TBitBtn then
      begin
        // PaintTo does not reach the owner drawing of TBitBtn; the VCL draws it on CN_DRAWITEM
        Result.SetSize(lControl.Width, lControl.Height);
        lDraw := Default(TDrawItemStruct);
        lDraw.CtlType := ODT_BUTTON;
        lDraw.itemAction := ODA_DRAWENTIRE;
        if not aEnabled then
          lDraw.itemState := ODS_DISABLED
        else if aState = rsPressed then
          lDraw.itemState := ODS_SELECTED;
        lDraw.hwndItem := TWinControl(lControl).Handle;
        lDraw.rcItem := lControl.ClientRect;
        // the lock keeps the VCL from freeing the bitmap's DC while the button creates its own glyph bitmaps
        Result.Canvas.Lock;
        try
          lDraw.hDC := Result.Canvas.Handle;
          lControl.Perform(CN_DRAWITEM, 0, LPARAM(@lDraw));
        finally
          Result.Canvas.Unlock;
        end;
      end else begin
        Result.SetSize(lForm.ClientWidth, lForm.ClientHeight);
        lForm.PaintTo(Result.Canvas, 0, 0);
      end;
    except
      Result.Free;
      raise;
    end;
  finally
    lForm.Free;
  end;
end;

function CompareBitmaps(aExpected, aActual: TBitmap): string;
var
  lExpected, lActual: PRGBQuad;
begin
  Result := '';
  if (aExpected.Width <> aActual.Width) or (aExpected.Height <> aActual.Height) then
    Exit('size differs');
  for var y := 0 to aExpected.Height - 1 do
  begin
    lExpected := aExpected.ScanLine[y];
    lActual := aActual.ScanLine[y];
    for var x := 0 to aExpected.Width - 1 do
    begin
      if Max(Max(Abs(lExpected.rgbRed - lActual.rgbRed), Abs(lExpected.rgbGreen - lActual.rgbGreen)),
        Abs(lExpected.rgbBlue - lActual.rgbBlue)) > 1 then
        Exit(Format('pixel (%d,%d) is %d,%d,%d instead of %d,%d,%d', [x, y, lActual.rgbRed, lActual.rgbGreen,
          lActual.rgbBlue, lExpected.rgbRed, lExpected.rgbGreen, lExpected.rgbBlue]));
      Inc(lExpected);
      Inc(lActual);
    end;
  end;
end;

function CountColor(aBitmap: TBitmap; aColor: TColor): Integer;
var
  lPixel: PRGBQuad;
begin
  Result := 0;
  for var y := 0 to aBitmap.Height - 1 do
  begin
    lPixel := aBitmap.ScanLine[y];
    for var x := 0 to aBitmap.Width - 1 do
    begin
      if (lPixel.rgbRed = GetRValue(aColor)) and (lPixel.rgbGreen = GetGValue(aColor)) and
        (lPixel.rgbBlue = GetBValue(aColor)) then
        Inc(Result);
      Inc(lPixel);
    end;
  end;
end;

procedure TImageListConverterTests.GlyphsMoveIntoOneVirtualListPerSize;
const
  cItems: array [0 .. 6] of string = ('btnOne', 'btnStrip2', 'btnStrip2_Disabled', 'btnStrip3',
    'btnStrip3_Disabled', 'btnStrip3_Pressed', 'btn4bit');
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
  lText: string;
  lCollection: TImageCollection;
  lPng: TPngImage;
  lColor: TColor;
begin
  lConverter := RunGlyphConverter(False);
  try
    for var lName in cGlyphButtons do
    begin
      lFinding := FindFinding(lConverter, lName);
      Assert.IsTrue(lFinding.IsGlyph, lName);
      Assert.AreEqual(icsConvertible, lFinding.Status, lName + ': ' + lFinding.ErrorMessage + lFinding.Details.Text);
      Assert.IsTrue((lFinding.MaxPixelDiff >= 0) and (lFinding.MaxPixelDiff <= 1),
        lName + ': max channel difference ' + IntToStr(lFinding.MaxPixelDiff));
    end;
    Assert.AreEqual('GlyphFormGlyphs16', FindFinding(lConverter, 'btnOne').TargetListName);
    Assert.AreEqual('GlyphFormGlyphs16Collection', FindFinding(lConverter, 'btnOne').CollectionName);
    Assert.AreEqual('GlyphFormGlyphs20', FindFinding(lConverter, 'btnBig').TargetListName);
    Assert.AreEqual(3, FindFinding(lConverter, 'btnStrip3').ImageCount);
    Assert.AreEqual(1, FindFinding(lConverter, 'btnWide').ImageCount,
      'without a stored NumGlyphs the streamed strip is one glyph at runtime');
    Assert.AreEqual('GlyphFormGlyphs48x16', FindFinding(lConverter, 'btnWide').TargetListName);
    Assert.AreEqual(ifsWouldChange, FindFileResult(lConverter, 'GlyphForm.dfm').Status);
    lText := DfmText(FindFileResult(lConverter, 'GlyphForm.dfm'));
  finally
    lConverter.Free;
  end;
  Assert.IsFalse(ContainsText(lText, 'Glyph.Data'), 'no legacy glyph remains');
  Assert.IsFalse(ContainsText(lText, 'NumGlyphs'), 'NumGlyphs is removed');
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnOne'),
    '    Images = GlyphFormGlyphs16'#13#10'    ImageIndex = 0'#13#10'  end'), ExtractObjectBlock(lText, 'btnOne'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnTwo'),
    '    Images = GlyphFormGlyphs16'#13#10'    ImageIndex = 0'#13#10'    TabOrder = 0'),
    'an identical glyph is stored once');
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnStrip2'),
    '    ImageIndex = 1'#13#10'    DisabledImageIndex = 2'#13#10'  end'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnStrip3'),
    '    ImageIndex = 3'#13#10'    DisabledImageIndex = 4'#13#10'    PressedImageIndex = 5'#13#10'  end'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btn4bit'), '    ImageIndex = 6'#13#10));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnBig'),
    '    Images = GlyphFormGlyphs20'#13#10'    ImageIndex = 0'#13#10));
  Assert.IsTrue(Pos('object GlyphFormGlyphs16Collection: TImageCollection', lText) > Pos('object btnBig:', lText),
    'the new components close the form');
  Assert.IsTrue(EndsStr('  end'#13#10'end'#13#10, lText));

  lCollection := LoadCollectionFromBlock(ExtractObjectBlock(lText, 'GlyphFormGlyphs16Collection'));
  try
    Assert.AreEqual(Length(cItems), lCollection.Count);
    for var i := 0 to High(cItems) do
      Assert.AreEqual(cItems[i], lCollection.Images[i].Name);
    lPng := LoadPng(lCollection, 0);
    try
      Assert.AreEqual(0, Integer(lPng.AlphaScanline[0]^[15]), 'the bottom-left colour is transparent');
      Assert.AreEqual(0, Integer(lPng.AlphaScanline[15]^[0]), 'the bottom-left colour is transparent');
      Assert.AreEqual(255, Integer(lPng.AlphaScanline[5]^[5]));
      // the image list round trip may shift a channel by one, the converter's MaxPixelDiff tolerance
      lColor := ColorToRGB(lPng.Pixels[5, 5]);
      Assert.IsTrue((Abs(GetRValue(lColor) - 200) <= 1) and (Abs(GetGValue(lColor) - 30) <= 1) and
        (Abs(GetBValue(lColor) - 30) <= 1), Format('pixel (5,5) is %d,%d,%d instead of 200,30,30',
        [GetRValue(lColor), GetGValue(lColor), GetBValue(lColor)]));
    finally
      lPng.Free;
    end;
  finally
    lCollection.Free;
  end;
end;

procedure TImageListConverterTests.ConvertedButtonsDrawLikeTheOriginal;
var
  lConverter: TImageListConverter;
  lBefore, lAfter, lLists: string;
  lOld, lNew: TBitmap;
begin
  lBefore := TFile.ReadAllText(WorkFile('GlyphForm.dfm'));
  lConverter := RunGlyphConverter(False);
  try
    lAfter := DfmText(FindFileResult(lConverter, 'GlyphForm.dfm'));
  finally
    lConverter.Free;
  end;
  lLists := '';
  for var lList in TArray<string>.Create('GlyphFormGlyphs16', 'GlyphFormGlyphs20', 'GlyphFormGlyphs48x16') do
    lLists := lLists + ExtractObjectBlock(lAfter, lList + 'Collection') + ExtractObjectBlock(lAfter, lList);
  for var i := 0 to High(cGlyphButtons) do
    for var lEnabled in [True, False] do
    begin
      // a single glyph has no disabled image; the VCL embosses it, the image list greys it out
      if not lEnabled and (cDisabledColors[i] = -1) then
        Continue;
      lOld := RenderButton(ExtractObjectBlock(lBefore, cGlyphButtons[i]), cGlyphButtons[i], lEnabled);
      try
        lNew := RenderButton(lLists + ExtractObjectBlock(lAfter, cGlyphButtons[i]), cGlyphButtons[i], lEnabled);
        try
          Assert.AreEqual('', CompareBitmaps(lOld, lNew), Format('%s (enabled: %s)', [cGlyphButtons[i],
            BoolToStr(lEnabled, True)]));
          if lEnabled then
            Assert.IsTrue(CountColor(lOld, cGlyphColors[i]) > 0, cGlyphButtons[i] + ': the glyph must be painted')
          else
            Assert.IsTrue(CountColor(lOld, cDisabledColors[i]) > 0, cGlyphButtons[i] +
              ': the disabled glyph must be painted');
        finally
          lNew.Free;
        end;
      finally
        lOld.Free;
      end;
    end;
end;

procedure TImageListConverterTests.GlyphFieldsAndUsesAreInserted;
var
  lConverter: TImageListConverter;
  lText: string;
begin
  lConverter := RunGlyphConverter(True);
  try
    Assert.AreEqual(ifsWritten, FindFileResult(lConverter, 'GlyphForm.dfm').Status);
    Assert.AreEqual(icsConverted, FindFinding(lConverter, 'btnOne').Status);
    Assert.AreEqual(icsConverted, FindFindingIn(FindFileResult(lConverter, 'GlyphSkipForm.dfm'), 'btnFine').Status,
      'skipped buttons do not block the other buttons of the form');
    Assert.AreEqual(0, lConverter.ErrorCount);
  finally
    lConverter.Free;
  end;
  lText := TFile.ReadAllText(WorkFile('GlyphForm.pas'));
  Assert.IsTrue(ContainsStr(lText, '  TGlyphForm = class(TForm)'#13#10 +
    '    GlyphFormGlyphs16Collection: TImageCollection;'#13#10'    GlyphFormGlyphs16: TVirtualImageList;'#13#10 +
    '    GlyphFormGlyphs20Collection: TImageCollection;'#13#10'    GlyphFormGlyphs20: TVirtualImageList;'#13#10 +
    '    GlyphFormGlyphs48x16Collection: TImageCollection;'#13#10'    GlyphFormGlyphs48x16: TVirtualImageList;' +
    #13#10'    btnOne: TSpeedButton;'), lText);
  Assert.IsTrue(ContainsStr(lText, 'Vcl.BaseImageCollection, Vcl.ImageCollection, Vcl.VirtualImageList'), lText);
  lText := TFile.ReadAllText(WorkFile('GlyphSkipForm.dfm'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnFine'), 'Images = GlyphSkipFormGlyphs16'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnCode'), 'Glyph.Data'), 'skipped buttons keep their glyph');
end;

procedure TImageListConverterTests.GlyphFormWithConditionalHeaderConverts;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
  lText: string;
begin
  lConverter := RunGlyphConverter(True);
  try
    Assert.AreEqual(icsConverted, FindFinding(lConverter, 'btnIfdef').Status,
      FindFinding(lConverter, 'btnIfdef').Details.Text);
    lFinding := FindFinding(lConverter, 'btnTwoBodies');
    Assert.AreEqual(icsSkipped, lFinding.Status, 'two complete declarations leave no single place for the fields');
    Assert.IsTrue(isrFieldDeclaration in lFinding.SkipReasons, lFinding.Details.Text);
    Assert.AreEqual(ifsNothingToConvert, FindFileResult(lConverter, 'GlyphTwoBodiesForm.dfm').Status);
  finally
    lConverter.Free;
  end;
  lText := TFile.ReadAllText(WorkFile('GlyphIfdefForm.pas'));
  Assert.IsTrue(ContainsStr(lText, '  TGlyphIfdefForm = class;'#13#10#13#10'  {$IFDEF USE_BASEFORM}'#13#10 +
    '  TGlyphIfdefForm = class(TBaseForm)'#13#10'  {$ELSE}'#13#10'  TGlyphIfdefForm = class(TForm)'#13#10 +
    '  {$ENDIF}'#13#10'    GlyphIfdefFormGlyphs16Collection: TImageCollection;'#13#10 +
    '    GlyphIfdefFormGlyphs16: TVirtualImageList;'#13#10'    btnIfdef: TSpeedButton;'), lText);
end;

procedure TImageListConverterTests.GlyphSkipRulesAreReported;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lFinding: TImageListFinding;
begin
  lConverter := RunGlyphConverter(False);
  try
    lResult := FindFileResult(lConverter, 'GlyphSkipForm.dfm');
    lFinding := FindFindingIn(lResult, 'btnAction');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrActionLinked in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'btnAction.Action = actDo'), lFinding.Details.Text);
    lFinding := FindFindingIn(lResult, 'btnCode');
    Assert.IsTrue(isrGlyphInCode in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'btnCode.Glyph'), lFinding.Details.Text);
    lFinding := FindFindingIn(lResult, 'btnPassed');
    Assert.IsTrue(isrPassedInCode in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'passed to UseButton'), lFinding.Details.Text);
    Assert.IsTrue(isrHasImages in FindFindingIn(lResult, 'btnImages').SkipReasons);
    lFinding := FindFindingIn(lResult, 'btnInherited');
    Assert.IsTrue(isrVisualInheritance in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'GlyphSkipChild.dfm'), lFinding.Details.Text);
    lFinding := FindFindingIn(lResult, 'btnOther');
    Assert.AreEqual(icsNotConverted, lFinding.Status);
    Assert.AreEqual('TJvSpeedButton', lFinding.ListClass);
    lFinding := FindFindingIn(lResult, 'btnFine');
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.ErrorMessage + lFinding.Details.Text);
    Assert.IsTrue(isrVisualInheritance in FindFindingIn(FindFileResult(lConverter, 'GlyphSkipChild.dfm'),
      'btnInherited').SkipReasons, 'the override itself is not converted');
    Assert.IsTrue(ContainsText(lConverter.BuildMarkdownReport, '## Button glyphs'));
    Assert.IsTrue(ContainsText(lConverter.BuildMarkdownReport, 'action-linked'));
    Assert.IsTrue(ContainsText(lConverter.BuildJsonReport, '"isGlyph": true'));
    Assert.IsTrue(ContainsText(lConverter.BuildSummaryText, 'Button glyphs (TBitBtn, TSpeedButton):'));
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.UsesInsideConditionalsAreLeftAlone;
const
  cBlock = '  {$IFDEF USE_BASEFORM}'#13#10'  , Vcl.ExtCtrls'#13#10'  {$ENDIF}'#13#10'  ;';
var
  lConverter: TImageListConverter;
  lFile, lOriginal, lText: string;
begin
  lFile := WorkFile('GlyphUsesForm.pas');
  lOriginal := TFile.ReadAllText(lFile);
  // a required unit only inside the conditional: adding it again would declare it twice, so the file fails
  TFile.WriteAllText(lFile, StringReplace(lOriginal, 'Vcl.ExtCtrls', 'Vcl.ImageCollection', []));
  lConverter := RunGlyphConverter(False);
  try
    Assert.AreEqual(ifsError, FindFileResult(lConverter, 'GlyphUsesForm.dfm').Status);
    Assert.IsTrue(ContainsText(FindFileResult(lConverter, 'GlyphUsesForm.dfm').ErrorMessage,
      'Vcl.ImageCollection is used only inside a compiler conditional'),
      FindFileResult(lConverter, 'GlyphUsesForm.dfm').ErrorMessage);
  finally
    lConverter.Free;
  end;

  // the new units go after the last unit outside the conditional, which stays unchanged
  TFile.WriteAllText(lFile, lOriginal);
  lConverter := RunGlyphConverter(True);
  try
    Assert.AreEqual(ifsWritten, FindFileResult(lConverter, 'GlyphUsesForm.dfm').Status,
      FindFileResult(lConverter, 'GlyphUsesForm.dfm').ErrorMessage);
  finally
    lConverter.Free;
  end;
  lText := TFile.ReadAllText(lFile);
  Assert.IsTrue(ContainsStr(lText, 'Vcl.Forms,'), lText);
  Assert.IsTrue(ContainsStr(lText, 'Vcl.VirtualImageList'#13#10 + cBlock), lText);
end;

procedure TImageListConverterTests.GlyphReferencesOutsideTheFormAreFound;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lFinding: TImageListFinding;

  procedure ExpectSkip(const aButton: string; aReason: TImageListSkipReason; const aDetail: string);
  begin
    lFinding := FindFindingIn(lResult, aButton);
    Assert.AreEqual(icsSkipped, lFinding.Status, aButton);
    Assert.IsTrue(aReason in lFinding.SkipReasons, aButton + ': ' + lFinding.Details.Text);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, aDetail), aButton + ': ' + lFinding.Details.Text);
  end;

begin
  lConverter := RunGlyphConverter(False);
  try
    lResult := FindFileResult(lConverter, 'GlyphReviewForm.dfm');
    ExpectSkip('btnCopy', isrGlyphInCode, 'btnCopy.CopyImage');
    ExpectSkip('btnParam', isrGlyphInCode, 'GlyphReviewUser.pas');
    ExpectSkip('btnQualifiedPass', isrPassedInCode, 'passed to UseControl');
    ExpectSkip('btnIndex', isrHasImages, 'btnIndex.ImageIndex = 2');
    ExpectSkip('btnDescendant', isrGlyphInCode, 'GlyphReviewChild.pas');
    // the same name on a parameter of another form class is not this button
    lFinding := FindFindingIn(lResult, 'btnShared');
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.ErrorMessage + lFinding.Details.Text);
    Assert.IsTrue(ContainsText(lFinding.Notes.Text, 'btnShared passed to RenderButtonImage'), lFinding.Notes.Text);
    // btnHandlerClick(btnHandler): the VCL passes the button to its own event handler anyway
    lFinding := FindFindingIn(lResult, 'btnHandler');
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.ErrorMessage + lFinding.Details.Text);
    Assert.IsTrue(ContainsText(lFinding.Notes.Text, 'passed to the event handler btnHandlerClick'),
      lFinding.Notes.Text);
    Assert.IsTrue(ContainsText(lFinding.Notes.Text, 'btnHandler passed to RenderButtonImage'), lFinding.Notes.Text);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ForcedGlyphsOverrideOnlyCodeFindings;
var
  lOptions: TImageListConverterOptions;
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lFinding: TImageListFinding;

  procedure ExpectForced(const aButton, aNote: string);
  begin
    lFinding := FindFindingIn(lResult, aButton);
    Assert.AreEqual(icsConvertible, lFinding.Status, aButton + ': ' + lFinding.Details.Text);
    Assert.IsTrue(ContainsText(lFinding.Notes.Text, 'forced: ') and ContainsText(lFinding.Notes.Text, aNote),
      aButton + ': ' + lFinding.Notes.Text);
  end;

begin
  lOptions := TImageListConverterOptions.Default;
  lOptions.ConvertGlyphs := True;
  lOptions.ConvertImageLists := False;
  lOptions.ForceGlyphs := ['GlyphReviewForm.btnQualifiedPass', 'GlyphReviewForm.btnParam',
    'glyphreviewform.BTNCOPY', 'GlyphReviewForm.btnIndex', 'GlyphSkipForm.btnAction'];
  lConverter := TImageListConverter.Create(lOptions);
  try
    lConverter.AddInput(fWorkDir);
    lConverter.Execute;
    lResult := FindFileResult(lConverter, 'GlyphReviewForm.dfm');
    ExpectForced('btnQualifiedPass', 'passed to UseControl');
    ExpectForced('btnParam', 'GlyphReviewUser.pas');
    ExpectForced('btnCopy', 'btnCopy.CopyImage');
    // only code findings can be overridden
    lFinding := FindFindingIn(lResult, 'btnIndex');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrHasImages in lFinding.SkipReasons);
    lFinding := FindFindingIn(FindFileResult(lConverter, 'GlyphSkipForm.dfm'), 'btnAction');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrActionLinked in lFinding.SkipReasons);
    // a button that is not listed keeps its skip
    lFinding := FindFindingIn(lResult, 'btnDescendant');
    Assert.AreEqual(icsSkipped, lFinding.Status);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ButtonStatesDrawLikeTheOriginal;
const
  cButtons: array [0 .. 1] of string = ('btnPress', 'btnSelect');
  cStates: array [0 .. 1] of TRenderState = (rsPressed, rsSelected);
  cStateProps: array [0 .. 1] of string = ('PressedImageIndex', 'SelectedImageIndex');
  // fixture generator: the third sub-glyph of the 3-glyph strip, the fourth of the 4-glyph strip, and the up glyph
  cStateColors: array [0 .. 1] of TColor = ($A05A0A, $961496);
  cUpColor: TColor = $1464C8;
var
  lConverter: TImageListConverter;
  lBefore, lAfter, lLists: string;
  lOld, lNew: TBitmap;
begin
  lBefore := TFile.ReadAllText(WorkFile('GlyphStateForm.dfm'));
  lConverter := RunGlyphConverter(False);
  try
    lAfter := DfmText(FindFileResult(lConverter, 'GlyphStateForm.dfm'));
  finally
    lConverter.Free;
  end;
  lLists := ExtractObjectBlock(lAfter, 'GlyphStateFormGlyphs16Collection') +
    ExtractObjectBlock(lAfter, 'GlyphStateFormGlyphs16');
  for var i := 0 to High(cButtons) do
  begin
    Assert.IsTrue(ContainsText(ExtractObjectBlock(lAfter, cButtons[i]), cStateProps[i] + ' = '),
      ExtractObjectBlock(lAfter, cButtons[i]));
    lOld := RenderButton(ExtractObjectBlock(lBefore, cButtons[i]), cButtons[i], True, cStates[i]);
    try
      lNew := RenderButton(lLists + ExtractObjectBlock(lAfter, cButtons[i]), cButtons[i], True, cStates[i]);
      try
        Assert.AreEqual('', CompareBitmaps(lOld, lNew), cButtons[i]);
        Assert.IsTrue(CountColor(lOld, cStateColors[i]) > 0, cButtons[i] + ': the state glyph must be painted');
        Assert.AreEqual(0, CountColor(lOld, cUpColor), cButtons[i] + ': the up glyph must not be painted');
      finally
        lNew.Free;
      end;
    finally
      lOld.Free;
    end;
  end;
end;

procedure TImageListConverterTests.GlyphChangedThroughCastBlocksTheForm;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunGlyphConverter(False);
  try
    lFinding := FindFinding(lConverter, 'btnCast');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrGlyphInCode in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'Glyph used on an expression'), lFinding.Details.Text);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.GlyphWaitsWhileTheFileConvertsImageLists;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  lConverter := RunGlyphConverter(False, True);
  try
    Assert.AreEqual(icsConvertible, FindFinding(lConverter, 'ImgEmpty').Status);
    lFinding := FindFinding(lConverter, 'btnList');
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrListConversionPending in lFinding.SkipReasons);
    Assert.AreEqual(icsConvertible, FindFinding(lConverter, 'btnOne').Status, 'other files are not affected');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.GlyphsAreIgnoredByDefault;
var
  lConverter: TImageListConverter;
begin
  lConverter := RunConverter(False);
  try
    for var lResult in lConverter.Results do
      for var lFinding in lResult.Findings do
        Assert.IsFalse(lFinding.IsGlyph, lFinding.ListName);
    Assert.AreEqual(ifsNoCandidates, FindFileResult(lConverter, 'GlyphForm.dfm').Status);
  finally
    lConverter.Free;
  end;
end;

{ Action-linked buttons }

const
  // colours of the fixture generator (GlyphActionForm): RGB as TColor
  cActionYellow = TColor($14C8DC);
  cActionBlue = TColor($C83C1E);
  cActionOrange = TColor($148CF0);
  cActionCyan = TColor($C8B414);
  cActionPurple = TColor($A02896);
  cActionTeal = TColor($788C14);
  cActionMaroon = TColor($3C1478);
  cActionPink = TColor($A050E6);
  cActionLime = TColor($28DC8C);

function CountColorNear(aBitmap: TBitmap; aColor: TColor): Integer;
var
  lPixel: PRGBQuad;
begin
  // the PNG export may shift a channel by one level (the converter's MaxPixelDiff tolerance)
  Result := 0;
  for var y := 0 to aBitmap.Height - 1 do
  begin
    lPixel := aBitmap.ScanLine[y];
    for var x := 0 to aBitmap.Width - 1 do
    begin
      if (Abs(lPixel.rgbRed - GetRValue(aColor)) <= 1) and (Abs(lPixel.rgbGreen - GetGValue(aColor)) <= 1) and
        (Abs(lPixel.rgbBlue - GetBValue(aColor)) <= 1) then
        Inc(Result);
      Inc(lPixel);
    end;
  end;
end;

function CountSubstrings(const aText, aPart: string): Integer;
var
  lPos: Integer;
begin
  Result := 0;
  lPos := Pos(aPart, aText);
  while lPos > 0 do
  begin
    Inc(Result);
    lPos := Pos(aPart, aText, lPos + Length(aPart));
  end;
end;

procedure ChangeActionImages(aForm: TForm);
var
  lAction: TCustomAction;
begin
  // code that gives every action an image of its list: a button with its own glyph keeps showing that glyph. An
  // index outside the list removed the glyph; the converter skips buttons whose action gets an index in code.
  for var i := 0 to aForm.ComponentCount - 1 do
    if aForm.Components[i] is TCustomAction then
    begin
      lAction := TCustomAction(aForm.Components[i]);
      if (lAction.ActionList.Images <> nil) and (lAction.ActionList.Images.Count > 0) then
        lAction.ImageIndex := 0;
    end;
end;

procedure TImageListConverterTests.ActionButtonsShareTheActionImageList;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lFinding: TImageListFinding;
  lBefore, lText, lBlock, lBlocks: string;
  lCollection: TImageCollection;
  lBitmap: TBitmap;
begin
  lBefore := TFile.ReadAllText(WorkFile('GlyphActionForm.dfm'));
  lConverter := RunGlyphConverter(True);
  try
    lResult := FindFileResult(lConverter, 'GlyphActionForm.dfm');
    Assert.AreEqual(ifsWritten, lResult.Status, lResult.ErrorMessage);
    for var lName in TArray<string>.Create('btnExisting', 'btnNew', 'btnSized16', 'btnSized24', 'btnToggleShow',
      'btnToggleHide', 'btnStrip', 'btnRepeat', 'btnOther') do
    begin
      lFinding := FindFindingIn(lResult, lName);
      Assert.AreEqual(icsConverted, lFinding.Status, lName + ': ' + lFinding.ErrorMessage + lFinding.Details.Text);
      Assert.IsTrue((lFinding.MaxPixelDiff >= 0) and (lFinding.MaxPixelDiff <= 1), lName);
    end;
    // with Images set, the VCL would give the speed button the action's GroupIndex
    lFinding := FindFindingIn(lResult, 'btnGrouped');
    Assert.AreNotEqual(icsConverted, lFinding.Status);
    Assert.IsTrue(isrActionLinked in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'GroupIndex 7'), lFinding.Details.Text);
    Assert.AreEqual('ActImages', FindFindingIn(lResult, 'btnSized16').TargetListName);
    Assert.AreEqual('ActImages24', FindFindingIn(lResult, 'btnSized24').TargetListName);
    Assert.AreEqual('ActImages2', FindFindingIn(lResult, 'btnOther').TargetListName);
    lFinding := FindFindingIn(lResult, 'btnExisting');
    Assert.IsTrue(ContainsText(lFinding.Notes.Text, 'actExisting has its own image'), lFinding.Notes.Text);
  finally
    lConverter.Free;
  end;

  lText := TFile.ReadAllText(WorkFile('GlyphActionForm.dfm'));
  // the actions and the menu item linked to one stay as they were
  Assert.AreEqual(ExtractObjectBlock(lBefore, 'ActionList1'), ExtractObjectBlock(lText, 'ActionList1'));
  Assert.AreEqual(ExtractObjectBlock(lBefore, 'ActionList2'), ExtractObjectBlock(lText, 'ActionList2'));
  Assert.AreEqual(ExtractObjectBlock(lBefore, 'PopupMenu1'), ExtractObjectBlock(lText, 'PopupMenu1'));
  Assert.AreEqual(ExtractObjectBlock(lBefore, 'btnGrouped'), ExtractObjectBlock(lText, 'btnGrouped'));
  // each button uses its own glyph, appended to the action list's images (or the list of its size over the same
  // collection); buttons of one action with the same glyph share it, different glyphs get their own items
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnExisting'),
    '    Images = ActImages'#13#10'    ImageIndex = 2'#13#10'    ImageName = ''actExisting'''#13#10'  end'),
    ExtractObjectBlock(lText, 'btnExisting'));
  Assert.AreEqual(1, CountSubstrings(ExtractObjectBlock(lText, 'btnExisting'), 'ImageIndex'),
    'the stored copy of the action''s index is replaced, not repeated');
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnNew'),
    '    Images = ActImages'#13#10'    ImageIndex = 3'#13#10'    ImageName = ''actNew'''#13#10'  end'),
    ExtractObjectBlock(lText, 'btnNew'));
  // glyphs of other sizes get items of their own: a larger source would replace a smaller picture when scaled
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnSized16'),
    '    Images = ActImages'#13#10'    ImageIndex = 4'#13#10'    ImageName = ''actSized'''#13#10));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnSized24'),
    '    Images = ActImages24'#13#10'    ImageIndex = 5'#13#10'    ImageName = ''actSized2'''#13#10));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnToggleShow'),
    '    ImageIndex = 6'#13#10'    ImageName = ''actToggle'''#13#10), ExtractObjectBlock(lText, 'btnToggleShow'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnToggleHide'),
    '    ImageIndex = 7'#13#10'    ImageName = ''actToggle2'''#13#10), ExtractObjectBlock(lText, 'btnToggleHide'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnStrip'), '    ImageIndex = 8'#13#10 +
    '    ImageName = ''actStrip'''#13#10'    DisabledImageIndex = 9'#13#10'  end'), ExtractObjectBlock(lText, 'btnStrip'));
  Assert.IsFalse(ContainsText(ExtractObjectBlock(lText, 'btnStrip'), 'NumGlyphs'));
  // identical images are stored once: both states of btnRepeat equal the glyph of btnNew
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnRepeat'), '    ImageIndex = 3'#13#10 +
    '    ImageName = ''actNew'''#13#10'    DisabledImageIndex = 3'#13#10'  end'), ExtractObjectBlock(lText, 'btnRepeat'));
  // the second action list's images share the collection: its item follows the items of the first list
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnOther'),
    '    Images = ActImages2'#13#10'    ImageIndex = 0'#13#10'    ImageName = ''actOther'''#13#10),
    ExtractObjectBlock(lText, 'btnOther'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'ActImages2'),
    '        CollectionIndex = 10'#13#10'        CollectionName = ''actOther'''#13#10), ExtractObjectBlock(lText,
    'ActImages2'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'ActImages24'), '    Width = 24'#13#10'    Height = 24'#13#10));
  Assert.AreEqual(10, CountSubstrings(ExtractObjectBlock(lText, 'ActImages'), 'CollectionIndex'));
  Assert.AreEqual(10, CountSubstrings(ExtractObjectBlock(lText, 'ActImages24'), 'CollectionIndex'));
  Assert.AreEqual(1, CountSubstrings(ExtractObjectBlock(lText, 'ActImages2'), 'CollectionIndex'));

  lCollection := LoadCollectionFromBlock(ExtractObjectBlock(lText, 'ActImagesCollection'));
  try
    Assert.AreEqual(11, lCollection.Count);
    for var i := 0 to 10 do
    begin
      Assert.AreEqual(TArray<string>.Create('ActImages\000', 'ActImages\001', 'actExisting', 'actNew', 'actSized',
        'actSized2', 'actToggle', 'actToggle2', 'actStrip', 'actStrip_Disabled', 'actOther')[i],
        lCollection.Images[i].Name);
      Assert.AreEqual(1, lCollection.Images[i].SourceImages.Count, 'one source per item');
    end;
  finally
    lCollection.Free;
  end;
  Assert.IsTrue(ContainsStr(TFile.ReadAllText(WorkFile('GlyphActionForm.pas')),
    '  TGlyphActionForm = class(TForm)'#13#10'    ActImages24: TVirtualImageList;'#13#10'    btnExisting:'));

  // A later run: btnNew has its glyph again, btnGrouped no longer has a GroupIndex, and the list's entry of the
  // image of btnNew is disabled, with an enabled entry of the same item after it. A disabled entry is never reused,
  // and new items go into the list of the other size the first run made, too.
  lText := StringReplace(lText, ExtractObjectBlock(lText, 'btnNew'), ExtractObjectBlock(lBefore, 'btnNew'), []);
  lText := StringReplace(lText, '    GroupIndex = 7'#13#10, '', []);
  for var lList in TArray<string>.Create('ActImages', 'ActImages24') do
  begin
    lBlock := ExtractObjectBlock(lText, lList);
    lText := StringReplace(lText, lBlock, StringReplace(StringReplace(lBlock,
      '        Name = ''actNew'''#13#10'      end'#13#10,
      '        Name = ''actNew'''#13#10'        Disabled = True'#13#10'      end'#13#10, []),
      '      end>'#13#10, '      end'#13#10'      item'#13#10'        CollectionIndex = 3'#13#10 +
      '        CollectionName = ''actNew'''#13#10'        Name = ''actNewEnabled'''#13#10'      end>'#13#10, []), []);
  end;
  TFile.WriteAllText(WorkFile('GlyphActionForm.dfm'), lText);
  lConverter := RunGlyphConverter(True);
  try
    lResult := FindFileResult(lConverter, 'GlyphActionForm.dfm');
    Assert.AreEqual(ifsWritten, lResult.Status, lResult.ErrorMessage);
    for var lName in TArray<string>.Create('btnNew', 'btnGrouped') do
    begin
      lFinding := FindFindingIn(lResult, lName);
      Assert.AreEqual(icsConverted, lFinding.Status, lName + ': ' + lFinding.ErrorMessage + lFinding.Details.Text);
    end;
  finally
    lConverter.Free;
  end;
  lText := TFile.ReadAllText(WorkFile('GlyphActionForm.dfm'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnNew'),
    '    Images = ActImages'#13#10'    ImageIndex = 10'#13#10'    ImageName = ''actNewEnabled'''#13#10'  end'),
    ExtractObjectBlock(lText, 'btnNew'));
  Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, 'btnGrouped'),
    '    Images = ActImages'#13#10'    ImageIndex = 11'#13#10'    ImageName = ''actGroup'''#13#10),
    ExtractObjectBlock(lText, 'btnGrouped'));
  for var lList in TArray<string>.Create('ActImages', 'ActImages24') do
  begin
    Assert.AreEqual(12, CountSubstrings(ExtractObjectBlock(lText, lList), 'CollectionIndex'), lList);
    Assert.IsTrue(ContainsStr(ExtractObjectBlock(lText, lList), '        CollectionIndex = 11'#13#10 +
      '        CollectionName = ''actGroup'''#13#10), lList);
  end;
  // twelve images, one source each; the existing list of the other size gets no second field
  Assert.AreEqual(12, CountSubstrings(ExtractObjectBlock(lText, 'ActImagesCollection'), 'Image.Data'));
  Assert.AreEqual(3, CountSubstrings(TFile.ReadAllText(WorkFile('GlyphActionForm.pas')), ': TVirtualImageList;'),
    'ActImages, ActImages2 and ActImages24');
  // the new item resolves by name in the list of the other size
  lBlocks := ExtractObjectBlock(lText, 'ActImagesCollection') + ExtractObjectBlock(lText, 'ActImages') +
    ExtractObjectBlock(lText, 'ActImages24') + ExtractObjectBlock(lText, 'ActionList1') +
    ExtractObjectBlock(lText, 'btnSized24');
  lBitmap := RenderButton(lBlocks, 'btnSized24', True, rsNormal,
    procedure(aForm: TForm)
    begin
      (aForm.FindComponent('btnSized24') as TBitBtn).ImageName := 'actGroup';
    end);
  try
    Assert.IsTrue(CountColorNear(lBitmap, cActionPink) > 0, 'btnSized24 shows the image actGroup at 24x24');
  finally
    lBitmap.Free;
  end;
end;

procedure TImageListConverterTests.ActionButtonsDrawLikeTheOriginal;
const
  cButtons: array [0 .. 8] of string = ('btnExisting', 'btnNew', 'btnSized16', 'btnSized24', 'btnToggleShow',
    'btnToggleHide', 'btnStrip', 'btnRepeat', 'btnOther');
  cColors: array [0 .. 8] of TColor = (cActionYellow, cActionBlue, cActionOrange, cActionOrange, cActionCyan,
    cActionPurple, cActionTeal, cActionBlue, cActionLime);
  // the disabled image of a strip: its second sub-glyph
  cDisabledColors: array [0 .. 8] of TColor = (clNone, clNone, clNone, clNone, clNone, clNone, cActionMaroon,
    cActionBlue, clNone);
var
  lConverter: TImageListConverter;
  lBefore, lAfter, lOldBlocks, lNewBlocks: string;
  lOld, lNew: TBitmap;
  lEnabled: Boolean;
  lPrepare: TProc<TForm>;
begin
  lBefore := TFile.ReadAllText(WorkFile('GlyphActionForm.dfm'));
  lConverter := RunGlyphConverter(False);
  try
    lAfter := DfmText(FindFileResult(lConverter, 'GlyphActionForm.dfm'));
  finally
    lConverter.Free;
  end;
  lOldBlocks := ExtractObjectBlock(lBefore, 'ActImagesCollection') + ExtractObjectBlock(lBefore, 'ActImages') +
    ExtractObjectBlock(lBefore, 'ActImages2') + ExtractObjectBlock(lBefore, 'ActionList1') +
    ExtractObjectBlock(lBefore, 'ActionList2');
  lNewBlocks := ExtractObjectBlock(lAfter, 'ActImagesCollection') + ExtractObjectBlock(lAfter, 'ActImages') +
    ExtractObjectBlock(lAfter, 'ActImages24') + ExtractObjectBlock(lAfter, 'ActImages2') +
    ExtractObjectBlock(lAfter, 'ActionList1') + ExtractObjectBlock(lAfter, 'ActionList2');
  for var i := 0 to High(cButtons) do
    for var lState in [0, 1] do
      for var lChangeImages in [False, True] do
      begin
        // only strips have a disabled glyph of their own; the VCL embosses a single glyph, the image list greys it
        lEnabled := lState = 0;
        if not lEnabled and (cDisabledColors[i] = clNone) then
          Continue;
        lPrepare := nil;
        if lChangeImages then
          lPrepare := ChangeActionImages;
        lOld := RenderButton(lOldBlocks + ExtractObjectBlock(lBefore, cButtons[i]), cButtons[i], lEnabled, rsNormal,
          lPrepare);
        try
          lNew := RenderButton(lNewBlocks + ExtractObjectBlock(lAfter, cButtons[i]), cButtons[i], lEnabled, rsNormal,
            lPrepare);
          try
            Assert.AreEqual('', CompareBitmaps(lOld, lNew), Format('%s (enabled: %s, action images changed: %s)',
              [cButtons[i], BoolToStr(lEnabled, True), BoolToStr(lChangeImages, True)]));
            if lEnabled then
              Assert.IsTrue(CountColorNear(lNew, cColors[i]) > 0, cButtons[i] + ': the image must be painted')
            else
              Assert.IsTrue(CountColorNear(lNew, cDisabledColors[i]) > 0, cButtons[i] +
                ': the disabled image must be painted');
          finally
            lNew.Free;
          end;
        finally
          lOld.Free;
        end;
      end;
end;

procedure TImageListConverterTests.ButtonImageNameResolvesInTheActionList;
var
  lConverter: TImageListConverter;
  lAfter, lBlocks: string;
  lBitmap: TBitmap;
begin
  lConverter := RunGlyphConverter(False);
  try
    lAfter := DfmText(FindFileResult(lConverter, 'GlyphActionForm.dfm'));
  finally
    lConverter.Free;
  end;
  lBlocks := ExtractObjectBlock(lAfter, 'ActImagesCollection') + ExtractObjectBlock(lAfter, 'ActImages') +
    ExtractObjectBlock(lAfter, 'ActImages24') + ExtractObjectBlock(lAfter, 'ActionList1') +
    ExtractObjectBlock(lAfter, 'btnNew') + ExtractObjectBlock(lAfter, 'btnSized24');
  // code that gives the button another image by name finds it in the action list's images
  lBitmap := RenderButton(lBlocks, 'btnNew', True, rsNormal,
    procedure(aForm: TForm)
    begin
      (aForm.FindComponent('btnNew') as TBitBtn).ImageName := 'actSized';
    end);
  try
    Assert.IsTrue(CountColorNear(lBitmap, cActionOrange) > 0, 'btnNew shows the image actSized');
    Assert.AreEqual(0, CountColorNear(lBitmap, cActionBlue), 'btnNew no longer shows its own image');
  finally
    lBitmap.Free;
  end;
  // ... and in the list of another size, which holds the same items
  lBitmap := RenderButton(lBlocks, 'btnSized24', True, rsNormal,
    procedure(aForm: TForm)
    begin
      (aForm.FindComponent('btnSized24') as TBitBtn).ImageName := 'actNew';
    end);
  try
    Assert.IsTrue(CountColorNear(lBitmap, cActionBlue) > 0, 'btnSized24 shows the image actNew at 24x24');
    Assert.AreEqual(0, CountColorNear(lBitmap, cActionOrange), 'btnSized24 no longer shows its own image');
  finally
    lBitmap.Free;
  end;
end;

procedure TImageListConverterTests.ActionListWithoutImageNamesIsSkipped;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lFinding: TImageListFinding;
  lText: string;
begin
  // a button looks its image up by name only when the list allows it; the second action list's list still does
  lText := TFile.ReadAllText(WorkFile('GlyphActionForm.dfm'));
  lText := StringReplace(lText, '    ImageCollection = ActImagesCollection'#13#10'    Left = 200'#13#10,
    '    ImageCollection = ActImagesCollection'#13#10'    ImageNameAvailable = False'#13#10'    Left = 200'#13#10, []);
  Assert.IsTrue(ContainsStr(lText, 'ImageNameAvailable = False'));
  TFile.WriteAllText(WorkFile('GlyphActionForm.dfm'), lText);
  lConverter := RunGlyphConverter(False);
  try
    lResult := FindFileResult(lConverter, 'GlyphActionForm.dfm');
    for var lName in TArray<string>.Create('btnExisting', 'btnNew', 'btnSized16', 'btnSized24', 'btnStrip') do
    begin
      lFinding := FindFindingIn(lResult, lName);
      Assert.AreNotEqual(icsConvertible, lFinding.Status, lName);
      Assert.AreNotEqual(icsConverted, lFinding.Status, lName);
      Assert.IsTrue(isrActionLinked in lFinding.SkipReasons, lName);
      Assert.IsTrue(ContainsText(lFinding.Details.Text, 'ImageNameAvailable = False'), lFinding.Details.Text);
    end;
    lFinding := FindFindingIn(lResult, 'btnOther');
    Assert.IsTrue(lFinding.Status in [icsConvertible, icsConverted], lFinding.ErrorMessage + lFinding.Details.Text);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ActionImageSetInCodeIsSkipped;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lFinding: TImageListFinding;
  lText: string;
begin
  // code that hides the image of actNew: its glyph buttons lost the glyph, converted ones would keep the image
  lText := TFile.ReadAllText(WorkFile('GlyphActionForm.pas'));
  lText := StringReplace(lText, '{$R *.dfm}'#13#10, '{$R *.dfm}'#13#10#13#10'procedure HideNewImage(aForm: ' +
    'TGlyphActionForm);'#13#10'begin'#13#10'  aForm.actNew.ImageIndex := -1;'#13#10'end;'#13#10, []);
  Assert.IsTrue(ContainsStr(lText, 'actNew.ImageIndex := -1'));
  TFile.WriteAllText(WorkFile('GlyphActionForm.pas'), lText);
  lConverter := RunGlyphConverter(False);
  try
    lResult := FindFileResult(lConverter, 'GlyphActionForm.dfm');
    for var lName in TArray<string>.Create('btnNew', 'btnRepeat') do
    begin
      lFinding := FindFindingIn(lResult, lName);
      Assert.IsTrue(isrActionLinked in lFinding.SkipReasons, lName);
      Assert.IsTrue(ContainsText(lFinding.Details.Text, 'sets actNew.ImageIndex in code'), lFinding.Details.Text);
    end;
    lFinding := FindFindingIn(lResult, 'btnSized16');
    Assert.IsTrue(lFinding.Status in [icsConvertible, icsConverted], lFinding.ErrorMessage + lFinding.Details.Text);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ExistingTwinIsReusedOnlyWhenItFitsOneList;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lFinding: TImageListFinding;
  lBefore, lRun1, lText, lBlock: string;
begin
  // the first run makes ActImages24, the 24 px twin of ActImages
  lBefore := TFile.ReadAllText(WorkFile('GlyphActionForm.dfm'));
  lConverter := RunGlyphConverter(True);
  try
    Assert.AreEqual(ifsWritten, FindFileResult(lConverter, 'GlyphActionForm.dfm').Status);
  finally
    lConverter.Free;
  end;
  lRun1 := TFile.ReadAllText(WorkFile('GlyphActionForm.dfm'));
  lRun1 := StringReplace(lRun1, '    GroupIndex = 7'#13#10, '', []);

  // ActImages2 now holds the same entries as ActImages, so ActImages24 mirrors both lists; both lists get new
  // items (btnGrouped, btnOther with its glyph again), and neither may extend ActImages24
  lBlock := ExtractObjectBlock(lRun1, 'ActImages');
  lText := StringReplace(lRun1, ExtractObjectBlock(lRun1, 'ActImages2'), StringReplace(lBlock,
    'object ActImages: TVirtualImageList', 'object ActImages2: TVirtualImageList', []), []);
  lText := StringReplace(lText, ExtractObjectBlock(lText, 'btnOther'), ExtractObjectBlock(lBefore, 'btnOther'), []);
  TFile.WriteAllText(WorkFile('GlyphActionForm.dfm'), lText);
  lConverter := RunGlyphConverter(True);
  try
    lResult := FindFileResult(lConverter, 'GlyphActionForm.dfm');
    Assert.AreEqual(ifsWritten, lResult.Status, lResult.ErrorMessage);
    for var lName in TArray<string>.Create('btnGrouped', 'btnOther') do
    begin
      lFinding := FindFindingIn(lResult, lName);
      Assert.AreEqual(icsConverted, lFinding.Status, lName + ': ' + lFinding.ErrorMessage + lFinding.Details.Text);
    end;
  finally
    lConverter.Free;
  end;
  lText := TFile.ReadAllText(WorkFile('GlyphActionForm.dfm'));
  Assert.AreEqual(ExtractObjectBlock(lRun1, 'ActImages24'), ExtractObjectBlock(lText, 'ActImages24'));
  Assert.AreEqual(11, CountSubstrings(ExtractObjectBlock(lText, 'ActImages'), 'CollectionIndex'));
  Assert.AreEqual(11, CountSubstrings(ExtractObjectBlock(lText, 'ActImages2'), 'CollectionIndex'));

  // a twin that does not scale is no twin: the 24 px button gets a new list, the fixed one stays as it was
  lText := StringReplace(lRun1, ExtractObjectBlock(lRun1, 'btnSized24'), ExtractObjectBlock(lBefore, 'btnSized24'),
    []);
  lBlock := ExtractObjectBlock(lText, 'ActImages24');
  lText := StringReplace(lText, lBlock, StringReplace(lBlock, '    Height = 24'#13#10,
    '    Height = 24'#13#10'    Scaled = False'#13#10, []), []);
  TFile.WriteAllText(WorkFile('GlyphActionForm.dfm'), lText);
  lConverter := RunGlyphConverter(True);
  try
    lResult := FindFileResult(lConverter, 'GlyphActionForm.dfm');
    Assert.AreEqual(ifsWritten, lResult.Status, lResult.ErrorMessage);
    lFinding := FindFindingIn(lResult, 'btnSized24');
    Assert.AreEqual(icsConverted, lFinding.Status, lFinding.ErrorMessage + lFinding.Details.Text);
    Assert.AreNotEqual('ActImages24', lFinding.TargetListName);
    Assert.AreEqual(icsConverted, FindFindingIn(lResult, 'btnGrouped').Status);
  finally
    lConverter.Free;
  end;
  Assert.AreEqual(ExtractObjectBlock(lText, 'ActImages24'), ExtractObjectBlock(TFile.ReadAllText(
    WorkFile('GlyphActionForm.dfm')), 'ActImages24'));

  // nor is a list that cannot look images up by name
  lText := StringReplace(lRun1, ExtractObjectBlock(lRun1, 'btnSized24'), ExtractObjectBlock(lBefore, 'btnSized24'),
    []);
  lBlock := ExtractObjectBlock(lText, 'ActImages24');
  lText := StringReplace(lText, lBlock, StringReplace(lBlock, '    Height = 24'#13#10,
    '    Height = 24'#13#10'    ImageNameAvailable = False'#13#10, []), []);
  Assert.IsTrue(ContainsStr(lText, 'ImageNameAvailable = False'));
  TFile.WriteAllText(WorkFile('GlyphActionForm.dfm'), lText);
  lConverter := RunGlyphConverter(True);
  try
    lResult := FindFileResult(lConverter, 'GlyphActionForm.dfm');
    Assert.AreEqual(ifsWritten, lResult.Status, lResult.ErrorMessage);
    lFinding := FindFindingIn(lResult, 'btnSized24');
    Assert.AreEqual(icsConverted, lFinding.Status, lFinding.ErrorMessage + lFinding.Details.Text);
    Assert.AreNotEqual('ActImages24', lFinding.TargetListName);
  finally
    lConverter.Free;
  end;
  Assert.AreEqual(ExtractObjectBlock(lText, 'ActImages24'), ExtractObjectBlock(TFile.ReadAllText(
    WorkFile('GlyphActionForm.dfm')), 'ActImages24'));
end;

{ TImage pictures }

type
  TGraphicDataAccess = class(TGraphic);

const
  cMagenta = TColor($FF00FF);

function GraphicData(aGraphic: TGraphic): TBytes;
var
  lStream: TBytesStream;
begin
  // what TPicture.WriteData stores after the class name
  lStream := TBytesStream.Create;
  try
    TGraphicDataAccess(aGraphic).WriteData(lStream);
    Result := Copy(lStream.Bytes, 0, lStream.Size);
  finally
    lStream.Free;
  end;
end;

function JvGifData(aGif: TGIFImage): TBytes;
var
  lStream: TBytesStream;
  lSize: Integer;
begin
  // JvGIF.pas, TJvGIFImage.WriteData: an Int32 size, then the GIF file
  lStream := TBytesStream.Create;
  try
    aGif.SaveToStream(lStream);
    lSize := lStream.Size;
    SetLength(Result, SizeOf(lSize) + lSize);
    Move(lSize, Result[0], SizeOf(lSize));
    Move(lStream.Bytes[0], Result[SizeOf(lSize)], lSize);
  finally
    lStream.Free;
  end;
end;

function PictureDataLines(const aClassName: string; const aPayload: TBytes): string;
var
  lData: TBytes;
  lHex: string;
  lPos: Integer;
begin
  lData := TBytes.Create(Length(aClassName)) + TEncoding.ASCII.GetBytes(aClassName) + aPayload;
  lHex := '';
  for var b in lData do
    lHex := lHex + IntToHex(b, 2);
  Result := '    Picture.Data = {' + sLineBreak;
  lPos := 1;
  while lPos <= Length(lHex) do
  begin
    Result := Result + '      ' + Copy(lHex, lPos, 64);
    Inc(lPos, 64);
    if lPos > Length(lHex) then
      Result := Result + '}';
    Result := Result + sLineBreak;
  end;
end;

function ImageBlock(const aName, aExtra, aPicture: string; aWidth: Integer = 40; aHeight: Integer = 30): string;
begin
  Result := '  object ' + aName + ': TImage' + sLineBreak + '    Left = 8' + sLineBreak + '    Top = 8' + sLineBreak +
    '    Width = ' + IntToStr(aWidth) + sLineBreak + '    Height = ' + IntToStr(aHeight) + sLineBreak + aExtra +
    aPicture + '  end' + sLineBreak;
end;

function NewBitmap(aWidth, aHeight: Integer; aBackground: TColor): TBitmap;
begin
  // a red square on the background; the bottom-left pixel is the background (the colour key of tmAuto)
  Result := TBitmap.Create;
  Result.PixelFormat := pf24bit;
  Result.SetSize(aWidth, aHeight);
  Result.Canvas.Brush.Color := aBackground;
  Result.Canvas.FillRect(Rect(0, 0, aWidth, aHeight));
  Result.Canvas.Brush.Color := clRed;
  Result.Canvas.FillRect(Rect(aWidth div 4, aHeight div 4, aWidth - aWidth div 4, aHeight - aHeight div 4));
end;

function BitmapPicture(aWidth, aHeight: Integer; aBackground: TColor = cMagenta): string;
var
  lBitmap: TBitmap;
begin
  lBitmap := NewBitmap(aWidth, aHeight, aBackground);
  try
    Result := PictureDataLines('TBitmap', GraphicData(lBitmap));
  finally
    lBitmap.Free;
  end;
end;

function ImagePng(aResult: TImageListFileResult): TPngImage;
var
  lCollection: TImageCollection;
  lText, lBlock: string;
  lStart: Integer;
  lLines: TStringList;
begin
  // the collection block of the converted form, loaded through the streaming system
  lText := TEncoding.UTF8.GetString(aResult.NewDfmBytes);
  lLines := TStringList.Create;
  try
    lLines.Text := lText;
    lStart := -1;
    for var i := 0 to lLines.Count - 1 do
      if StartsText('object ImgFormImages: TImageCollection', TrimLeft(lLines[i])) then
        lStart := i;
    if lStart < 0 then
      raise Exception.Create('no image collection in the converted DFM');
    lBlock := '';
    for var i := lStart to lLines.Count - 1 do
    begin
      lBlock := lBlock + TrimLeft(lLines[i]) + sLineBreak;
      if lLines[i] = '  end' then
        Break;
    end;
  finally
    lLines.Free;
  end;
  lCollection := LoadCollectionFromBlock(lBlock);
  try
    Result := LoadPng(lCollection, 0);
  finally
    lCollection.Free;
  end;
end;

function TImageListConverterTests.ImageDir: string;
begin
  Result := TPath.Combine(fWorkDir, 'Images');
end;

procedure TImageListConverterTests.WriteImageForm(const aBlocks, aMembers, aImplementation: string);
const
  cPas = 'unit ImgForm;'#13#10#13#10'interface'#13#10#13#10'uses'#13#10 +
    '  System.Classes, System.Types, Vcl.Controls, Vcl.ExtCtrls, Vcl.Forms, Vcl.Graphics;'#13#10#13#10'type'#13#10 +
    '  TImgForm = class(TForm)'#13#10'%s  private'#13#10'  public'#13#10'  end;'#13#10#13#10'var'#13#10 +
    '  ImgForm: TImgForm;'#13#10#13#10'implementation'#13#10#13#10'{$R *.dfm}'#13#10#13#10'%s'#13#10'end.'#13#10;
begin
  TDirectory.CreateDirectory(ImageDir);
  TFile.WriteAllBytes(TPath.Combine(ImageDir, 'ImgForm.dfm'), TEncoding.ASCII.GetBytes(
    'object ImgForm: TImgForm'#13#10'  Left = 0'#13#10'  Top = 0'#13#10'  Caption = ''ImgForm'''#13#10 +
    '  ClientHeight = 200'#13#10'  ClientWidth = 300'#13#10'  Color = clBtnFace'#13#10 + aBlocks + 'end'#13#10));
  TFile.WriteAllBytes(TPath.Combine(ImageDir, 'ImgForm.pas'), TEncoding.ASCII.GetBytes(Format(cPas,
    [aMembers, aImplementation])));
end;

function TImageListConverterTests.RunImageConverter(aApply: Boolean;
  const aForced: TArray<string>): TImageListConverter;
var
  lOptions: TImageListConverterOptions;
begin
  lOptions := TImageListConverterOptions.Default;
  lOptions.Apply := aApply;
  lOptions.ConvertImageLists := False;
  lOptions.ConvertImages := True;
  lOptions.ForceImages := aForced;
  Result := TImageListConverter.Create(lOptions);
  try
    Result.AddInput(ImageDir);
    Result.Execute;
  except
    Result.Free;
    raise;
  end;
end;

procedure AssertImageConverted(aResult: TImageListFileResult; const aName: string);
var
  lFinding: TImageListFinding;
begin
  lFinding := FindFindingIn(aResult, aName);
  Assert.IsTrue(lFinding.IsImage, aName);
  Assert.AreEqual(icsConverted, lFinding.Status, aName + ': ' + lFinding.ErrorMessage + ' ' + lFinding.Details.Text);
  Assert.IsTrue((lFinding.MaxPixelDiff >= 0) and (lFinding.MaxPixelDiff <= 1), aName + ': max pixel difference ' +
    IntToStr(lFinding.MaxPixelDiff));
end;

procedure AssertImageSkipped(aResult: TImageListFileResult; const aName: string; aReason: TImageListSkipReason);
var
  lFinding: TImageListFinding;
begin
  lFinding := FindFindingIn(aResult, aName);
  Assert.AreEqual(icsSkipped, lFinding.Status, aName + ': ' + lFinding.Details.Text);
  Assert.IsTrue(aReason in lFinding.SkipReasons, aName + ': ' + lFinding.Details.Text);
end;

procedure TImageListConverterTests.TransparentBitmapKeyColourBecomesAlpha;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lPng: TPngImage;
begin
  WriteImageForm(ImageBlock('imgA', '    Transparent = True' + sLineBreak, BitmapPicture(16, 16)),
    '    imgA: TImage;'#13#10, '');
  lConverter := RunImageConverter(True);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    Assert.AreEqual(ifsWritten, lResult.Status, lResult.ErrorMessage);
    AssertImageConverted(lResult, 'imgA');
    lPng := ImagePng(lResult);
    try
      Assert.AreEqual(Integer(COLOR_RGBALPHA), Integer(lPng.Header.ColorType));
      for var y := 0 to 15 do
        for var x := 0 to 15 do
          if (x in [4 .. 11]) and (y in [4 .. 11]) then
          begin
            Assert.AreEqual(255, Integer(lPng.AlphaScanline[y]^[x]), Format('alpha (%d,%d)', [x, y]));
            Assert.AreEqual(Integer(clRed), Integer(lPng.Pixels[x, y]), Format('colour (%d,%d)', [x, y]));
          end else
            Assert.AreEqual(0, Integer(lPng.AlphaScanline[y]^[x]), Format('magenta key (%d,%d)', [x, y]));
    finally
      lPng.Free;
    end;
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.PngPictureKeepsItsAlpha;
var
  lSource, lPng: TPngImage;
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lPicture: string;
  lRow: PRGBTriple;
begin
  lSource := TPngImage.CreateBlank(COLOR_RGBALPHA, 8, 8, 8);
  try
    for var y := 0 to 7 do
    begin
      lRow := lSource.Scanline[y];
      for var x := 0 to 7 do
      begin
        lRow^.rgbtBlue := 200;
        lRow^.rgbtGreen := 40 + x * 20;
        lRow^.rgbtRed := 20;
        lSource.AlphaScanline[y]^[x] := cAlphas[(x + y) mod 8];
        Inc(lRow);
      end;
    end;
    lPicture := PictureDataLines('TPngImage', GraphicData(lSource));
  finally
    lSource.Free;
  end;
  WriteImageForm(ImageBlock('imgPng', '', lPicture), '    imgPng: TImage;'#13#10, '');
  lConverter := RunImageConverter(True);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    AssertImageConverted(lResult, 'imgPng');
    lPng := ImagePng(lResult);
    try
      Assert.AreEqual(Integer(COLOR_RGBALPHA), Integer(lPng.Header.ColorType));
      for var y := 0 to 7 do
        for var x := 0 to 7 do
          Assert.AreEqual(Integer(cAlphas[(x + y) mod 8]), Integer(lPng.AlphaScanline[y]^[x]),
            Format('alpha (%d,%d)', [x, y]));
    finally
      lPng.Free;
    end;
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ColourKeyPngWithoutVisiblePixelsIsConverted;
var
  lSource: TPngImage;
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
  lPicture: string;
  lRow: PRGBTriple;
begin
  // an RGB PNG without alpha channel whose tRNS colour key hides every pixel: it paints nothing, rightly
  lSource := TPngImage.CreateBlank(COLOR_RGB, 8, 8, 8);
  try
    for var y := 0 to 7 do
    begin
      lRow := lSource.Scanline[y];
      for var x := 0 to 7 do
      begin
        lRow^.rgbtBlue := 255;
        lRow^.rgbtGreen := 255;
        lRow^.rgbtRed := 255;
        Inc(lRow);
      end;
    end;
    lSource.TransparentColor := clWhite;
    Assert.AreEqual(Ord(ptmBit), Ord(lSource.TransparencyMode), 'test setup: colour key transparency');
    lPicture := PictureDataLines('TPngImage', GraphicData(lSource));
  finally
    lSource.Free;
  end;
  WriteImageForm(ImageBlock('imgKey', '', lPicture), '    imgKey: TImage;'#13#10, '');
  lConverter := RunImageConverter(False);
  try
    lFinding := FindFinding(lConverter, 'imgKey');
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.ErrorMessage + ' ' + lFinding.Details.Text);
    Assert.Contains(lFinding.Notes.Text, 'fully transparent');
  finally
    lConverter.Free;
  end;
end;

function WithGammaChunk(const aPng: TBytes; aGamma: Cardinal): TBytes;
var
  lChunk: TBytes;
  lCrc: Cardinal;
begin
  // a gAMA chunk right after IHDR (signature 8 bytes + IHDR 25 bytes)
  lChunk := TBytes.Create(0, 0, 0, 4, Ord('g'), Ord('A'), Ord('M'), Ord('A'), Byte(aGamma shr 24),
    Byte(aGamma shr 16), Byte(aGamma shr 8), Byte(aGamma));
  lCrc := System.ZLib.crc32(0, @lChunk[4], 8);
  lChunk := lChunk + TBytes.Create(Byte(lCrc shr 24), Byte(lCrc shr 16), Byte(lCrc shr 8), Byte(lCrc));
  Result := Copy(aPng, 0, 33) + lChunk + Copy(aPng, 33, MaxInt);
end;

procedure TImageListConverterTests.PngGammaIsAppliedLikeTheImage;
var
  lSource, lDecoded, lPng: TPngImage;
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lData: TBytes;
  lStream: TBytesStream;
  lRow: PRGBTriple;
begin
  // TPngImage applies gAMA while decoding, WIC does not: the collection must get the colours the TImage shows
  lSource := TPngImage.CreateBlank(COLOR_RGBALPHA, 8, 8, 8);
  try
    for var y := 0 to 7 do
    begin
      lRow := lSource.Scanline[y];
      for var x := 0 to 7 do
      begin
        lRow^.rgbtBlue := 128;
        lRow^.rgbtGreen := 118;
        lRow^.rgbtRed := 100;
        lSource.AlphaScanline[y]^[x] := IfThen(x < 4, 255, 128);
        Inc(lRow);
      end;
    end;
    lData := WithGammaChunk(GraphicData(lSource), 55556);
  finally
    lSource.Free;
  end;
  lDecoded := TPngImage.Create;
  lStream := TBytesStream.Create(lData);
  try
    lDecoded.LoadFromStream(lStream);
    Assert.AreNotEqual(Integer(RGB(100, 118, 128)), Integer(lDecoded.Pixels[0, 0]), 'the gamma changes the colour');
    WriteImageForm(ImageBlock('imgGamma', '', PictureDataLines('TPngImage', lData)), '    imgGamma: TImage;'#13#10,
      '');
    lConverter := RunImageConverter(True);
    try
      lResult := FindFileResult(lConverter, 'ImgForm.dfm');
      AssertImageConverted(lResult, 'imgGamma');
      lPng := ImagePng(lResult);
      try
        Assert.AreEqual(Integer(lDecoded.Pixels[0, 0]), Integer(lPng.Pixels[0, 0]));
        Assert.AreEqual(128, Integer(lPng.AlphaScanline[0]^[5]));
      finally
        lPng.Free;
      end;
    finally
      lConverter.Free;
    end;
  finally
    lStream.Free;
    lDecoded.Free;
  end;
end;

procedure TImageListConverterTests.JpegPictureStaysOpaque;
var
  lBitmap: TBitmap;
  lJpeg: TJPEGImage;
  lPicture: string;
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lPng: TPngImage;
begin
  lBitmap := NewBitmap(16, 16, clWhite);
  lJpeg := TJPEGImage.Create;
  try
    lJpeg.Assign(lBitmap);
    // the compressed data is what TJPEGImage.WriteData stores
    lJpeg.Compress;
    lPicture := PictureDataLines('TJPEGImage', GraphicData(lJpeg));
  finally
    lJpeg.Free;
    lBitmap.Free;
  end;
  // Transparent = True does not make a JPEG transparent
  WriteImageForm(ImageBlock('imgJpeg', '    Transparent = True' + sLineBreak, lPicture), '    imgJpeg: TImage;'#13#10,
    '');
  lConverter := RunImageConverter(True);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    AssertImageConverted(lResult, 'imgJpeg');
    lPng := ImagePng(lResult);
    try
      Assert.AreEqual(Integer(COLOR_RGB), Integer(lPng.Header.ColorType), 'an opaque picture has no alpha channel');
    finally
      lPng.Free;
    end;
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.JvGifTransparentIndexBecomesAlpha;
var
  lBitmap: TBitmap;
  lGif: TGIFImage;
  lPicture: string;
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lPng: TPngImage;
begin
  lBitmap := NewBitmap(16, 16, cMagenta);
  lGif := TGIFImage.Create;
  try
    lBitmap.Transparent := True;
    lGif.Assign(lBitmap);
    Assert.IsTrue(lGif.Images[0].Transparent, 'the test GIF has a transparent index');
    lPicture := PictureDataLines('TJvGIFImage', JvGifData(lGif));
  finally
    lGif.Free;
    lBitmap.Free;
  end;
  WriteImageForm(ImageBlock('imgGif', '    Transparent = True' + sLineBreak, lPicture), '    imgGif: TImage;'#13#10,
    '');
  lConverter := RunImageConverter(True);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    AssertImageConverted(lResult, 'imgGif');
    Assert.AreEqual('TJvGIFImage', FindFindingIn(lResult, 'imgGif').ColorDepth);
    lPng := ImagePng(lResult);
    try
      Assert.AreEqual(Integer(COLOR_RGBALPHA), Integer(lPng.Header.ColorType));
      Assert.AreEqual(0, Integer(lPng.AlphaScanline[0]^[0]), 'transparent index');
      Assert.AreEqual(255, Integer(lPng.AlphaScanline[8]^[8]), 'red square');
      Assert.AreEqual(Integer(clRed), Integer(lPng.Pixels[8, 8]));
    finally
      lPng.Free;
    end;
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.AutoSizeImageGetsThePictureBounds;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lBlock: string;
begin
  WriteImageForm(ImageBlock('imgAuto', '    AutoSize = True' + sLineBreak, BitmapPicture(16, 12, clWhite), 100, 90),
    '    imgAuto: TImage;'#13#10, '');
  lConverter := RunImageConverter(True);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    AssertImageConverted(lResult, 'imgAuto');
    lBlock := ExtractObjectBlock(DfmText(lResult), 'imgAuto');
    Assert.Contains(lBlock, 'object imgAuto: TVirtualImage');
    Assert.Contains(lBlock, 'Width = 16');
    Assert.Contains(lBlock, 'Height = 12');
    Assert.DoesNotContain(lBlock, 'AutoSize');
    Assert.DoesNotContain(lBlock, 'Width = 100');
    Assert.Contains(FindFindingIn(lResult, 'imgAuto').Notes.Text, 'AutoSize: Width 100 becomes the picture width 16');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.CenteredImageKeepsCenter;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lBlock: string;
begin
  WriteImageForm(ImageBlock('imgCenter', '    Center = True' + sLineBreak, BitmapPicture(16, 16, clWhite), 60, 50),
    '    imgCenter: TImage;'#13#10, '');
  lConverter := RunImageConverter(True);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    AssertImageConverted(lResult, 'imgCenter');
    lBlock := ExtractObjectBlock(DfmText(lResult), 'imgCenter');
    Assert.Contains(lBlock, 'Center = True');
    Assert.Contains(lBlock, 'Width = 60');
    Assert.Contains(lBlock, 'Height = 50');
    Assert.Contains(lBlock, 'ImageCollection = ImgFormImages');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.StretchedImageIsNotACandidate;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  WriteImageForm(ImageBlock('imgStretch', '    Stretch = True' + sLineBreak, BitmapPicture(16, 16)),
    '    imgStretch: TImage;'#13#10, '');
  lConverter := RunImageConverter(True);
  try
    lFinding := FindFinding(lConverter, 'imgStretch');
    Assert.AreEqual(icsNotConverted, lFinding.Status);
    Assert.AreNotEqual(ifsWritten, FindFileResult(lConverter, 'ImgForm.dfm').Status);
  finally
    lConverter.Free;
  end;
end;

const
  cPictureCode = 'procedure TImgForm.FormCreate(Sender: TObject);'#13#10'begin'#13#10 +
    '  imgA.Picture.Assign(nil);'#13#10'end;'#13#10;
  cPictureMembers = '    imgA: TImage;'#13#10'    procedure FormCreate(Sender: TObject);'#13#10;

procedure TImageListConverterTests.PictureUsedInCodeIsSkipped;
var
  lConverter: TImageListConverter;
begin
  WriteImageForm(ImageBlock('imgA', '', BitmapPicture(16, 16)), cPictureMembers, cPictureCode);
  lConverter := RunImageConverter(False);
  try
    AssertImageSkipped(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA', isrImageInCode);
    Assert.Contains(FindFinding(lConverter, 'imgA').Details.Text, 'imgA.Picture');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.HarmlessCodeUseStillConverts;
var
  lConverter: TImageListConverter;
begin
  WriteImageForm(ImageBlock('imgA', '', BitmapPicture(16, 16)), cPictureMembers,
    'procedure TImgForm.FormCreate(Sender: TObject);'#13#10'begin'#13#10'  imgA.Visible := False;'#13#10 +
    '  imgA.Hint := ''x'';'#13#10'  imgA.SetBounds(1, 2, 3, 4);'#13#10'end;'#13#10);
  lConverter := RunImageConverter(True);
  try
    AssertImageConverted(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ForcedImageConvertsDespiteCodeUse;
var
  lConverter: TImageListConverter;
begin
  WriteImageForm(ImageBlock('imgA', '', BitmapPicture(16, 16)), cPictureMembers, cPictureCode);
  lConverter := RunImageConverter(True, ['imgform.IMGA']);
  try
    AssertImageConverted(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA');
    Assert.Contains(FindFinding(lConverter, 'imgA').Notes.Text, 'imgA.Picture');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.EventSenderCastIsSkipped;
var
  lConverter: TImageListConverter;
begin
  WriteImageForm(ImageBlock('imgA', '    OnClick = imgAClick' + sLineBreak, BitmapPicture(16, 16)),
    '    imgA: TImage;'#13#10'    procedure imgAClick(Sender: TObject);'#13#10,
    'procedure TImgForm.imgAClick(Sender: TObject);'#13#10'begin'#13#10 +
    '  TImage(Sender).Picture.Assign(nil);'#13#10'end;'#13#10);
  lConverter := RunImageConverter(False);
  try
    AssertImageSkipped(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA', isrEventSenderCast);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.UnsupportedImagePropertyIsSkipped;
var
  lConverter: TImageListConverter;
begin
  // TVirtualImage has no OnProgress. CustomHint is published by TControl and therefore kept.
  WriteImageForm(ImageBlock('imgA', '    OnProgress = imgAProgress' + sLineBreak, BitmapPicture(16, 16)),
    '    imgA: TImage;'#13#10'    procedure imgAProgress(Sender: TObject; Stage: TProgressStage; ' +
    'PercentDone: Byte; RedrawNow: Boolean; const R: TRect; const Msg: string);'#13#10,
    'procedure TImgForm.imgAProgress(Sender: TObject; Stage: TProgressStage; PercentDone: Byte; ' +
    'RedrawNow: Boolean; const R: TRect; const Msg: string);'#13#10'begin'#13#10'end;'#13#10);
  lConverter := RunImageConverter(False);
  try
    AssertImageSkipped(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA', isrUnsupportedProperty);
    Assert.Contains(FindFinding(lConverter, 'imgA').Details.Text, 'OnProgress');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ProportionalShrinkIsSkipped;
var
  lConverter: TImageListConverter;
begin
  WriteImageForm(ImageBlock('imgA', '    Proportional = True' + sLineBreak, BitmapPicture(32, 32), 16, 16),
    '    imgA: TImage;'#13#10, '');
  lConverter := RunImageConverter(False);
  try
    AssertImageSkipped(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA', isrPictureShrunk);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.AnimatedGifIsSkipped;
var
  lFirst, lSecond: TBitmap;
  lGif: TGIFImage;
  lPicture: string;
  lConverter: TImageListConverter;
begin
  lFirst := NewBitmap(16, 16, clWhite);
  lSecond := NewBitmap(16, 16, clBlue);
  lGif := TGIFImage.Create;
  try
    lGif.Add(lFirst);
    lGif.Add(lSecond);
    lPicture := PictureDataLines('TGIFImage', GraphicData(lGif));
  finally
    lGif.Free;
    lSecond.Free;
    lFirst.Free;
  end;
  WriteImageForm(ImageBlock('imgAnim', '', lPicture), '    imgAnim: TImage;'#13#10, '');
  lConverter := RunImageConverter(False);
  try
    AssertImageSkipped(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgAnim', isrAnimatedPicture);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.RedeclaredTFormDoesNotHideTheVclBase;
var
  lConverter: TImageListConverter;
begin
  // an unrelated form inherits a component of the same name; an obsolete unit redeclares TForm. The ancestry of the
  // unrelated form ends at the VCL TForm, so it does not inherit imgA from TImgForm.
  WriteImageForm(ImageBlock('imgA', '', BitmapPicture(16, 16)), '    imgA: TImage;'#13#10, '');
  TFile.WriteAllBytes(TPath.Combine(ImageDir, 'OldForms.pas'), TEncoding.ASCII.GetBytes(
    'unit OldForms;'#13#10#13#10'interface'#13#10#13#10'uses'#13#10'  Vcl.Controls;'#13#10#13#10'type'#13#10 +
    '  TForm = class(TWinControl)'#13#10'  end;'#13#10#13#10'implementation'#13#10#13#10'end.'#13#10));
  TFile.WriteAllBytes(TPath.Combine(ImageDir, 'OtherForm.pas'), TEncoding.ASCII.GetBytes(
    'unit OtherForm;'#13#10#13#10'interface'#13#10#13#10'uses'#13#10'  Vcl.ExtCtrls, Vcl.Forms;'#13#10#13#10 +
    'type'#13#10'  TOtherForm = class(TForm)'#13#10'    imgA: TImage;'#13#10'  end;'#13#10#13#10 +
    'implementation'#13#10#13#10'{$R *.dfm}'#13#10#13#10'end.'#13#10));
  TFile.WriteAllBytes(TPath.Combine(ImageDir, 'OtherForm.dfm'), TEncoding.ASCII.GetBytes(
    'inherited OtherForm: TOtherForm'#13#10'  Caption = ''OtherForm'''#13#10 +
    '  inherited imgA: TImage'#13#10'    Left = 20'#13#10'  end'#13#10'end'#13#10));
  lConverter := RunImageConverter(False);
  try
    Assert.AreEqual(icsConvertible, FindFindingIn(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA').Status,
      FindFindingIn(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA').Details.Text);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ImagePassedToCastingHandlerIsSkipped;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  // imgA has no event, but FormCreate hands it to a handler of the form that casts Sender to TImage
  WriteImageForm(ImageBlock('imgA', '', BitmapPicture(16, 16)) + ImageBlock('imgB', '    OnClick = SharedClick' +
    sLineBreak, BitmapPicture(16, 16)), '    imgA: TImage;'#13#10'    imgB: TImage;'#13#10 +
    '    procedure FormCreate(Sender: TObject);'#13#10'    procedure SharedClick(Sender: TObject);'#13#10,
    'procedure TImgForm.FormCreate(Sender: TObject);'#13#10'begin'#13#10'  SharedClick(imgA);'#13#10'end;'#13#10 +
    #13#10'procedure TImgForm.SharedClick(Sender: TObject);'#13#10'begin'#13#10 +
    '  TImage(Sender).Picture.Assign(nil);'#13#10'end;'#13#10);
  lConverter := RunImageConverter(False);
  try
    AssertImageSkipped(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA', isrEventSenderCast);
    lFinding := FindFinding(lConverter, 'imgA');
    Assert.Contains(lFinding.Details.Text, 'imgA is passed to the event handler SharedClick');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ProportionalImageMustKeepItsSize;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lFinding: TImageListFinding;
begin
  // the 16x16 pictures fit their 40x30 controls; TImage would shrink them once a control becomes smaller
  WriteImageForm(
    ImageBlock('imgFixed', '    Proportional = True' + sLineBreak, BitmapPicture(16, 16)) +
    ImageBlock('imgAligned', '    Align = alTop' + sLineBreak + '    Proportional = True' + sLineBreak,
      BitmapPicture(16, 16)) +
    ImageBlock('imgAnchored', '    Anchors = [akLeft, akTop, akRight]' + sLineBreak + '    Proportional = True' +
      sLineBreak, BitmapPicture(16, 16)) +
    ImageBlock('imgConstrained', '    Constraints.MaxHeight = 12' + sLineBreak + '    Proportional = True' +
      sLineBreak, BitmapPicture(16, 16)) +
    ImageBlock('imgResized', '    Proportional = True' + sLineBreak, BitmapPicture(16, 16)) +
    ImageBlock('imgMoved', '    Proportional = True' + sLineBreak, BitmapPicture(16, 16)),
    '    imgFixed: TImage;'#13#10'    imgAligned: TImage;'#13#10'    imgAnchored: TImage;'#13#10 +
    '    imgConstrained: TImage;'#13#10'    imgResized: TImage;'#13#10'    imgMoved: TImage;'#13#10 +
    '    procedure FormCreate(Sender: TObject);'#13#10,
    'procedure TImgForm.FormCreate(Sender: TObject);'#13#10'begin'#13#10'  imgResized.SetBounds(0, 0, 8, 8);' +
    #13#10'  imgMoved.Left := 20;'#13#10'end;'#13#10);
  lConverter := RunImageConverter(False);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    for var lName in TArray<string>.Create('imgAligned', 'imgAnchored', 'imgConstrained', 'imgResized') do
      AssertImageSkipped(lResult, lName, isrProportionalResizable);
    for var lName in TArray<string>.Create('imgFixed', 'imgMoved') do
    begin
      lFinding := FindFindingIn(lResult, lName);
      Assert.AreEqual(icsConvertible, lFinding.Status, lName + ': ' + lFinding.Details.Text);
    end;
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ImageOutsideItsParentIsStillCompared;
var
  lConverter: TImageListConverter;
  lFinding: TImageListFinding;
begin
  // the stored position puts the image outside the form and Visible is False: verification still paints it
  WriteImageForm(ImageBlock('imgA', '    Visible = False' + sLineBreak, BitmapPicture(16, 16)).Replace(
    'Left = 8', 'Left = -500').Replace('Top = 8', 'Top = -500'), '    imgA: TImage;'#13#10, '');
  lConverter := RunImageConverter(False);
  try
    lFinding := FindFinding(lConverter, 'imgA');
    Assert.AreEqual(icsConvertible, lFinding.Status, lFinding.ErrorMessage + ' ' + lFinding.Details.Text);
    Assert.IsTrue((lFinding.MaxPixelDiff >= 0) and (lFinding.MaxPixelDiff <= 1));
    Assert.DoesNotContain(lFinding.Notes.Text, 'paints nothing');
    Assert.DoesNotContain(lFinding.Notes.Text, 'fully transparent');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.InterposerTFormKeepsTheInheritance;
var
  lConverter: TImageListConverter;
begin
  // OtherForm uses a unit whose interposer TForm descends from TImgForm: OtherForm inherits imgA
  WriteImageForm(ImageBlock('imgA', '', BitmapPicture(16, 16)), '    imgA: TImage;'#13#10, '');
  TFile.WriteAllBytes(TPath.Combine(ImageDir, 'Interposer.pas'), TEncoding.ASCII.GetBytes(
    'unit Interposer;'#13#10#13#10'interface'#13#10#13#10'uses'#13#10'  ImgForm;'#13#10#13#10'type'#13#10 +
    '  TForm = class(TImgForm)'#13#10'  end;'#13#10#13#10'implementation'#13#10#13#10'end.'#13#10));
  TFile.WriteAllBytes(TPath.Combine(ImageDir, 'OtherForm.pas'), TEncoding.ASCII.GetBytes(
    'unit OtherForm;'#13#10#13#10'interface'#13#10#13#10'uses'#13#10'  Vcl.ExtCtrls, Vcl.Forms, Interposer;' +
    #13#10#13#10'type'#13#10'  TOtherForm = class(TForm)'#13#10'  end;'#13#10#13#10 +
    'implementation'#13#10#13#10'{$R *.dfm}'#13#10#13#10'end.'#13#10));
  TFile.WriteAllBytes(TPath.Combine(ImageDir, 'OtherForm.dfm'), TEncoding.ASCII.GetBytes(
    'inherited OtherForm: TOtherForm'#13#10'  Caption = ''OtherForm'''#13#10 +
    '  inherited imgA: TImage'#13#10'    Left = 20'#13#10'  end'#13#10'end'#13#10));
  lConverter := RunImageConverter(False);
  try
    AssertImageSkipped(FindFileResult(lConverter, 'ImgForm.dfm'), 'imgA', isrVisualInheritance);
    Assert.DoesNotContain(FindFinding(lConverter, 'imgA').Details.Text, 'not resolved');
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.AutoSizeFollowsAlign;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lText, lBlock: string;
begin
  // AutoSize sets only the dimensions Align leaves free
  WriteImageForm(
    ImageBlock('imgTop', '    Align = alTop' + sLineBreak + '    AutoSize = True' + sLineBreak,
      BitmapPicture(16, 12, clWhite), 100, 90) +
    ImageBlock('imgLeft', '    Align = alLeft' + sLineBreak + '    AutoSize = True' + sLineBreak,
      BitmapPicture(16, 12, clWhite), 100, 90) +
    ImageBlock('imgClient', '    Align = alClient' + sLineBreak + '    AutoSize = True' + sLineBreak,
      BitmapPicture(16, 12, clWhite), 100, 90),
    '    imgTop: TImage;'#13#10'    imgLeft: TImage;'#13#10'    imgClient: TImage;'#13#10, '');
  lConverter := RunImageConverter(True);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    for var lName in TArray<string>.Create('imgTop', 'imgLeft', 'imgClient') do
      AssertImageConverted(lResult, lName);
    lText := DfmText(lResult);
    lBlock := ExtractObjectBlock(lText, 'imgTop');
    Assert.Contains(lBlock, 'Width = 100');
    Assert.Contains(lBlock, 'Height = 12');
    lBlock := ExtractObjectBlock(lText, 'imgLeft');
    Assert.Contains(lBlock, 'Width = 16');
    Assert.Contains(lBlock, 'Height = 90');
    lBlock := ExtractObjectBlock(lText, 'imgClient');
    Assert.Contains(lBlock, 'Width = 100');
    Assert.Contains(lBlock, 'Height = 90');
    Assert.AreEqual(0, CountSubstrings(lText, 'AutoSize'), lText);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.ListGlyphAndImageOfOneFileConvertInTurn;
var
  lOptions: TImageListConverterOptions;
  lDfmFile, lPasFile, lText: string;
  lBefore, lAfter: TBytes;

  function RunAll: TImageListConverter;
  begin
    lOptions := TImageListConverterOptions.Default;
    lOptions.Apply := True;
    lOptions.ConvertImageLists := True;
    lOptions.ConvertGlyphs := True;
    lOptions.ConvertImages := True;
    Result := TImageListConverter.Create(lOptions);
    try
      Result.AddInput(ImageDir);
      Result.Execute;
    except
      Result.Free;
      raise;
    end;
  end;

  procedure Expect(const aName: string; aStatus: TImageListConversionStatus; aReason: TImageListSkipReason);
  var
    lConverter: TImageListConverter;
    lFinding: TImageListFinding;
  begin
    lConverter := RunAll;
    try
      Assert.AreEqual(ifsWritten, FindFileResult(lConverter, 'GlyphListForm.dfm').Status, aName);
      lFinding := FindFinding(lConverter, aName);
      Assert.AreEqual(aStatus, lFinding.Status, aName + ': ' + lFinding.ErrorMessage + lFinding.Details.Text);
      if aStatus <> icsConverted then
        Assert.IsTrue(aReason in lFinding.SkipReasons);
      Assert.IsTrue(isrImageConversionPending in FindFinding(lConverter, 'imgA').SkipReasons, 'the image waits');
    finally
      lConverter.Free;
    end;
  end;

var
  lConverter: TImageListConverter;
begin
  // a form with an image list, a glyph and an image: lists first, then glyphs, then images, then nothing
  TDirectory.CreateDirectory(ImageDir);
  lDfmFile := TPath.Combine(ImageDir, 'GlyphListForm.dfm');
  lPasFile := TPath.Combine(ImageDir, 'GlyphListForm.pas');
  lText := TFile.ReadAllText(WorkFile('GlyphListForm.dfm'));
  Assert.IsTrue(EndsStr('end' + sLineBreak, lText));
  lText := Copy(lText, 1, Length(lText) - Length('end' + sLineBreak)) + ImageBlock('imgA', '',
    BitmapPicture(16, 16)) + 'end' + sLineBreak;
  TFile.WriteAllBytes(lDfmFile, TEncoding.ASCII.GetBytes(lText));
  lText := TFile.ReadAllText(WorkFile('GlyphListForm.pas')).Replace('    ImgEmpty: TImageList;',
    '    ImgEmpty: TImageList;'#13#10'    imgA: TImage;').Replace('Vcl.Controls, ', 'Vcl.Controls, Vcl.ExtCtrls, ');
  TFile.WriteAllBytes(lPasFile, TEncoding.ASCII.GetBytes(lText));

  Expect('ImgEmpty', icsConverted, isrListConversionPending);
  Expect('btnList', icsConverted, isrListConversionPending);
  lConverter := RunAll;
  try
    Assert.AreEqual(ifsWritten, FindFileResult(lConverter, 'GlyphListForm.dfm').Status);
    AssertImageConverted(FindFileResult(lConverter, 'GlyphListForm.dfm'), 'imgA');
  finally
    lConverter.Free;
  end;
  lBefore := TFile.ReadAllBytes(lDfmFile) + TFile.ReadAllBytes(lPasFile);
  lConverter := RunAll;
  try
    Assert.AreNotEqual(ifsWritten, FindFileResult(lConverter, 'GlyphListForm.dfm').Status);
  finally
    lConverter.Free;
  end;
  lAfter := TFile.ReadAllBytes(lDfmFile) + TFile.ReadAllBytes(lPasFile);
  Assert.IsTrue((Length(lBefore) = Length(lAfter)) and CompareMem(@lBefore[0], @lAfter[0], Length(lBefore)),
    'the fourth run changed the files');
  lText := TFile.ReadAllText(lPasFile);
  Assert.Contains(lText, 'ImgEmpty: TVirtualImageList;');
  Assert.Contains(lText, 'btnList: TSpeedButton;');
  Assert.Contains(lText, 'imgA: TVirtualImage;');
end;

procedure TImageListConverterTests.ImagePasFieldAndUsesAreUpdated;
var
  lConverter: TImageListConverter;
  lResult: TImageListFileResult;
  lPas, lDfm: string;
begin
  WriteImageForm(ImageBlock('imgA', '', BitmapPicture(16, 16)) + ImageBlock('imgB', '', BitmapPicture(16, 16)),
    '    imgA: TImage;'#13#10'    imgB: TImage;'#13#10, '');
  lConverter := RunImageConverter(True);
  try
    lResult := FindFileResult(lConverter, 'ImgForm.dfm');
    Assert.AreEqual(ifsWritten, lResult.Status, lResult.ErrorMessage);
    AssertImageConverted(lResult, 'imgA');
    AssertImageConverted(lResult, 'imgB');
    lPas := TFile.ReadAllText(TPath.Combine(ImageDir, 'ImgForm.pas'));
    Assert.Contains(lPas, 'imgA: TVirtualImage;');
    Assert.Contains(lPas, 'imgB: TVirtualImage;');
    Assert.DoesNotContain(lPas, ': TImage;');
    Assert.Contains(lPas, 'ImgFormImages: TImageCollection;');
    Assert.IsTrue(Pos('ImgFormImages: TImageCollection;', lPas) < Pos('imgA: TVirtualImage;', lPas),
      'the collection field opens the form class');
    for var lUnit in TArray<string>.Create('Vcl.BaseImageCollection', 'Vcl.ImageCollection', 'Vcl.VirtualImage') do
      Assert.Contains(lPas, lUnit);
    // identical pictures are stored once and both images show that item
    lDfm := TFile.ReadAllText(TPath.Combine(ImageDir, 'ImgForm.dfm'));
    Assert.AreEqual(1, CountSubstrings(lDfm, 'SourceImages = <'), lDfm);
    Assert.AreEqual(2, CountSubstrings(lDfm, 'ImageName = ''imgA'''), lDfm);
  finally
    lConverter.Free;
  end;
end;

procedure TImageListConverterTests.SecondImageRunChangesNothing;
var
  lConverter: TImageListConverter;
  lBefore, lAfter: TBytes;
begin
  WriteImageForm(ImageBlock('imgA', '    Transparent = True' + sLineBreak, BitmapPicture(16, 16)),
    '    imgA: TImage;'#13#10, '');
  lConverter := RunImageConverter(True);
  try
    Assert.AreEqual(ifsWritten, FindFileResult(lConverter, 'ImgForm.dfm').Status);
  finally
    lConverter.Free;
  end;
  lBefore := TFile.ReadAllBytes(TPath.Combine(ImageDir, 'ImgForm.dfm')) +
    TFile.ReadAllBytes(TPath.Combine(ImageDir, 'ImgForm.pas'));
  lConverter := RunImageConverter(True);
  try
    Assert.AreNotEqual(ifsWritten, FindFileResult(lConverter, 'ImgForm.dfm').Status);
  finally
    lConverter.Free;
  end;
  lAfter := TFile.ReadAllBytes(TPath.Combine(ImageDir, 'ImgForm.dfm')) +
    TFile.ReadAllBytes(TPath.Combine(ImageDir, 'ImgForm.pas'));
  Assert.IsTrue((Length(lBefore) = Length(lAfter)) and CompareMem(@lBefore[0], @lAfter[0], Length(lBefore)),
    'the second run changed the files');
end;

initialization
  RegisterClasses([TSpeedButton, TBitBtn, TImageCollection, TVirtualImageList, TActionList, TAction]);
  TDUnitX.RegisterTestFixture(TImageListConverterTests);

end.
