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
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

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
  end;

implementation

uses
  System.IOUtils, System.StrUtils,
  Winapi.Windows,
  Vcl.Graphics, Vcl.ImageCollection, Vcl.Imaging.pngimage;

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
    Assert.AreEqual(icsSkipped, lFinding.Status);
    Assert.IsTrue(isrStrictReference in lFinding.SkipReasons);
    Assert.IsTrue(ContainsText(lFinding.Details.Text, 'TBalloonHint.Images is typed TImageList'),
      lFinding.Details.Text);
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
  Assert.AreEqual(ircStrict, CheckImageListPropertyType('TBalloonHint', 'Images', lDetail), lDetail);
  Assert.AreEqual(ircUnknown, CheckImageListPropertyType('TcxButton', 'Images', lDetail), lDetail);
  Assert.AreEqual(ircUnknown, CheckImageListPropertyType('TToolBar', 'NoSuchImages', lDetail), lDetail);
end;

initialization
  TDUnitX.RegisterTestFixture(TImageListConverterTests);

end.
