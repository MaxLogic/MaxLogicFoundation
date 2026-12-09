unit MaxLogic.Vcl.ImageCollectionShare.Tests;

{ Tests for MaxLogic.Vcl.ImageCollectionShare: moving forms from their own TImageCollection onto a shared one.
  Each test writes a shared module, a form (DFM and PAS) and a mapping to a temporary folder; the test exe needs
  sk4d.dll next to it for the image hashes. }

interface

uses
  System.Classes, System.SysUtils, System.UITypes,
  DUnitX.TestFramework,
  MaxLogic.Vcl.ImageCollectionShare;

type
  [TestFixture]
  TImageCollectionShareTests = class
  private
    fDir: string;
    fRed, fGray, fBlue: TBytes;
    function MakePng(aColor: TAlphaColor): TBytes;
    function HashOf(const aPng: TBytes): string;
    function CollectionText: string;
    procedure WriteShared;
    procedure WriteForm(const aPasBody: string = ''; const aImplementationUses: string = '');
    procedure WriteMapping(const aBlueConcept: string = 'Save'; const aBlueDecision: string = 'replace');
    function NewSharer(aApply: Boolean; const aExcludeMasks: TArray<string> = nil): TImageCollectionSharer;
    function Run(aApply: Boolean): TImageCollectionSharer;
    function FormDfm: string;
    function FormPas: string;
    function ReadText(const aFileName: string): string;
    function CountOf(const aText, aPart: string): Integer;
    procedure CheckUnchanged(aSharer: TImageCollectionSharer; const aReason: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure FullyMappedCollectionIsMovedOntoTheSharedCollection;
    [Test]
    procedure DisabledItemDropsTheButtonsDisabledImage;
    [Test]
    procedure SharedUnitIsAppendedToTheImplementationUses;
    [Test]
    procedure KeepItemLeavesTheCollectionUntouched;
    [Test]
    procedure CodeReferenceLeavesTheCollectionUntouched;
    [Test]
    procedure ReferenceFromAnotherDfmLeavesTheCollectionUntouched;
    [Test]
    procedure ConceptMissingInTheSharedCollectionIsSkipped;
    [Test]
    procedure DryRunWritesNothing;
  end;

implementation

uses
  System.IOUtils, System.Types, System.Skia,
  Vcl.ImageCollection,
  MaxLogic.Vcl.ImageCollectionTransfer;

const
  cRed = $FFFF0000;
  cGray = $FF808080;
  cBlue = $FF0000FF;

function SameBytes(const aLeft, aRight: TBytes): Boolean;
begin
  Result := (Length(aLeft) = Length(aRight)) and
    ((Length(aLeft) = 0) or CompareMem(@aLeft[0], @aRight[0], Length(aLeft)));
end;

{ TImageCollectionShareTests }

procedure TImageCollectionShareTests.Setup;
begin
  fDir := TPath.Combine(TPath.GetTempPath, 'icshare-test-' + TGUID.NewGuid.ToString.Trim(['{', '}']));
  TDirectory.CreateDirectory(fDir);
  fRed := MakePng(cRed);
  fGray := MakePng(cGray);
  fBlue := MakePng(cBlue);
  WriteShared;
end;

procedure TImageCollectionShareTests.TearDown;
begin
  if (fDir <> '') and TDirectory.Exists(fDir) then
    TDirectory.Delete(fDir, True);
end;

// a 16x16 square of aColor with a transparent 1 px border
function TImageCollectionShareTests.MakePng(aColor: TAlphaColor): TBytes;
var
  lSurface: ISkSurface;
  lPaint: ISkPaint;
begin
  lSurface := TSkSurface.MakeRaster(16, 16);
  lSurface.Canvas.Clear(TAlphaColors.Null);
  lPaint := TSkPaint.Create;
  lPaint.Color := aColor;
  lSurface.Canvas.DrawRect(RectF(1, 1, 15, 15), lPaint);
  Result := lSurface.MakeImageSnapshot.Encode(TSkEncodedImageFormat.PNG);
end;

function TImageCollectionShareTests.HashOf(const aPng: TBytes): string;
var
  lWidth, lHeight: Integer;
  lPixels: TBytes;
begin
  Assert.IsTrue(DecodeImagePixels(aPng, lWidth, lHeight, lPixels), 'decode');
  Result := ImagePixelHash(lWidth, lHeight, lPixels);
end;

// the form's collection as the IDE streams it: btnPrint (red), btnPrint_Disabled (gray), btnSave (blue)
function TImageCollectionShareTests.CollectionText: string;
const
  cNames: array [0 .. 2] of string = ('btnPrint', 'btnPrint_Disabled', 'btnSave');
var
  lCollection: TImageCollection;
  lPngs: array [0 .. 2] of TBytes;
  lPngStream: TBytesStream;
  lBinary, lText: TMemoryStream;
begin
  lPngs[0] := fRed;
  lPngs[1] := fGray;
  lPngs[2] := fBlue;
  lCollection := TImageCollection.Create(nil);
  lBinary := TMemoryStream.Create;
  lText := TMemoryStream.Create;
  try
    lCollection.Name := 'icButtons';
    for var i := 0 to High(cNames) do
    begin
      var lItem := lCollection.Images.Add;
      lItem.Name := cNames[i];
      lPngStream := TBytesStream.Create(lPngs[i]);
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

procedure TImageCollectionShareTests.WriteShared;
var
  lLines: TStringList;
begin
  lLines := TStringList.Create;
  try
    lLines.Add('object SharedImagesDM: TSharedImagesDM');
    lLines.Add('  Height = 240');
    lLines.Add('  Width = 320');
    lLines.Add('  object icIcons: TImageCollection');
    lLines.Add('    Images = <');
    lLines.Add('      item');
    lLines.Add('        Name = ''Print''');
    lLines.Add('      end');
    lLines.Add('      item');
    lLines.Add('        Name = ''Save''');
    lLines.Add('      end>');
    lLines.Add('    Left = 8');
    lLines.Add('    Top = 8');
    lLines.Add('  end');
    lLines.Add('end');
    lLines.LineBreak := #13#10;
    // in the scanned folder on purpose: the shared module itself is never changed
    TFile.WriteAllText(TPath.Combine(fDir, 'SharedImages.dfm'), lLines.Text, TEncoding.ANSI);
  finally
    lLines.Free;
  end;
end;

procedure TImageCollectionShareTests.WriteForm(const aPasBody, aImplementationUses: string);
var
  lLines: TStringList;
begin
  lLines := TStringList.Create;
  try
    lLines.LineBreak := #13#10;
    lLines.Add('object TestForm: TTestForm');
    lLines.Add('  Left = 0');
    lLines.Add('  Top = 0');
    lLines.Add('  Caption = ''Test''');
    for var lLine in CollectionText.Split([#10]) do
      lLines.Add('  ' + lLine);
    lLines.Add('  object vilButtons: TVirtualImageList');
    lLines.Add('    Images = <');
    lLines.Add('      item');
    lLines.Add('        CollectionIndex = 0');
    lLines.Add('        CollectionName = ''btnPrint''');
    lLines.Add('        Name = ''btnPrint''');
    lLines.Add('      end');
    lLines.Add('      item');
    lLines.Add('        CollectionIndex = 1');
    lLines.Add('        CollectionName = ''btnPrint_Disabled''');
    lLines.Add('        Name = ''btnPrint_Disabled''');
    lLines.Add('      end');
    lLines.Add('      item');
    lLines.Add('        CollectionIndex = 2');
    lLines.Add('        CollectionName = ''btnSave''');
    lLines.Add('        Name = ''btnSave''');
    lLines.Add('      end>');
    lLines.Add('    ImageCollection = icButtons');
    lLines.Add('    Left = 8');
    lLines.Add('    Top = 8');
    lLines.Add('  end');
    lLines.Add('  object btnPrint: TBitBtn');
    lLines.Add('    Left = 8');
    lLines.Add('    Top = 40');
    lLines.Add('    Caption = ''Print''');
    lLines.Add('    ImageIndex = 0');
    lLines.Add('    Images = vilButtons');
    lLines.Add('    PressedImageIndex = 0');
    lLines.Add('    DisabledImageIndex = 1');
    lLines.Add('  end');
    lLines.Add('  object btnSave: TSpeedButton');
    lLines.Add('    Left = 8');
    lLines.Add('    Top = 80');
    lLines.Add('    ImageIndex = 2');
    lLines.Add('    ImageName = ''btnSave''');
    lLines.Add('    Images = vilButtons');
    lLines.Add('    DisabledImageName = ''btnPrint_Disabled''');
    lLines.Add('  end');
    lLines.Add('  object vimLogo: TVirtualImage');
    lLines.Add('    Left = 8');
    lLines.Add('    Top = 120');
    lLines.Add('    Width = 16');
    lLines.Add('    Height = 16');
    lLines.Add('    ImageCollection = icButtons');
    lLines.Add('    ImageWidth = 0');
    lLines.Add('    ImageHeight = 0');
    lLines.Add('    ImageIndex = 2');
    lLines.Add('    ImageName = ''btnSave''');
    lLines.Add('  end');
    lLines.Add('end');
    TFile.WriteAllText(TPath.Combine(fDir, 'TestForm.dfm'), lLines.Text, TEncoding.ANSI);

    lLines.Clear;
    lLines.Add('unit TestForm;');
    lLines.Add('');
    lLines.Add('interface');
    lLines.Add('');
    lLines.Add('uses');
    lLines.Add('  System.Classes, Vcl.Controls, Vcl.Forms, Vcl.Buttons, Vcl.BaseImageCollection, Vcl.ImageCollection,');
    lLines.Add('  Vcl.ImgList, Vcl.VirtualImageList, Vcl.VirtualImage;');
    lLines.Add('');
    lLines.Add('type');
    lLines.Add('  TTestForm = class(TForm)');
    lLines.Add('    icButtons: TImageCollection;');
    lLines.Add('    vilButtons: TVirtualImageList;');
    lLines.Add('    btnPrint: TBitBtn;');
    lLines.Add('    btnSave: TSpeedButton;');
    lLines.Add('    vimLogo: TVirtualImage;');
    lLines.Add('  private');
    lLines.Add('    procedure Refresh;');
    lLines.Add('  end;');
    lLines.Add('');
    lLines.Add('implementation');
    lLines.Add('');
    if aImplementationUses <> '' then
    begin
      lLines.Add(aImplementationUses);
      lLines.Add('');
    end;
    lLines.Add('{$R *.dfm}');
    lLines.Add('');
    lLines.Add('procedure TTestForm.Refresh;');
    lLines.Add('begin');
    if aPasBody <> '' then
      lLines.Add(aPasBody);
    lLines.Add('end;');
    lLines.Add('');
    lLines.Add('end.');
    TFile.WriteAllText(TPath.Combine(fDir, 'TestForm.pas'), lLines.Text, TEncoding.ANSI);
  finally
    lLines.Free;
  end;
end;

procedure TImageCollectionShareTests.WriteMapping(const aBlueConcept, aBlueDecision: string);
var
  lText: string;
begin
  lText := 'hash,width,height,state,concept,decision,uses,first_use,note'#13#10 +
    HashOf(fRed) + ',16,16,normal,Print,replace,1,TestForm.dfm:001,'#13#10 +
    HashOf(fGray) + ',16,16,disabled,Print,replace,1,TestForm.dfm:002,"gray, as the list draws it"'#13#10 +
    HashOf(fBlue) + ',16,16,normal,' + aBlueConcept + ',' + aBlueDecision + ',1,TestForm.dfm:003,'#13#10;
  // TEncoding.UTF8 writes the BOM, which the mapping may have
  TFile.WriteAllText(TPath.Combine(fDir, 'mapping.csv'), lText, TEncoding.UTF8);
end;

function TImageCollectionShareTests.NewSharer(aApply: Boolean;
  const aExcludeMasks: TArray<string>): TImageCollectionSharer;
var
  lOptions: TImageShareOptions;
begin
  lOptions := TImageShareOptions.Default;
  lOptions.MappingFile := TPath.Combine(fDir, 'mapping.csv');
  lOptions.SharedDfm := TPath.Combine(fDir, 'SharedImages.dfm');
  lOptions.SharedCollection := 'SharedImagesDM.icIcons';
  lOptions.SharedUnit := 'SharedImages';
  lOptions.Apply := aApply;
  lOptions.ExcludeMasks := aExcludeMasks;
  lOptions.BaseDir := fDir;
  Result := TImageCollectionSharer.Create(lOptions);
  Result.AddInput(fDir);
end;

function TImageCollectionShareTests.Run(aApply: Boolean): TImageCollectionSharer;
begin
  Result := NewSharer(aApply);
  Result.Execute;
end;

function TImageCollectionShareTests.ReadText(const aFileName: string): string;
begin
  Result := TFile.ReadAllText(aFileName, TEncoding.ANSI);
end;

function TImageCollectionShareTests.FormDfm: string;
begin
  Result := ReadText(TPath.Combine(fDir, 'TestForm.dfm'));
end;

function TImageCollectionShareTests.FormPas: string;
begin
  Result := ReadText(TPath.Combine(fDir, 'TestForm.pas'));
end;

function TImageCollectionShareTests.CountOf(const aText, aPart: string): Integer;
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

// the collection was reported with aReason and neither file changed
procedure TImageCollectionShareTests.CheckUnchanged(aSharer: TImageCollectionSharer; const aReason: string);
var
  lDfm, lPas: TBytes;
begin
  lDfm := TFile.ReadAllBytes(TPath.Combine(fDir, 'TestForm.dfm'));
  lPas := TFile.ReadAllBytes(TPath.Combine(fDir, 'TestForm.pas'));
  aSharer.Execute;
  Assert.AreEqual(0, aSharer.ErrorCount, aSharer.Messages.Text);
  Assert.AreEqual(0, aSharer.MovedCount, 'moved');
  Assert.IsTrue(aSharer.Results.Count >= 1, 'results');
  Assert.AreEqual(Ord(isoSkipped), Ord(aSharer.Results[0].Outcome), 'outcome');
  Assert.AreEqual(aReason, aSharer.Results[0].Reason, aSharer.Results[0].Detail);
  Assert.AreEqual(0, aSharer.ChangedFiles.Count, 'changed files');
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(TPath.Combine(fDir, 'TestForm.dfm')), lDfm), 'the DFM changed');
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(TPath.Combine(fDir, 'TestForm.pas')), lPas), 'the PAS changed');
end;

procedure TImageCollectionShareTests.FullyMappedCollectionIsMovedOntoTheSharedCollection;
var
  lSharer: TImageCollectionSharer;
  lDfm, lPas, lError: string;
  lInput: TBytesStream;
  lBinary: TMemoryStream;
begin
  WriteForm;
  WriteMapping;
  lSharer := Run(True);
  try
    Assert.AreEqual(0, lSharer.ErrorCount, lSharer.Messages.Text);
    Assert.IsFalse(lSharer.Fatal, 'fatal');
    // the shared module in the same folder is not scanned
    Assert.AreEqual(1, lSharer.DfmCount, 'DFMs scanned');
    Assert.AreEqual(1, lSharer.MovedCount, 'moved');
    Assert.AreEqual(1, lSharer.Results[0].ListCount, 'lists');
    Assert.AreEqual(1, lSharer.Results[0].ImageCount, 'images');
    Assert.AreEqual(2, lSharer.ChangedFiles.Count, 'changed files');
  finally
    lSharer.Free;
  end;

  lDfm := FormDfm;
  Assert.IsFalse(lDfm.Contains('TImageCollection'), 'the collection is still in the DFM');
  Assert.IsFalse(lDfm.Contains('icButtons'), 'icButtons is still referenced');
  Assert.AreEqual(2, CountOf(lDfm, 'ImageCollection = SharedImagesDM.icIcons'), 'list and image rebound');
  // the list: CollectionIndex goes, the concept by name, names and order stay
  Assert.IsFalse(lDfm.Contains('CollectionIndex'), 'CollectionIndex');
  Assert.AreEqual(2, CountOf(lDfm, 'CollectionName = ''Print'''), 'Print items');
  Assert.AreEqual(1, CountOf(lDfm, 'CollectionName = ''Save'''), 'Save item');
  Assert.IsTrue(lDfm.Contains(
    '      item'#13#10'        CollectionName = ''Print'''#13#10'        Name = ''btnPrint_Disabled'''#13#10),
    'the disabled item keeps its name');
  Assert.IsTrue((Pos('Name = ''btnPrint''', lDfm) < Pos('Name = ''btnPrint_Disabled''', lDfm)) and
    (Pos('Name = ''btnPrint_Disabled''', lDfm) < Pos('Name = ''btnSave''', lDfm)), 'item order');
  Assert.IsTrue(lDfm.Contains('    DisabledGrayscale = True'#13#10'    Images = <'), 'DisabledGrayscale');
  // the image: by name, whatever the index in the shared collection
  Assert.IsTrue(lDfm.Contains('    ImageIndex = -1'#13#10'    ImageName = ''Save'''#13#10'  end'), 'image name');
  Assert.IsTrue(lDfm.EndsWith('end'#13#10), 'line breaks');

  lInput := TBytesStream.Create(TEncoding.UTF8.GetBytes(lDfm));
  lBinary := TMemoryStream.Create;
  try
    lError := '';
    try
      ObjectTextToBinary(lInput, lBinary);
    except
      on e: Exception do
        lError := e.Message;
    end;
    Assert.AreEqual('', lError, 'the new DFM converts');
  finally
    lBinary.Free;
    lInput.Free;
  end;

  lPas := FormPas;
  Assert.IsFalse(lPas.Contains('icButtons'), 'the field is still declared');
  Assert.IsTrue(lPas.Contains('  TTestForm = class(TForm)'#13#10'    vilButtons: TVirtualImageList;'), 'field line');
  Assert.IsTrue(lPas.Contains('implementation'#13#10#13#10'uses'#13#10'  SharedImages;'#13#10#13#10'{$R *.dfm}'),
    'implementation uses');
end;

procedure TImageCollectionShareTests.DisabledItemDropsTheButtonsDisabledImage;
var
  lSharer: TImageCollectionSharer;
  lDfm: string;
begin
  WriteForm;
  WriteMapping;
  lSharer := Run(True);
  try
    Assert.AreEqual(0, lSharer.ErrorCount, lSharer.Messages.Text);
    Assert.AreEqual(2, lSharer.Results[0].DisabledRefCount, 'disabled references');
  finally
    lSharer.Free;
  end;
  lDfm := FormDfm;
  Assert.IsFalse(lDfm.Contains('DisabledImageIndex'), 'TBitBtn.DisabledImageIndex');
  Assert.IsFalse(lDfm.Contains('DisabledImageName'), 'TSpeedButton.DisabledImageName');
  Assert.IsTrue(lDfm.Contains('    Images = vilButtons'#13#10'    PressedImageIndex = 0'#13#10'  end'),
    'PressedImageIndex stays');
end;

procedure TImageCollectionShareTests.SharedUnitIsAppendedToTheImplementationUses;
var
  lSharer: TImageCollectionSharer;
begin
  WriteForm('', 'uses'#13#10'  System.SysUtils;');
  WriteMapping;
  lSharer := Run(True);
  try
    Assert.AreEqual(0, lSharer.ErrorCount, lSharer.Messages.Text);
    Assert.AreEqual(1, lSharer.MovedCount, 'moved');
  finally
    lSharer.Free;
  end;
  Assert.IsTrue(FormPas.Contains('implementation'#13#10#13#10'uses'#13#10'  System.SysUtils, SharedImages;'#13#10),
    FormPas);
end;

procedure TImageCollectionShareTests.KeepItemLeavesTheCollectionUntouched;
var
  lSharer: TImageCollectionSharer;
begin
  WriteForm;
  WriteMapping('Save', 'keep');
  lSharer := NewSharer(True);
  try
    CheckUnchanged(lSharer, 'mixed decisions');
    Assert.IsTrue(lSharer.Results[0].Detail.Contains('btnSave (keep)'), lSharer.Results[0].Detail);
  finally
    lSharer.Free;
  end;
end;

procedure TImageCollectionShareTests.CodeReferenceLeavesTheCollectionUntouched;
var
  lSharer: TImageCollectionSharer;
begin
  WriteForm('  icButtons.Images.Clear;');
  WriteMapping;
  lSharer := NewSharer(True);
  try
    CheckUnchanged(lSharer, 'code reference');
  finally
    lSharer.Free;
  end;
end;

procedure TImageCollectionShareTests.ReferenceFromAnotherDfmLeavesTheCollectionUntouched;
var
  lSharer: TImageCollectionSharer;
begin
  WriteForm;
  WriteMapping;
  TFile.WriteAllText(TPath.Combine(fDir, 'OtherForm.dfm'), 'object OtherForm: TOtherForm'#13#10 +
    '  object vilOther: TVirtualImageList'#13#10'    ImageCollection = TestForm.icButtons'#13#10'  end'#13#10 +
    'end'#13#10, TEncoding.ANSI);
  // the other DFM is only a reference: it has no collection to move
  lSharer := NewSharer(True, ['OtherForm.dfm']);
  try
    CheckUnchanged(lSharer, 'other DFM reference');
    Assert.AreEqual(1, lSharer.DfmCount, 'DFMs scanned');
  finally
    lSharer.Free;
  end;
end;

procedure TImageCollectionShareTests.ConceptMissingInTheSharedCollectionIsSkipped;
var
  lSharer: TImageCollectionSharer;
begin
  WriteForm;
  WriteMapping('Export', 'replace');
  lSharer := NewSharer(True);
  try
    CheckUnchanged(lSharer, 'concept missing in shared collection');
    Assert.AreEqual('Export', lSharer.Results[0].Detail);
  finally
    lSharer.Free;
  end;
end;

procedure TImageCollectionShareTests.DryRunWritesNothing;
var
  lSharer: TImageCollectionSharer;
  lDfm, lPas: TBytes;
begin
  WriteForm;
  WriteMapping;
  lDfm := TFile.ReadAllBytes(TPath.Combine(fDir, 'TestForm.dfm'));
  lPas := TFile.ReadAllBytes(TPath.Combine(fDir, 'TestForm.pas'));
  lSharer := Run(False);
  try
    Assert.AreEqual(0, lSharer.ErrorCount, lSharer.Messages.Text);
    Assert.AreEqual(1, lSharer.MovedCount, 'to move');
    Assert.AreEqual(2, lSharer.ChangedFiles.Count, 'files that would change');
    Assert.IsTrue(lSharer.BuildSummaryText.StartsWith('Share (dry run): 1 DFMs scanned, 1 collections to move'),
      lSharer.BuildSummaryText);
  finally
    lSharer.Free;
  end;
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(TPath.Combine(fDir, 'TestForm.dfm')), lDfm), 'the DFM changed');
  Assert.IsTrue(SameBytes(TFile.ReadAllBytes(TPath.Combine(fDir, 'TestForm.pas')), lPas), 'the PAS changed');
  Assert.AreEqual(0, Length(TDirectory.GetFiles(fDir, '*.icshare.*')), 'temporary or backup files');
end;

initialization
  TDUnitX.RegisterTestFixture(TImageCollectionShareTests);

end.
