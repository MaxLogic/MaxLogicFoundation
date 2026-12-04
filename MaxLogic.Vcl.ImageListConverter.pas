unit MaxLogic.Vcl.ImageListConverter;

{
  Offline converter for design-time TImageList components (text DFM + PAS).

  A convertible TImageList keeps its name but becomes a TVirtualImageList. Its images move, in order, as 32-bit
  PNGs with alpha into a new TImageCollection. Every converted list is verified in memory before anything is
  written: the new DFM block must parse, the image count and order must match and every image must render like the
  original at the original size. See readme.ImageListConverter.md for usage, skip rules and limitations.
}

interface

uses
  System.Classes, System.Generics.Collections, System.SysUtils;

type
  TImageListConversionStatus = (icsConvertible, icsConverted, icsSkipped, icsNotConverted, icsError);

  TImageListSkipReason = (
    isrMutatedInCode,
    isrPassedAsImageList,
    isrWithStatement,
    isrStrictReference,
    isrUnknownReference,
    isrDataModuleShared,
    isrVisualInheritance,
    isrEventHandler,
    isrNoUnit,
    isrFieldDeclaration);
  TImageListSkipReasons = set of TImageListSkipReason;

  TImageListFinding = class
  private
    fListName: string;
    fListClass: string;
    fOwnerName: string;
    fOwnerClass: string;
    fLine: Integer;
    fStatus: TImageListConversionStatus;
    fSkipReasons: TImageListSkipReasons;
    fImageCount: Integer;
    fImageWidth: Integer;
    fImageHeight: Integer;
    fColorDepth: string;
    fCollectionName: string;
    fMaxPixelDiff: Integer;
    fVerificationPath: string;
    fErrorMessage: string;
    fDetails: TStringList;
    fNotes: TStringList;
  public
    constructor Create;
    destructor Destroy; override;
    procedure AddSkip(aReason: TImageListSkipReason; const aDetail: string);
    procedure AddNote(const aNote: string);
    procedure MarkError(const aMessage: string);
    property ListName: string read fListName write fListName;
    property ListClass: string read fListClass write fListClass;
    property OwnerName: string read fOwnerName write fOwnerName;
    property OwnerClass: string read fOwnerClass write fOwnerClass;
    /// <summary>1-based DFM line of the component header.</summary>
    property Line: Integer read fLine write fLine;
    property Status: TImageListConversionStatus read fStatus write fStatus;
    property SkipReasons: TImageListSkipReasons read fSkipReasons;
    property ImageCount: Integer read fImageCount write fImageCount;
    property ImageWidth: Integer read fImageWidth write fImageWidth;
    property ImageHeight: Integer read fImageHeight write fImageHeight;
    property ColorDepth: string read fColorDepth write fColorDepth;
    property CollectionName: string read fCollectionName write fCollectionName;
    /// <summary>Largest per-channel difference between original and converted rendering; -1 when not verified.</summary>
    property MaxPixelDiff: Integer read fMaxPixelDiff write fMaxPixelDiff;
    property VerificationPath: string read fVerificationPath write fVerificationPath;
    property ErrorMessage: string read fErrorMessage write fErrorMessage;
    /// <summary>Evidence for skip reasons and errors (file:line plus what was found).</summary>
    property Details: TStringList read fDetails;
    /// <summary>Informational notes that did not block the conversion.</summary>
    property Notes: TStringList read fNotes;
  end;

  TImageListFileStatus = (ifsNoCandidates, ifsBinarySkipped, ifsNothingToConvert, ifsWouldChange, ifsWritten,
    ifsError);

  TImageListFileResult = class
  private
    fDfmFile: string;
    fPasFile: string;
    fStatus: TImageListFileStatus;
    fErrorMessage: string;
    fFindings: TObjectList<TImageListFinding>;
    fNewDfmBytes: TBytes;
    fNewPasBytes: TBytes;
  public
    constructor Create(const aDfmFile: string);
    destructor Destroy; override;
    property DfmFile: string read fDfmFile;
    property PasFile: string read fPasFile write fPasFile;
    property Status: TImageListFileStatus read fStatus write fStatus;
    property ErrorMessage: string read fErrorMessage write fErrorMessage;
    property Findings: TObjectList<TImageListFinding> read fFindings;
    /// <summary>Converted DFM bytes (also filled in dry-run mode); empty when the file does not change.</summary>
    property NewDfmBytes: TBytes read fNewDfmBytes write fNewDfmBytes;
    /// <summary>Converted PAS bytes (also filled in dry-run mode); empty when the file does not change.</summary>
    property NewPasBytes: TBytes read fNewPasBytes write fNewPasBytes;
  end;

  TImageListConverterOptions = record
    Apply: Boolean;
    Backup: Boolean;
    AllowUnknownRefs: Boolean;
    IncludeMasks: TArray<string>;
    ExcludeMasks: TArray<string>;
    class function Default: TImageListConverterOptions; static;
  end;

  TImageListRefCompatibility = (ircCompatible, ircStrict, ircUnknown);

  TImageListConverter = class
  private
    fOptions: TImageListConverterOptions;
    fInputs: TStringList;
    fResults: TObjectList<TImageListFileResult>;
    fGlobalNotes: TStringList;
    fComInitialized: Boolean;
    fState: TObject;
    procedure CheckEnvironment;
  public
    constructor Create(const aOptions: TImageListConverterOptions);
    destructor Destroy; override;
    /// <summary>Adds a root folder (scanned recursively) or a single .dfm/.pas file.</summary>
    procedure AddInput(const aPath: string);
    /// <summary>Scans, analyses, converts in memory and verifies; writes only when Options.Apply is set.</summary>
    procedure Execute;
    function BuildMarkdownReport: string;
    function BuildJsonReport: string;
    function BuildSummaryText: string;
    function ErrorCount: Integer;
    property Options: TImageListConverterOptions read fOptions;
    property Results: TObjectList<TImageListFileResult> read fResults;
    property GlobalNotes: TStringList read fGlobalNotes;
  end;

function ImageListSkipReasonText(aReason: TImageListSkipReason): string;
function ImageListSkipReasonKey(aReason: TImageListSkipReason): string;
function ImageListStatusText(aStatus: TImageListConversionStatus): string;
function ImageListFileStatusText(aStatus: TImageListFileStatus): string;

/// <summary>
/// Checks, via RTTI of the VCL classes linked into this unit, whether a DFM property of a standard VCL class can
/// hold a TVirtualImageList. Returns ircUnknown for classes this unit does not know.
/// </summary>
function CheckImageListPropertyType(const aClassName, aPropertyPath: string; out aDetail: string):
  TImageListRefCompatibility;

implementation

uses
  System.Character, System.Generics.Defaults, System.IOUtils, System.JSON, System.Masks, System.Math, System.StrUtils, System.TypInfo,
  Winapi.ActiveX, Winapi.CommCtrl, Winapi.Windows,
  Vcl.ActnCtrls, Vcl.ActnList, Vcl.ActnMan, Vcl.ActnMenus, Vcl.ActnPopup, Vcl.BaseImageCollection, Vcl.ButtonGroup,
  Vcl.Buttons, Vcl.CategoryButtons, Vcl.ComCtrls, Vcl.Controls, Vcl.DBCtrls, Vcl.ExtCtrls, Vcl.Forms, Vcl.Graphics,
  Vcl.ImageCollection, Vcl.ImgList, Vcl.Imaging.pngimage, Vcl.Menus, Vcl.StdCtrls, Vcl.Tabs, Vcl.Themes,
  Vcl.VirtualImage, Vcl.VirtualImageList, Vcl.WinXCtrls;

const
  cConvertedClassName = 'TImageList';
  cMaxRoundingDiff = 1;
  cMaxUsesLineLength = 120;
  cCollectionSuffix = 'Collection';
  cCollectionLeftOffset = 48;
  cTempSuffix = '.ilconv.tmp';
  cBackupSuffix = '.ilconv.bak';

  cRequiredUnits: array [0 .. 2] of string = ('Vcl.BaseImageCollection', 'Vcl.ImageCollection',
    'Vcl.VirtualImageList');

  // Members that mutate the list or draw/extract its images directly (see readme, "Skip rules").
  cMutatingMembers: array [0 .. 34] of string = ('add', 'addmasked', 'addicon', 'addimage', 'addimages',
    'insert', 'insertmasked', 'inserticon', 'replace', 'replacemasked', 'replaceicon', 'delete', 'clear', 'move',
    'draw', 'drawoverlay', 'getbitmap', 'geticon', 'getimagebitmap', 'getmaskbitmap', 'assign', 'setsize',
    'colordepth', 'masked', 'bkcolor', 'handle', 'fileload', 'getresource', 'getinstres', 'resourceload',
    'resinstload', 'overlay', 'imagetype', 'shareimages', 'allocby');

  // Write access to these members changes the geometry of the list.
  cGeometryMembers: array [0 .. 1] of string = ('width', 'height');

  // Property names that are TCustomImageList-typed on standard VCL classes. Used only as a fallback in code when
  // the receiving object's type cannot be resolved; DFM references are always checked with RTTI.
  cCompatiblePropertyNames: array [0 .. 9] of string = ('images', 'hotimages', 'disabledimages', 'largeimages',
    'smallimages', 'stateimages', 'submenuimages', 'groupheaderimages', 'largedisabledimages', 'icons');

  cOtherImageListClassHints: array [0 .. 2] of string = ('imagelist', 'imagecollection', 'iconlist');

type
  { ---------------------------------------------------------------------------------------------------------------- }
  { Text files                                                                                                        }
  { ---------------------------------------------------------------------------------------------------------------- }

  TTextFileContent = record
    Bytes: TBytes;
    Text: string;
    Encoding: TEncoding;
    PreambleSize: Integer;
    LineBreak: string;
  end;

  { ---------------------------------------------------------------------------------------------------------------- }
  { DFM structure                                                                                                     }
  { ---------------------------------------------------------------------------------------------------------------- }

  TDfmObjectKind = (dokObject, dokInherited, dokInline);

  TDfmPropertyRef = record
    Path: string;
    Value: string;
    Line: Integer;
    InCollectionItem: Boolean;
  end;

  TDfmObjectInfo = class
  private
    fName: string;
    fObjClassName: string;
    fKind: TDfmObjectKind;
    fHeaderLine: Integer;
    fEndLine: Integer;
    fIndent: string;
    fParent: TDfmObjectInfo;
    fProps: TList<TDfmPropertyRef>;
  public
    constructor Create;
    destructor Destroy; override;
    function HasEventProperty(out aEventName: string): Boolean;
    property Name: string read fName;
    property ObjClassName: string read fObjClassName;
    property Kind: TDfmObjectKind read fKind;
    property HeaderLine: Integer read fHeaderLine;
    property EndLine: Integer read fEndLine;
    property Indent: string read fIndent;
    property Parent: TDfmObjectInfo read fParent;
    property Props: TList<TDfmPropertyRef> read fProps;
  end;

  TDfmFrameKind = (dfkObject, dfkCollection, dfkItem);

  TDfmFrame = record
    Kind: TDfmFrameKind;
    Obj: TDfmObjectInfo;
    CollectionProp: string;
  end;

  TDfmDocument = class
  private
    fFileName: string;
    fContent: TTextFileContent;
    fLines: TArray<string>;
    fBreaks: TArray<string>;
    fObjects: TObjectList<TDfmObjectInfo>;
    fRoot: TDfmObjectInfo;
    fIsBinary: Boolean;
    fParseError: string;
    procedure SplitLines(const aText: string);
  public
    constructor Create(const aFileName: string);
    destructor Destroy; override;
    function Load: Boolean;
    function ParseText(const aText: string): Boolean;
    function FindObject(const aName: string): TDfmObjectInfo;
    function ObjectText(aObj: TDfmObjectInfo): string;
    property FileName: string read fFileName;
    property Content: TTextFileContent read fContent;
    property Lines: TArray<string> read fLines;
    property Breaks: TArray<string> read fBreaks;
    property Objects: TObjectList<TDfmObjectInfo> read fObjects;
    property Root: TDfmObjectInfo read fRoot;
    property IsBinary: Boolean read fIsBinary;
    property ParseError: string read fParseError;
  end;

  { ---------------------------------------------------------------------------------------------------------------- }
  { Pascal source                                                                                                    }
  { ---------------------------------------------------------------------------------------------------------------- }

  TPasTokenKind = (ptkIdent, ptkSymbol, ptkString, ptkNumber);

  TPasToken = record
    Kind: TPasTokenKind;
    Text: string;
    Pos: Integer;
    Len: Integer;
    Line: Integer;
  end;

  TPasUnitInfo = class
  private
    fFileName: string;
    fTokens: TArray<TPasToken>;
    fImageListVars: TDictionary<string, Integer>;
    fDecls: TDictionary<string, string>;
    procedure CollectDeclarations;
  public
    constructor Create(const aFileName: string);
    destructor Destroy; override;
    function IsIdent(aIndex: Integer; const aText: string): Boolean;
    function IsSymbol(aIndex: Integer; const aText: string): Boolean;
    function TokenText(aIndex: Integer): string;
    function DeclaredType(const aName: string): string;
    property FileName: string read fFileName;
    property Tokens: TArray<TPasToken> read fTokens;
    property ImageListVars: TDictionary<string, Integer> read fImageListVars;
  end;

  TCodeOccurrence = record
    UnitInfo: TPasUnitInfo;
    TokenIndex: Integer;
    Qualifier: string;
  end;

  { ---------------------------------------------------------------------------------------------------------------- }
  { Conversion state                                                                                                  }
  { ---------------------------------------------------------------------------------------------------------------- }

  TCandidate = class
  private
    fDoc: TDfmDocument;
    fObj: TDfmObjectInfo;
    fFinding: TImageListFinding;
    fFileResult: TImageListFileResult;
    fOwnerNames: TStringList;
    fFieldTokenIndex: Integer;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  TPremultiplyInverse = array [0 .. 255, 0 .. 255] of Byte;
  PPremultiplyInverse = ^TPremultiplyInverse;

  TConverterState = class
  private
    fDocs: TObjectList<TDfmDocument>;
    fIncludedDocs: TList<TDfmDocument>;
    fUnits: TObjectList<TPasUnitInfo>;
    fUnitsByFile: TDictionary<string, TPasUnitInfo>;
    fCandidates: TObjectList<TCandidate>;
    fCandidatesByName: TObjectDictionary<string, TList<TCandidate>>;
    fOccurrences: TObjectDictionary<string, TList<TCodeOccurrence>>;
    fClassAncestors: TDictionary<string, string>;
    fImageListParamRoutines: TDictionary<string, string>;
    fInheritedListObjects: TObjectDictionary<string, TStringList>;
    fInverse: PPremultiplyInverse;
    fInverseReady: Boolean;
    fUseThemedEmulation: Boolean;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  TConverterRoot = class(TComponent)
  protected
    procedure GetChildren(aProc: TGetChildProc; aRoot: TComponent); override;
  end;

  TThemedBitmapProvider = class
  public
    procedure GetBitmap(aSourceImage: TWICImage; aWidth, aHeight: Integer; out aBitmap: TBitmap);
  end;

  TPixelBuffer = TArray<TRGBQuad>;

  TTextEdit = record
    Pos: Integer;
    DeleteLen: Integer;
    Text: string;
  end;

  EImageListConversion = class(Exception);

var
  gKnownClasses: TDictionary<string, TClass>;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Helpers                                                                                                           }
{ ------------------------------------------------------------------------------------------------------------------ }

function ImageListSkipReasonKey(aReason: TImageListSkipReason): string;
begin
  case aReason of
    isrMutatedInCode:
      Result := 'mutated-or-drawn-in-code';
    isrPassedAsImageList:
      Result := 'passed-as-TImageList';
    isrWithStatement:
      Result := 'with-statement';
    isrStrictReference:
      Result := 'strict-TImageList-property';
    isrUnknownReference:
      Result := 'unknown-reference-needs-review';
    isrDataModuleShared:
      Result := 'datamodule-shared';
    isrVisualInheritance:
      Result := 'visual-inheritance';
    isrEventHandler:
      Result := 'event-handler';
    isrNoUnit:
      Result := 'no-unit';
    isrFieldDeclaration:
      Result := 'field-declaration';
  else
    Result := 'unknown';
  end;
end;

function ImageListSkipReasonText(aReason: TImageListSkipReason): string;
begin
  case aReason of
    isrMutatedInCode:
      Result := 'mutated or drawn from in code';
    isrPassedAsImageList:
      Result := 'passed to a TImageList-typed variable or parameter';
    isrWithStatement:
      Result := 'used in a with statement (needs manual review)';
    isrStrictReference:
      Result := 'referenced by a property typed TImageList';
    isrUnknownReference:
      Result := 'referenced by an unknown or third-party property (needs manual review)';
    isrDataModuleShared:
      Result := 'lives in a data module and is used from other units';
    isrVisualInheritance:
      Result := 'visual form inheritance (inherited/overridden in another DFM)';
    isrEventHandler:
      Result := 'has an event handler assigned';
    isrNoUnit:
      Result := 'no matching .pas unit';
    isrFieldDeclaration:
      Result := 'field declaration not found or not a single-name declaration';
  else
    Result := 'unknown';
  end;
end;

function ImageListStatusText(aStatus: TImageListConversionStatus): string;
begin
  case aStatus of
    icsConvertible:
      Result := 'convertible';
    icsConverted:
      Result := 'converted';
    icsSkipped:
      Result := 'skipped';
    icsNotConverted:
      Result := 'not-converted';
    icsError:
      Result := 'error';
  else
    Result := 'unknown';
  end;
end;

function ImageListFileStatusText(aStatus: TImageListFileStatus): string;
begin
  case aStatus of
    ifsNoCandidates:
      Result := 'no-candidates';
    ifsBinarySkipped:
      Result := 'binary-dfm-skipped';
    ifsNothingToConvert:
      Result := 'nothing-to-convert';
    ifsWouldChange:
      Result := 'would-change';
    ifsWritten:
      Result := 'written';
    ifsError:
      Result := 'error';
  else
    Result := 'unknown';
  end;
end;

function ArrayContainsText(const aValues: array of string; const aValue: string): Boolean;
begin
  for var i := Low(aValues) to High(aValues) do
    if SameText(aValues[i], aValue) then
      Exit(True);
  Result := False;
end;

function BytesEqual(const aLeft, aRight: TBytes): Boolean;
begin
  Result := (Length(aLeft) = Length(aRight)) and
    ((Length(aLeft) = 0) or CompareMem(@aLeft[0], @aRight[0], Length(aLeft)));
end;

function IsIdentStart(c: Char): Boolean;
begin
  Result := CharInSet(c, ['A' .. 'Z', 'a' .. 'z', '_']) or ((Ord(c) > 127) and c.IsLetter);
end;

function IsIdentChar(c: Char): Boolean;
begin
  Result := CharInSet(c, ['A' .. 'Z', 'a' .. 'z', '_', '0' .. '9']) or ((Ord(c) > 127) and c.IsLetterOrDigit);
end;

function IsIdentifierPath(const aValue: string): Boolean;
var
  lExpectStart: Boolean;
begin
  if aValue = '' then
    Exit(False);
  lExpectStart := True;
  for var i := 1 to Length(aValue) do
  begin
    if lExpectStart then
    begin
      if not IsIdentStart(aValue[i]) then
        Exit(False);
      lExpectStart := False;
    end else if aValue[i] = '.' then
      lExpectStart := True
    else if not IsIdentChar(aValue[i]) then
      Exit(False);
  end;
  Result := not lExpectStart;
end;

function LastSegment(const aDottedName: string): string;
var
  lPos: Integer;
begin
  lPos := LastDelimiter('.', aDottedName);
  if lPos > 0 then
    Result := Copy(aDottedName, lPos + 1, MaxInt)
  else
    Result := aDottedName;
end;

function LeadingWhitespace(const aLine: string): string;
var
  lCount: Integer;
begin
  lCount := 0;
  while (lCount < Length(aLine)) and CharInSet(aLine[lCount + 1], [' ', #9]) do
    Inc(lCount);
  Result := Copy(aLine, 1, lCount);
end;

function RelativeOrFull(const aBase, aFileName: string): string;
begin
  if (aBase <> '') and StartsText(IncludeTrailingPathDelimiter(aBase), aFileName) then
    Result := Copy(aFileName, Length(IncludeTrailingPathDelimiter(aBase)) + 1, MaxInt)
  else
    Result := aFileName;
end;

function LoadTextFile(const aFileName: string; out aContent: TTextFileContent; out aError: string): Boolean;
var
  lEncoding: TEncoding;
  lCheck: TBytes;
begin
  aContent := Default(TTextFileContent);
  aError := '';
  aContent.Bytes := TFile.ReadAllBytes(aFileName);
  lEncoding := nil;
  aContent.PreambleSize := TEncoding.GetBufferEncoding(aContent.Bytes, lEncoding, TEncoding.ANSI);
  aContent.Encoding := lEncoding;
  aContent.Text := lEncoding.GetString(aContent.Bytes, aContent.PreambleSize,
    Length(aContent.Bytes) - aContent.PreambleSize);
  lCheck := Copy(aContent.Bytes, 0, aContent.PreambleSize) + lEncoding.GetBytes(aContent.Text);
  if not BytesEqual(lCheck, aContent.Bytes) then
  begin
    aError := Format('%s: the text does not survive a decode/encode round trip with %s; the file cannot be ' +
      'rewritten byte-exactly', [aFileName, lEncoding.EncodingName]);
    Exit(False);
  end;
  if Pos(#13#10, aContent.Text) > 0 then
    aContent.LineBreak := #13#10
  else if Pos(#10, aContent.Text) > 0 then
    aContent.LineBreak := #10
  else
    aContent.LineBreak := #13#10;
  Result := True;
end;

function EncodeTextLike(const aContent: TTextFileContent; const aText: string): TBytes;
begin
  Result := Copy(aContent.Bytes, 0, aContent.PreambleSize) + aContent.Encoding.GetBytes(aText);
end;

function ParseDfmTextToBinary(const aText: string; out aError: string): Boolean;
var
  lInput: TBytesStream;
  lOutput: TMemoryStream;
begin
  aError := '';
  lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(aText));
  lOutput := TMemoryStream.Create;
  try
    try
      ObjectTextToBinary(lInput, lOutput);
      Result := True;
    except
      on e: Exception do
      begin
        aError := e.Message;
        Result := False;
      end;
    end;
  finally
    lOutput.Free;
    lInput.Free;
  end;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Known VCL classes and RTTI property checks                                                                       }
{ ------------------------------------------------------------------------------------------------------------------ }

procedure EnsureKnownClasses;
const
  cClasses: array [0 .. 40] of TClass = (TForm, TFrame, TDataModule, TToolBar, TToolButton, TCoolBar, TListView,
    TTreeView, TPageControl, TTabControl, THeaderControl, TComboBoxEx, TStatusBar, TMainMenu, TPopupMenu,
    TMenuItem, TActionList, TAction, TActionManager, TActionToolBar, TActionMainMenuBar, TPopupActionBar, TButton,
    TBitBtn, TSpeedButton, TButtonedEdit, TCategoryButtons, TButtonGroup, TCategoryPanelGroup, TBalloonHint,
    TTrayIcon, TTabSet, TSearchBox, TDBNavigator, TImage, TVirtualImage, TImageList, TVirtualImageList,
    TImageCollection, TPanel, TControlBar);
begin
  if gKnownClasses <> nil then
    Exit;
  gKnownClasses := TDictionary<string, TClass>.Create;
  for var i := Low(cClasses) to High(cClasses) do
    gKnownClasses.AddOrSetValue(LowerCase(cClasses[i].ClassName), cClasses[i]);
end;

function FindKnownClass(const aClassName: string): TClass;
begin
  EnsureKnownClasses;
  if not gKnownClasses.TryGetValue(LowerCase(aClassName), Result) then
    Result := nil;
end;

function CheckPropertyOnClass(aClass: TClass; const aPropertyPath: string; out aDetail: string):
  TImageListRefCompatibility;
var
  lSegments: TArray<string>;
  lCurrent: TClass;
  lPropInfo: PPropInfo;
  lPropClass: TClass;
begin
  lSegments := aPropertyPath.Split(['.']);
  lCurrent := aClass;
  for var i := 0 to High(lSegments) do
  begin
    lPropInfo := GetPropInfo(lCurrent, lSegments[i]);
    if lPropInfo = nil then
    begin
      aDetail := Format('%s has no published property %s', [lCurrent.ClassName, lSegments[i]]);
      Exit(ircUnknown);
    end;
    if lPropInfo^.PropType^.Kind <> tkClass then
    begin
      aDetail := Format('%s.%s is not an object property', [lCurrent.ClassName, lSegments[i]]);
      Exit(ircUnknown);
    end;
    lPropClass := GetTypeData(lPropInfo^.PropType^)^.ClassType;
    if i < High(lSegments) then
      lCurrent := lPropClass
    else if TVirtualImageList.InheritsFrom(lPropClass) then
    begin
      aDetail := Format('%s.%s is typed %s', [aClass.ClassName, aPropertyPath, lPropClass.ClassName]);
      Exit(ircCompatible);
    end else begin
      aDetail := Format('%s.%s is typed %s', [aClass.ClassName, aPropertyPath, lPropClass.ClassName]);
      Exit(ircStrict);
    end;
  end;
  aDetail := Format('empty property path on %s', [aClass.ClassName]);
  Result := ircUnknown;
end;

function CheckImageListPropertyType(const aClassName, aPropertyPath: string; out aDetail: string):
  TImageListRefCompatibility;
var
  lClass: TClass;
begin
  lClass := FindKnownClass(aClassName);
  if lClass = nil then
  begin
    aDetail := Format('class %s is not a known VCL class', [aClassName]);
    Exit(ircUnknown);
  end;
  Result := CheckPropertyOnClass(lClass, aPropertyPath, aDetail);
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TImageListFinding                                                                                                 }
{ ------------------------------------------------------------------------------------------------------------------ }

constructor TImageListFinding.Create;
begin
  inherited Create;
  fDetails := TStringList.Create;
  fNotes := TStringList.Create;
  fMaxPixelDiff := -1;
end;

destructor TImageListFinding.Destroy;
begin
  fNotes.Free;
  fDetails.Free;
  inherited;
end;

procedure TImageListFinding.AddSkip(aReason: TImageListSkipReason; const aDetail: string);
begin
  Include(fSkipReasons, aReason);
  if fDetails.IndexOf(aDetail) < 0 then
    fDetails.Add(aDetail);
  if fStatus <> icsError then
    fStatus := icsSkipped;
end;

procedure TImageListFinding.AddNote(const aNote: string);
begin
  if fNotes.IndexOf(aNote) < 0 then
    fNotes.Add(aNote);
end;

procedure TImageListFinding.MarkError(const aMessage: string);
begin
  fStatus := icsError;
  fErrorMessage := aMessage;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TImageListFileResult                                                                                              }
{ ------------------------------------------------------------------------------------------------------------------ }

constructor TImageListFileResult.Create(const aDfmFile: string);
begin
  inherited Create;
  fDfmFile := aDfmFile;
  fFindings := TObjectList<TImageListFinding>.Create(True);
  fStatus := ifsNoCandidates;
end;

destructor TImageListFileResult.Destroy;
begin
  fFindings.Free;
  inherited;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TImageListConverterOptions                                                                                        }
{ ------------------------------------------------------------------------------------------------------------------ }

class function TImageListConverterOptions.Default: TImageListConverterOptions;
begin
  Result.Apply := False;
  Result.Backup := False;
  Result.AllowUnknownRefs := False;
  Result.IncludeMasks := nil;
  Result.ExcludeMasks := nil;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TDfmObjectInfo / TDfmDocument                                                                                     }
{ ------------------------------------------------------------------------------------------------------------------ }

constructor TDfmObjectInfo.Create;
begin
  inherited Create;
  fProps := TList<TDfmPropertyRef>.Create;
  fEndLine := -1;
end;

destructor TDfmObjectInfo.Destroy;
begin
  fProps.Free;
  inherited;
end;

function TDfmObjectInfo.HasEventProperty(out aEventName: string): Boolean;
begin
  for var lProp in fProps do
    if (not lProp.InCollectionItem) and StartsText('On', lProp.Path) and (Length(lProp.Path) > 2) and
      CharInSet(lProp.Path[3], ['A' .. 'Z']) then
    begin
      aEventName := lProp.Path;
      Exit(True);
    end;
  aEventName := '';
  Result := False;
end;

constructor TDfmDocument.Create(const aFileName: string);
begin
  inherited Create;
  fFileName := aFileName;
  fObjects := TObjectList<TDfmObjectInfo>.Create(True);
end;

destructor TDfmDocument.Destroy;
begin
  fObjects.Free;
  inherited;
end;

procedure TDfmDocument.SplitLines(const aText: string);
var
  lLines: TList<string>;
  lBreaks: TList<string>;
  lStart, lPos, lLength: Integer;
begin
  lLines := TList<string>.Create;
  lBreaks := TList<string>.Create;
  try
    lStart := 1;
    lPos := 1;
    lLength := Length(aText);
    while lPos <= lLength do
    begin
      if aText[lPos] = #13 then
      begin
        lLines.Add(Copy(aText, lStart, lPos - lStart));
        if (lPos < lLength) and (aText[lPos + 1] = #10) then
        begin
          lBreaks.Add(#13#10);
          Inc(lPos);
        end else
          lBreaks.Add(#13);
        lStart := lPos + 1;
      end else if aText[lPos] = #10 then
      begin
        lLines.Add(Copy(aText, lStart, lPos - lStart));
        lBreaks.Add(#10);
        lStart := lPos + 1;
      end;
      Inc(lPos);
    end;
    if lStart <= lLength then
    begin
      lLines.Add(Copy(aText, lStart, MaxInt));
      lBreaks.Add('');
    end;
    fLines := lLines.ToArray;
    fBreaks := lBreaks.ToArray;
  finally
    lBreaks.Free;
    lLines.Free;
  end;
end;

function TDfmDocument.Load: Boolean;
var
  lError: string;
begin
  fContent.Bytes := TFile.ReadAllBytes(fFileName);
  fIsBinary := (Length(fContent.Bytes) > 0) and ((fContent.Bytes[0] = $FF) or ((Length(fContent.Bytes) >= 4) and
    (fContent.Bytes[0] = Ord('T')) and (fContent.Bytes[1] = Ord('P')) and (fContent.Bytes[2] = Ord('F')) and
    (fContent.Bytes[3] = Ord('0'))));
  if fIsBinary then
    Exit(False);
  if not LoadTextFile(fFileName, fContent, lError) then
  begin
    fParseError := lError;
    Exit(False);
  end;
  Result := ParseText(fContent.Text);
end;

function LastCharOutsideQuotes(const aText: string): Char;
var
  lInQuote: Boolean;
begin
  Result := #0;
  lInQuote := False;
  for var i := 1 to Length(aText) do
  begin
    if aText[i] = '''' then
      lInQuote := not lInQuote
    else if (not lInQuote) and (not CharInSet(aText[i], [' ', #9])) then
      Result := aText[i];
  end;
  if lInQuote then
    Result := #0;
end;

function TDfmDocument.ParseText(const aText: string): Boolean;
var
  lStack: TList<TDfmFrame>;
  lFrame: TDfmFrame;
  lObj, lCurrentObj: TDfmObjectInfo;
  lLine, lLower, lRest, lName, lValue, lPath: string;
  lInBinary, lInList: Boolean;
  lEqualPos, lColonPos, lSpacePos: Integer;
  lProp: TDfmPropertyRef;
  lInItem: Boolean;

  function CurrentObject: TDfmObjectInfo;
  begin
    Result := nil;
    for var j := lStack.Count - 1 downto 0 do
      if lStack[j].Kind = dfkObject then
        Exit(lStack[j].Obj);
  end;

  function CollectionPath: string;
  begin
    Result := '';
    for var j := lStack.Count - 1 downto 0 do
    begin
      if lStack[j].Kind = dfkObject then
        Break;
      if lStack[j].Kind = dfkCollection then
        Result := lStack[j].CollectionProp + '.' + Result;
    end;
  end;

  function Fail(const aMessage: string; aLineIndex: Integer): Boolean;
  begin
    fParseError := Format('%s(%d): %s', [fFileName, aLineIndex + 1, aMessage]);
    Result := False;
  end;

begin
  fObjects.Clear;
  fRoot := nil;
  fParseError := '';
  SplitLines(aText);
  lStack := TList<TDfmFrame>.Create;
  try
    lInBinary := False;
    lInList := False;
    for var i := 0 to High(fLines) do
    begin
      lLine := Trim(fLines[i]);
      if lInBinary then
      begin
        if EndsStr('}', lLine) then
          lInBinary := False;
        Continue;
      end;
      if lInList then
      begin
        if LastCharOutsideQuotes(lLine) = ')' then
          lInList := False;
        Continue;
      end;
      if (lLine = '') or CharInSet(lLine[1], ['''', '#']) then
        Continue;
      lLower := LowerCase(lLine);
      if StartsStr('object ', lLower) or StartsStr('inherited ', lLower) or StartsStr('inline ', lLower) then
      begin
        lObj := TDfmObjectInfo.Create;
        fObjects.Add(lObj);
        if StartsStr('object ', lLower) then
          lObj.fKind := dokObject
        else if StartsStr('inherited ', lLower) then
          lObj.fKind := dokInherited
        else
          lObj.fKind := dokInline;
        lSpacePos := Pos(' ', lLine);
        lRest := Trim(Copy(lLine, lSpacePos + 1, MaxInt));
        if Pos('[', lRest) > 0 then
          lRest := Trim(Copy(lRest, 1, Pos('[', lRest) - 1));
        lColonPos := Pos(':', lRest);
        if lColonPos > 0 then
        begin
          lObj.fName := Trim(Copy(lRest, 1, lColonPos - 1));
          lObj.fObjClassName := Trim(Copy(lRest, lColonPos + 1, MaxInt));
        end else
          lObj.fObjClassName := lRest;
        lObj.fHeaderLine := i;
        lObj.fIndent := LeadingWhitespace(fLines[i]);
        lObj.fParent := CurrentObject;
        if fRoot = nil then
          fRoot := lObj
        else if lStack.Count = 0 then
          Exit(Fail('second root object', i));
        lFrame := Default(TDfmFrame);
        lFrame.Kind := dfkObject;
        lFrame.Obj := lObj;
        lStack.Add(lFrame);
        Continue;
      end;
      if (lLower = 'item') or StartsStr('item ', lLower) then
      begin
        if (lStack.Count = 0) or (lStack.Last.Kind <> dfkCollection) then
          Exit(Fail('collection item outside a collection', i));
        lFrame := Default(TDfmFrame);
        lFrame.Kind := dfkItem;
        lStack.Add(lFrame);
        Continue;
      end;
      if (lLower = 'end') or (lLower = 'end>') then
      begin
        if lStack.Count = 0 then
          Exit(Fail('unbalanced end', i));
        if lStack.Last.Kind = dfkObject then
        begin
          if lLower <> 'end' then
            Exit(Fail('object closed with end>', i));
          lStack.Last.Obj.fEndLine := i;
          lStack.Delete(lStack.Count - 1);
        end else if lStack.Last.Kind = dfkItem then
        begin
          lStack.Delete(lStack.Count - 1);
          if lLower = 'end>' then
          begin
            if (lStack.Count = 0) or (lStack.Last.Kind <> dfkCollection) then
              Exit(Fail('end> without collection', i));
            lStack.Delete(lStack.Count - 1);
          end;
        end else
          Exit(Fail('end inside a collection without item', i));
        Continue;
      end;
      lEqualPos := Pos('=', lLine);
      if lEqualPos <= 1 then
        Continue;
      lName := Trim(Copy(lLine, 1, lEqualPos - 1));
      lValue := Trim(Copy(lLine, lEqualPos + 1, MaxInt));
      if lValue = '<' then
      begin
        lFrame := Default(TDfmFrame);
        lFrame.Kind := dfkCollection;
        lFrame.CollectionProp := lName;
        lStack.Add(lFrame);
        Continue;
      end;
      if StartsStr('{', lValue) then
      begin
        lInBinary := not EndsStr('}', lValue);
        Continue;
      end;
      if StartsStr('(', lValue) then
      begin
        lInList := LastCharOutsideQuotes(lValue) <> ')';
        Continue;
      end;
      lCurrentObj := CurrentObject;
      if (lCurrentObj <> nil) and IsIdentifierPath(lValue) and not SameText(lValue, 'True') and
        not SameText(lValue, 'False') then
      begin
        lPath := CollectionPath;
        lInItem := lPath <> '';
        lProp := Default(TDfmPropertyRef);
        lProp.Path := lPath + lName;
        lProp.Value := lValue;
        lProp.Line := i;
        lProp.InCollectionItem := lInItem;
        lCurrentObj.fProps.Add(lProp);
      end;
    end;
    if lStack.Count > 0 then
      Exit(Fail('unexpected end of file (unclosed object or collection)', High(fLines)));
    if fRoot = nil then
      Exit(Fail('no root object', 0));
    Result := True;
  finally
    lStack.Free;
  end;
end;

function TDfmDocument.FindObject(const aName: string): TDfmObjectInfo;
begin
  for var lObj in fObjects do
    if SameText(lObj.Name, aName) then
      Exit(lObj);
  Result := nil;
end;

function TDfmDocument.ObjectText(aObj: TDfmObjectInfo): string;
var
  sb: TStringBuilder;
begin
  sb := TStringBuilder.Create;
  try
    for var i := aObj.HeaderLine to aObj.EndLine do
      sb.Append(fLines[i]).Append(#13#10);
    Result := sb.ToString;
  finally
    sb.Free;
  end;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Pascal tokenizer                                                                                                  }
{ ------------------------------------------------------------------------------------------------------------------ }

procedure TokenizePascal(const aText: string; aTokens: TList<TPasToken>);
var
  lPos, lLength, lLine, lStart: Integer;
  lToken: TPasToken;
  c: Char;

  procedure Emit(aKind: TPasTokenKind; aStart, aEnd: Integer);
  begin
    lToken.Kind := aKind;
    lToken.Pos := aStart;
    lToken.Len := aEnd - aStart;
    if aKind in [ptkIdent, ptkSymbol] then
      lToken.Text := Copy(aText, aStart, aEnd - aStart)
    else
      lToken.Text := '';
    lToken.Line := lLine;
    aTokens.Add(lToken);
  end;

  procedure SkipUntil(const aTerminator: string);
  var
    lFound: Integer;
  begin
    lFound := PosEx(aTerminator, aText, lPos);
    if lFound = 0 then
      lFound := lLength + 1;
    for var k := lPos to Min(lFound - 1, lLength) do
      if aText[k] = #10 then
        Inc(lLine);
    lPos := lFound + Length(aTerminator);
  end;

begin
  lToken := Default(TPasToken);
  lPos := 1;
  lLine := 1;
  lLength := Length(aText);
  while lPos <= lLength do
  begin
    c := aText[lPos];
    if c = #10 then
    begin
      Inc(lLine);
      Inc(lPos);
    end else if CharInSet(c, [#0 .. ' ']) then
      Inc(lPos)
    else if c = '{' then
    begin
      Inc(lPos);
      SkipUntil('}');
    end else if (c = '(') and (lPos < lLength) and (aText[lPos + 1] = '*') then
    begin
      Inc(lPos, 2);
      SkipUntil('*)');
    end else if (c = '/') and (lPos < lLength) and (aText[lPos + 1] = '/') then
    begin
      while (lPos <= lLength) and not CharInSet(aText[lPos], [#10, #13]) do
        Inc(lPos);
    end else if c = '''' then
    begin
      lStart := lPos;
      if (lPos + 2 <= lLength) and (aText[lPos + 1] = '''') and (aText[lPos + 2] = '''') and
        ((lPos + 3 > lLength) or CharInSet(aText[lPos + 3], [#13, #10])) then
      begin
        // Delphi 12 multi-line string literal
        Inc(lPos, 3);
        SkipUntil('''''''');
      end else begin
        Inc(lPos);
        while lPos <= lLength do
        begin
          if aText[lPos] = '''' then
          begin
            if (lPos < lLength) and (aText[lPos + 1] = '''') then
              Inc(lPos, 2)
            else
            begin
              Inc(lPos);
              Break;
            end;
          end else if CharInSet(aText[lPos], [#10, #13]) then
            Break
          else
            Inc(lPos);
        end;
      end;
      Emit(ptkString, lStart, lPos);
    end else if c = '#' then
    begin
      lStart := lPos;
      Inc(lPos);
      while (lPos <= lLength) and CharInSet(aText[lPos], ['0' .. '9', '$', 'A' .. 'F', 'a' .. 'f']) do
        Inc(lPos);
      Emit(ptkString, lStart, lPos);
    end else if IsIdentStart(c) or ((c = '&') and (lPos < lLength) and IsIdentStart(aText[lPos + 1])) then
    begin
      if c = '&' then
        Inc(lPos);
      lStart := lPos;
      while (lPos <= lLength) and IsIdentChar(aText[lPos]) do
        Inc(lPos);
      Emit(ptkIdent, lStart, lPos);
    end else if CharInSet(c, ['0' .. '9', '$', '%']) then
    begin
      lStart := lPos;
      Inc(lPos);
      while (lPos <= lLength) and CharInSet(aText[lPos], ['0' .. '9', 'A' .. 'F', 'a' .. 'f', '_', 'x', 'X']) do
        Inc(lPos);
      Emit(ptkNumber, lStart, lPos);
    end else begin
      lStart := lPos;
      if (lPos < lLength) and (((c = ':') and (aText[lPos + 1] = '=')) or ((c = '<') and
        CharInSet(aText[lPos + 1], ['=', '>'])) or ((c = '>') and (aText[lPos + 1] = '=')) or
        ((c = '.') and (aText[lPos + 1] = '.'))) then
        Inc(lPos, 2)
      else
        Inc(lPos);
      Emit(ptkSymbol, lStart, lPos);
    end;
  end;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TPasUnitInfo                                                                                                      }
{ ------------------------------------------------------------------------------------------------------------------ }

constructor TPasUnitInfo.Create(const aFileName: string);
begin
  inherited Create;
  fFileName := aFileName;
  fImageListVars := TDictionary<string, Integer>.Create;
end;

destructor TPasUnitInfo.Destroy;
begin
  fDecls.Free;
  fImageListVars.Free;
  inherited;
end;

function TPasUnitInfo.IsIdent(aIndex: Integer; const aText: string): Boolean;
begin
  Result := (aIndex >= 0) and (aIndex < Length(fTokens)) and (fTokens[aIndex].Kind = ptkIdent) and
    SameText(fTokens[aIndex].Text, aText);
end;

function TPasUnitInfo.IsSymbol(aIndex: Integer; const aText: string): Boolean;
begin
  Result := (aIndex >= 0) and (aIndex < Length(fTokens)) and (fTokens[aIndex].Kind = ptkSymbol) and
    (fTokens[aIndex].Text = aText);
end;

function TPasUnitInfo.TokenText(aIndex: Integer): string;
begin
  if (aIndex >= 0) and (aIndex < Length(fTokens)) then
    Result := fTokens[aIndex].Text
  else
    Result := '';
end;

procedure TPasUnitInfo.CollectDeclarations;
var
  lNames: TList<string>;
  lIndex, lTypeIndex: Integer;
  lTypeName: string;
begin
  fDecls := TDictionary<string, string>.Create;
  lNames := TList<string>.Create;
  try
    // name {, name} : Type[.Type] followed by ; ) = or 'read'
    for var i := 0 to High(fTokens) - 2 do
    begin
      if not IsSymbol(i, ':') then
        Continue;
      if (fTokens[i + 1].Kind <> ptkIdent) then
        Continue;
      lTypeIndex := i + 1;
      lTypeName := fTokens[lTypeIndex].Text;
      while IsSymbol(lTypeIndex + 1, '.') and (lTypeIndex + 2 <= High(fTokens)) and
        (fTokens[lTypeIndex + 2].Kind = ptkIdent) do
      begin
        Inc(lTypeIndex, 2);
        lTypeName := fTokens[lTypeIndex].Text;
      end;
      if not (IsSymbol(lTypeIndex + 1, ';') or IsSymbol(lTypeIndex + 1, ')') or IsSymbol(lTypeIndex + 1, '=') or
        IsIdent(lTypeIndex + 1, 'read')) then
        Continue;
      lNames.Clear;
      lIndex := i - 1;
      while (lIndex >= 0) and (fTokens[lIndex].Kind = ptkIdent) do
      begin
        lNames.Add(fTokens[lIndex].Text);
        if IsSymbol(lIndex - 1, ',') then
          Dec(lIndex, 2)
        else
          Break;
      end;
      for var lName in lNames do
        fDecls.AddOrSetValue(LowerCase(lName), LowerCase(lTypeName));
    end;
  finally
    lNames.Free;
  end;
end;

function TPasUnitInfo.DeclaredType(const aName: string): string;
begin
  if fDecls = nil then
    CollectDeclarations;
  if not fDecls.TryGetValue(LowerCase(aName), Result) then
    Result := '';
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TCandidate / TConverterState                                                                                      }
{ ------------------------------------------------------------------------------------------------------------------ }

constructor TCandidate.Create;
begin
  inherited Create;
  fOwnerNames := TStringList.Create;
  fOwnerNames.CaseSensitive := False;
  fOwnerNames.Duplicates := dupIgnore;
  fOwnerNames.Sorted := True;
  fFieldTokenIndex := -1;
end;

destructor TCandidate.Destroy;
begin
  fOwnerNames.Free;
  inherited;
end;

constructor TConverterState.Create;
begin
  inherited Create;
  fDocs := TObjectList<TDfmDocument>.Create(True);
  fIncludedDocs := TList<TDfmDocument>.Create;
  fUnits := TObjectList<TPasUnitInfo>.Create(True);
  fUnitsByFile := TDictionary<string, TPasUnitInfo>.Create;
  fCandidates := TObjectList<TCandidate>.Create(True);
  fCandidatesByName := TObjectDictionary<string, TList<TCandidate>>.Create([doOwnsValues]);
  fOccurrences := TObjectDictionary<string, TList<TCodeOccurrence>>.Create([doOwnsValues]);
  fClassAncestors := TDictionary<string, string>.Create;
  fImageListParamRoutines := TDictionary<string, string>.Create;
  fInheritedListObjects := TObjectDictionary<string, TStringList>.Create([doOwnsValues]);
end;

destructor TConverterState.Destroy;
begin
  if fInverse <> nil then
    Dispose(fInverse);
  fInheritedListObjects.Free;
  fImageListParamRoutines.Free;
  fClassAncestors.Free;
  fOccurrences.Free;
  fCandidatesByName.Free;
  fCandidates.Free;
  fUnitsByFile.Free;
  fUnits.Free;
  fIncludedDocs.Free;
  fDocs.Free;
  inherited;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TConverterRoot / TThemedBitmapProvider                                                                            }
{ ------------------------------------------------------------------------------------------------------------------ }

procedure TConverterRoot.GetChildren(aProc: TGetChildProc; aRoot: TComponent);
begin
  for var i := 0 to ComponentCount - 1 do
    aProc(Components[i]);
end;

procedure TThemedBitmapProvider.GetBitmap(aSourceImage: TWICImage; aWidth, aHeight: Integer; out aBitmap: TBitmap);
begin
  // Mirrors the visual-styles branch of TImageCollection.GetBitmap (Vcl.ImageCollection.pas, Delphi 12) for the
  // original-size case. Used only for verification when visual styles are inactive in the converting session.
  if (aSourceImage.Width <> aWidth) or (aSourceImage.Height <> aHeight) then
    raise EImageListConversion.CreateFmt('themed emulation supports only the original size (%dx%d requested, ' +
      'source %dx%d)', [aWidth, aHeight, aSourceImage.Width, aSourceImage.Height]);
  aBitmap := TBitmap.Create;
  aBitmap.Assign(aSourceImage);
  if aBitmap.PixelFormat = pf32bit then
    aBitmap.AlphaFormat := afIgnored;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Pixel helpers                                                                                                     }
{ ------------------------------------------------------------------------------------------------------------------ }

procedure ReadBitmapPixels(aBitmap: HBITMAP; out aPixels: TPixelBuffer; out aWidth, aHeight: Integer);
var
  lBitmap: BITMAP;
  lInfo: TBitmapInfo;
  lDC: HDC;
begin
  if GetObject(aBitmap, SizeOf(lBitmap), @lBitmap) = 0 then
    raise EImageListConversion.Create('GetObject failed for an image list bitmap');
  aWidth := lBitmap.bmWidth;
  aHeight := lBitmap.bmHeight;
  SetLength(aPixels, aWidth * aHeight);
  if Length(aPixels) = 0 then
    Exit;
  lInfo := Default(TBitmapInfo);
  lInfo.bmiHeader.biSize := SizeOf(lInfo.bmiHeader);
  lInfo.bmiHeader.biWidth := aWidth;
  lInfo.bmiHeader.biHeight := -aHeight;
  lInfo.bmiHeader.biPlanes := 1;
  lInfo.bmiHeader.biBitCount := 32;
  lInfo.bmiHeader.biCompression := BI_RGB;
  lDC := GetDC(0);
  try
    if GetDIBits(lDC, aBitmap, 0, aHeight, @aPixels[0], lInfo, DIB_RGB_COLORS) = 0 then
      raise EImageListConversion.Create('GetDIBits failed for an image list bitmap');
  finally
    ReleaseDC(0, lDC);
  end;
end;

procedure RenderImageListImage(aHandle: HIMAGELIST; aIndex, aWidth, aHeight: Integer; aBackground: Byte;
  out aPixels: TPixelBuffer);
var
  lInfo: TBitmapInfo;
  lBits: Pointer;
  lBitmap: HBITMAP;
  lDC: HDC;
  lOld: HGDIOBJ;
begin
  lInfo := Default(TBitmapInfo);
  lInfo.bmiHeader.biSize := SizeOf(lInfo.bmiHeader);
  lInfo.bmiHeader.biWidth := aWidth;
  lInfo.bmiHeader.biHeight := -aHeight;
  lInfo.bmiHeader.biPlanes := 1;
  lInfo.bmiHeader.biBitCount := 32;
  lInfo.bmiHeader.biCompression := BI_RGB;
  lDC := CreateCompatibleDC(0);
  if lDC = 0 then
    raise EImageListConversion.Create('CreateCompatibleDC failed');
  try
    lBits := nil;
    lBitmap := CreateDIBSection(lDC, lInfo, DIB_RGB_COLORS, lBits, 0, 0);
    if (lBitmap = 0) or (lBits = nil) then
      raise EImageListConversion.Create('CreateDIBSection failed');
    try
      lOld := SelectObject(lDC, lBitmap);
      try
        FillChar(lBits^, aWidth * aHeight * SizeOf(TRGBQuad), aBackground);
        if not ImageList_DrawEx(aHandle, aIndex, lDC, 0, 0, 0, 0, CLR_NONE, CLR_NONE, ILD_TRANSPARENT) then
          raise EImageListConversion.CreateFmt('ImageList_DrawEx failed for image %d', [aIndex]);
        GdiFlush;
        SetLength(aPixels, aWidth * aHeight);
        Move(lBits^, aPixels[0], aWidth * aHeight * SizeOf(TRGBQuad));
      finally
        SelectObject(lDC, lOld);
      end;
    finally
      DeleteObject(lBitmap);
    end;
  finally
    DeleteDC(lDC);
  end;
end;

function SavePngToBytes(aPng: TPngImage): TBytes;
var
  lStream: TBytesStream;
begin
  lStream := TBytesStream.Create;
  try
    aPng.SaveToStream(lStream);
    Result := Copy(lStream.Bytes, 0, lStream.Size);
  finally
    lStream.Free;
  end;
end;

procedure BuildPremultiplyInverse(aInverse: PPremultiplyInverse; aProvider: TThemedBitmapProvider;
  aUseProvider: Boolean);
const
  cSize = 256;
var
  lPng: TPngImage;
  lWic: TWICImage;
  lStream: TBytesStream;
  lBitmap: TBitmap;
  lHandle: HIMAGELIST;
  lInfo: TImageInfo;
  lPixels: TPixelBuffer;
  lStoreWidth, lStoreHeight: Integer;
  lForward: array [0 .. 255, 0 .. 255] of Byte;
  lRow: PRGBTriple;
  lPixel: TRGBQuad;
  lBest, lBestDiff, lDiff: Integer;
begin
  // Measures the end-to-end transfer function PNG straight value -> premultiplied value stored by comctl32 for
  // the path TVirtualImageList uses (WIC -> TBitmap.Assign -> AlphaFormat := afIgnored -> ImageList_Add) and
  // inverts it, so exported PNGs reproduce the original stored pixels exactly wherever that value is reachable.
  lPng := TPngImage.CreateBlank(COLOR_RGBALPHA, 8, cSize, cSize);
  try
    for var a := 0 to cSize - 1 do
    begin
      lRow := lPng.Scanline[a];
      for var c := 0 to cSize - 1 do
      begin
        lRow^.rgbtBlue := c;
        lRow^.rgbtGreen := c;
        lRow^.rgbtRed := c;
        Inc(lRow);
        lPng.AlphaScanline[a]^[c] := a;
      end;
    end;
    lStream := TBytesStream.Create(SavePngToBytes(lPng));
  finally
    lPng.Free;
  end;
  lWic := TWICImage.Create;
  try
    lWic.LoadFromStream(lStream);
    lStream.Free;
    if aUseProvider then
      aProvider.GetBitmap(lWic, cSize, cSize, lBitmap)
    else
    begin
      lBitmap := TBitmap.Create;
      lBitmap.Assign(lWic);
      if lBitmap.PixelFormat = pf32bit then
        lBitmap.AlphaFormat := afIgnored;
    end;
  finally
    lWic.Free;
  end;
  try
    lHandle := ImageList_Create(cSize, cSize, ILC_COLOR32 or ILC_MASK, 1, 1);
    if lHandle = 0 then
      raise EImageListConversion.Create('ImageList_Create failed');
    try
      if ImageList_Add(lHandle, lBitmap.Handle, 0) < 0 then
        raise EImageListConversion.Create('ImageList_Add failed while measuring the alpha transfer function');
      if not ImageList_GetImageInfo(lHandle, 0, lInfo) then
        raise EImageListConversion.Create('ImageList_GetImageInfo failed');
      ReadBitmapPixels(lInfo.hbmImage, lPixels, lStoreWidth, lStoreHeight);
      for var a := 0 to cSize - 1 do
        for var c := 0 to cSize - 1 do
        begin
          lPixel := lPixels[(lInfo.rcImage.Top + a) * lStoreWidth + lInfo.rcImage.Left + c];
          if (lPixel.rgbReserved <> a) or (lPixel.rgbRed <> lPixel.rgbGreen) or (lPixel.rgbBlue <> lPixel.rgbGreen) then
            raise EImageListConversion.CreateFmt('unexpected alpha transfer result for value %d alpha %d', [c, a]);
          lForward[a, c] := lPixel.rgbGreen;
        end;
    finally
      ImageList_Destroy(lHandle);
    end;
  finally
    lBitmap.Free;
  end;
  for var a := 0 to cSize - 1 do
    for var p := 0 to cSize - 1 do
    begin
      lBest := 0;
      lBestDiff := MaxInt;
      for var c := 0 to cSize - 1 do
      begin
        lDiff := Abs(lForward[a, c] - p);
        if lDiff < lBestDiff then
        begin
          lBestDiff := lDiff;
          lBest := c;
          if lDiff = 0 then
            Break;
        end;
      end;
      aInverse^[a, p] := lBest;
    end;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TImageListConverter                                                                                               }
{ ------------------------------------------------------------------------------------------------------------------ }

type
  TConverterAccess = class
  private
    fOwner: TImageListConverter;
    fState: TConverterState;
    fProvider: TThemedBitmapProvider;
    fBaseFolders: TStringList;
    function State: TConverterState;
    function IsIncluded(const aFileName: string): Boolean;
    procedure CollectFiles(aDfmFiles, aPasFiles: TStringList);
    procedure LoadDocuments(aDfmFiles: TStringList);
    procedure CollectCandidates;
    procedure ScanUnits(aPasFiles: TStringList);
    procedure ScanUnitTokens(aUnit: TPasUnitInfo);
    procedure AnalyseCandidates;
    procedure AnalyseCandidate(aCandidate: TCandidate);
    procedure AnalyseDfmReferences(aCandidate: TCandidate);
    procedure AnalyseCodeOccurrence(aCandidate: TCandidate; const aOcc: TCodeOccurrence; aOwningUnit: Boolean);
    function ResolveClassForRef(const aClassName: string; out aResolvedVia: string): TClass;
    function InheritsFromClassName(const aClassName, aAncestor: string): Boolean;
    function InheritanceScopeContains(aIsInline: Boolean; const aScopeClass, aOwnerClass: string;
      out aResolved: Boolean): Boolean;
    function FindFieldDeclaration(aCandidate: TCandidate; aUnit: TPasUnitInfo; out aDetail: string): Integer;
    procedure ConvertDocuments;
    procedure ConvertDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult; aCandidates: TList<TCandidate>);
    function BuildConvertedBlock(aCandidate: TCandidate; const aCollectionName: string; out aBlockText: string): Boolean;
    function UniqueCollectionName(aDoc: TDfmDocument; aUnit: TPasUnitInfo; const aListName: string;
      aUsedNames: TStringList): string;
    function EditPasText(aUnit: TPasUnitInfo; const aText: string; aCandidates: TList<TCandidate>;
      aCollectionNames: TStringList; const aLineBreak: string; out aNewText, aError: string): Boolean;
    procedure EnsureInverse;
    procedure ApplyResult(aFileResult: TImageListFileResult; const aOldDfm, aOldPas: TBytes);
  public
    constructor Create(aOwner: TImageListConverter);
    destructor Destroy; override;
  end;

constructor TConverterAccess.Create(aOwner: TImageListConverter);
begin
  inherited Create;
  fOwner := aOwner;
  fState := TConverterState(aOwner.fState);
  fProvider := TThemedBitmapProvider.Create;
  fBaseFolders := TStringList.Create;
end;

destructor TConverterAccess.Destroy;
begin
  fBaseFolders.Free;
  fProvider.Free;
  inherited;
end;

function TConverterAccess.State: TConverterState;
begin
  Result := fState;
end;

function TConverterAccess.IsIncluded(const aFileName: string): Boolean;
var
  lName, lRelative: string;

  function Matches(const aMask: string): Boolean;
  begin
    Result := MatchesMask(lName, aMask) or MatchesMask(lRelative, aMask) or MatchesMask(aFileName, aMask);
  end;

begin
  lName := ExtractFileName(aFileName);
  lRelative := aFileName;
  for var lBase in fBaseFolders do
    if StartsText(IncludeTrailingPathDelimiter(lBase), aFileName) then
    begin
      lRelative := RelativeOrFull(lBase, aFileName);
      Break;
    end;
  if Length(fOwner.fOptions.IncludeMasks) > 0 then
  begin
    Result := False;
    for var lMask in fOwner.fOptions.IncludeMasks do
      if Matches(lMask) then
      begin
        Result := True;
        Break;
      end;
    if not Result then
      Exit;
  end;
  for var lMask in fOwner.fOptions.ExcludeMasks do
    if Matches(lMask) then
      Exit(False);
  Result := True;
end;

function IsIgnoredFolder(const aFileName: string): Boolean;
begin
  Result := ContainsText(aFileName, '\__history\') or ContainsText(aFileName, '\__recovery\');
end;

procedure TConverterAccess.CollectFiles(aDfmFiles, aPasFiles: TStringList);
var
  lPath, lPas: string;
begin
  for lPath in fOwner.fInputs do
  begin
    if TDirectory.Exists(lPath) then
    begin
      fBaseFolders.Add(ExcludeTrailingPathDelimiter(lPath));
      for var lFile in TDirectory.GetFiles(lPath, '*.dfm', TSearchOption.soAllDirectories) do
        if not IsIgnoredFolder(lFile) then
          aDfmFiles.Add(lFile);
      for var lFile in TDirectory.GetFiles(lPath, '*.pas', TSearchOption.soAllDirectories) do
        if not IsIgnoredFolder(lFile) then
          aPasFiles.Add(lFile);
    end else if TFile.Exists(lPath) then
    begin
      if SameText(ExtractFileExt(lPath), '.dfm') then
      begin
        aDfmFiles.Add(lPath);
        lPas := ChangeFileExt(lPath, '.pas');
        if TFile.Exists(lPas) then
          aPasFiles.Add(lPas);
      end else if SameText(ExtractFileExt(lPath), '.pas') then
      begin
        aPasFiles.Add(lPath);
        if TFile.Exists(ChangeFileExt(lPath, '.dfm')) then
          aDfmFiles.Add(ChangeFileExt(lPath, '.dfm'));
      end;
    end else
      raise EImageListConversion.CreateFmt('input not found: %s', [lPath]);
  end;
end;

procedure TConverterAccess.LoadDocuments(aDfmFiles: TStringList);
var
  lDoc: TDfmDocument;
  lResult: TImageListFileResult;
  lIncluded: Boolean;
begin
  for var lFile in aDfmFiles do
  begin
    lDoc := TDfmDocument.Create(lFile);
    State.fDocs.Add(lDoc);
    lIncluded := IsIncluded(lFile);
    try
      lDoc.Load;
    except
      on e: Exception do
        lDoc.fParseError := Format('%s: %s', [lFile, e.Message]);
    end;
    if not lIncluded then
    begin
      if lDoc.IsBinary then
        fOwner.fGlobalNotes.Add(Format('binary DFM (not scanned for references): %s', [lFile]))
      else if lDoc.ParseError <> '' then
        fOwner.fGlobalNotes.Add(Format('DFM not parsed (not scanned for references): %s', [lDoc.ParseError]));
      Continue;
    end;
    lResult := TImageListFileResult.Create(lFile);
    fOwner.fResults.Add(lResult);
    lResult.PasFile := ChangeFileExt(lFile, '.pas');
    if not TFile.Exists(lResult.PasFile) then
      lResult.PasFile := '';
    if lDoc.IsBinary then
    begin
      lResult.Status := ifsBinarySkipped;
      Continue;
    end;
    if lDoc.ParseError <> '' then
    begin
      lResult.Status := ifsError;
      lResult.ErrorMessage := lDoc.ParseError;
      Continue;
    end;
    State.fIncludedDocs.Add(lDoc);
  end;
end;

function IsOtherImageListClass(const aClassName: string): Boolean;
begin
  if SameText(aClassName, cConvertedClassName) then
    Exit(False);
  for var lHint in cOtherImageListClassHints do
    if ContainsText(aClassName, lHint) then
      Exit(not SameText(aClassName, 'TImageCollection'));
  Result := False;
end;

procedure TConverterAccess.CollectCandidates;
var
  lResult: TImageListFileResult;
  lCandidate: TCandidate;
  lFinding: TImageListFinding;
  lList: TList<TCandidate>;
  lNames: TStringList;
  lKey, lScope: string;
  lScopeObj: TDfmObjectInfo;
begin
  // inherited TImageList objects anywhere in scope (visual form inheritance and frame overrides). Each entry
  // records the class whose ancestry declares the list: the class of the enclosing inline frame, or the root class
  // of a descendant form/frame (encoded as "inline|class|where" or "root|class|where").
  for var lDoc in State.fDocs do
    if (lDoc.Root <> nil) and (lDoc.ParseError = '') then
      for var lObj in lDoc.Objects do
        if (lObj.Kind <> dokObject) and SameText(lObj.ObjClassName, cConvertedClassName) then
        begin
          lScopeObj := lObj.Parent;
          while (lScopeObj <> nil) and (lScopeObj.Kind <> dokInline) and (lScopeObj <> lDoc.Root) do
            lScopeObj := lScopeObj.Parent;
          if (lScopeObj <> nil) and (lScopeObj.Kind = dokInline) then
            lScope := 'inline|' + lScopeObj.ObjClassName
          else
            lScope := 'root|' + lDoc.Root.ObjClassName;
          lKey := LowerCase(lObj.Name);
          if not State.fInheritedListObjects.TryGetValue(lKey, lNames) then
          begin
            lNames := TStringList.Create;
            State.fInheritedListObjects.Add(lKey, lNames);
          end;
          lNames.Add(Format('%s|%s(%d)', [lScope, lDoc.FileName, lObj.HeaderLine + 1]));
        end;

  for var lDoc in State.fIncludedDocs do
  begin
    lResult := nil;
    for var r in fOwner.fResults do
      if r.DfmFile = lDoc.FileName then
      begin
        lResult := r;
        Break;
      end;
    for var lObj in lDoc.Objects do
    begin
      if lObj = lDoc.Root then
        Continue;
      if SameText(lObj.ObjClassName, cConvertedClassName) then
      begin
        lFinding := TImageListFinding.Create;
        lResult.Findings.Add(lFinding);
        lFinding.ListName := lObj.Name;
        lFinding.ListClass := lObj.ObjClassName;
        lFinding.OwnerName := lDoc.Root.Name;
        lFinding.OwnerClass := lDoc.Root.ObjClassName;
        lFinding.Line := lObj.HeaderLine + 1;
        lFinding.Status := icsConvertible;
        lCandidate := TCandidate.Create;
        State.fCandidates.Add(lCandidate);
        lCandidate.fDoc := lDoc;
        lCandidate.fObj := lObj;
        lCandidate.fFinding := lFinding;
        lCandidate.fFileResult := lResult;
        lCandidate.fOwnerNames.Add(lDoc.Root.Name);
        lKey := LowerCase(lObj.Name);
        if not State.fCandidatesByName.TryGetValue(lKey, lList) then
        begin
          lList := TList<TCandidate>.Create;
          State.fCandidatesByName.Add(lKey, lList);
        end;
        lList.Add(lCandidate);
      end else if IsOtherImageListClass(lObj.ObjClassName) then
      begin
        lFinding := TImageListFinding.Create;
        lResult.Findings.Add(lFinding);
        lFinding.ListName := lObj.Name;
        lFinding.ListClass := lObj.ObjClassName;
        lFinding.OwnerName := lDoc.Root.Name;
        lFinding.OwnerClass := lDoc.Root.ObjClassName;
        lFinding.Line := lObj.HeaderLine + 1;
        lFinding.Status := icsNotConverted;
        lFinding.Details.Add(Format('class %s is not %s; not converted', [lObj.ObjClassName, cConvertedClassName]));
      end;
    end;
    if (lResult.Status = ifsNoCandidates) and (lResult.Findings.Count > 0) then
      lResult.Status := ifsNothingToConvert;
  end;
end;

procedure TConverterAccess.ScanUnits(aPasFiles: TStringList);
var
  lUnit: TPasUnitInfo;
  lContent: TTextFileContent;
  lError: string;
  lTokens: TList<TPasToken>;
begin
  for var lFile in aPasFiles do
  begin
    if State.fUnitsByFile.ContainsKey(LowerCase(lFile)) then
      Continue;
    try
      if not LoadTextFile(lFile, lContent, lError) then
      begin
        fOwner.fGlobalNotes.Add(Format('unit not scanned: %s', [lError]));
        Continue;
      end;
    except
      on e: Exception do
      begin
        fOwner.fGlobalNotes.Add(Format('unit not scanned: %s: %s', [lFile, e.Message]));
        Continue;
      end;
    end;
    lUnit := TPasUnitInfo.Create(lFile);
    State.fUnits.Add(lUnit);
    State.fUnitsByFile.Add(LowerCase(lFile), lUnit);
    lTokens := TList<TPasToken>.Create;
    try
      TokenizePascal(lContent.Text, lTokens);
      lUnit.fTokens := lTokens.ToArray;
    finally
      lTokens.Free;
    end;
    ScanUnitTokens(lUnit);
  end;
end;

procedure TConverterAccess.ScanUnitTokens(aUnit: TPasUnitInfo);
var
  lTokens: TArray<TPasToken>;
  lCount, lDepth, lIndex, lTypeIndex: Integer;
  lHasOccurrence: Boolean;
  lOcc: TCodeOccurrence;
  lList: TList<TCodeOccurrence>;
  lKey, lRoutine: string;
  lNames: TList<string>;
  lScan: Integer;

  function IsImageListTypeAt(aIndex: Integer; out aEndIndex: Integer): Boolean;
  begin
    // TImageList or Vcl.Controls.TImageList
    aEndIndex := aIndex;
    while aUnit.IsSymbol(aEndIndex + 1, '.') and (aEndIndex + 2 < lCount) and
      (lTokens[aEndIndex + 2].Kind = ptkIdent) do
      Inc(aEndIndex, 2);
    Result := aUnit.IsIdent(aEndIndex, cConvertedClassName);
  end;

begin
  lTokens := aUnit.fTokens;
  lCount := Length(lTokens);
  lHasOccurrence := False;
  lNames := TList<string>.Create;
  try
    for var i := 0 to lCount - 1 do
    begin
      if lTokens[i].Kind <> ptkIdent then
        Continue;

      // class ancestry: TName = class(TAncestor
      if aUnit.IsSymbol(i + 1, '=') and aUnit.IsIdent(i + 2, 'class') and aUnit.IsSymbol(i + 3, '(') and
        (i + 4 < lCount) and (lTokens[i + 4].Kind = ptkIdent) then
      begin
        lTypeIndex := i + 4;
        while aUnit.IsSymbol(lTypeIndex + 1, '.') and (lTypeIndex + 2 < lCount) do
          Inc(lTypeIndex, 2);
        State.fClassAncestors.AddOrSetValue(LowerCase(lTokens[i].Text), LowerCase(lTokens[lTypeIndex].Text));
      end;

      // routines with a TImageList-typed parameter
      if (SameText(lTokens[i].Text, 'procedure') or SameText(lTokens[i].Text, 'function') or
        SameText(lTokens[i].Text, 'constructor')) and (i + 1 < lCount) and (lTokens[i + 1].Kind = ptkIdent) then
      begin
        lIndex := i + 1;
        while aUnit.IsSymbol(lIndex + 1, '.') and (lIndex + 2 < lCount) do
          Inc(lIndex, 2);
        lRoutine := lTokens[lIndex].Text;
        if aUnit.IsSymbol(lIndex + 1, '(') then
        begin
          lDepth := 0;
          lScan := lIndex + 1;
          while lScan < lCount do
          begin
            if aUnit.IsSymbol(lScan, '(') then
              Inc(lDepth)
            else if aUnit.IsSymbol(lScan, ')') then
            begin
              Dec(lDepth);
              if lDepth = 0 then
                Break;
            end else if aUnit.IsSymbol(lScan, ':') and IsImageListTypeAt(lScan + 1, lTypeIndex) and
              (aUnit.IsSymbol(lTypeIndex + 1, ';') or aUnit.IsSymbol(lTypeIndex + 1, ')') or
              aUnit.IsSymbol(lTypeIndex + 1, '=')) then
              State.fImageListParamRoutines.AddOrSetValue(LowerCase(lRoutine), Format('%s(%d)',
                [aUnit.FileName, lTokens[lScan].Line]));
            Inc(lScan);
          end;
        end;
      end;

      // variables/fields declared as TImageList
      if aUnit.IsSymbol(i + 1, ':') and IsImageListTypeAt(i + 2, lTypeIndex) and
        (aUnit.IsSymbol(lTypeIndex + 1, ';') or aUnit.IsSymbol(lTypeIndex + 1, '=') or
        aUnit.IsSymbol(lTypeIndex + 1, ')')) then
      begin
        lNames.Clear;
        lIndex := i;
        while (lIndex >= 0) and (lTokens[lIndex].Kind = ptkIdent) do
        begin
          lNames.Add(lTokens[lIndex].Text);
          if aUnit.IsSymbol(lIndex - 1, ',') then
            Dec(lIndex, 2)
          else
            Break;
        end;
        for var lName in lNames do
          aUnit.fImageListVars.AddOrSetValue(LowerCase(lName), lTokens[i].Line);
      end;

      // occurrences of candidate list names
      lKey := LowerCase(lTokens[i].Text);
      if State.fCandidatesByName.ContainsKey(lKey) then
      begin
        lOcc := Default(TCodeOccurrence);
        lOcc.UnitInfo := aUnit;
        lOcc.TokenIndex := i;
        if aUnit.IsSymbol(i - 1, '.') and (i >= 2) and (lTokens[i - 2].Kind = ptkIdent) then
          lOcc.Qualifier := LowerCase(lTokens[i - 2].Text);
        if not State.fOccurrences.TryGetValue(lKey, lList) then
        begin
          lList := TList<TCodeOccurrence>.Create;
          State.fOccurrences.Add(lKey, lList);
        end;
        lList.Add(lOcc);
        lHasOccurrence := True;
      end;
    end;
  finally
    lNames.Free;
  end;
  if not lHasOccurrence then
    aUnit.fTokens := nil;
end;

function TConverterAccess.InheritsFromClassName(const aClassName, aAncestor: string): Boolean;
var
  lCurrent, lNext: string;
  lGuard: Integer;
begin
  lCurrent := LowerCase(aClassName);
  lGuard := 0;
  while lCurrent <> '' do
  begin
    if SameText(lCurrent, aAncestor) then
      Exit(True);
    if not State.fClassAncestors.TryGetValue(lCurrent, lNext) then
      Break;
    lCurrent := lNext;
    Inc(lGuard);
    if lGuard > 64 then
      Break;
  end;
  Result := False;
end;

function TConverterAccess.InheritanceScopeContains(aIsInline: Boolean; const aScopeClass, aOwnerClass: string;
  out aResolved: Boolean): Boolean;
var
  lCurrent, lNext: string;
  lGuard: Integer;
begin
  // inline frame: the frame class or one of its ancestors declares the list.
  // descendant form/frame: one of the root class's ancestors (not the class itself) declares the list.
  aResolved := True;
  lCurrent := LowerCase(aScopeClass);
  if aIsInline and SameText(lCurrent, aOwnerClass) then
    Exit(True);
  lGuard := 0;
  while lGuard < 64 do
  begin
    if not State.fClassAncestors.TryGetValue(lCurrent, lNext) then
    begin
      // the chain reached a VCL base class (owner ruled out) or left the scanned units (cannot rule it out)
      if SameText(lCurrent, 'tform') or SameText(lCurrent, 'tframe') or SameText(lCurrent, 'tdatamodule') then
        Exit(False);
      aResolved := False;
      Exit(True);
    end;
    if SameText(lNext, aOwnerClass) then
      Exit(True);
    lCurrent := lNext;
    Inc(lGuard);
  end;
  Result := False;
end;

function TConverterAccess.ResolveClassForRef(const aClassName: string; out aResolvedVia: string): TClass;
var
  lCurrent, lNext: string;
  lGuard: Integer;
begin
  aResolvedVia := '';
  Result := FindKnownClass(aClassName);
  if Result <> nil then
    Exit;
  lCurrent := LowerCase(aClassName);
  lGuard := 0;
  while State.fClassAncestors.TryGetValue(lCurrent, lNext) and (lGuard < 64) do
  begin
    Result := FindKnownClass(lNext);
    if Result <> nil then
    begin
      aResolvedVia := Result.ClassName;
      Exit;
    end;
    lCurrent := lNext;
    Inc(lGuard);
  end;
  Result := nil;
end;

procedure TConverterAccess.AnalyseCandidates;
begin
  for var lCandidate in State.fCandidates do
    AnalyseCandidate(lCandidate);
end;

function TConverterAccess.FindFieldDeclaration(aCandidate: TCandidate; aUnit: TPasUnitInfo;
  out aDetail: string): Integer;
var
  lTokens: TArray<TPasToken>;
  lCount, lStart, lMatches, lEnd, lIndex: Integer;
  lClassName: string;
begin
  Result := -1;
  aDetail := '';
  lTokens := aUnit.Tokens;
  lCount := Length(lTokens);
  lClassName := aCandidate.fDoc.Root.ObjClassName;
  lStart := -1;
  for var i := 0 to lCount - 4 do
    if aUnit.IsIdent(i, lClassName) and aUnit.IsSymbol(i + 1, '=') and aUnit.IsIdent(i + 2, 'class') and
      aUnit.IsSymbol(i + 3, '(') then
    begin
      lStart := i + 4;
      Break;
    end;
  if lStart < 0 then
  begin
    aDetail := Format('%s: class %s declaration not found', [aUnit.FileName, lClassName]);
    Exit;
  end;
  lMatches := 0;
  lIndex := lStart;
  while lIndex < lCount do
  begin
    if aUnit.IsIdent(lIndex, 'private') or aUnit.IsIdent(lIndex, 'protected') or aUnit.IsIdent(lIndex, 'public') or
      aUnit.IsIdent(lIndex, 'strict') or aUnit.IsIdent(lIndex, 'end') then
      Break;
    if aUnit.IsIdent(lIndex, aCandidate.fObj.Name) and aUnit.IsSymbol(lIndex + 1, ':') then
    begin
      lEnd := lIndex + 2;
      while aUnit.IsSymbol(lEnd + 1, '.') do
        Inc(lEnd, 2);
      if aUnit.IsIdent(lEnd, cConvertedClassName) and aUnit.IsSymbol(lEnd + 1, ';') then
      begin
        if aUnit.IsSymbol(lIndex - 1, ',') then
        begin
          aDetail := Format('%s(%d): %s is declared in a combined declaration', [aUnit.FileName,
            lTokens[lIndex].Line, aCandidate.fObj.Name]);
          Exit(-1);
        end;
        Inc(lMatches);
        Result := lIndex;
      end;
    end;
    Inc(lIndex);
  end;
  if lMatches <> 1 then
  begin
    aDetail := Format('%s: expected exactly one "%s: TImageList;" field in %s, found %d', [aUnit.FileName,
      aCandidate.fObj.Name, lClassName, lMatches]);
    Result := -1;
  end;
end;

procedure TConverterAccess.AnalyseCandidate(aCandidate: TCandidate);
var
  lFinding: TImageListFinding;
  lEventName, lDetail, lKey: string;
  lUnit: TPasUnitInfo;
  lInherited: TStringList;
  lOccurrences: TList<TCodeOccurrence>;
  lIsOwningUnit, lIsDataModule, lUsedElsewhere, lResolved: Boolean;
  lParts: TArray<string>;
begin
  lFinding := aCandidate.fFinding;
  lKey := LowerCase(aCandidate.fObj.Name);

  if aCandidate.fObj.HasEventProperty(lEventName) then
    lFinding.AddSkip(isrEventHandler, Format('%s(%d): %s.%s is assigned', [aCandidate.fDoc.FileName,
      aCandidate.fObj.HeaderLine + 1, aCandidate.fObj.Name, lEventName]));

  if aCandidate.fObj.Kind <> dokObject then
    lFinding.AddSkip(isrVisualInheritance, Format('%s(%d): inherited %s is declared in an ancestor; convert the ' +
      'ancestor', [aCandidate.fDoc.FileName, aCandidate.fObj.HeaderLine + 1, aCandidate.fObj.Name]))
  else if State.fInheritedListObjects.TryGetValue(lKey, lInherited) then
    for var lEntry in lInherited do
    begin
      lParts := lEntry.Split(['|'], 3);
      if InheritanceScopeContains(lParts[0] = 'inline', lParts[1], aCandidate.fDoc.Root.ObjClassName,
        lResolved) then
        lFinding.AddSkip(isrVisualInheritance, Format('%s: inherited %s: TImageList (descendant of %s)%s',
          [lParts[2], aCandidate.fObj.Name, aCandidate.fDoc.Root.ObjClassName, IfThen(lResolved, '',
          ' -- class ancestry not resolved in the scanned units')]));
    end;

  lUnit := nil;
  if aCandidate.fFileResult.PasFile = '' then
    lFinding.AddSkip(isrNoUnit, Format('%s: no .pas file next to the DFM', [aCandidate.fDoc.FileName]))
  else if not State.fUnitsByFile.TryGetValue(LowerCase(aCandidate.fFileResult.PasFile), lUnit) then
    lFinding.AddSkip(isrNoUnit, Format('%s: unit could not be scanned', [aCandidate.fFileResult.PasFile]))
  else if lUnit.Tokens = nil then
    lFinding.AddSkip(isrFieldDeclaration, Format('%s: %s is not mentioned in the unit', [lUnit.FileName,
      aCandidate.fObj.Name]))
  else begin
    aCandidate.fFieldTokenIndex := FindFieldDeclaration(aCandidate, lUnit, lDetail);
    if aCandidate.fFieldTokenIndex < 0 then
      lFinding.AddSkip(isrFieldDeclaration, lDetail);
    // global variables of the owner class count as qualifiers in other units
    for var i := 0 to High(lUnit.Tokens) - 2 do
      if lUnit.IsSymbol(i + 1, ':') and lUnit.IsIdent(i + 2, aCandidate.fDoc.Root.ObjClassName) and
        lUnit.IsSymbol(i + 3, ';') and (lUnit.Tokens[i].Kind = ptkIdent) then
        aCandidate.fOwnerNames.Add(lUnit.Tokens[i].Text);
  end;

  AnalyseDfmReferences(aCandidate);

  lIsDataModule := InheritsFromClassName(aCandidate.fDoc.Root.ObjClassName, 'tdatamodule');
  lUsedElsewhere := False;
  if State.fOccurrences.TryGetValue(lKey, lOccurrences) then
    for var lOcc in lOccurrences do
    begin
      lIsOwningUnit := (lUnit <> nil) and (lOcc.UnitInfo = lUnit);
      if lIsOwningUnit then
      begin
        if (lOcc.Qualifier <> '') and (lOcc.Qualifier <> 'self') and
          (aCandidate.fOwnerNames.IndexOf(lOcc.Qualifier) < 0) then
          Continue;
        if lOcc.TokenIndex = aCandidate.fFieldTokenIndex then
          Continue;
      end else begin
        if (lOcc.Qualifier = '') or (aCandidate.fOwnerNames.IndexOf(lOcc.Qualifier) < 0) then
          Continue;
        lUsedElsewhere := True;
        if lIsDataModule then
          lFinding.AddSkip(isrDataModuleShared, Format('%s(%d): %s.%s', [lOcc.UnitInfo.FileName,
            lOcc.UnitInfo.Tokens[lOcc.TokenIndex].Line, lOcc.Qualifier, aCandidate.fObj.Name]));
      end;
      AnalyseCodeOccurrence(aCandidate, lOcc, lIsOwningUnit);
    end;
  if lUsedElsewhere and not lIsDataModule then
    lFinding.AddNote('used from other units (checked)');
end;

procedure TConverterAccess.AnalyseDfmReferences(aCandidate: TCandidate);
var
  lFinding: TImageListFinding;
  lIsLocal, lIsQualified, lIsDataModule: Boolean;
  lClass: TClass;
  lVia, lDetail, lWhere, lQualifier: string;
  lCompat: TImageListRefCompatibility;
  lDotPos: Integer;
begin
  lFinding := aCandidate.fFinding;
  lIsDataModule := InheritsFromClassName(aCandidate.fDoc.Root.ObjClassName, 'tdatamodule');
  for var lDoc in State.fDocs do
  begin
    if (lDoc.Root = nil) or (lDoc.ParseError <> '') then
      Continue;
    for var lObj in lDoc.Objects do
      for var lProp in lObj.Props do
      begin
        lIsLocal := (lDoc = aCandidate.fDoc) and SameText(lProp.Value, aCandidate.fObj.Name);
        lIsQualified := False;
        lDotPos := Pos('.', lProp.Value);
        if (lDotPos > 0) and SameText(Copy(lProp.Value, lDotPos + 1, MaxInt), aCandidate.fObj.Name) then
        begin
          lQualifier := Copy(lProp.Value, 1, lDotPos - 1);
          lIsQualified := aCandidate.fOwnerNames.IndexOf(lQualifier) >= 0;
        end;
        if not (lIsLocal or lIsQualified) then
          Continue;
        lWhere := Format('%s(%d): %s.%s = %s', [lDoc.FileName, lProp.Line + 1, lObj.Name, lProp.Path,
          lProp.Value]);
        if lIsQualified and (lDoc <> aCandidate.fDoc) and lIsDataModule then
          lFinding.AddSkip(isrDataModuleShared, lWhere);
        if lProp.InCollectionItem then
        begin
          lFinding.AddSkip(isrUnknownReference, lWhere + ' (collection item property; needs manual review)');
          Continue;
        end;
        lClass := ResolveClassForRef(lObj.ObjClassName, lVia);
        if lClass = nil then
        begin
          lCompat := ircUnknown;
          lDetail := Format('class %s is not a known VCL class', [lObj.ObjClassName]);
        end else begin
          lCompat := CheckPropertyOnClass(lClass, lProp.Path, lDetail);
          if lVia <> '' then
            lDetail := lDetail + Format(' (via ancestor %s of %s)', [lVia, lObj.ObjClassName]);
        end;
        case lCompat of
          ircStrict:
            lFinding.AddSkip(isrStrictReference, lWhere + ' -- ' + lDetail);
          ircUnknown:
            if fOwner.fOptions.AllowUnknownRefs then
              lFinding.AddNote('unknown reference allowed by --allow-unknown-refs: ' + lWhere + ' -- ' + lDetail)
            else
              lFinding.AddSkip(isrUnknownReference, lWhere + ' -- ' + lDetail);
        end;
      end;
  end;
end;

procedure TConverterAccess.AnalyseCodeOccurrence(aCandidate: TCandidate; const aOcc: TCodeOccurrence;
  aOwningUnit: Boolean);
var
  lUnit: TPasUnitInfo;
  lIndex, lDepth, lChainStart: Integer;
  lMember, lWhere, lRoutine, lRoutineWhere, lObjName, lTypeName, lDetail, lVia: string;
  lFinding: TImageListFinding;
  lClass: TClass;
  lCompat: TImageListRefCompatibility;
  lBack, lArgIndex, lScan: Integer;
begin
  lUnit := aOcc.UnitInfo;
  lIndex := aOcc.TokenIndex;
  lFinding := aCandidate.fFinding;
  lWhere := Format('%s(%d)', [lUnit.FileName, lUnit.Tokens[lIndex].Line]);

  // with statements make every later member access ambiguous
  lBack := lIndex - 1;
  while (lBack >= 0) and (lIndex - lBack < 32) do
  begin
    if lUnit.IsSymbol(lBack, ';') or lUnit.IsIdent(lBack, 'begin') or lUnit.IsIdent(lBack, 'do') or
      lUnit.IsIdent(lBack, 'then') or lUnit.IsIdent(lBack, 'else') then
      Break;
    if lUnit.IsIdent(lBack, 'with') then
    begin
      lFinding.AddSkip(isrWithStatement, Format('%s: with ... %s', [lWhere, aCandidate.fObj.Name]));
      Exit;
    end;
    Dec(lBack);
  end;

  if lUnit.IsSymbol(lIndex + 1, '.') and (lIndex + 2 < Length(lUnit.Tokens)) then
  begin
    lMember := lUnit.TokenText(lIndex + 2);
    if ArrayContainsText(cMutatingMembers, lMember) then
      lFinding.AddSkip(isrMutatedInCode, Format('%s: %s.%s', [lWhere, aCandidate.fObj.Name, lMember]))
    else if ArrayContainsText(cGeometryMembers, lMember) and lUnit.IsSymbol(lIndex + 3, ':=') then
      lFinding.AddSkip(isrMutatedInCode, Format('%s: %s.%s :=', [lWhere, aCandidate.fObj.Name, lMember]));
    Exit;
  end;

  // bare use of the list
  if lUnit.IsSymbol(lIndex - 1, ':=') or (lUnit.IsSymbol(lIndex - 1, '.') and lUnit.IsSymbol(lIndex - 3, ':=')) then
  begin
    // assignment: find the left-hand chain a.b.c :=
    if lUnit.IsSymbol(lIndex - 1, ':=') then
      lChainStart := lIndex - 2
    else
      lChainStart := lIndex - 4;
    if (lChainStart >= 0) and (lUnit.Tokens[lChainStart].Kind = ptkIdent) then
    begin
      lMember := lUnit.TokenText(lChainStart);
      if lUnit.IsSymbol(lChainStart - 1, '.') and (lChainStart >= 2) and
        (lUnit.Tokens[lChainStart - 2].Kind = ptkIdent) and not lUnit.IsIdent(lChainStart - 2, 'Self') then
      begin
        lObjName := lUnit.TokenText(lChainStart - 2);
        lTypeName := lUnit.DeclaredType(lObjName);
        lClass := nil;
        if lTypeName <> '' then
          lClass := ResolveClassForRef(lTypeName, lVia);
        if lClass <> nil then
        begin
          lCompat := CheckPropertyOnClass(lClass, lMember, lDetail);
          case lCompat of
            ircStrict:
              lFinding.AddSkip(isrStrictReference, Format('%s: %s.%s := %s -- %s', [lWhere, lObjName, lMember,
                aCandidate.fObj.Name, lDetail]));
            ircUnknown:
              if fOwner.fOptions.AllowUnknownRefs then
                lFinding.AddNote(Format('%s: %s.%s := %s -- %s', [lWhere, lObjName, lMember, aCandidate.fObj.Name,
                  lDetail]))
              else
                lFinding.AddSkip(isrUnknownReference, Format('%s: %s.%s := %s -- %s', [lWhere, lObjName, lMember,
                  aCandidate.fObj.Name, lDetail]));
          end;
        end else if ArrayContainsText(cCompatiblePropertyNames, lMember) then
          lFinding.AddNote(Format('%s: %s.%s := %s (receiver type unresolved; property name is a known ' +
            'TCustomImageList property)', [lWhere, lObjName, lMember, aCandidate.fObj.Name]))
        else if fOwner.fOptions.AllowUnknownRefs then
          lFinding.AddNote(Format('%s: %s.%s := %s (receiver type unresolved)', [lWhere, lObjName, lMember,
            aCandidate.fObj.Name]))
        else
          lFinding.AddSkip(isrUnknownReference, Format('%s: %s.%s := %s (receiver type unresolved)', [lWhere,
            lObjName, lMember, aCandidate.fObj.Name]));
      end else if lUnit.ImageListVars.ContainsKey(LowerCase(lMember)) then
        lFinding.AddSkip(isrPassedAsImageList, Format('%s: %s := %s (%s is declared as TImageList)', [lWhere,
          lMember, aCandidate.fObj.Name, lMember]))
      else
        lFinding.AddNote(Format('%s: %s := %s (target type not TImageList in this unit)', [lWhere, lMember,
          aCandidate.fObj.Name]));
    end;
    Exit;
  end;

  // argument of a call: find the opening parenthesis and the routine name
  lArgIndex := lIndex - 1;
  if lUnit.IsSymbol(lArgIndex, '.') then
    Dec(lArgIndex, 2);
  if lUnit.IsSymbol(lArgIndex, '(') or lUnit.IsSymbol(lArgIndex, ',') then
  begin
    lDepth := 0;
    lScan := lArgIndex;
    while lScan >= 0 do
    begin
      if lUnit.IsSymbol(lScan, ')') or lUnit.IsSymbol(lScan, ']') then
        Inc(lDepth)
      else if lUnit.IsSymbol(lScan, '(') or lUnit.IsSymbol(lScan, '[') then
      begin
        if lDepth = 0 then
          Break;
        Dec(lDepth);
      end else if lUnit.IsSymbol(lScan, ';') then
      begin
        lScan := -1;
        Break;
      end;
      Dec(lScan);
    end;
    if (lScan > 0) and lUnit.IsSymbol(lScan, '(') and (lUnit.Tokens[lScan - 1].Kind = ptkIdent) then
    begin
      lRoutine := lUnit.TokenText(lScan - 1);
      if SameText(lRoutine, 'Assigned') or SameText(lRoutine, 'FreeAndNil') then
        Exit;
      if SameText(lRoutine, 'Assign') or SameText(lRoutine, 'AddImages') then
        lFinding.AddSkip(isrMutatedInCode, Format('%s: %s(%s) copies from the list', [lWhere, lRoutine,
          aCandidate.fObj.Name]))
      else if State.fImageListParamRoutines.TryGetValue(LowerCase(lRoutine), lRoutineWhere) then
        lFinding.AddSkip(isrPassedAsImageList, Format('%s: passed to %s (TImageList parameter declared at %s)',
          [lWhere, lRoutine, lRoutineWhere]))
      else
        lFinding.AddNote(Format('%s: passed to %s (no TImageList-typed parameter found in the scanned units)',
          [lWhere, lRoutine]));
    end;
  end;
end;

function TConverterAccess.UniqueCollectionName(aDoc: TDfmDocument; aUnit: TPasUnitInfo; const aListName: string;
  aUsedNames: TStringList): string;
var
  lBase: string;
  lCounter: Integer;

  function IsTaken(const aName: string): Boolean;
  begin
    Result := (aDoc.FindObject(aName) <> nil) or (aUsedNames.IndexOf(aName) >= 0);
    if (not Result) and (aUnit <> nil) then
      for var lToken in aUnit.Tokens do
        if (lToken.Kind = ptkIdent) and SameText(lToken.Text, aName) then
          Exit(True);
  end;

begin
  lBase := aListName + cCollectionSuffix;
  Result := lBase;
  lCounter := 1;
  while IsTaken(Result) do
  begin
    Inc(lCounter);
    Result := lBase + IntToStr(lCounter);
  end;
  aUsedNames.Add(Result);
end;

procedure TConverterAccess.EnsureInverse;
begin
  if State.fInverseReady then
    Exit;
  New(State.fInverse);
  BuildPremultiplyInverse(State.fInverse, fProvider, State.fUseThemedEmulation);
  State.fInverseReady := True;
end;

function ColorDepthName(aDepth: TColorDepth): string;
begin
  Result := GetEnumName(TypeInfo(TColorDepth), Ord(aDepth));
end;

function TConverterAccess.BuildConvertedBlock(aCandidate: TCandidate; const aCollectionName: string;
  out aBlockText: string): Boolean;
var
  lFinding: TImageListFinding;
  lOriginal: TImageList;
  lInput: TBytesStream;
  lBinary, lWritten, lText: TMemoryStream;
  lReader: TReader;
  lError: string;
  lStore, lMask: TPixelBuffer;
  lStoreWidth, lStoreHeight, lMaskWidth, lMaskHeight: Integer;
  lInfo: TImageInfo;
  lHasMaskBitmap, lAlphaImage, lAnyVisible: Boolean;
  lPng: TPngImage;
  lRow: PRGBTriple;
  lPixel, lMaskPixel: TRGBQuad;
  a, p: Byte;
  lRoot, lVerifyRoot: TConverterRoot;
  lCollection: TImageCollection;
  lVirtual: TVirtualImageList;
  lPngBytes: TBytes;
  lItemName, lGenerated, lWrapper: string;
  lDigits: Integer;
  lDoc: TDfmDocument;
  lOrigBlack, lOrigWhite, lNewBlack, lNewWhite: TPixelBuffer;
  lMaxDiff, lDiff, lDiffImage, lDiffPixel: Integer;
  lDiffText: string;
  lDesign: Integer;
  lVerifyCollection: TImageCollection;
  lVerifyList: TVirtualImageList;
  sb: TStringBuilder;
  lChild: TDfmObjectInfo;
  lStream: TBytesStream;
  lLineText: string;
begin
  Result := False;
  aBlockText := '';
  lFinding := aCandidate.fFinding;
  lOriginal := TImageList.Create(nil);
  try
    // 1. read the original component from its own DFM block
    lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble +
      TEncoding.UTF8.GetBytes(aCandidate.fDoc.ObjectText(aCandidate.fObj)));
    lBinary := TMemoryStream.Create;
    try
      try
        ObjectTextToBinary(lInput, lBinary);
        lBinary.Position := 0;
        lReader := TReader.Create(lBinary, 4096);
        try
          lReader.ReadRootComponent(lOriginal);
        finally
          lReader.Free;
        end;
      except
        on e: Exception do
        begin
          lFinding.MarkError(Format('reading the original %s failed: %s', [aCandidate.fObj.Name, e.Message]));
          Exit;
        end;
      end;
    finally
      lBinary.Free;
      lInput.Free;
    end;

    lFinding.ImageCount := lOriginal.Count;
    lFinding.ImageWidth := lOriginal.Width;
    lFinding.ImageHeight := lOriginal.Height;
    lFinding.ColorDepth := ColorDepthName(lOriginal.ColorDepth);
    if lOriginal.BkColor <> clNone then
      lFinding.AddNote(Format('BkColor %s is not carried over; images are exported with transparency',
        [ColorToString(lOriginal.BkColor)]));
    if lOriginal.DrawingStyle <> dsNormal then
      lFinding.AddNote('DrawingStyle ' + GetEnumName(TypeInfo(TDrawingStyle), Ord(lOriginal.DrawingStyle)) +
        ' is not carried over (TVirtualImageList does not publish it)');
    if lOriginal.BlendColor <> clNone then
      lFinding.AddNote('BlendColor is not carried over');

    EnsureInverse;

    // 2. export every image as straight-alpha PNG, then build the new components
    lRoot := TConverterRoot.Create(nil);
    try
      lRoot.Name := 'ImageListConverterRoot';
      lCollection := TImageCollection.Create(lRoot);
      lCollection.Name := aCollectionName;
      lVirtual := TVirtualImageList.Create(lRoot);
      lVirtual.Name := aCandidate.fObj.Name;
      lVirtual.SetSize(lOriginal.Width, lOriginal.Height);
      lVirtual.Tag := lOriginal.Tag;
      lVirtual.DesignInfo := lOriginal.DesignInfo;
      lDesign := LongRec(lOriginal.DesignInfo).Lo + cCollectionLeftOffset;
      if lDesign > High(SmallInt) then
        lDesign := LongRec(lOriginal.DesignInfo).Lo;
      lCollection.DesignInfo := MakeLong(Word(lDesign), LongRec(lOriginal.DesignInfo).Hi);

      lStore := nil;
      lMask := nil;
      lHasMaskBitmap := False;
      if lOriginal.Count > 0 then
      begin
        if not ImageList_GetImageInfo(lOriginal.Handle, 0, lInfo) then
        begin
          lFinding.MarkError('ImageList_GetImageInfo failed');
          Exit;
        end;
        ReadBitmapPixels(lInfo.hbmImage, lStore, lStoreWidth, lStoreHeight);
        lHasMaskBitmap := lInfo.hbmMask <> 0;
        if lHasMaskBitmap then
          ReadBitmapPixels(lInfo.hbmMask, lMask, lMaskWidth, lMaskHeight);
      end;
      lDigits := Max(3, Length(IntToStr(lOriginal.Count - 1)));
      for var lIndex := 0 to lOriginal.Count - 1 do
      begin
        if not ImageList_GetImageInfo(lOriginal.Handle, lIndex, lInfo) then
        begin
          lFinding.MarkError(Format('ImageList_GetImageInfo failed for image %d', [lIndex]));
          Exit;
        end;
        lAlphaImage := False;
        if lOriginal.ColorDepth = cd32Bit then
          for var y := 0 to lOriginal.Height - 1 do
          begin
            for var x := 0 to lOriginal.Width - 1 do
              if lStore[(lInfo.rcImage.Top + y) * lStoreWidth + lInfo.rcImage.Left + x].rgbReserved <> 0 then
              begin
                lAlphaImage := True;
                Break;
              end;
            if lAlphaImage then
              Break;
          end;
        lPng := TPngImage.CreateBlank(COLOR_RGBALPHA, 8, lOriginal.Width, lOriginal.Height);
        try
          lAnyVisible := False;
          for var y := 0 to lOriginal.Height - 1 do
          begin
            lRow := lPng.Scanline[y];
            for var x := 0 to lOriginal.Width - 1 do
            begin
              lPixel := lStore[(lInfo.rcImage.Top + y) * lStoreWidth + lInfo.rcImage.Left + x];
              if lAlphaImage then
                a := lPixel.rgbReserved
              else if lHasMaskBitmap then
              begin
                lMaskPixel := lMask[(lInfo.rcImage.Top + y) * lMaskWidth + lInfo.rcImage.Left + x];
                if (lMaskPixel.rgbRed or lMaskPixel.rgbGreen or lMaskPixel.rgbBlue) <> 0 then
                  a := 0
                else
                  a := 255;
              end else
                a := 255;
              if a = 0 then
              begin
                lRow^.rgbtBlue := 0;
                lRow^.rgbtGreen := 0;
                lRow^.rgbtRed := 0;
              end else begin
                lAnyVisible := True;
                p := lPixel.rgbBlue;
                lRow^.rgbtBlue := State.fInverse^[a, p];
                p := lPixel.rgbGreen;
                lRow^.rgbtGreen := State.fInverse^[a, p];
                p := lPixel.rgbRed;
                lRow^.rgbtRed := State.fInverse^[a, p];
              end;
              lPng.AlphaScanline[y]^[x] := a;
              Inc(lRow);
            end;
          end;
          if (not lAnyVisible) and (lOriginal.Width > 0) and (lOriginal.Height > 0) then
          begin
            // comctl32 treats a 32-bit image whose alpha is zero everywhere as opaque; one nearly invisible
            // pixel keeps the image transparent (rendering difference at most 1 level on that pixel).
            lPng.AlphaScanline[0]^[0] := 1;
            lFinding.AddNote(Format('image %d is fully transparent; pixel (0,0) gets alpha 1 so comctl32 keeps ' +
              'it transparent', [lIndex]));
          end;
          lPngBytes := SavePngToBytes(lPng);
        finally
          lPng.Free;
        end;
        lItemName := Format('%s\%s', [aCandidate.fObj.Name, Format('%.*d', [lDigits, lIndex])]);
        lStream := TBytesStream.Create(lPngBytes);
        try
          lCollection.Add(lItemName, lStream);
        finally
          lStream.Free;
        end;
      end;
      lVirtual.ImageCollection := lCollection;
      for var lIndex := 0 to lCollection.Count - 1 do
        lVirtual.Add(lCollection.Images[lIndex].Name, lIndex);
      if lVirtual.Images.Count <> lOriginal.Count then
      begin
        lFinding.MarkError(Format('the new list has %d items instead of %d', [lVirtual.Images.Count,
          lOriginal.Count]));
        Exit;
      end;

      // 3. stream the real components to DFM text
      lWritten := TMemoryStream.Create;
      lText := TMemoryStream.Create;
      try
        lWritten.WriteComponent(lRoot);
        lWritten.Position := 0;
        ObjectBinaryToText(lWritten, lText);
        SetLength(lPngBytes, lText.Size);
        if lText.Size > 0 then
          Move(lText.Memory^, lPngBytes[0], lText.Size);
        lGenerated := TEncoding.UTF8.GetString(lPngBytes);
        if (lGenerated <> '') and (lGenerated[1] = #$FEFF) then
          Delete(lGenerated, 1, 1);
      finally
        lText.Free;
        lWritten.Free;
      end;
    finally
      lRoot.Free;
    end;

    // 4. cut the two child blocks out of the generated root and re-indent them
    lDoc := TDfmDocument.Create('(generated)');
    sb := TStringBuilder.Create;
    try
      if not lDoc.ParseText(lGenerated) then
      begin
        lFinding.MarkError('generated DFM text could not be parsed: ' + lDoc.ParseError);
        Exit;
      end;
      for var lName in TArray<string>.Create(aCollectionName, aCandidate.fObj.Name) do
      begin
        lChild := lDoc.FindObject(lName);
        if (lChild = nil) or (lChild.Parent <> lDoc.Root) then
        begin
          lFinding.MarkError('generated DFM text misses ' + lName);
          Exit;
        end;
        for var i := lChild.HeaderLine to lChild.EndLine do
        begin
          lLineText := lDoc.Lines[i];
          if StartsStr(lChild.Indent, lLineText) then
            lLineText := Copy(lLineText, Length(lChild.Indent) + 1, MaxInt);
          sb.Append(aCandidate.fObj.Indent).Append(lLineText).Append(#13#10);
        end;
      end;
      aBlockText := sb.ToString;
    finally
      sb.Free;
      lDoc.Free;
    end;

    // 5. verification: parse the new block, reload it, compare count, order and rendering
    lWrapper := 'object ImageListConverterVerify: TConverterRoot'#13#10 + aBlockText + 'end'#13#10;
    if not ParseDfmTextToBinary(lWrapper, lError) then
    begin
      lFinding.MarkError('new DFM block does not parse: ' + lError);
      Exit;
    end;
    lVerifyRoot := TConverterRoot.Create(nil);
    try
      lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(lWrapper));
      lBinary := TMemoryStream.Create;
      try
        try
          ObjectTextToBinary(lInput, lBinary);
          lBinary.Position := 0;
          lReader := TReader.Create(lBinary, 4096);
          try
            lReader.ReadRootComponent(lVerifyRoot);
          finally
            lReader.Free;
          end;
        except
          on e: Exception do
          begin
            lFinding.MarkError('reloading the new DFM block failed: ' + e.Message);
            Exit;
          end;
        end;
      finally
        lBinary.Free;
        lInput.Free;
      end;
      lVerifyCollection := lVerifyRoot.FindComponent(aCollectionName) as TImageCollection;
      lVerifyList := lVerifyRoot.FindComponent(aCandidate.fObj.Name) as TVirtualImageList;
      if (lVerifyCollection = nil) or (lVerifyList = nil) then
      begin
        lFinding.MarkError('reloaded block misses the collection or the list');
        Exit;
      end;
      if (lVerifyCollection.Count <> lOriginal.Count) or (lVerifyList.Images.Count <> lOriginal.Count) then
      begin
        lFinding.MarkError(Format('image count mismatch after reload: collection %d, list %d, original %d',
          [lVerifyCollection.Count, lVerifyList.Images.Count, lOriginal.Count]));
        Exit;
      end;
      if (lVerifyList.Width <> lOriginal.Width) or (lVerifyList.Height <> lOriginal.Height) then
      begin
        lFinding.MarkError('image size mismatch after reload');
        Exit;
      end;
      for var lIndex := 0 to lOriginal.Count - 1 do
        if (lVerifyList.Images[lIndex].CollectionIndex <> lIndex) or not SameText(
          lVerifyList.Images[lIndex].CollectionName, lVerifyCollection.Images[lIndex].Name) then
        begin
          lFinding.MarkError(Format('item order mismatch at index %d', [lIndex]));
          Exit;
        end;
      if State.fUseThemedEmulation then
      begin
        lVerifyCollection.OnGetBitmap := fProvider.GetBitmap;
        lFinding.VerificationPath := 'TVirtualImageList with emulated visual-styles bitmap path (visual styles ' +
          'are inactive in this session)';
      end else
        lFinding.VerificationPath := 'TVirtualImageList with the VCL visual-styles bitmap path';
      lVerifyList.UpdateImageList;
      if lVerifyList.Count <> lOriginal.Count then
      begin
        lFinding.MarkError(Format('rendered list has %d images instead of %d', [lVerifyList.Count,
          lOriginal.Count]));
        Exit;
      end;
      lMaxDiff := 0;
      lDiffText := '';
      for var lIndex := 0 to lOriginal.Count - 1 do
      begin
        RenderImageListImage(lOriginal.Handle, lIndex, lOriginal.Width, lOriginal.Height, 0, lOrigBlack);
        RenderImageListImage(lOriginal.Handle, lIndex, lOriginal.Width, lOriginal.Height, 255, lOrigWhite);
        RenderImageListImage(lVerifyList.Handle, lIndex, lOriginal.Width, lOriginal.Height, 0, lNewBlack);
        RenderImageListImage(lVerifyList.Handle, lIndex, lOriginal.Width, lOriginal.Height, 255, lNewWhite);
        for var k := 0 to High(lOrigBlack) do
        begin
          lDiff := Max(Max(Abs(lOrigBlack[k].rgbRed - lNewBlack[k].rgbRed),
            Abs(lOrigBlack[k].rgbGreen - lNewBlack[k].rgbGreen)), Abs(lOrigBlack[k].rgbBlue - lNewBlack[k].rgbBlue));
          lDiff := Max(lDiff, Max(Max(Abs(lOrigWhite[k].rgbRed - lNewWhite[k].rgbRed),
            Abs(lOrigWhite[k].rgbGreen - lNewWhite[k].rgbGreen)), Abs(lOrigWhite[k].rgbBlue - lNewWhite[k].rgbBlue)));
          if lDiff > lMaxDiff then
          begin
            lMaxDiff := lDiff;
            lDiffImage := lIndex;
            lDiffPixel := k;
            lDiffText := Format('largest difference %d at image %d pixel (%d,%d): original on black/white ' +
              '%d,%d,%d / %d,%d,%d, converted %d,%d,%d / %d,%d,%d', [lMaxDiff, lDiffImage,
              lDiffPixel mod lOriginal.Width, lDiffPixel div lOriginal.Width, lOrigBlack[k].rgbRed,
              lOrigBlack[k].rgbGreen, lOrigBlack[k].rgbBlue, lOrigWhite[k].rgbRed, lOrigWhite[k].rgbGreen,
              lOrigWhite[k].rgbBlue, lNewBlack[k].rgbRed, lNewBlack[k].rgbGreen, lNewBlack[k].rgbBlue,
              lNewWhite[k].rgbRed, lNewWhite[k].rgbGreen, lNewWhite[k].rgbBlue]);
          end;
        end;
        if lMaxDiff > cMaxRoundingDiff then
        begin
          lFinding.MaxPixelDiff := lMaxDiff;
          lFinding.Details.Add(lDiffText);
          lFinding.MarkError(Format('image %d renders differently (max channel difference %d, allowed %d)',
            [lIndex, lMaxDiff, cMaxRoundingDiff]));
          Exit;
        end;
      end;
      lFinding.MaxPixelDiff := lMaxDiff;
      if lDiffText <> '' then
        lFinding.AddNote(lDiffText);
    finally
      lVerifyRoot.Free;
    end;
    lFinding.CollectionName := aCollectionName;
    Result := True;
  finally
    lOriginal.Free;
  end;
end;

function TConverterAccess.EditPasText(aUnit: TPasUnitInfo; const aText: string; aCandidates: TList<TCandidate>;
  aCollectionNames: TStringList; const aLineBreak: string; out aNewText, aError: string): Boolean;
var
  lEdits: TList<TTextEdit>;
  lEdit: TTextEdit;
  lTokens: TArray<TPasToken>;
  lTypeIndex, lLineStart, lUsesIndex, lEndIndex, lAnchorEnd, lAnchorLineStart, lAnchorLineEnd: Integer;
  lCandidate: TCandidate;
  lIndent, lMissing, lUnitName, lAnchorLine, lInsert: string;
  lPresent: TStringList;
  lAnchorIndex, lLastVclIndex, lLastUnitEnd: Integer;
  lStartIndex, lTokenIndex: Integer;

  function ReadDottedName(aIndex: Integer; out aEndIndex: Integer): string;
  begin
    Result := lTokens[aIndex].Text;
    aEndIndex := aIndex;
    while aUnit.IsSymbol(aEndIndex + 1, '.') and (aEndIndex + 2 < Length(lTokens)) and
      (lTokens[aEndIndex + 2].Kind = ptkIdent) do
    begin
      Result := Result + '.' + lTokens[aEndIndex + 2].Text;
      Inc(aEndIndex, 2);
    end;
  end;

begin
  Result := False;
  aNewText := '';
  aError := '';
  lTokens := aUnit.Tokens;
  lEdits := TList<TTextEdit>.Create;
  lPresent := TStringList.Create;
  try
    lPresent.CaseSensitive := False;
    for var i := 0 to aCandidates.Count - 1 do
    begin
      lCandidate := aCandidates[i];
      if lCandidate.fFieldTokenIndex < 0 then
      begin
        aError := 'field declaration index missing for ' + lCandidate.fObj.Name;
        Exit;
      end;
      lTypeIndex := lCandidate.fFieldTokenIndex + 2;
      while aUnit.IsSymbol(lTypeIndex + 1, '.') do
        Inc(lTypeIndex, 2);
      // type: everything from the first type token to the class name, e.g. "Vcl.Controls.TImageList"
      lEdit.Pos := lTokens[lCandidate.fFieldTokenIndex + 2].Pos;
      lEdit.DeleteLen := lTokens[lTypeIndex].Pos + lTokens[lTypeIndex].Len - lEdit.Pos;
      lEdit.Text := 'TVirtualImageList';
      lEdits.Add(lEdit);
      // new collection field on its own line before the list field
      lLineStart := lTokens[lCandidate.fFieldTokenIndex].Pos;
      while (lLineStart > 1) and not CharInSet(aText[lLineStart - 1], [#10, #13]) do
        Dec(lLineStart);
      lIndent := Copy(aText, lLineStart, lTokens[lCandidate.fFieldTokenIndex].Pos - lLineStart);
      if Trim(lIndent) <> '' then
      begin
        aError := Format('%s(%d): %s does not start its own line', [aUnit.FileName,
          lTokens[lCandidate.fFieldTokenIndex].Line, lCandidate.fObj.Name]);
        Exit;
      end;
      lEdit.Pos := lLineStart;
      lEdit.DeleteLen := 0;
      lEdit.Text := lIndent + aCollectionNames[i] + ': TImageCollection;' + aLineBreak;
      lEdits.Add(lEdit);
    end;

    // interface uses clause
    lUsesIndex := -1;
    for var i := 0 to High(lTokens) do
      if aUnit.IsIdent(i, 'interface') then
      begin
        if aUnit.IsIdent(i + 1, 'uses') then
          lUsesIndex := i + 1;
        Break;
      end;
    if lUsesIndex < 0 then
    begin
      aError := aUnit.FileName + ': interface uses clause not found';
      Exit;
    end;
    lAnchorIndex := -1;
    lLastVclIndex := -1;
    lLastUnitEnd := -1;
    lStartIndex := lUsesIndex + 1;
    lTokenIndex := lStartIndex;
    while (lTokenIndex < Length(lTokens)) and not aUnit.IsSymbol(lTokenIndex, ';') do
    begin
      if lTokens[lTokenIndex].Kind = ptkIdent then
      begin
        lUnitName := ReadDottedName(lTokenIndex, lEndIndex);
        lPresent.Add(lUnitName);
        if Pos('.', lUnitName) = 0 then
          lPresent.Add('Vcl.' + lUnitName);
        if SameText(lUnitName, 'Vcl.ImgList') or SameText(lUnitName, 'ImgList') then
          lAnchorIndex := lEndIndex;
        if StartsText('Vcl.', lUnitName) then
          lLastVclIndex := lEndIndex;
        lLastUnitEnd := lEndIndex;
        lTokenIndex := lEndIndex + 1;
        if aUnit.IsIdent(lTokenIndex, 'in') then
          Inc(lTokenIndex, 2);
      end else
        Inc(lTokenIndex);
    end;
    if lLastUnitEnd < 0 then
    begin
      aError := aUnit.FileName + ': interface uses clause is empty';
      Exit;
    end;
    lMissing := '';
    for var lRequired in cRequiredUnits do
      if lPresent.IndexOf(lRequired) < 0 then
      begin
        if lMissing <> '' then
          lMissing := lMissing + ', ';
        lMissing := lMissing + lRequired;
      end;
    if lMissing <> '' then
    begin
      if lAnchorIndex < 0 then
        lAnchorIndex := lLastVclIndex;
      if lAnchorIndex < 0 then
        lAnchorIndex := lLastUnitEnd;
      lAnchorEnd := lTokens[lAnchorIndex].Pos + lTokens[lAnchorIndex].Len;
      lAnchorLineStart := lTokens[lAnchorIndex].Pos;
      while (lAnchorLineStart > 1) and not CharInSet(aText[lAnchorLineStart - 1], [#10, #13]) do
        Dec(lAnchorLineStart);
      lAnchorLineEnd := lAnchorEnd;
      while (lAnchorLineEnd <= Length(aText)) and not CharInSet(aText[lAnchorLineEnd], [#10, #13]) do
        Inc(lAnchorLineEnd);
      lAnchorLine := Copy(aText, lAnchorLineStart, lAnchorLineEnd - lAnchorLineStart);
      if Length(lAnchorLine) + Length(lMissing) + 2 <= cMaxUsesLineLength then
        lInsert := ', ' + lMissing
      else begin
        lIndent := LeadingWhitespace(lAnchorLine);
        if StartsText('uses', TrimLeft(lAnchorLine)) then
          lIndent := lIndent + '  ';
        lInsert := ',' + aLineBreak + lIndent + lMissing;
      end;
      lEdit.Pos := lAnchorEnd;
      lEdit.DeleteLen := 0;
      lEdit.Text := lInsert;
      lEdits.Add(lEdit);
    end;

    // apply edits from the end so earlier positions stay valid
    lEdits.Sort(TComparer<TTextEdit>.Construct(
      function(const aLeft, aRight: TTextEdit): Integer
      begin
        Result := CompareValue(aRight.Pos, aLeft.Pos);
      end));
    aNewText := aText;
    for var lItem in lEdits do
    begin
      Delete(aNewText, lItem.Pos, lItem.DeleteLen);
      Insert(lItem.Text, aNewText, lItem.Pos);
    end;
    Result := True;
  finally
    lPresent.Free;
    lEdits.Free;
  end;
end;

procedure TConverterAccess.ConvertDocuments;
var
  lByDoc: TObjectDictionary<TDfmDocument, TList<TCandidate>>;
  lList: TList<TCandidate>;
begin
  lByDoc := TObjectDictionary<TDfmDocument, TList<TCandidate>>.Create([doOwnsValues]);
  try
    for var lCandidate in State.fCandidates do
    begin
      if lCandidate.fFinding.Status <> icsConvertible then
        Continue;
      if not lByDoc.TryGetValue(lCandidate.fDoc, lList) then
      begin
        lList := TList<TCandidate>.Create;
        lByDoc.Add(lCandidate.fDoc, lList);
      end;
      lList.Add(lCandidate);
    end;
    for var lDoc in State.fIncludedDocs do
      if lByDoc.TryGetValue(lDoc, lList) then
        ConvertDocument(lDoc, lList[0].fFileResult, lList);
  finally
    lByDoc.Free;
  end;
end;

procedure TConverterAccess.ConvertDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult;
  aCandidates: TList<TCandidate>);
var
  lUnit: TPasUnitInfo;
  lPasContent: TTextFileContent;
  lUsedNames, lCollectionNames: TStringList;
  lBlocks: TDictionary<TDfmObjectInfo, string>;
  lBlock, lError, lNewPas, lNewDfm, lCollectionName: string;
  sb: TStringBuilder;
  lFailed: Boolean;
  lReplacement: string;
  lCandidate: TCandidate;
  lLine: Integer;

  procedure FailAll(const aMessage: string);
  begin
    aFileResult.Status := ifsError;
    aFileResult.ErrorMessage := aMessage;
    for var c in aCandidates do
      if c.fFinding.Status = icsConvertible then
        c.fFinding.MarkError('file not converted: ' + aMessage);
  end;

begin
  if not State.fUnitsByFile.TryGetValue(LowerCase(aFileResult.PasFile), lUnit) then
  begin
    FailAll('unit not scanned');
    Exit;
  end;
  if not LoadTextFile(aFileResult.PasFile, lPasContent, lError) then
  begin
    FailAll(lError);
    Exit;
  end;
  if not ParseDfmTextToBinary(aDoc.Content.Text, lError) then
  begin
    FailAll('the original DFM does not parse: ' + lError);
    Exit;
  end;
  lUsedNames := TStringList.Create;
  lCollectionNames := TStringList.Create;
  lBlocks := TDictionary<TDfmObjectInfo, string>.Create;
  try
    lUsedNames.CaseSensitive := False;
    lFailed := False;
    for lCandidate in aCandidates do
    begin
      lCollectionName := UniqueCollectionName(aDoc, lUnit, lCandidate.fObj.Name, lUsedNames);
      lCollectionNames.Add(lCollectionName);
      try
        if not BuildConvertedBlock(lCandidate, lCollectionName, lBlock) then
          lFailed := True
        else
          lBlocks.Add(lCandidate.fObj, lBlock);
      except
        on e: Exception do
        begin
          lCandidate.fFinding.MarkError(e.ClassName + ': ' + e.Message);
          lFailed := True;
        end;
      end;
    end;
    if lFailed then
    begin
      aFileResult.Status := ifsError;
      aFileResult.ErrorMessage := 'at least one list failed verification; nothing is written for this file';
      for lCandidate in aCandidates do
        if lCandidate.fFinding.Status = icsConvertible then
          lCandidate.fFinding.AddNote('not written: another list in this file failed');
      Exit;
    end;

    // new DFM text: original lines except the replaced blocks
    sb := TStringBuilder.Create;
    try
      lLine := 0;
      while lLine <= High(aDoc.Lines) do
      begin
        lCandidate := nil;
        for var c in aCandidates do
          if c.fObj.HeaderLine = lLine then
          begin
            lCandidate := c;
            Break;
          end;
        if lCandidate <> nil then
        begin
          lReplacement := lBlocks[lCandidate.fObj];
          if aDoc.Content.LineBreak <> #13#10 then
            lReplacement := StringReplace(lReplacement, #13#10, aDoc.Content.LineBreak, [rfReplaceAll]);
          // the block replaces the lines including the line break of its end line
          if aDoc.Breaks[lCandidate.fObj.EndLine] = '' then
            lReplacement := Copy(lReplacement, 1, Length(lReplacement) - Length(aDoc.Content.LineBreak));
          sb.Append(lReplacement);
          lLine := lCandidate.fObj.EndLine + 1;
          Continue;
        end;
        sb.Append(aDoc.Lines[lLine]).Append(aDoc.Breaks[lLine]);
        Inc(lLine);
      end;
      lNewDfm := sb.ToString;
    finally
      sb.Free;
    end;
    if not ParseDfmTextToBinary(lNewDfm, lError) then
    begin
      FailAll('the converted DFM does not parse: ' + lError);
      Exit;
    end;
    if not EditPasText(lUnit, lPasContent.Text, aCandidates, lCollectionNames, lPasContent.LineBreak, lNewPas,
      lError) then
    begin
      FailAll(lError);
      Exit;
    end;
    aFileResult.NewDfmBytes := EncodeTextLike(aDoc.Content, lNewDfm);
    aFileResult.NewPasBytes := EncodeTextLike(lPasContent, lNewPas);
    if not BytesEqual(EncodeTextLike(aDoc.Content, aDoc.Content.Text), aDoc.Content.Bytes) then
    begin
      FailAll('DFM encoding round trip failed');
      Exit;
    end;
    aFileResult.Status := ifsWouldChange;
    if fOwner.fOptions.Apply then
    begin
      try
        ApplyResult(aFileResult, aDoc.Content.Bytes, lPasContent.Bytes);
        aFileResult.Status := ifsWritten;
        for lCandidate in aCandidates do
          lCandidate.fFinding.Status := icsConverted;
      except
        on e: Exception do
          FailAll('writing failed: ' + e.Message);
      end;
    end;
  finally
    lBlocks.Free;
    lCollectionNames.Free;
    lUsedNames.Free;
  end;
end;

procedure TConverterAccess.ApplyResult(aFileResult: TImageListFileResult; const aOldDfm, aOldPas: TBytes);
var
  lDfmTemp, lPasTemp: string;
begin
  lDfmTemp := aFileResult.DfmFile + cTempSuffix;
  lPasTemp := aFileResult.PasFile + cTempSuffix;
  // the originals must still be what we analysed
  if not BytesEqual(TFile.ReadAllBytes(aFileResult.DfmFile), aOldDfm) or
    not BytesEqual(TFile.ReadAllBytes(aFileResult.PasFile), aOldPas) then
    raise EImageListConversion.Create('the DFM or PAS file changed on disk during the run');
  TFile.WriteAllBytes(lDfmTemp, aFileResult.NewDfmBytes);
  try
    TFile.WriteAllBytes(lPasTemp, aFileResult.NewPasBytes);
  except
    TFile.Delete(lDfmTemp);
    raise;
  end;
  if fOwner.fOptions.Backup then
  begin
    TFile.WriteAllBytes(aFileResult.DfmFile + cBackupSuffix, aOldDfm);
    TFile.WriteAllBytes(aFileResult.PasFile + cBackupSuffix, aOldPas);
  end;
  if not MoveFileEx(PChar(lDfmTemp), PChar(aFileResult.DfmFile), MOVEFILE_REPLACE_EXISTING or
    MOVEFILE_WRITE_THROUGH) then
  begin
    TFile.Delete(lDfmTemp);
    TFile.Delete(lPasTemp);
    RaiseLastOSError;
  end;
  if not MoveFileEx(PChar(lPasTemp), PChar(aFileResult.PasFile), MOVEFILE_REPLACE_EXISTING or
    MOVEFILE_WRITE_THROUGH) then
  begin
    // restore the DFM so the pair stays consistent
    TFile.WriteAllBytes(aFileResult.DfmFile, aOldDfm);
    TFile.Delete(lPasTemp);
    RaiseLastOSError;
  end;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TImageListConverter                                                                                               }
{ ------------------------------------------------------------------------------------------------------------------ }

constructor TImageListConverter.Create(const aOptions: TImageListConverterOptions);
var
  lHr: HRESULT;
begin
  inherited Create;
  fOptions := aOptions;
  fInputs := TStringList.Create;
  fResults := TObjectList<TImageListFileResult>.Create(True);
  fGlobalNotes := TStringList.Create;
  lHr := CoInitializeEx(nil, COINIT_APARTMENTTHREADED);
  fComInitialized := (lHr = S_OK) or (lHr = S_FALSE);
  RegisterClasses([TImageList, TImageCollection, TVirtualImageList, TConverterRoot]);
end;

destructor TImageListConverter.Destroy;
begin
  fState.Free;
  fGlobalNotes.Free;
  fResults.Free;
  fInputs.Free;
  if fComInitialized then
    CoUninitialize;
  inherited;
end;

procedure TImageListConverter.AddInput(const aPath: string);
begin
  fInputs.Add(ExcludeTrailingPathDelimiter(ExpandFileName(aPath)));
end;

procedure TImageListConverter.CheckEnvironment;
begin
  if GetComCtlVersion < ComCtlVersionIE6 then
    raise EImageListConversion.CreateFmt('comctl32 version 6 is required (loaded: %x). The executable needs a ' +
      'manifest that enables Common Controls 6.', [GetComCtlVersion]);
end;

procedure TImageListConverter.Execute;
var
  lAccess: TConverterAccess;
  lDfmFiles, lPasFiles: TStringList;
begin
  CheckEnvironment;
  FreeAndNil(fState);
  fState := TConverterState.Create;
  fResults.Clear;
  fGlobalNotes.Clear;
  TConverterState(fState).fUseThemedEmulation := not TStyleManager.ActiveStyle.Enabled;
  lAccess := TConverterAccess.Create(Self);
  lDfmFiles := TStringList.Create;
  lPasFiles := TStringList.Create;
  try
    lDfmFiles.Sorted := True;
    lDfmFiles.Duplicates := dupIgnore;
    lPasFiles.Sorted := True;
    lPasFiles.Duplicates := dupIgnore;
    lAccess.CollectFiles(lDfmFiles, lPasFiles);
    lAccess.LoadDocuments(lDfmFiles);
    lAccess.CollectCandidates;
    lAccess.ScanUnits(lPasFiles);
    lAccess.AnalyseCandidates;
    lAccess.ConvertDocuments;
  finally
    lPasFiles.Free;
    lDfmFiles.Free;
    lAccess.Free;
  end;
end;

function TImageListConverter.ErrorCount: Integer;
begin
  Result := 0;
  for var lResult in fResults do
  begin
    if lResult.Status = ifsError then
      Inc(Result);
    for var lFinding in lResult.Findings do
      if (lFinding.Status = icsError) and (lResult.Status <> ifsError) then
        Inc(Result);
  end;
end;

type
  TReportTotals = record
    DfmFiles, BinaryDfms, FileErrors, FilesChanged: Integer;
    Lists, Convertible, Converted, Skipped, NotConverted, ListErrors: Integer;
    SkipCounts: array [TImageListSkipReason] of Integer;
  end;

function ComputeTotals(aResults: TObjectList<TImageListFileResult>): TReportTotals;
begin
  Result := Default(TReportTotals);
  for var lResult in aResults do
  begin
    Inc(Result.DfmFiles);
    case lResult.Status of
      ifsBinarySkipped:
        Inc(Result.BinaryDfms);
      ifsError:
        Inc(Result.FileErrors);
      ifsWouldChange, ifsWritten:
        Inc(Result.FilesChanged);
    end;
    for var lFinding in lResult.Findings do
    begin
      if lFinding.Status = icsNotConverted then
      begin
        Inc(Result.NotConverted);
        Continue;
      end;
      Inc(Result.Lists);
      case lFinding.Status of
        icsConvertible:
          Inc(Result.Convertible);
        icsConverted:
          Inc(Result.Converted);
        icsSkipped:
          Inc(Result.Skipped);
        icsError:
          Inc(Result.ListErrors);
      end;
      for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
        if lReason in lFinding.SkipReasons then
          Inc(Result.SkipCounts[lReason]);
    end;
  end;
end;

function TImageListConverter.BuildSummaryText: string;
var
  lTotals: TReportTotals;
  sb: TStringBuilder;
begin
  lTotals := ComputeTotals(fResults);
  sb := TStringBuilder.Create;
  try
    if fOptions.Apply then
      sb.AppendLine('Mode: apply')
    else
      sb.AppendLine('Mode: dry run (nothing written)');
    sb.AppendFormat('DFM files: %d (binary skipped: %d, file errors: %d, files that %s: %d)',
      [lTotals.DfmFiles, lTotals.BinaryDfms, lTotals.FileErrors, IfThen(fOptions.Apply, 'were written',
      'would change'), lTotals.FilesChanged]).AppendLine;
    sb.AppendFormat('TImageList components: %d', [lTotals.Lists]).AppendLine;
    sb.AppendFormat('  convertible (verified): %d', [lTotals.Convertible]).AppendLine;
    sb.AppendFormat('  converted: %d', [lTotals.Converted]).AppendLine;
    sb.AppendFormat('  skipped: %d', [lTotals.Skipped]).AppendLine;
    for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
      if lTotals.SkipCounts[lReason] > 0 then
        sb.AppendFormat('    %s: %d', [ImageListSkipReasonText(lReason), lTotals.SkipCounts[lReason]]).AppendLine;
    sb.AppendFormat('  errors: %d', [lTotals.ListErrors]).AppendLine;
    sb.AppendFormat('Other image-list classes (not converted): %d', [lTotals.NotConverted]).AppendLine;
    Result := sb.ToString;
  finally
    sb.Free;
  end;
end;

function MarkdownEscape(const aText: string): string;
begin
  Result := StringReplace(aText, '|', '\|', [rfReplaceAll]);
end;

function TImageListConverter.BuildMarkdownReport: string;
var
  sb: TStringBuilder;
  lTotals: TReportTotals;
  lReasons: string;
begin
  lTotals := ComputeTotals(fResults);
  sb := TStringBuilder.Create;
  try
    sb.AppendLine('# TImageList conversion report').AppendLine;
    sb.AppendLine('```text').Append(BuildSummaryText).AppendLine('```').AppendLine;
    sb.AppendLine('## Lists').AppendLine;
    sb.AppendLine('| DFM | Line | Owner | Name | Class | Status | Images | Size | Depth | Max diff | Reasons |');
    sb.AppendLine('|---|---|---|---|---|---|---|---|---|---|---|');
    for var lResult in fResults do
      for var lFinding in lResult.Findings do
      begin
        lReasons := '';
        for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
          if lReason in lFinding.SkipReasons then
            lReasons := lReasons + IfThen(lReasons <> '', ', ', '') + ImageListSkipReasonKey(lReason);
        if lFinding.Status = icsError then
          lReasons := lReasons + IfThen(lReasons <> '', ', ', '') + 'error';
        sb.AppendFormat('| %s | %d | %s | %s | %s | %s | %d | %dx%d | %s | %d | %s |', [MarkdownEscape(
          lResult.DfmFile), lFinding.Line, lFinding.OwnerName, lFinding.ListName, lFinding.ListClass,
          ImageListStatusText(lFinding.Status), lFinding.ImageCount, lFinding.ImageWidth, lFinding.ImageHeight,
          lFinding.ColorDepth, lFinding.MaxPixelDiff, lReasons]).AppendLine;
      end;
    sb.AppendLine.AppendLine('## Details').AppendLine;
    for var lResult in fResults do
    begin
      if (lResult.Findings.Count = 0) and (lResult.Status <> ifsError) then
        Continue;
      sb.AppendFormat('### %s', [lResult.DfmFile]).AppendLine.AppendLine;
      sb.AppendFormat('- file status: %s', [ImageListFileStatusText(lResult.Status)]).AppendLine;
      if lResult.ErrorMessage <> '' then
        sb.AppendFormat('- file error: %s', [lResult.ErrorMessage]).AppendLine;
      for var lFinding in lResult.Findings do
      begin
        sb.AppendFormat('- **%s** (%s, line %d): %s', [lFinding.ListName, lFinding.ListClass, lFinding.Line,
          ImageListStatusText(lFinding.Status)]).AppendLine;
        if lFinding.ErrorMessage <> '' then
          sb.AppendFormat('  - error: %s', [lFinding.ErrorMessage]).AppendLine;
        for var lDetail in lFinding.Details do
          sb.AppendFormat('  - %s', [lDetail]).AppendLine;
        for var lNote in lFinding.Notes do
          sb.AppendFormat('  - note: %s', [lNote]).AppendLine;
        if lFinding.CollectionName <> '' then
          sb.AppendFormat('  - new collection: %s; verified: %s; max channel difference %d', [
            lFinding.CollectionName, lFinding.VerificationPath, lFinding.MaxPixelDiff]).AppendLine;
      end;
      sb.AppendLine;
    end;
    if fGlobalNotes.Count > 0 then
    begin
      sb.AppendLine('## Notes').AppendLine;
      for var lNote in fGlobalNotes do
        sb.AppendFormat('- %s', [lNote]).AppendLine;
    end;
    Result := sb.ToString;
  finally
    sb.Free;
  end;
end;

function TImageListConverter.BuildJsonReport: string;
var
  lRoot, lSummary, lFileObj, lListObj, lSkipObj: TJSONObject;
  lFiles, lLists, lArray: TJSONArray;
  lTotals: TReportTotals;
begin
  lTotals := ComputeTotals(fResults);
  lRoot := TJSONObject.Create;
  try
    lRoot.AddPair('mode', IfThen(fOptions.Apply, 'apply', 'dry-run'));
    lSummary := TJSONObject.Create;
    lRoot.AddPair('summary', lSummary);
    lSummary.AddPair('dfmFiles', TJSONNumber.Create(lTotals.DfmFiles));
    lSummary.AddPair('binaryDfms', TJSONNumber.Create(lTotals.BinaryDfms));
    lSummary.AddPair('fileErrors', TJSONNumber.Create(lTotals.FileErrors));
    lSummary.AddPair('filesChanged', TJSONNumber.Create(lTotals.FilesChanged));
    lSummary.AddPair('lists', TJSONNumber.Create(lTotals.Lists));
    lSummary.AddPair('convertible', TJSONNumber.Create(lTotals.Convertible));
    lSummary.AddPair('converted', TJSONNumber.Create(lTotals.Converted));
    lSummary.AddPair('skipped', TJSONNumber.Create(lTotals.Skipped));
    lSummary.AddPair('errors', TJSONNumber.Create(lTotals.ListErrors));
    lSummary.AddPair('otherImageListClasses', TJSONNumber.Create(lTotals.NotConverted));
    lSkipObj := TJSONObject.Create;
    lSummary.AddPair('skipReasons', lSkipObj);
    for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
      lSkipObj.AddPair(ImageListSkipReasonKey(lReason), TJSONNumber.Create(lTotals.SkipCounts[lReason]));
    lFiles := TJSONArray.Create;
    lRoot.AddPair('files', lFiles);
    for var lResult in fResults do
    begin
      if (lResult.Findings.Count = 0) and (lResult.Status in [ifsNoCandidates]) then
        Continue;
      lFileObj := TJSONObject.Create;
      lFiles.AddElement(lFileObj);
      lFileObj.AddPair('dfm', lResult.DfmFile);
      lFileObj.AddPair('pas', lResult.PasFile);
      lFileObj.AddPair('status', ImageListFileStatusText(lResult.Status));
      if lResult.ErrorMessage <> '' then
        lFileObj.AddPair('error', lResult.ErrorMessage);
      lLists := TJSONArray.Create;
      lFileObj.AddPair('lists', lLists);
      for var lFinding in lResult.Findings do
      begin
        lListObj := TJSONObject.Create;
        lLists.AddElement(lListObj);
        lListObj.AddPair('name', lFinding.ListName);
        lListObj.AddPair('class', lFinding.ListClass);
        lListObj.AddPair('owner', lFinding.OwnerName);
        lListObj.AddPair('ownerClass', lFinding.OwnerClass);
        lListObj.AddPair('line', TJSONNumber.Create(lFinding.Line));
        lListObj.AddPair('status', ImageListStatusText(lFinding.Status));
        lListObj.AddPair('imageCount', TJSONNumber.Create(lFinding.ImageCount));
        lListObj.AddPair('width', TJSONNumber.Create(lFinding.ImageWidth));
        lListObj.AddPair('height', TJSONNumber.Create(lFinding.ImageHeight));
        lListObj.AddPair('colorDepth', lFinding.ColorDepth);
        lListObj.AddPair('maxPixelDiff', TJSONNumber.Create(lFinding.MaxPixelDiff));
        if lFinding.CollectionName <> '' then
          lListObj.AddPair('collection', lFinding.CollectionName);
        if lFinding.VerificationPath <> '' then
          lListObj.AddPair('verification', lFinding.VerificationPath);
        if lFinding.ErrorMessage <> '' then
          lListObj.AddPair('error', lFinding.ErrorMessage);
        lArray := TJSONArray.Create;
        lListObj.AddPair('skipReasons', lArray);
        for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
          if lReason in lFinding.SkipReasons then
            lArray.Add(ImageListSkipReasonKey(lReason));
        lArray := TJSONArray.Create;
        lListObj.AddPair('details', lArray);
        for var lDetail in lFinding.Details do
          lArray.Add(lDetail);
        lArray := TJSONArray.Create;
        lListObj.AddPair('notes', lArray);
        for var lNote in lFinding.Notes do
          lArray.Add(lNote);
      end;
    end;
    lArray := TJSONArray.Create;
    lRoot.AddPair('notes', lArray);
    for var lNote in fGlobalNotes do
      lArray.Add(lNote);
    Result := lRoot.Format(2);
  finally
    lRoot.Free;
  end;
end;

initialization

finalization
  FreeAndNil(gKnownClasses);

end.
