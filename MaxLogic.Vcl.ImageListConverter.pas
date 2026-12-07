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
    isrFieldDeclaration,
    isrGlyphInCode,
    isrPassedInCode,
    isrActionLinked,
    isrHasImages,
    isrGlyphGeometry,
    isrListConversionPending,
    isrImageInCode,
    isrEventSenderCast,
    isrUnsupportedProperty,
    isrUnsupportedPicture,
    isrAnimatedPicture,
    isrPictureShrunk,
    isrProportionalResizable,
    isrImageConversionPending);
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
    fIsGlyph: Boolean;
    fIsImage: Boolean;
    fTargetListName: string;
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
    /// <summary>True for a button glyph (TBitBtn/TSpeedButton) instead of an image list.</summary>
    property IsGlyph: Boolean read fIsGlyph write fIsGlyph;
    /// <summary>True for a TImage picture (--images) instead of an image list. ColorDepth then holds the
    /// picture's graphic class, ImageWidth/ImageHeight its size and CollectionName the form's collection.</summary>
    property IsImage: Boolean read fIsImage write fIsImage;
    /// <summary>Glyph findings: the TVirtualImageList the button uses after the conversion.</summary>
    property TargetListName: string read fTargetListName write fTargetListName;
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
    /// <summary>Converts design-time TImageList components (default True).</summary>
    ConvertImageLists: Boolean;
    /// <summary>Moves TBitBtn/TSpeedButton glyphs into a TVirtualImageList per form (default False).</summary>
    ConvertGlyphs: Boolean;
    /// <summary>Glyph buttons as '&lt;Form&gt;.&lt;Button&gt;' (DFM root and component names) whose
    /// passed-in-code and glyph-changed-in-code findings were reviewed: they become notes. Other skip
    /// reasons still apply.</summary>
    ForceGlyphs: TArray<string>;
    /// <summary>Turns design-time TImage pictures into a TVirtualImage over a TImageCollection per form
    /// (default False).</summary>
    ConvertImages: Boolean;
    /// <summary>Images as '&lt;Form&gt;.&lt;Image&gt;' whose image-used-in-code and event-sender-cast findings were
    /// reviewed: they become notes. Other skip reasons still apply.</summary>
    ForceImages: TArray<string>;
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
  System.Character, System.Generics.Defaults, System.IOUtils, System.JSON, System.Masks, System.Math, System.StrUtils,
  System.Types, System.TypInfo,
  Winapi.ActiveX, Winapi.CommCtrl, Winapi.Windows,
  Vcl.ActnCtrls, Vcl.ActnList, Vcl.ActnMan, Vcl.ActnMenus, Vcl.ActnPopup, Vcl.BaseImageCollection, Vcl.ButtonGroup,
  Vcl.Buttons, Vcl.CategoryButtons, Vcl.ComCtrls, Vcl.Controls, Vcl.DBCtrls, Vcl.ExtCtrls, Vcl.Forms, Vcl.Graphics,
  Vcl.ImageCollection, Vcl.ImgList, Vcl.Imaging.GIFImg, Vcl.Imaging.jpeg, Vcl.Imaging.pngimage, Vcl.Menus, Vcl.StdCtrls, Vcl.Tabs, Vcl.Themes,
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

  cGlyphButtonClasses: array [0 .. 1] of string = ('TBitBtn', 'TSpeedButton');

  // Members whose use in code means the glyph or the image binding of a button is managed at runtime.
  cGlyphMembers: array [0 .. 16] of string = ('glyph', 'numglyphs', 'images', 'imageindex', 'imagename',
    'disabledimageindex', 'disabledimagename', 'hotimageindex', 'hotimagename', 'pressedimageindex',
    'pressedimagename', 'selectedimageindex', 'selectedimagename', 'kind', 'action', 'assign', 'copyimage');

  // DFM properties of a glyph button that already bind images; a converted glyph would compete with them.
  cGlyphBindingProps: array [0 .. 11] of string = ('Images', 'ImageIndex', 'ImageName', 'DisabledImageIndex',
    'DisabledImageName', 'HotImageIndex', 'HotImageName', 'PressedImageIndex', 'PressedImageName',
    'SelectedImageIndex', 'SelectedImageName', 'Kind');

  // DFM properties of an inherited button that would override the converted glyph.
  cGlyphDfmProps: array [0 .. 14] of string = ('Glyph.Data', 'NumGlyphs', 'Images', 'ImageIndex', 'ImageName',
    'DisabledImageIndex', 'DisabledImageName', 'HotImageIndex', 'HotImageName', 'PressedImageIndex',
    'PressedImageName', 'SelectedImageIndex', 'SelectedImageName', 'Kind', 'Action');

  // Sub-glyph order of a glyph strip (TButtonState order in Vcl.Buttons) and the matching button properties.
  cGlyphStateSuffixes: array [0 .. 3] of string = ('', '_Disabled', '_Pressed', '_Selected');
  cGlyphStateProperties: array [0 .. 3] of string = ('ImageIndex', 'DisabledImageIndex', 'PressedImageIndex',
    'SelectedImageIndex');

  // qualifier of a name reached through a call or an index; the object behind it is unknown
  cUnknownQualifier = '?';

  cGlyphListLeft = 8;
  cGlyphListTop = 8;
  cGlyphListSpacing = 112;

  // TImage pictures (--images)
  cImageClassName = 'TImage';
  cImageCollectionSuffix = 'Images';
  cImageCollectionLeft = 8;
  cImageCollectionTop = 64;
  cImageRequiredUnits: array [0 .. 2] of string = ('Vcl.BaseImageCollection', 'Vcl.ImageCollection',
    'Vcl.VirtualImage');

  // Members of an image whose use in code works the same on a TVirtualImage.
  // members of the harmless list that can make a control smaller than its Proportional picture
  cImageBoundsMembers: array [0 .. 5] of string = ('width', 'height', 'boundsrect', 'setbounds', 'align',
    'anchors');
  cImageHarmlessMembers: array [0 .. 24] of string = ('visible', 'enabled', 'hint', 'showhint', 'left', 'top',
    'width', 'height', 'boundsrect', 'setbounds', 'align', 'anchors', 'cursor', 'tag', 'parent', 'bringtofront',
    'sendtoback', 'show', 'hide', 'refresh', 'repaint', 'invalidate', 'update', 'clienttoscreen', 'screentoclient');

  // TImage properties the conversion maps or drops; everything else stored must be published by TVirtualImage.
  cImageMappedProps: array [0 .. 5] of string = ('Picture.Data', 'Stretch', 'AutoSize', 'Transparent',
    'Proportional', 'IncrementalDisplay');

  // Properties TControl stores through DefineProperties (designer data), not as published properties.
  cImageDefinedProps: array [0 .. 3] of string = ('ExplicitLeft', 'ExplicitTop', 'ExplicitWidth',
    'ExplicitHeight');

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

  TUsesEntry = record
    Name: string;
    TokenIndex: Integer;
  end;

  TPasToken = record
    Kind: TPasTokenKind;
    Text: string;
    Pos: Integer;
    Len: Integer;
    Line: Integer;
  end;

  TGlyphAccess = record
    Member: string;
    /// <summary>Lower-case identifier before the dot; empty for a cast, call result or bare use.</summary>
    Receiver: string;
    Line: Integer;
  end;

  TPasUnitInfo = class
  private
    fFileName: string;
    fTokens: TArray<TPasToken>;
    fImageListVars: TDictionary<string, Integer>;
    fGlyphAccesses: TList<TGlyphAccess>;
    fImageWrites: TList<TGlyphAccess>;
    fImageCasts: TList<Integer>;
    fClasses: TStringList;
    fUnitName: string;
    fUses: TList<TUsesEntry>;
    fDecls: TDictionary<string, string>;
    fDeclSets: TDictionary<string, string>;
    procedure CollectDeclarations;
  public
    constructor Create(const aFileName: string);
    destructor Destroy; override;
    function IsIdent(aIndex: Integer; const aText: string): Boolean;
    function IsSymbol(aIndex: Integer; const aText: string): Boolean;
    function TokenText(aIndex: Integer): string;
    /// <summary>The type of the last declaration of aName in the unit, lower case; '' when none.</summary>
    function DeclaredType(const aName: string): string;
    /// <summary>The types of all declarations of aName in the unit, lower case; empty when none.</summary>
    function DeclaredTypes(const aName: string): TArray<string>;
    property FileName: string read fFileName;
    property Tokens: TArray<TPasToken> read fTokens;
    property ImageListVars: TDictionary<string, Integer> read fImageListVars;
    /// <summary>Glyph/NumGlyphs member uses, kept even when the tokens are released.</summary>
    property GlyphAccesses: TList<TGlyphAccess> read fGlyphAccesses;
    /// <summary>Assignments to ImageIndex/ImageName of a named receiver (Name.ImageIndex := ...).</summary>
    property ImageWrites: TList<TGlyphAccess> read fImageWrites;
    /// <summary>Lines of casts to TImage ("TImage(" or "as TImage"), kept even when the tokens are released.</summary>
    property ImageCasts: TList<Integer> read fImageCasts;
    /// <summary>Classes declared with an ancestor ("TName = class(TAncestor"), lower case, kept even when the
    /// tokens are released.</summary>
    property DeclaredClasses: TStringList read fClasses;
    /// <summary>The name after "unit", lower case.</summary>
    property PasUnitName: string read fUnitName;
    /// <summary>The units of all uses clauses in source order, lower case, kept even when the tokens are
    /// released.</summary>
    property UsedUnits: TList<TUsesEntry> read fUses;
  end;

  /// <summary>A class declared with an ancestor ("TName = class(Unit.TAncestor"), for resolving the ancestry in
  /// the scope of the declaring unit.</summary>
  TClassDecl = record
    UnitInfo: TPasUnitInfo;
    TokenIndex: Integer;
    Ancestor: string;
    AncestorUnit: string;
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
    // glyph candidates (TBitBtn/TSpeedButton)
    fIsGlyph: Boolean;
    fGlyph: TBitmap;
    fNumGlyphs: Integer;
    fGlyphLine: Integer;
    fGlyphEndLine: Integer;
    fNumGlyphsLine: Integer;
    fImageIndexes: array [0 .. 3] of Integer;
    // listed in TImageListConverterOptions.ForceGlyphs
    fForced: Boolean;
    // action-linked glyph buttons: the action, its list's TVirtualImageList and that list's TImageCollection
    fAction: TDfmObjectInfo;
    fActionImages: TDfmObjectInfo;
    fActionCollection: TDfmObjectInfo;
    // image the action already has (DFM values); -1 / '' when none
    fActionImageIndex: Integer;
    fActionImageName: string;
    // the list the converted button uses (the action list's images or a list of another size over the same
    // collection) and the image name of its up state
    fTargetList: string;
    fTargetImageName: string;
    // TImage candidates (--images): the Picture.Data lines, the picture as stored (graphic class and the data its
    // ReadData reads), the PNG that replaces it, its size and the bounds the converted control gets
    fIsImage: Boolean;
    fPictureLine: Integer;
    fPictureEndLine: Integer;
    fPictureClass: string;
    fPictureData: TBytes;
    fPng: TBytes;
    fPictureSize: TPoint;
    fNewWidth: Integer;
    fNewHeight: Integer;
    // the item of the form's collection the converted image shows
    fItemIndex: Integer;
    fItemName: string;
    // Proportional = True: TImage shrinks the picture when the control becomes smaller than it
    fProportional: Boolean;
    // an event handler of the form the code passes the image to (imgLogoClick(imgLogo))
    fPassedToHandler: string;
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
    fClassDecls: TObjectDictionary<string, TList<TClassDecl>>;
    fImageListParamRoutines: TDictionary<string, string>;
    fInheritedListObjects: TObjectDictionary<string, TStringList>;
    fInheritedGlyphObjects: TObjectDictionary<string, TStringList>;
    fInheritedImageObjects: TObjectDictionary<string, TStringList>;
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

  // replaces the DFM lines Line..EndLine (Line is the dictionary key) by Text, which carries its own line breaks
  TLineEdit = record
    EndLine: Integer;
    Text: string;
  end;

  // an image of an action list's collection: the PNG data of its sources and its item in the list
  TKnownImage = record
    Pngs: TArray<TBytes>;
    ListIndex: Integer;
    Name: string;
  end;

  // an item appended to a TVirtualImageList
  TListEntry = record
    CollectionIndex: Integer;
    Name: string;
  end;

  // the items appended to one TImageCollection, shared by every action list over it
  TCollectionAppend = class
  public
    Root: TConverterRoot;
    NewRoot: TConverterRoot;
    Items: TImageCollection;
    OldCount: Integer;
    destructor Destroy; override;
  end;

  // the action-linked buttons whose actions share one action list's TVirtualImageList
  TActionImageGroup = class
  public
    Images: TDfmObjectInfo;
    Collection: TDfmObjectInfo;
    Members: TList<TCandidate>;
    // new lists of the other glyph sizes over the same collection, with the same items: name -> size
    TwinNames: TStringList;
    TwinSizes: TList<TPoint>;
    // such lists an earlier run created; they get the new items too
    ExistingTwins: TList<TDfmObjectInfo>;
    ExistingTwinSizes: TList<TPoint>;
    OldItemCount: Integer;
    OldListCount: Integer;
    ListWidth: Integer;
    ListHeight: Integer;
    constructor Create;
    destructor Destroy; override;
  end;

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
    isrGlyphInCode:
      Result := 'glyph-changed-in-code';
    isrPassedInCode:
      Result := 'passed-in-code';
    isrActionLinked:
      Result := 'action-linked';
    isrHasImages:
      Result := 'has-images';
    isrGlyphGeometry:
      Result := 'glyph-geometry';
    isrListConversionPending:
      Result := 'list-conversion-pending';
    isrImageInCode:
      Result := 'image-used-in-code';
    isrEventSenderCast:
      Result := 'event-sender-cast';
    isrUnsupportedProperty:
      Result := 'unsupported-property';
    isrUnsupportedPicture:
      Result := 'unsupported-picture-format';
    isrAnimatedPicture:
      Result := 'animated-picture';
    isrPictureShrunk:
      Result := 'picture-shrunk';
    isrProportionalResizable:
      Result := 'proportional-resizable';
    isrImageConversionPending:
      Result := 'image-conversion-pending';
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
    isrGlyphInCode:
      Result := 'glyph, image or action properties changed in code';
    isrPassedInCode:
      Result := 'button passed to a routine or assigned in code (needs manual review)';
    isrActionLinked:
      Result := 'linked to an action whose action list has no TVirtualImageList on this form to share';
    isrHasImages:
      Result := 'button already has Images, an image index/name or a Kind';
    isrGlyphGeometry:
      Result := 'glyph bitmap unreadable or width not divisible by NumGlyphs';
    isrListConversionPending:
      Result := 'file also converts image lists in this run; run again to convert glyphs';
    isrImageInCode:
      Result := 'image used in code beyond position, visibility and hint (needs manual review)';
    isrEventSenderCast:
      Result := 'has an event handler and the code casts to TImage (needs manual review)';
    isrUnsupportedProperty:
      Result := 'stores a property that TVirtualImage does not publish';
    isrUnsupportedPicture:
      Result := 'picture format not supported or not readable';
    isrAnimatedPicture:
      Result := 'animated picture (more than one frame)';
    isrPictureShrunk:
      Result := 'Proportional shrinks a picture larger than the control';
    isrProportionalResizable:
      Result := 'Proportional picture in a control that Align, Anchors, Constraints or code can make smaller';
    isrImageConversionPending:
      Result := 'file also converts image lists or glyphs in this run; run again to convert images';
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

function CheckPropertyOnClass(aClass: TClass; const aPropertyPath: string; out aDetail: string;
  aTarget: TClass = nil): TImageListRefCompatibility;
var
  lSegments: TArray<string>;
  lCurrent: TClass;
  lPropInfo: PPropInfo;
  lPropClass: TClass;
begin
  // aTarget: the class the referenced component gets; TVirtualImageList when nil
  if aTarget = nil then
    aTarget := TVirtualImageList;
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
    else if aTarget.InheritsFrom(lPropClass) then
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
  Result.ConvertImageLists := True;
  Result.ConvertGlyphs := False;
  Result.ForceGlyphs := nil;
  Result.ConvertImages := False;
  Result.ForceImages := nil;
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
  fGlyphAccesses := TList<TGlyphAccess>.Create;
  fImageWrites := TList<TGlyphAccess>.Create;
  fImageCasts := TList<Integer>.Create;
  fClasses := TStringList.Create;
  fClasses.Duplicates := dupIgnore;
  fClasses.Sorted := True;
  fUses := TList<TUsesEntry>.Create;
end;

destructor TPasUnitInfo.Destroy;
begin
  fUses.Free;
  fImageCasts.Free;
  fImageWrites.Free;
  fGlyphAccesses.Free;
  fClasses.Free;
  fDeclSets.Free;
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
  lTypeName, lKey, lSet: string;
begin
  fDecls := TDictionary<string, string>.Create;
  fDeclSets := TDictionary<string, string>.Create;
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
      begin
        lKey := LowerCase(lName);
        fDecls.AddOrSetValue(lKey, LowerCase(lTypeName));
        // ';'-separated set of all declared types
        if not fDeclSets.TryGetValue(lKey, lSet) then
          fDeclSets.Add(lKey, LowerCase(lTypeName))
        else if Pos(';' + LowerCase(lTypeName) + ';', ';' + lSet + ';') = 0 then
          fDeclSets[lKey] := lSet + ';' + LowerCase(lTypeName);
      end;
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

function TPasUnitInfo.DeclaredTypes(const aName: string): TArray<string>;
var
  lSet: string;
begin
  if fDecls = nil then
    CollectDeclarations;
  if fDeclSets.TryGetValue(LowerCase(aName), lSet) then
    Result := lSet.Split([';'])
  else
    Result := nil;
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
  fNumGlyphs := 1;
  fGlyphLine := -1;
  fGlyphEndLine := -1;
  fNumGlyphsLine := -1;
  fActionImageIndex := -1;
  fPictureLine := -1;
  fPictureEndLine := -1;
  fItemIndex := -1;
  for var i := Low(fImageIndexes) to High(fImageIndexes) do
    fImageIndexes[i] := -1;
end;

constructor TActionImageGroup.Create;
begin
  inherited Create;
  Members := TList<TCandidate>.Create;
  TwinNames := TStringList.Create;
  TwinSizes := TList<TPoint>.Create;
  ExistingTwins := TList<TDfmObjectInfo>.Create;
  ExistingTwinSizes := TList<TPoint>.Create;
end;

destructor TActionImageGroup.Destroy;
begin
  ExistingTwinSizes.Free;
  ExistingTwins.Free;
  TwinSizes.Free;
  TwinNames.Free;
  Members.Free;
  inherited;
end;

destructor TCollectionAppend.Destroy;
begin
  NewRoot.Free;
  Root.Free;
  inherited;
end;

destructor TCandidate.Destroy;
begin
  fGlyph.Free;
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
  fClassDecls := TObjectDictionary<string, TList<TClassDecl>>.Create([doOwnsValues]);
  fImageListParamRoutines := TDictionary<string, string>.Create;
  fInheritedListObjects := TObjectDictionary<string, TStringList>.Create([doOwnsValues]);
  fInheritedGlyphObjects := TObjectDictionary<string, TStringList>.Create([doOwnsValues]);
  fInheritedImageObjects := TObjectDictionary<string, TStringList>.Create([doOwnsValues]);
end;

destructor TConverterState.Destroy;
begin
  if fInverse <> nil then
    Dispose(fInverse);
  fInheritedImageObjects.Free;
  fInheritedGlyphObjects.Free;
  fInheritedListObjects.Free;
  fImageListParamRoutines.Free;
  fClassDecls.Free;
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
var
  lScaled: TWICImage;
begin
  // Mirrors the visual-styles branch of TImageCollection.GetBitmap (Vcl.ImageCollection.pas, Delphi 12) for the
  // original-size case. Used only for verification when visual styles are inactive in the converting session.
  // Other sizes (a list of another size over the same collection) are only scaled so the list can be built; the
  // converter compares images at their source size only.
  aBitmap := TBitmap.Create;
  if (aSourceImage.Width <> aWidth) or (aSourceImage.Height <> aHeight) then
  begin
    lScaled := aSourceImage.CreateScaledCopy(aWidth, aHeight);
    try
      aBitmap.Assign(lScaled);
    finally
      lScaled.Free;
    end;
  end else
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
{ Button glyph helpers                                                                                              }
{ ------------------------------------------------------------------------------------------------------------------ }

function IsGlyphButtonClass(const aClassName: string): Boolean;
begin
  Result := ArrayContainsText(cGlyphButtonClasses, aClassName);
end;

function FindOwnPropertyLine(aDoc: TDfmDocument; aObj: TDfmObjectInfo; const aPropName: string): Integer;
var
  lIndent, lLine: string;
begin
  // own properties sit two spaces deeper than the object header; deeper lines belong to children, collection
  // items or continued values
  lIndent := aObj.Indent + '  ';
  for var i := aObj.HeaderLine + 1 to aObj.EndLine - 1 do
  begin
    lLine := aDoc.Lines[i];
    if (LeadingWhitespace(lLine) = lIndent) and StartsText(aPropName + ' =', Copy(lLine, Length(lIndent) + 1,
      MaxInt)) then
      Exit(i);
  end;
  Result := -1;
end;

function OwnPropertyValue(aDoc: TDfmDocument; aObj: TDfmObjectInfo; const aPropName: string): string;
var
  lLine: Integer;
  lText: string;
begin
  // the value of a single-line own property, as written in the DFM; '' when the property is not stored
  Result := '';
  lLine := FindOwnPropertyLine(aDoc, aObj, aPropName);
  if lLine < 0 then
    Exit;
  lText := aDoc.Lines[lLine];
  Result := Trim(Copy(lText, Pos('=', lText) + 1, MaxInt));
end;

function FailWith(out aDetail: string; const aMessage: string): Boolean;
begin
  aDetail := aMessage;
  Result := False;
end;

function TryDfmIdentString(const aValue: string; out aText: string): Boolean;
begin
  // a quoted DFM string without escapes or #-codes, e.g. 'acPrint'
  aText := '';
  Result := (Length(aValue) >= 2) and (aValue[1] = '''') and (aValue[Length(aValue)] = '''') and
    (Pos('''', Copy(aValue, 2, Length(aValue) - 2)) = 0);
  if Result then
    aText := Copy(aValue, 2, Length(aValue) - 2);
end;

function FindCollectionLines(aDoc: TDfmDocument; aObj: TDfmObjectInfo; const aPropName: string;
  out aStartLine, aCloseLine: Integer): Boolean;
var
  lItemIndent, lText: string;
begin
  // aStartLine: "Images = <" (or "Images = <>" when empty, then aCloseLine = aStartLine); aCloseLine: the "end>"
  // of the last item, two spaces deeper than the property
  aCloseLine := -1;
  aStartLine := FindOwnPropertyLine(aDoc, aObj, aPropName);
  if aStartLine < 0 then
    Exit(False);
  lText := Trim(aDoc.Lines[aStartLine]);
  if EndsStr('<>', lText) then
  begin
    aCloseLine := aStartLine;
    Exit(True);
  end;
  if not EndsStr('<', lText) then
    Exit(False);
  lItemIndent := LeadingWhitespace(aDoc.Lines[aStartLine]) + '  ';
  for var i := aStartLine + 1 to aObj.EndLine - 1 do
    if (LeadingWhitespace(aDoc.Lines[i]) = lItemIndent) and (Trim(aDoc.Lines[i]) = 'end>') then
    begin
      aCloseLine := i;
      Exit(True);
    end;
  Result := False;
end;

function LoadCandidateGlyph(aCandidate: TCandidate; out aError: string): Boolean;
var
  sb: TStringBuilder;
  lText: string;
  lButton: TSpeedButton;
  lInput: TBytesStream;
  lBinary: TMemoryStream;
  lReader: TReader;
begin
  // the glyph goes through the real streaming code, so NumGlyphs ends up as at runtime: Glyph.Data is read into the
  // existing bitmap, which bypasses the NumGlyphs detection of TButtonGlyph.SetGlyph; only a stored NumGlyphs counts
  aError := '';
  sb := TStringBuilder.Create;
  try
    sb.Append('object GlyphSource: TSpeedButton').Append(#13#10);
    for var i := aCandidate.fGlyphLine to aCandidate.fGlyphEndLine do
      sb.Append(aCandidate.fDoc.Lines[i]).Append(#13#10);
    if aCandidate.fNumGlyphsLine >= 0 then
      sb.Append(aCandidate.fDoc.Lines[aCandidate.fNumGlyphsLine]).Append(#13#10);
    sb.Append('end').Append(#13#10);
    lText := sb.ToString;
  finally
    sb.Free;
  end;
  lButton := TSpeedButton.Create(nil);
  try
    lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(lText));
    lBinary := TMemoryStream.Create;
    try
      try
        ObjectTextToBinary(lInput, lBinary);
        lBinary.Position := 0;
        lReader := TReader.Create(lBinary, 4096);
        try
          lReader.ReadRootComponent(lButton);
        finally
          lReader.Free;
        end;
      except
        on e: Exception do
        begin
          aError := e.Message;
          Exit(False);
        end;
      end;
    finally
      lBinary.Free;
      lInput.Free;
    end;
    FreeAndNil(aCandidate.fGlyph);
    aCandidate.fGlyph := TBitmap.Create;
    aCandidate.fGlyph.Assign(lButton.Glyph);
    aCandidate.fNumGlyphs := lButton.NumGlyphs;
  finally
    lButton.Free;
  end;
  Result := True;
end;

function CreateGlyphStateBitmap(aGlyph: TBitmap; aNumGlyphs, aState: Integer): TBitmap;
var
  lWidth, lHeight: Integer;
begin
  // Mirrors TButtonGlyph.CreateButtonGlyph (Vcl.Buttons, Delphi 12) for the up, down and exclusive states: the
  // sub-glyph is copied onto a clBtnFace bitmap that is then added masked by its bottom-left pixel. The disabled
  // sub-glyph is copied the same way; the white/gray recolouring the VCL applies to it is not reproduced.
  lWidth := aGlyph.Width div aNumGlyphs;
  lHeight := aGlyph.Height;
  Result := TBitmap.Create;
  try
    Result.Width := lWidth;
    Result.Height := lHeight;
    Result.Canvas.Brush.Color := clBtnFace;
    Result.Palette := CopyPalette(aGlyph.Palette);
    Result.Canvas.CopyRect(Rect(0, 0, lWidth, lHeight), aGlyph.Canvas, Rect(aState * lWidth, 0,
      (aState + 1) * lWidth, lHeight));
  except
    Result.Free;
    raise;
  end;
end;

function GlyphPixelKey(aBitmap: TBitmap): string;
var
  lCopy: TBitmap;
  lRow: PByte;
  sb: TStringBuilder;
begin
  lCopy := TBitmap.Create;
  sb := TStringBuilder.Create;
  try
    lCopy.PixelFormat := pf24bit;
    lCopy.SetSize(aBitmap.Width, aBitmap.Height);
    lCopy.Canvas.Draw(0, 0, aBitmap);
    sb.Append(aBitmap.Width).Append('x').Append(aBitmap.Height).Append(':');
    for var y := 0 to lCopy.Height - 1 do
    begin
      lRow := lCopy.ScanLine[y];
      for var x := 0 to lCopy.Width * 3 - 1 do
        sb.Append(IntToHex(lRow[x], 2));
    end;
    Result := sb.ToString;
  finally
    sb.Free;
    lCopy.Free;
  end;
end;

function GlyphIndexText(aCandidate: TCandidate): string;
begin
  Result := '';
  for var s := 0 to aCandidate.fNumGlyphs - 1 do
    Result := Result + IfThen(Result <> '', ', ', '') + Format('%s %d', [cGlyphStateProperties[s],
      aCandidate.fImageIndexes[s]]);
end;

function LineStartAt(const aText: string; aPos: Integer): Integer;
begin
  Result := aPos;
  while (Result > 1) and not CharInSet(aText[Result - 1], [#10, #13]) do
    Dec(Result);
end;

type
  TConditionalDirective = record
    Pos: Integer;
    Delta: Integer; // +1 opens a conditional block ({$IF...}), -1 closes it ({$ENDIF}, {$IFEND})
  end;

function FindConditionalDirectives(const aText: string; aFrom, aTo: Integer): TArray<TConditionalDirective>;
var
  lList: TList<TConditionalDirective>;
  lItem: TConditionalDirective;
  lPos, lStart: Integer;
  lName, lClose: string;
begin
  // conditional compiler directives in aText[aFrom..aTo), skipping strings and // comments
  lList := TList<TConditionalDirective>.Create;
  try
    lPos := aFrom;
    while lPos < aTo do
    begin
      if aText[lPos] = '''' then
      begin
        Inc(lPos);
        while (lPos < aTo) and (aText[lPos] <> '''') do
          Inc(lPos);
        Inc(lPos);
      end else if (aText[lPos] = '/') and (lPos + 1 < aTo) and (aText[lPos + 1] = '/') then
      begin
        while (lPos < aTo) and not CharInSet(aText[lPos], [#10, #13]) do
          Inc(lPos);
      end else if (aText[lPos] = '{') or ((aText[lPos] = '(') and (lPos + 1 < aTo) and (aText[lPos + 1] = '*')) then
      begin
        lStart := lPos;
        if aText[lPos] = '{' then
        begin
          lClose := '}';
          Inc(lPos);
        end else begin
          lClose := '*)';
          Inc(lPos, 2);
        end;
        if (lPos < aTo) and (aText[lPos] = '$') then
        begin
          Inc(lPos);
          lName := '';
          while (lPos < aTo) and CharInSet(aText[lPos], ['A' .. 'Z', 'a' .. 'z']) do
          begin
            lName := lName + aText[lPos];
            Inc(lPos);
          end;
          lItem.Pos := lStart;
          lItem.Delta := 0;
          if SameText(lName, 'IF') or SameText(lName, 'IFDEF') or SameText(lName, 'IFNDEF') or
            SameText(lName, 'IFOPT') then
            lItem.Delta := 1
          else if SameText(lName, 'ENDIF') or SameText(lName, 'IFEND') then
            lItem.Delta := -1;
          if lItem.Delta <> 0 then
            lList.Add(lItem);
        end;
        lPos := PosEx(lClose, aText, lPos);
        if lPos = 0 then
          Break;
        Inc(lPos, Length(lClose));
      end else
        Inc(lPos);
    end;
    Result := lList.ToArray;
  finally
    lList.Free;
  end;
end;

function ConditionalDepthAt(const aDirectives: TArray<TConditionalDirective>; aPos: Integer): Integer;
begin
  Result := 0;
  for var lItem in aDirectives do
    if lItem.Pos < aPos then
      Inc(Result, lItem.Delta);
end;

function FindClassBody(aUnit: TPasUnitInfo; const aClassName: string; out aDetail: string): Integer;
var
  lTokens: TArray<TPasToken>;
  lDepth, lIndex, lMatches: Integer;
begin
  // returns the first token after "TName = class(...)". Headers that follow each other directly are the
  // alternatives of a compiler conditional ({$IFDEF X} TName = class(TA) {$ELSE} TName = class(TB) {$ENDIF};
  // the tokenizer drops directives); they count as one declaration whose body follows the last header.
  Result := -1;
  aDetail := '';
  lTokens := aUnit.Tokens;
  lMatches := 0;
  for var i := 0 to Length(lTokens) - 4 do
    if aUnit.IsIdent(i, aClassName) and aUnit.IsSymbol(i + 1, '=') and aUnit.IsIdent(i + 2, 'class') and
      aUnit.IsSymbol(i + 3, '(') then
    begin
      if i <> Result then // Result is still -1 or the token after the previous header
        Inc(lMatches);
      lDepth := 0;
      lIndex := i + 3;
      while lIndex < Length(lTokens) do
      begin
        if aUnit.IsSymbol(lIndex, '(') then
          Inc(lDepth)
        else if aUnit.IsSymbol(lIndex, ')') then
        begin
          Dec(lDepth);
          if lDepth = 0 then
            Break;
        end;
        Inc(lIndex);
      end;
      Result := lIndex + 1;
    end;
  if lMatches <> 1 then
  begin
    aDetail := Format('%s: expected exactly one "%s = class(" declaration, found %d', [aUnit.FileName, aClassName,
      lMatches]);
    Exit(-1);
  end;
  if (Result >= Length(lTokens)) or aUnit.IsSymbol(Result, ';') then
  begin
    aDetail := Format('%s: class %s has no body', [aUnit.FileName, aClassName]);
    Exit(-1);
  end;
  if lTokens[Result].Line = lTokens[Result - 1].Line then
  begin
    aDetail := Format('%s(%d): the body of %s starts on its header line', [aUnit.FileName, lTokens[Result].Line,
      aClassName]);
    Exit(-1);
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
    procedure CollectGlyphOverrides;
    procedure CollectGlyphCandidate(aDoc: TDfmDocument; aObj: TDfmObjectInfo; aResult: TImageListFileResult);
    procedure ScanUnits(aPasFiles: TStringList);
    procedure ScanUnitTokens(aUnit: TPasUnitInfo);
    procedure AnalyseCandidates;
    procedure AnalyseCandidate(aCandidate: TCandidate);
    procedure AnalyseDfmReferences(aCandidate: TCandidate);
    procedure AnalyseCodeOccurrence(aCandidate: TCandidate; const aOcc: TCodeOccurrence; aOwningUnit: Boolean);
    procedure AnalyseGlyphCandidate(aCandidate: TCandidate);
    function ResolveButtonAction(aCandidate: TCandidate; const aActionName: string; out aDetail: string): Boolean;
    procedure AnalyseGlyphOccurrence(aCandidate: TCandidate; const aOcc: TCodeOccurrence);
    procedure AddGlyphCodeSkip(aCandidate: TCandidate; aReason: TImageListSkipReason; const aDetail: string);
    function GlyphOccurrenceApplies(aCandidate: TCandidate; const aOcc: TCodeOccurrence;
      aOwningUnit: TPasUnitInfo): Boolean;
    function UnitDeclaresDescendant(aUnit: TPasUnitInfo; const aClassName: string): Boolean;
    function IsFormEventHandler(aCandidate: TCandidate; const aRoutine: string): Boolean;
    function ResolveClassForRef(const aClassName: string; out aResolvedVia: string): TClass;
    function InheritsFromClassName(const aClassName, aAncestor: string): Boolean;
    function InheritanceScopeContains(aIsInline: Boolean; const aScopeClass, aOwnerClass, aWhere: string;
      out aResolved: Boolean): Boolean;
    function ResolveClassDecl(const aClassName, aUnitName: string; aFromUnit: TPasUnitInfo; aBeforeToken: Integer;
      out aDecl: TClassDecl): Boolean;
    function FindFieldDeclaration(aCandidate: TCandidate; aUnit: TPasUnitInfo; out aDetail: string;
      const aTypeName: string = cConvertedClassName): Integer;
    procedure ConvertDocuments;
    procedure ConvertDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult; aCandidates: TList<TCandidate>);
    function BuildConvertedBlock(aCandidate: TCandidate; const aCollectionName: string; out aBlockText: string): Boolean;
    function BuildVirtualListBlock(aSource: TImageList; const aListName, aCollectionName: string;
      const aItemNames: TArray<string>; const aIndent: string; aFinding: TImageListFinding;
      out aBlockText: string): Boolean;
    procedure ConvertGlyphDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult;
      aCandidates: TList<TCandidate>);
    procedure BuildActionEdits(aDoc: TDfmDocument; aUnit: TPasUnitInfo; aCandidates: TList<TCandidate>;
      aUsedNames: TStringList; aEdits: TDictionary<Integer, TLineEdit>; aGroups: TObjectList<TActionImageGroup>;
      const aLineBreak: string);
    function VerifyActionGroups(aDoc, aNewDoc: TDfmDocument; aGroups: TObjectList<TActionImageGroup>;
      const aLineBreak: string; out aTwinBlocks: string): Boolean;
    function ExportImageListPng(aSource: TImageList; aIndex: Integer; aFinding: TImageListFinding;
      out aPngBytes: TBytes): Boolean;
    function FindCandidateFor(aObj: TDfmObjectInfo): TCandidate;
    function FinishDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult; aCandidates: TList<TCandidate>;
      const aPasContent: TTextFileContent; const aNewDfm, aNewPas: string; out aError: string): Boolean;
    function UniqueComponentName(aUnit: TPasUnitInfo; const aBase: string; aUsedNames: TStringList): string;
    function AddUsesEdit(aUnit: TPasUnitInfo; const aText, aLineBreak: string; aEdits: TList<TTextEdit>;
      out aError: string): Boolean; overload;
    function AddUsesEdit(aUnit: TPasUnitInfo; const aText, aLineBreak: string; aEdits: TList<TTextEdit>;
      const aRequiredUnits: array of string; out aError: string): Boolean; overload;
    function EditGlyphPasText(aUnit: TPasUnitInfo; const aText, aClassName: string; aListNames,
      aCollectionNames: TStringList; const aLineBreak: string; out aNewText, aError: string): Boolean;
    function UniqueCollectionName(aDoc: TDfmDocument; aUnit: TPasUnitInfo; const aListName: string;
      aUsedNames: TStringList): string;
    function EditPasText(aUnit: TPasUnitInfo; const aText: string; aCandidates: TList<TCandidate>;
      aCollectionNames: TStringList; const aLineBreak: string; out aNewText, aError: string): Boolean;
    procedure EnsureInverse;
    // TImage pictures (--images)
    procedure CollectImageCandidate(aDoc: TDfmDocument; aObj: TDfmObjectInfo; aResult: TImageListFileResult);
    procedure AnalyseImageCandidate(aCandidate: TCandidate);
    procedure PrepareImagePicture(aCandidate: TCandidate);
    procedure CheckProportionalBounds(aCandidate: TCandidate; aPictureWidth, aPictureHeight: Integer);
    procedure AnalyseImageDfmReferences(aCandidate: TCandidate);
    procedure AnalyseImageOccurrence(aCandidate: TCandidate; const aOcc: TCodeOccurrence);
    function VerifyImage(aCandidate: TCandidate; const aCollectionBlock, aCollectionName: string): Boolean;
    function EditImagePasText(aUnit: TPasUnitInfo; const aText, aClassName, aCollectionName: string;
      aCandidates: TList<TCandidate>; const aLineBreak: string; out aNewText, aError: string): Boolean;
    procedure ConvertImageDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult;
      aCandidates: TList<TCandidate>);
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

  if fOwner.fOptions.ConvertGlyphs then
    CollectGlyphOverrides;

  // inherited TImage objects (visual form inheritance, frame instances), encoded like the inherited image lists
  if fOwner.fOptions.ConvertImages then
    for var lDoc in State.fDocs do
      if (lDoc.Root <> nil) and (lDoc.ParseError = '') then
        for var lObj in lDoc.Objects do
          if (lObj.Kind <> dokObject) and SameText(lObj.ObjClassName, cImageClassName) then
          begin
            lScopeObj := lObj.Parent;
            while (lScopeObj <> nil) and (lScopeObj.Kind <> dokInline) and (lScopeObj <> lDoc.Root) do
              lScopeObj := lScopeObj.Parent;
            if (lScopeObj <> nil) and (lScopeObj.Kind = dokInline) then
              lScope := 'inline|' + lScopeObj.ObjClassName
            else
              lScope := 'root|' + lDoc.Root.ObjClassName;
            lKey := LowerCase(lObj.Name);
            if not State.fInheritedImageObjects.TryGetValue(lKey, lNames) then
            begin
              lNames := TStringList.Create;
              State.fInheritedImageObjects.Add(lKey, lNames);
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
      if fOwner.fOptions.ConvertGlyphs then
        CollectGlyphCandidate(lDoc, lObj, lResult);
      if fOwner.fOptions.ConvertImages then
        CollectImageCandidate(lDoc, lObj, lResult);
      if not fOwner.fOptions.ConvertImageLists then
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

procedure TConverterAccess.CollectGlyphOverrides;
var
  lScopeObj: TDfmObjectInfo;
  lScope, lKey, lProp: string;
  lNames: TStringList;
begin
  // inherited buttons (visual form inheritance, frame instances) that set glyph or image properties themselves;
  // encoded like the inherited image lists: "inline|class|where" or "root|class|where"
  for var lDoc in State.fDocs do
    if (lDoc.Root <> nil) and (lDoc.ParseError = '') then
      for var lObj in lDoc.Objects do
        if (lObj.Kind <> dokObject) and IsGlyphButtonClass(lObj.ObjClassName) then
        begin
          lProp := '';
          for var lName in cGlyphDfmProps do
            if FindOwnPropertyLine(lDoc, lObj, lName) >= 0 then
            begin
              lProp := lName;
              Break;
            end;
          if lProp = '' then
            Continue;
          lScopeObj := lObj.Parent;
          while (lScopeObj <> nil) and (lScopeObj.Kind <> dokInline) and (lScopeObj <> lDoc.Root) do
            lScopeObj := lScopeObj.Parent;
          if (lScopeObj <> nil) and (lScopeObj.Kind = dokInline) then
            lScope := 'inline|' + lScopeObj.ObjClassName
          else
            lScope := 'root|' + lDoc.Root.ObjClassName;
          lKey := LowerCase(lObj.Name);
          if not State.fInheritedGlyphObjects.TryGetValue(lKey, lNames) then
          begin
            lNames := TStringList.Create;
            State.fInheritedGlyphObjects.Add(lKey, lNames);
          end;
          lNames.Add(Format('%s|%s(%d) sets %s', [lScope, lDoc.FileName, lObj.HeaderLine + 1, lProp]));
        end;
end;

procedure TConverterAccess.CollectGlyphCandidate(aDoc: TDfmDocument; aObj: TDfmObjectInfo;
  aResult: TImageListFileResult);
var
  lGlyphLine: Integer;
  lFinding: TImageListFinding;
  lCandidate: TCandidate;
  lList: TList<TCandidate>;
  lKey: string;
begin
  lGlyphLine := FindOwnPropertyLine(aDoc, aObj, 'Glyph.Data');
  if lGlyphLine < 0 then
    Exit;
  lFinding := TImageListFinding.Create;
  aResult.Findings.Add(lFinding);
  lFinding.IsGlyph := True;
  lFinding.ListName := aObj.Name;
  lFinding.ListClass := aObj.ObjClassName;
  lFinding.OwnerName := aDoc.Root.Name;
  lFinding.OwnerClass := aDoc.Root.ObjClassName;
  lFinding.Line := aObj.HeaderLine + 1;
  if not IsGlyphButtonClass(aObj.ObjClassName) then
  begin
    lFinding.Status := icsNotConverted;
    lFinding.Details.Add(Format('class %s has a Glyph; only TBitBtn and TSpeedButton glyphs are converted',
      [aObj.ObjClassName]));
    Exit;
  end;
  lFinding.Status := icsConvertible;
  lCandidate := TCandidate.Create;
  State.fCandidates.Add(lCandidate);
  lCandidate.fIsGlyph := True;
  for var lForced in fOwner.fOptions.ForceGlyphs do
    if SameText(Trim(lForced), aDoc.Root.Name + '.' + aObj.Name) then
      lCandidate.fForced := True;
  lCandidate.fDoc := aDoc;
  lCandidate.fObj := aObj;
  lCandidate.fFinding := lFinding;
  lCandidate.fFileResult := aResult;
  lCandidate.fOwnerNames.Add(aDoc.Root.Name);
  lCandidate.fGlyphLine := lGlyphLine;
  for var i := lGlyphLine to aObj.EndLine - 1 do
    if EndsStr('}', TrimRight(aDoc.Lines[i])) then
    begin
      lCandidate.fGlyphEndLine := i;
      Break;
    end;
  lCandidate.fNumGlyphsLine := FindOwnPropertyLine(aDoc, aObj, 'NumGlyphs');
  lKey := LowerCase(aObj.Name);
  if not State.fCandidatesByName.TryGetValue(lKey, lList) then
  begin
    lList := TList<TCandidate>.Create;
    State.fCandidatesByName.Add(lKey, lList);
  end;
  lList.Add(lCandidate);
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
  lAccess: TGlyphAccess;
  lUses: TUsesEntry;
  lDecl: TClassDecl;
  lDecls: TList<TClassDecl>;

  function IsImageListTypeAt(aIndex: Integer; out aEndIndex: Integer): Boolean;
  begin
    // TImageList or Vcl.Controls.TImageList
    aEndIndex := aIndex;
    while aUnit.IsSymbol(aEndIndex + 1, '.') and (aEndIndex + 2 < lCount) and
      (lTokens[aEndIndex + 2].Kind = ptkIdent) do
      Inc(aEndIndex, 2);
    Result := aUnit.IsIdent(aEndIndex, cConvertedClassName);
  end;

  function DottedNameAt(aIndex: Integer; out aEndIndex: Integer): string;
  begin
    // A.B.C starting at aIndex; aEndIndex is the last identifier
    Result := lTokens[aIndex].Text;
    aEndIndex := aIndex;
    while aUnit.IsSymbol(aEndIndex + 1, '.') and (aEndIndex + 2 < lCount) and
      (lTokens[aEndIndex + 2].Kind = ptkIdent) do
    begin
      Result := Result + '.' + lTokens[aEndIndex + 2].Text;
      Inc(aEndIndex, 2);
    end;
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

      // unit name and uses clauses: unit A.B; uses X, Y.Z in 'y.z.pas';
      if SameText(lTokens[i].Text, 'unit') and (aUnit.fUnitName = '') and (i < 3) and (i + 1 < lCount) and
        (lTokens[i + 1].Kind = ptkIdent) then
        aUnit.fUnitName := LowerCase(DottedNameAt(i + 1, lScan));
      if SameText(lTokens[i].Text, 'uses') and not aUnit.IsSymbol(i - 1, '.') then
      begin
        lScan := i + 1;
        while (lScan < lCount) and not aUnit.IsSymbol(lScan, ';') do
        begin
          if lTokens[lScan].Kind = ptkIdent then
          begin
            lUses.Name := LowerCase(DottedNameAt(lScan, lIndex));
            lUses.TokenIndex := lScan;
            aUnit.fUses.Add(lUses);
            lScan := lIndex + 1;
            // skip "in 'file'" up to the separator
            while (lScan < lCount) and not aUnit.IsSymbol(lScan, ',') and not aUnit.IsSymbol(lScan, ';') do
              Inc(lScan);
            if aUnit.IsSymbol(lScan, ',') then
              Inc(lScan);
          end else
            Inc(lScan);
        end;
      end;

      // class ancestry: TName = class(TAncestor or class(Unit.TAncestor
      if aUnit.IsSymbol(i + 1, '=') and aUnit.IsIdent(i + 2, 'class') and aUnit.IsSymbol(i + 3, '(') and
        (i + 4 < lCount) and (lTokens[i + 4].Kind = ptkIdent) then
      begin
        lTypeIndex := i + 4;
        while aUnit.IsSymbol(lTypeIndex + 1, '.') and (lTypeIndex + 2 < lCount) do
          Inc(lTypeIndex, 2);
        State.fClassAncestors.AddOrSetValue(LowerCase(lTokens[i].Text), LowerCase(lTokens[lTypeIndex].Text));
        aUnit.fClasses.Add(LowerCase(lTokens[i].Text));
        lDecl.UnitInfo := aUnit;
        lDecl.TokenIndex := i;
        lDecl.Ancestor := LowerCase(lTokens[lTypeIndex].Text);
        lDecl.AncestorUnit := '';
        if lTypeIndex > i + 4 then
          lDecl.AncestorUnit := LowerCase(Copy(DottedNameAt(i + 4, lIndex), 1,
            Length(DottedNameAt(i + 4, lIndex)) - Length(lTokens[lTypeIndex].Text) - 1));
        if not State.fClassDecls.TryGetValue(LowerCase(lTokens[i].Text), lDecls) then
        begin
          lDecls := TList<TClassDecl>.Create;
          State.fClassDecls.Add(LowerCase(lTokens[i].Text), lDecls);
        end;
        lDecls.Add(lDecl);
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

      // glyph members on any receiver: glyph changes that cannot be tied to a button name block its form
      if (SameText(lTokens[i].Text, 'Glyph') or SameText(lTokens[i].Text, 'NumGlyphs')) and
        not aUnit.IsSymbol(i + 1, ':') and not aUnit.IsIdent(i - 1, 'property') then
      begin
        lAccess := Default(TGlyphAccess);
        lAccess.Member := lTokens[i].Text;
        lAccess.Line := lTokens[i].Line;
        if aUnit.IsSymbol(i - 1, '.') and (i >= 2) and (lTokens[i - 2].Kind = ptkIdent) then
          lAccess.Receiver := LowerCase(lTokens[i - 2].Text);
        aUnit.fGlyphAccesses.Add(lAccess);
      end;

      // Name.ImageIndex/ImageName := ...: on an action, it decides whether its glyph buttons can share its list
      if (SameText(lTokens[i].Text, 'ImageIndex') or SameText(lTokens[i].Text, 'ImageName')) and
        aUnit.IsSymbol(i + 1, ':=') and aUnit.IsSymbol(i - 1, '.') and (i >= 2) and
        (lTokens[i - 2].Kind = ptkIdent) then
      begin
        lAccess := Default(TGlyphAccess);
        lAccess.Member := lTokens[i].Text;
        lAccess.Line := lTokens[i].Line;
        lAccess.Receiver := LowerCase(lTokens[i - 2].Text);
        aUnit.fImageWrites.Add(lAccess);
      end;

      // casts to TImage: TImage(Sender), Sender as TImage
      if SameText(lTokens[i].Text, cImageClassName) and (aUnit.IsSymbol(i + 1, '(') or aUnit.IsIdent(i - 1, 'as')) then
        aUnit.fImageCasts.Add(lTokens[i].Line);

      // occurrences of candidate list and button names
      lKey := LowerCase(lTokens[i].Text);
      if State.fCandidatesByName.ContainsKey(lKey) then
      begin
        lOcc := Default(TCodeOccurrence);
        lOcc.UnitInfo := aUnit;
        lOcc.TokenIndex := i;
        if aUnit.IsSymbol(i - 1, '.') and (i >= 2) and (lTokens[i - 2].Kind = ptkIdent) then
          lOcc.Qualifier := LowerCase(lTokens[i - 2].Text)
        else if aUnit.IsSymbol(i - 1, '.') then
          lOcc.Qualifier := cUnknownQualifier; // GetForm().Name, Forms[i].Name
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

function TConverterAccess.ResolveClassDecl(const aClassName, aUnitName: string; aFromUnit: TPasUnitInfo;
  aBeforeToken: Integer; out aDecl: TClassDecl): Boolean;
var
  lDecls: TList<TClassDecl>;
begin
  // the declaration Pascal scoping picks: Unit.TName names its unit; otherwise the unit itself, then the used
  // units, the last one listed first. A declaration in a unit nobody uses (an obsolete "TForm = class(TWinControl)")
  // is not visible.
  aDecl := Default(TClassDecl);
  if not State.fClassDecls.TryGetValue(LowerCase(aClassName), lDecls) then
    Exit(False);
  if aUnitName <> '' then
  begin
    for var d in lDecls do
      if SameText(d.UnitInfo.PasUnitName, aUnitName) then
      begin
        aDecl := d;
        Exit(True);
      end;
    Exit(False);
  end;
  if aFromUnit = nil then
  begin
    // no scanning scope: only a single declaration is unambiguous
    Result := lDecls.Count = 1;
    if Result then
      aDecl := lDecls[0];
    Exit;
  end;
  for var d in lDecls do
    if d.UnitInfo = aFromUnit then
    begin
      aDecl := d;
      Exit(True);
    end;
  for var i := aFromUnit.UsedUnits.Count - 1 downto 0 do
    if aFromUnit.UsedUnits[i].TokenIndex < aBeforeToken then
      for var d in lDecls do
        if SameText(d.UnitInfo.PasUnitName, aFromUnit.UsedUnits[i].Name) then
        begin
          aDecl := d;
          Exit(True);
        end;
  Result := False;
end;

function TConverterAccess.InheritanceScopeContains(aIsInline: Boolean; const aScopeClass, aOwnerClass,
  aWhere: string; out aResolved: Boolean): Boolean;
var
  lCurrent, lDfmFile: string;
  lFromUnit: TPasUnitInfo;
  lDecl, lPrevious: TClassDecl;
  lFound: Boolean;
  lGuard, lParenPos: Integer;
begin
  // inline frame: the frame class or one of its ancestors declares the list.
  // descendant form/frame: one of the root class's ancestors (not the class itself) declares the list.
  // The ancestry is resolved in the scope of the descendant's unit (aWhere: "<dfm>(<line>)"), so an interposer
  // class counts and a redeclaration in an unrelated unit does not.
  aResolved := True;
  lCurrent := LowerCase(aScopeClass);
  if aIsInline and SameText(lCurrent, aOwnerClass) then
    Exit(True);
  lDfmFile := aWhere;
  lParenPos := LastDelimiter('(', lDfmFile);
  if lParenPos > 0 then
    lDfmFile := Copy(lDfmFile, 1, lParenPos - 1);
  if not State.fUnitsByFile.TryGetValue(LowerCase(ChangeFileExt(lDfmFile, '.pas')), lFromUnit) then
    lFromUnit := nil;
  lFound := ResolveClassDecl(lCurrent, '', lFromUnit, MaxInt, lDecl);
  lGuard := 0;
  while lGuard < 64 do
  begin
    if not lFound then
    begin
      // the chain reached a VCL base class (owner ruled out) or left the scanned units (cannot rule it out)
      if SameText(lCurrent, 'tform') or SameText(lCurrent, 'tframe') or SameText(lCurrent, 'tdatamodule') then
        Exit(False);
      aResolved := False;
      Exit(True);
    end;
    if SameText(lDecl.Ancestor, aOwnerClass) then
      Exit(True);
    // the next lookup starts from a copy: lDecl is its out parameter
    lPrevious := lDecl;
    lCurrent := lPrevious.Ancestor;
    lFound := ResolveClassDecl(lCurrent, lPrevious.AncestorUnit, lPrevious.UnitInfo, lPrevious.TokenIndex, lDecl);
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
    if lCandidate.fIsGlyph then
      AnalyseGlyphCandidate(lCandidate)
    else if lCandidate.fIsImage then
      AnalyseImageCandidate(lCandidate)
    else
      AnalyseCandidate(lCandidate);
end;

function TConverterAccess.FindFieldDeclaration(aCandidate: TCandidate; aUnit: TPasUnitInfo;
  out aDetail: string; const aTypeName: string): Integer;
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
      if aUnit.IsIdent(lEnd, aTypeName) and aUnit.IsSymbol(lEnd + 1, ';') then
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
    aDetail := Format('%s: expected exactly one "%s: %s;" field in %s, found %d', [aUnit.FileName,
      aCandidate.fObj.Name, aTypeName, lClassName, lMatches]);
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
        lParts[2], lResolved) then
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
        if (lOcc.Qualifier <> '') and (lOcc.Qualifier <> cUnknownQualifier) and (lOcc.Qualifier <> 'self') and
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

procedure TConverterAccess.AnalyseGlyphCandidate(aCandidate: TCandidate);
var
  lFinding: TImageListFinding;
  lKey, lDetail, lError: string;
  lUnit: TPasUnitInfo;
  lInherited: TStringList;
  lParts: TArray<string>;
  lResolved: Boolean;
  lOccurrences: TList<TCodeOccurrence>;
  lLine: Integer;
begin
  lFinding := aCandidate.fFinding;
  lKey := LowerCase(aCandidate.fObj.Name);

  if aCandidate.fObj.Kind <> dokObject then
    lFinding.AddSkip(isrVisualInheritance, Format('%s(%d): inherited %s overrides the glyph of an ancestor; ' +
      'convert the ancestor', [aCandidate.fDoc.FileName, aCandidate.fObj.HeaderLine + 1, aCandidate.fObj.Name]))
  else if State.fInheritedGlyphObjects.TryGetValue(lKey, lInherited) then
    for var lEntry in lInherited do
    begin
      lParts := lEntry.Split(['|'], 3);
      if InheritanceScopeContains(lParts[0] = 'inline', lParts[1], aCandidate.fDoc.Root.ObjClassName,
        lParts[2], lResolved) then
        lFinding.AddSkip(isrVisualInheritance, Format('%s: inherited %s (descendant of %s)%s', [lParts[2],
          aCandidate.fObj.Name, aCandidate.fDoc.Root.ObjClassName, IfThen(lResolved, '',
          ' -- class ancestry not resolved in the scanned units')]));
    end;

  for var lProp in aCandidate.fObj.Props do
  begin
    if lProp.InCollectionItem then
      Continue;
    if SameText(lProp.Path, 'Action') and not ResolveButtonAction(aCandidate, lProp.Value, lDetail) then
      lFinding.AddSkip(isrActionLinked, Format('%s(%d): %s.Action = %s: %s', [aCandidate.fDoc.FileName,
        lProp.Line + 1, aCandidate.fObj.Name, lProp.Value, lDetail]))
  end;
  // Images, an image index or name (they would compete with the new binding) or a Kind; read from the DFM lines,
  // because the reference list above holds identifier values only. An action-linked button's ImageIndex and
  // ImageName are copies the designer streamed from the action; the conversion replaces them.
  for var lPropName in cGlyphBindingProps do
  begin
    if (aCandidate.fAction <> nil) and (SameText(lPropName, 'ImageIndex') or SameText(lPropName, 'ImageName')) then
      Continue;
    lLine := FindOwnPropertyLine(aCandidate.fDoc, aCandidate.fObj, lPropName);
    if lLine >= 0 then
      lFinding.AddSkip(isrHasImages, Format('%s(%d): %s.%s', [aCandidate.fDoc.FileName, lLine + 1,
        aCandidate.fObj.Name, Trim(aCandidate.fDoc.Lines[lLine])]));
  end;

  if aCandidate.fGlyphEndLine < 0 then
    lFinding.AddSkip(isrGlyphGeometry, Format('%s(%d): Glyph.Data of %s is not terminated', [
      aCandidate.fDoc.FileName, aCandidate.fGlyphLine + 1, aCandidate.fObj.Name]))
  else if not LoadCandidateGlyph(aCandidate, lError) then
    lFinding.AddSkip(isrGlyphGeometry, Format('%s(%d): the glyph of %s could not be read: %s', [
      aCandidate.fDoc.FileName, aCandidate.fGlyphLine + 1, aCandidate.fObj.Name, lError]))
  else if (aCandidate.fGlyph.Width = 0) or (aCandidate.fGlyph.Height = 0) or
    (aCandidate.fGlyph.Width mod aCandidate.fNumGlyphs <> 0) then
    lFinding.AddSkip(isrGlyphGeometry, Format('%s(%d): glyph %dx%d with NumGlyphs %d', [aCandidate.fDoc.FileName,
      aCandidate.fGlyphLine + 1, aCandidate.fGlyph.Width, aCandidate.fGlyph.Height, aCandidate.fNumGlyphs]))
  else begin
    lFinding.ImageCount := aCandidate.fNumGlyphs;
    lFinding.ImageWidth := aCandidate.fGlyph.Width div aCandidate.fNumGlyphs;
    lFinding.ImageHeight := aCandidate.fGlyph.Height;
    lFinding.ColorDepth := GetEnumName(TypeInfo(TPixelFormat), Ord(aCandidate.fGlyph.PixelFormat));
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
    if FindClassBody(lUnit, aCandidate.fDoc.Root.ObjClassName, lDetail) < 0 then
      lFinding.AddSkip(isrFieldDeclaration, lDetail);
    // global variables of the owner class count as qualifiers in other units
    for var i := 0 to High(lUnit.Tokens) - 2 do
      if lUnit.IsSymbol(i + 1, ':') and lUnit.IsIdent(i + 2, aCandidate.fDoc.Root.ObjClassName) and
        lUnit.IsSymbol(i + 3, ';') and (lUnit.Tokens[i].Kind = ptkIdent) then
        aCandidate.fOwnerNames.Add(lUnit.Tokens[i].Text);
  end;

  if State.fOccurrences.TryGetValue(lKey, lOccurrences) then
    for var lOcc in lOccurrences do
      if GlyphOccurrenceApplies(aCandidate, lOcc, lUnit) then
        AnalyseGlyphOccurrence(aCandidate, lOcc);

  // Glyph/NumGlyphs used on something that is not a component of this form (Sender, casts, loops over
  // Components) in the form's unit or in a unit of a descendant class: any button of the form may be affected
  for var lScanUnit in State.fUnits do
    if (lScanUnit = lUnit) or UnitDeclaresDescendant(lScanUnit, aCandidate.fDoc.Root.ObjClassName) then
      for var lAccess in lScanUnit.GlyphAccesses do
        if (lAccess.Receiver = '') or (aCandidate.fDoc.FindObject(lAccess.Receiver) = nil) then
          AddGlyphCodeSkip(aCandidate, isrGlyphInCode, Format('%s(%d): %s used on %s, which is not a component of %s', [
            lScanUnit.FileName, lAccess.Line, lAccess.Member, IfThen(lAccess.Receiver = '', 'an expression',
            lAccess.Receiver), aCandidate.fDoc.Root.Name]));
end;

function TConverterAccess.ResolveButtonAction(aCandidate: TCandidate; const aActionName: string;
  out aDetail: string): Boolean;
var
  lDoc: TDfmDocument;
  lAction, lList, lImages, lCollection: TDfmObjectInfo;
  lImagesName, lCollectionName, lValue: string;
begin
  // The button shares the image list of its action, so that its ImageIndex and ImageName resolve in the same list as
  // the action's: the action must sit in a TActionList of this form whose Images is a TVirtualImageList of this form.
  Result := False;
  aDetail := '';
  lDoc := aCandidate.fDoc;
  if Pos('.', aActionName) > 0 then
    Exit(FailWith(aDetail, 'the action belongs to another form or data module'));
  lAction := lDoc.FindObject(aActionName);
  if lAction = nil then
    Exit(FailWith(aDetail, 'the action is not a component of this form'));
  if lAction.Kind <> dokObject then
    Exit(FailWith(aDetail, 'the action is inherited from an ancestor form'));
  lList := lAction.Parent;
  if (lList = nil) or not SameText(lList.ObjClassName, 'TActionList') or (lList.Kind <> dokObject) then
    Exit(FailWith(aDetail, 'the action is not in a TActionList of this form'));
  lImagesName := '';
  for var lProp in lList.Props do
    if (not lProp.InCollectionItem) and SameText(lProp.Path, 'Images') then
      lImagesName := lProp.Value;
  if lImagesName = '' then
    Exit(FailWith(aDetail, Format('the action list %s has no Images', [lList.Name])));
  lImages := nil;
  if Pos('.', lImagesName) = 0 then
    lImages := lDoc.FindObject(lImagesName);
  if lImages = nil then
    Exit(FailWith(aDetail, Format('the images %s of %s are not on this form', [lImagesName, lList.Name])));
  if SameText(lImages.ObjClassName, cConvertedClassName) then
    Exit(FailWith(aDetail, Format('%s still uses the TImageList %s; convert it first', [lList.Name, lImages.Name])));
  if not SameText(lImages.ObjClassName, 'TVirtualImageList') or (lImages.Kind <> dokObject) then
    Exit(FailWith(aDetail, Format('the images %s of %s are a %s, not a TVirtualImageList of this form', [lImages.Name,
      lList.Name, lImages.ObjClassName])));
  if SameText(OwnPropertyValue(lDoc, lImages, 'AutoFill'), 'True') then
    Exit(FailWith(aDetail, Format('%s fills itself from its collection (AutoFill)', [lImages.Name])));
  // the buttons look images up by name only when the list allows it
  if SameText(OwnPropertyValue(lDoc, lImages, 'ImageNameAvailable'), 'False') then
    Exit(FailWith(aDetail, Format('%s has ImageNameAvailable = False', [lImages.Name])));
  // A glyph button lost its glyph when code gave the action an index outside its list (or -1); a button with
  // Images keeps its own image. Any unit may name the action (Form.actName); a namesake only costs a conversion.
  for var lScanUnit in State.fUnits do
    for var lWrite in lScanUnit.ImageWrites do
      if SameText(lWrite.Receiver, lAction.Name) then
        Exit(FailWith(aDetail, Format('%s(%d) sets %s.%s in code', [lScanUnit.FileName, lWrite.Line, lAction.Name,
          lWrite.Member])));
  // with Images set, TSpeedButton.ActionChange takes the action's GroupIndex on load; with a glyph it keeps its own
  if not SameText(aCandidate.fObj.ObjClassName, 'TBitBtn') and
    (StrToIntDef(OwnPropertyValue(lDoc, aCandidate.fObj, 'GroupIndex'), 0) <>
    StrToIntDef(OwnPropertyValue(lDoc, lAction, 'GroupIndex'), 0)) then
    Exit(FailWith(aDetail, Format('GroupIndex %d differs from the action''s %d, which the VCL would take over',
      [StrToIntDef(OwnPropertyValue(lDoc, aCandidate.fObj, 'GroupIndex'), 0),
      StrToIntDef(OwnPropertyValue(lDoc, lAction, 'GroupIndex'), 0)])));
  lCollectionName := '';
  for var lProp in lImages.Props do
    if (not lProp.InCollectionItem) and SameText(lProp.Path, 'ImageCollection') then
      lCollectionName := lProp.Value;
  lCollection := nil;
  if (lCollectionName <> '') and (Pos('.', lCollectionName) = 0) then
    lCollection := lDoc.FindObject(lCollectionName);
  if (lCollection = nil) or not SameText(lCollection.ObjClassName, 'TImageCollection') or
    (lCollection.Kind <> dokObject) then
    Exit(FailWith(aDetail, Format('the collection of %s is not a TImageCollection of this form', [lImages.Name])));

  aCandidate.fActionImageIndex := StrToIntDef(OwnPropertyValue(lDoc, lAction, 'ImageIndex'), -1);
  lValue := OwnPropertyValue(lDoc, lAction, 'ImageName');
  if (lValue <> '') and not TryDfmIdentString(lValue, aCandidate.fActionImageName) then
    Exit(FailWith(aDetail, Format('the ImageName %s of the action cannot be read', [lValue])));
  aCandidate.fAction := lAction;
  aCandidate.fActionImages := lImages;
  aCandidate.fActionCollection := lCollection;
  Result := True;
end;

function GlyphStatesKey(aCandidate: TCandidate): string;
var
  lState: TBitmap;
begin
  Result := IntToStr(aCandidate.fNumGlyphs);
  for var s := 0 to aCandidate.fNumGlyphs - 1 do
  begin
    lState := CreateGlyphStateBitmap(aCandidate.fGlyph, aCandidate.fNumGlyphs, s);
    try
      Result := Result + '|' + GlyphPixelKey(lState);
    finally
      lState.Free;
    end;
  end;
end;

function TConverterAccess.FindCandidateFor(aObj: TDfmObjectInfo): TCandidate;
begin
  for var c in State.fCandidates do
    if c.fObj = aObj then
      Exit(c);
  Result := nil;
end;

function TConverterAccess.UnitDeclaresDescendant(aUnit: TPasUnitInfo; const aClassName: string): Boolean;
begin
  // a class of the unit inherits from aClassName (the class itself does not count)
  for var lClass in aUnit.DeclaredClasses do
    if not SameText(lClass, aClassName) and InheritsFromClassName(lClass, aClassName) then
      Exit(True);
  Result := False;
end;

function TConverterAccess.GlyphOccurrenceApplies(aCandidate: TCandidate; const aOcc: TCodeOccurrence;
  aOwningUnit: TPasUnitInfo): Boolean;
var
  lOwnerClass: string;
  lTypes: TArray<string>;
begin
  // a false conversion is worse than a false skip: a reference counts unless it provably names another object
  lOwnerClass := aCandidate.fDoc.Root.ObjClassName;
  // unqualified: code of the form class itself or of a descendant class
  if (aOcc.Qualifier = '') or (aOcc.Qualifier = 'self') then
    Exit((aOcc.UnitInfo = aOwningUnit) or UnitDeclaresDescendant(aOcc.UnitInfo, lOwnerClass));
  if (aOcc.Qualifier = cUnknownQualifier) or (aCandidate.fOwnerNames.IndexOf(aOcc.Qualifier) >= 0) then
    Exit(True);
  // Form.btnName: the qualifier names this form when it is declared as the form class or a descendant; without
  // a declaration in the unit (inherited field, global of another unit) it may name this form
  lTypes := aOcc.UnitInfo.DeclaredTypes(aOcc.Qualifier);
  if lTypes = nil then
    Exit(True);
  for var lType in lTypes do
    if InheritsFromClassName(lType, lOwnerClass) then
      Exit(True);
  Result := False;
end;

procedure TConverterAccess.AnalyseGlyphOccurrence(aCandidate: TCandidate; const aOcc: TCodeOccurrence);
var
  lUnit: TPasUnitInfo;
  lIndex, lStart, lBack, lDepth, lScan: Integer;
  lWhere, lMember, lRoutine, lTarget: string;
  lFinding: TImageListFinding;
begin
  lUnit := aOcc.UnitInfo;
  lIndex := aOcc.TokenIndex;
  lFinding := aCandidate.fFinding;
  lWhere := Format('%s(%d)', [lUnit.FileName, lUnit.Tokens[lIndex].Line]);

  // declarations (fields, variables, parameters) are not uses
  if lUnit.IsSymbol(lIndex + 1, ':') then
    Exit;

  // the expression starts at the qualifier chain: Form1.btnOne, GetForm().btnOne, Forms[i].btnOne
  lStart := lIndex;
  while lUnit.IsSymbol(lStart - 1, '.') and (lStart >= 2) do
  begin
    lScan := lStart - 2;
    if lUnit.IsSymbol(lScan, ')') or lUnit.IsSymbol(lScan, ']') then
    begin
      lDepth := 0;
      while lScan >= 0 do
      begin
        if lUnit.IsSymbol(lScan, ')') or lUnit.IsSymbol(lScan, ']') then
          Inc(lDepth)
        else if lUnit.IsSymbol(lScan, '(') or lUnit.IsSymbol(lScan, '[') then
        begin
          Dec(lDepth);
          if lDepth = 0 then
            Break;
        end;
        Dec(lScan);
      end;
      if lScan < 0 then
        Break;
      // the call or index belongs to the name before it; a bare parenthesis starts the expression itself
      if (lScan >= 1) and (lUnit.Tokens[lScan - 1].Kind = ptkIdent) then
        Dec(lScan);
    end else if lUnit.Tokens[lScan].Kind <> ptkIdent then
      Break;
    lStart := lScan;
  end;

  lBack := lStart - 1;
  while (lBack >= 0) and (lStart - lBack < 32) do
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
    if ArrayContainsText(cGlyphMembers, lMember) then
      AddGlyphCodeSkip(aCandidate, isrGlyphInCode, Format('%s: %s.%s', [lWhere, aCandidate.fObj.Name, lMember]));
    Exit;
  end;

  if lUnit.IsSymbol(lIndex + 1, ':=') then
  begin
    AddGlyphCodeSkip(aCandidate, isrPassedInCode, Format('%s: %s is reassigned', [lWhere, aCandidate.fObj.Name]));
    Exit;
  end;

  if lUnit.IsSymbol(lStart - 1, ':=') then
  begin
    lTarget := '';
    if (lStart >= 2) and (lUnit.Tokens[lStart - 2].Kind = ptkIdent) then
      lTarget := lUnit.TokenText(lStart - 2);
    if SameText(lTarget, 'ActiveControl') or SameText(lTarget, 'FocusControl') then
      lFinding.AddNote(Format('%s: %s := %s', [lWhere, lTarget, aCandidate.fObj.Name]))
    else
      AddGlyphCodeSkip(aCandidate, isrPassedInCode, Format('%s: %s := %s', [lWhere, IfThen(lTarget = '', '...', lTarget),
        aCandidate.fObj.Name]));
    Exit;
  end;

  if lUnit.IsSymbol(lStart - 1, '(') or lUnit.IsSymbol(lStart - 1, ',') or lUnit.IsSymbol(lStart - 1, '[') then
  begin
    lRoutine := '';
    lDepth := 0;
    lScan := lStart - 1;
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
      lRoutine := lUnit.TokenText(lScan - 1);
    if SameText(lRoutine, 'Assigned') or SameText(lRoutine, 'FreeAndNil') then
      Exit;
    // RenderButtonImage (MaxLogic.Vcl.ButtonImage or THighDpiAdjuster) reads Images/ImageIndex and works
    // for converted buttons
    if SameText(lRoutine, 'RenderButtonImage') then
    begin
      lFinding.AddNote(Format('%s: %s passed to RenderButtonImage', [lWhere, aCandidate.fObj.Name]));
      Exit;
    end;
    // btnOkClick(btnOk): the VCL passes the button to its event handlers anyway
    if (lRoutine <> '') and IsFormEventHandler(aCandidate, lRoutine) then
    begin
      lFinding.AddNote(Format('%s: %s passed to the event handler %s', [lWhere, aCandidate.fObj.Name, lRoutine]));
      Exit;
    end;
    AddGlyphCodeSkip(aCandidate, isrPassedInCode, Format('%s: %s passed to %s', [lWhere, aCandidate.fObj.Name,
      IfThen(lRoutine = '', 'an expression', lRoutine)]));
  end;
end;

procedure TConverterAccess.AddGlyphCodeSkip(aCandidate: TCandidate; aReason: TImageListSkipReason;
  const aDetail: string);
begin
  // a reviewed button (--force-glyph): the code use is reported, but does not block the conversion
  if aCandidate.fForced then
    aCandidate.fFinding.AddNote('forced: ' + aDetail)
  else
    aCandidate.fFinding.AddSkip(aReason, aDetail);
end;

function TConverterAccess.IsFormEventHandler(aCandidate: TCandidate; const aRoutine: string): Boolean;
var
  lOwnerClass, lName: string;
begin
  // assigned to an On* event in the DFM of this form or of a descendant; glyph changes through Sender in their
  // units block the form (see AnalyseGlyphCandidate)
  lOwnerClass := aCandidate.fDoc.Root.ObjClassName;
  for var lDoc in State.fDocs do
    if (lDoc.Root <> nil) and InheritsFromClassName(lDoc.Root.ObjClassName, lOwnerClass) then
      for var lObj in lDoc.Objects do
        for var lProp in lObj.Props do
        begin
          lName := lProp.Path.Substring(lProp.Path.LastIndexOf('.') + 1);
          if StartsText('On', lName) and SameText(lProp.Value, aRoutine) then
            Exit(True);
        end;
  Result := False;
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

function TConverterAccess.UniqueComponentName(aUnit: TPasUnitInfo; const aBase: string;
  aUsedNames: TStringList): string;
var
  lCounter: Integer;

  function IsTaken(const aName: string): Boolean;
  begin
    if aUsedNames.IndexOf(aName) >= 0 then
      Exit(True);
    // a new component must not clash with one of an ancestor or descendant form, so every scanned DFM counts
    for var lDoc in State.fDocs do
      if lDoc.FindObject(aName) <> nil then
        Exit(True);
    if aUnit <> nil then
      for var lToken in aUnit.Tokens do
        if (lToken.Kind = ptkIdent) and SameText(lToken.Text, aName) then
          Exit(True);
    Result := False;
  end;

begin
  Result := aBase;
  lCounter := 1;
  while IsTaken(Result) do
  begin
    Inc(lCounter);
    Result := aBase + IntToStr(lCounter);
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
  lBinary: TMemoryStream;
  lReader: TReader;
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

    Result := BuildVirtualListBlock(lOriginal, aCandidate.fObj.Name, aCollectionName, nil, aCandidate.fObj.Indent,
      lFinding, aBlockText);
  finally
    lOriginal.Free;
  end;
end;

function TConverterAccess.ExportImageListPng(aSource: TImageList; aIndex: Integer; aFinding: TImageListFinding;
  out aPngBytes: TBytes): Boolean;
var
  lStore, lMask: TPixelBuffer;
  lStoreWidth, lStoreHeight, lMaskWidth, lMaskHeight: Integer;
  lInfo: TImageInfo;
  lHasMaskBitmap, lAlphaImage, lAnyVisible: Boolean;
  lPng: TPngImage;
  lRow: PRGBTriple;
  lPixel, lMaskPixel: TRGBQuad;
  a, p: Byte;
begin
  // one image of the list as a straight-alpha PNG that renders like the stored image (see BuildPremultiplyInverse)
  Result := False;
  aPngBytes := nil;
  EnsureInverse;
  if not ImageList_GetImageInfo(aSource.Handle, aIndex, lInfo) then
  begin
    aFinding.MarkError(Format('ImageList_GetImageInfo failed for image %d', [aIndex]));
    Exit;
  end;
  ReadBitmapPixels(lInfo.hbmImage, lStore, lStoreWidth, lStoreHeight);
  lHasMaskBitmap := lInfo.hbmMask <> 0;
  if lHasMaskBitmap then
    ReadBitmapPixels(lInfo.hbmMask, lMask, lMaskWidth, lMaskHeight);
  lAlphaImage := False;
  if aSource.ColorDepth = cd32Bit then
    for var y := 0 to aSource.Height - 1 do
    begin
      for var x := 0 to aSource.Width - 1 do
        if lStore[(lInfo.rcImage.Top + y) * lStoreWidth + lInfo.rcImage.Left + x].rgbReserved <> 0 then
        begin
          lAlphaImage := True;
          Break;
        end;
      if lAlphaImage then
        Break;
    end;
  lPng := TPngImage.CreateBlank(COLOR_RGBALPHA, 8, aSource.Width, aSource.Height);
  try
    lAnyVisible := False;
    for var y := 0 to aSource.Height - 1 do
    begin
      lRow := lPng.Scanline[y];
      for var x := 0 to aSource.Width - 1 do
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
    if (not lAnyVisible) and (aSource.Width > 0) and (aSource.Height > 0) then
    begin
      // comctl32 treats a 32-bit image whose alpha is zero everywhere as opaque; one nearly invisible
      // pixel keeps the image transparent (rendering difference at most 1 level on that pixel).
      lPng.AlphaScanline[0]^[0] := 1;
      aFinding.AddNote(Format('image %d is fully transparent; pixel (0,0) gets alpha 1 so comctl32 keeps ' +
        'it transparent', [aIndex]));
    end;
    aPngBytes := SavePngToBytes(lPng);
  finally
    lPng.Free;
  end;
  Result := True;
end;

function TConverterAccess.BuildVirtualListBlock(aSource: TImageList; const aListName, aCollectionName: string;
  const aItemNames: TArray<string>; const aIndent: string; aFinding: TImageListFinding;
  out aBlockText: string): Boolean;
var
  lInput: TBytesStream;
  lBinary, lWritten, lText: TMemoryStream;
  lReader: TReader;
  lError: string;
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
  if (aItemNames <> nil) and (Length(aItemNames) <> aSource.Count) then
  begin
    aFinding.MarkError(Format('%d item names for %d images', [Length(aItemNames), aSource.Count]));
    Exit;
  end;
  EnsureInverse;

  // 2. export every image as straight-alpha PNG, then build the new components
  lRoot := TConverterRoot.Create(nil);
  try
    lRoot.Name := 'ImageListConverterRoot';
    lCollection := TImageCollection.Create(lRoot);
    lCollection.Name := aCollectionName;
    lVirtual := TVirtualImageList.Create(lRoot);
    lVirtual.Name := aListName;
    lVirtual.SetSize(aSource.Width, aSource.Height);
    lVirtual.Tag := aSource.Tag;
    lVirtual.DesignInfo := aSource.DesignInfo;
    lDesign := LongRec(aSource.DesignInfo).Lo + cCollectionLeftOffset;
    if lDesign > High(SmallInt) then
      lDesign := LongRec(aSource.DesignInfo).Lo;
    lCollection.DesignInfo := MakeLong(Word(lDesign), LongRec(aSource.DesignInfo).Hi);

    lDigits := Max(3, Length(IntToStr(aSource.Count - 1)));
    for var lIndex := 0 to aSource.Count - 1 do
    begin
      if not ExportImageListPng(aSource, lIndex, aFinding, lPngBytes) then
        Exit;
      if aItemNames <> nil then
        lItemName := aItemNames[lIndex]
      else
        lItemName := Format('%s\%s', [aListName, Format('%.*d', [lDigits, lIndex])]);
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
    if lVirtual.Images.Count <> aSource.Count then
    begin
      aFinding.MarkError(Format('the new list has %d items instead of %d', [lVirtual.Images.Count,
        aSource.Count]));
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
      aFinding.MarkError('generated DFM text could not be parsed: ' + lDoc.ParseError);
      Exit;
    end;
    for var lName in TArray<string>.Create(aCollectionName, aListName) do
    begin
      lChild := lDoc.FindObject(lName);
      if (lChild = nil) or (lChild.Parent <> lDoc.Root) then
      begin
        aFinding.MarkError('generated DFM text misses ' + lName);
        Exit;
      end;
      for var i := lChild.HeaderLine to lChild.EndLine do
      begin
        lLineText := lDoc.Lines[i];
        if StartsStr(lChild.Indent, lLineText) then
          lLineText := Copy(lLineText, Length(lChild.Indent) + 1, MaxInt);
        sb.Append(aIndent).Append(lLineText).Append(#13#10);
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
    aFinding.MarkError('new DFM block does not parse: ' + lError);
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
          aFinding.MarkError('reloading the new DFM block failed: ' + e.Message);
          Exit;
        end;
      end;
    finally
      lBinary.Free;
      lInput.Free;
    end;
    lVerifyCollection := lVerifyRoot.FindComponent(aCollectionName) as TImageCollection;
    lVerifyList := lVerifyRoot.FindComponent(aListName) as TVirtualImageList;
    if (lVerifyCollection = nil) or (lVerifyList = nil) then
    begin
      aFinding.MarkError('reloaded block misses the collection or the list');
      Exit;
    end;
    if (lVerifyCollection.Count <> aSource.Count) or (lVerifyList.Images.Count <> aSource.Count) then
    begin
      aFinding.MarkError(Format('image count mismatch after reload: collection %d, list %d, original %d',
        [lVerifyCollection.Count, lVerifyList.Images.Count, aSource.Count]));
      Exit;
    end;
    if (lVerifyList.Width <> aSource.Width) or (lVerifyList.Height <> aSource.Height) then
    begin
      aFinding.MarkError('image size mismatch after reload');
      Exit;
    end;
    for var lIndex := 0 to aSource.Count - 1 do
      if (lVerifyList.Images[lIndex].CollectionIndex <> lIndex) or not SameText(
        lVerifyList.Images[lIndex].CollectionName, lVerifyCollection.Images[lIndex].Name) then
      begin
        aFinding.MarkError(Format('item order mismatch at index %d', [lIndex]));
        Exit;
      end;
    if State.fUseThemedEmulation then
    begin
      lVerifyCollection.OnGetBitmap := fProvider.GetBitmap;
      aFinding.VerificationPath := 'TVirtualImageList with emulated visual-styles bitmap path (visual styles ' +
        'are inactive in this session)';
    end else
      aFinding.VerificationPath := 'TVirtualImageList with the VCL visual-styles bitmap path';
    lVerifyList.UpdateImageList;
    if lVerifyList.Count <> aSource.Count then
    begin
      aFinding.MarkError(Format('rendered list has %d images instead of %d', [lVerifyList.Count,
        aSource.Count]));
      Exit;
    end;
    lMaxDiff := 0;
    lDiffText := '';
    for var lIndex := 0 to aSource.Count - 1 do
    begin
      RenderImageListImage(aSource.Handle, lIndex, aSource.Width, aSource.Height, 0, lOrigBlack);
      RenderImageListImage(aSource.Handle, lIndex, aSource.Width, aSource.Height, 255, lOrigWhite);
      RenderImageListImage(lVerifyList.Handle, lIndex, aSource.Width, aSource.Height, 0, lNewBlack);
      RenderImageListImage(lVerifyList.Handle, lIndex, aSource.Width, aSource.Height, 255, lNewWhite);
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
            lDiffPixel mod aSource.Width, lDiffPixel div aSource.Width, lOrigBlack[k].rgbRed,
            lOrigBlack[k].rgbGreen, lOrigBlack[k].rgbBlue, lOrigWhite[k].rgbRed, lOrigWhite[k].rgbGreen,
            lOrigWhite[k].rgbBlue, lNewBlack[k].rgbRed, lNewBlack[k].rgbGreen, lNewBlack[k].rgbBlue,
            lNewWhite[k].rgbRed, lNewWhite[k].rgbGreen, lNewWhite[k].rgbBlue]);
        end;
      end;
      if lMaxDiff > cMaxRoundingDiff then
      begin
        aFinding.MaxPixelDiff := lMaxDiff;
        aFinding.Details.Add(lDiffText);
        aFinding.MarkError(Format('image %d renders differently (max channel difference %d, allowed %d)',
          [lIndex, lMaxDiff, cMaxRoundingDiff]));
        Exit;
      end;
    end;
    aFinding.MaxPixelDiff := lMaxDiff;
    if lDiffText <> '' then
      aFinding.AddNote(lDiffText);
  finally
    lVerifyRoot.Free;
  end;
  aFinding.CollectionName := aCollectionName;
  Result := True;
end;

function ApplyTextEdits(const aText: string; aEdits: TList<TTextEdit>): string;
begin
  // apply edits from the end so earlier positions stay valid
  aEdits.Sort(TComparer<TTextEdit>.Construct(
    function(const aLeft, aRight: TTextEdit): Integer
    begin
      Result := CompareValue(aRight.Pos, aLeft.Pos);
    end));
  Result := aText;
  for var lItem in aEdits do
  begin
    Delete(Result, lItem.Pos, lItem.DeleteLen);
    Insert(lItem.Text, Result, lItem.Pos);
  end;
end;

function TConverterAccess.AddUsesEdit(aUnit: TPasUnitInfo; const aText, aLineBreak: string;
  aEdits: TList<TTextEdit>; out aError: string): Boolean;
begin
  Result := AddUsesEdit(aUnit, aText, aLineBreak, aEdits, cRequiredUnits, aError);
end;

function TConverterAccess.AddUsesEdit(aUnit: TPasUnitInfo; const aText, aLineBreak: string;
  aEdits: TList<TTextEdit>; const aRequiredUnits: array of string; out aError: string): Boolean;
var
  lTokens: TArray<TPasToken>;
  lEdit: TTextEdit;
  lPresent, lConditional: TStringList;
  lUsesIndex, lEndIndex, lAnchorEnd, lAnchorLineStart, lAnchorLineEnd: Integer;
  lAnchorIndex, lLastVclIndex, lLastUnitEnd, lTokenIndex: Integer;
  lIndent, lMissing, lUnitName, lAnchorLine, lInsert: string;
  lDirectives: TArray<TConditionalDirective>;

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
  aError := '';
  lTokens := aUnit.Tokens;
  lConditional := nil;
  lPresent := TStringList.Create;
  try
    lPresent.CaseSensitive := False;
    lConditional := TStringList.Create;
    lConditional.CaseSensitive := False;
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
    // the tokenizer drops compiler directives: find the conditional blocks of the clause in the text, so that
    // units inside {$IFDEF}..{$ENDIF} neither count as present nor serve as the insertion point
    lTokenIndex := lUsesIndex + 1;
    while (lTokenIndex < Length(lTokens)) and not aUnit.IsSymbol(lTokenIndex, ';') do
      Inc(lTokenIndex);
    if lTokenIndex >= Length(lTokens) then
    begin
      aError := aUnit.FileName + ': interface uses clause is not terminated';
      Exit;
    end;
    lDirectives := FindConditionalDirectives(aText, lTokens[lUsesIndex].Pos, lTokens[lTokenIndex].Pos);
    lAnchorIndex := -1;
    lLastVclIndex := -1;
    lLastUnitEnd := -1;
    lTokenIndex := lUsesIndex + 1;
    while (lTokenIndex < Length(lTokens)) and not aUnit.IsSymbol(lTokenIndex, ';') do
    begin
      if lTokens[lTokenIndex].Kind = ptkIdent then
      begin
        lUnitName := ReadDottedName(lTokenIndex, lEndIndex);
        if ConditionalDepthAt(lDirectives, lTokens[lTokenIndex].Pos) > 0 then
        begin
          lConditional.Add(lUnitName);
          if Pos('.', lUnitName) = 0 then
            lConditional.Add('Vcl.' + lUnitName);
        end else begin
          lPresent.Add(lUnitName);
          if Pos('.', lUnitName) = 0 then
            lPresent.Add('Vcl.' + lUnitName);
          if SameText(lUnitName, 'Vcl.ImgList') or SameText(lUnitName, 'ImgList') then
            lAnchorIndex := lEndIndex;
          if StartsText('Vcl.', lUnitName) then
            lLastVclIndex := lEndIndex;
          lLastUnitEnd := lEndIndex;
        end;
        lTokenIndex := lEndIndex + 1;
        if aUnit.IsIdent(lTokenIndex, 'in') then
          Inc(lTokenIndex, 2);
      end else
        Inc(lTokenIndex);
    end;
    if lLastUnitEnd < 0 then
    begin
      aError := aUnit.FileName + ': interface uses clause has no unit outside compiler conditionals';
      Exit;
    end;
    lMissing := '';
    for var lRequired in aRequiredUnits do
      if lPresent.IndexOf(lRequired) < 0 then
      begin
        // adding it unconditionally would declare it twice when the condition holds
        if lConditional.IndexOf(lRequired) >= 0 then
        begin
          aError := Format('%s: %s is used only inside a compiler conditional of the interface uses clause',
            [aUnit.FileName, lRequired]);
          Exit;
        end;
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
      aEdits.Add(lEdit);
    end;

    Result := True;
  finally
    lConditional.Free;
    lPresent.Free;
  end;
end;

function TConverterAccess.EditPasText(aUnit: TPasUnitInfo; const aText: string; aCandidates: TList<TCandidate>;
  aCollectionNames: TStringList; const aLineBreak: string; out aNewText, aError: string): Boolean;
var
  lEdits: TList<TTextEdit>;
  lEdit: TTextEdit;
  lTokens: TArray<TPasToken>;
  lTypeIndex, lLineStart: Integer;
  lCandidate: TCandidate;
  lIndent: string;
begin
  Result := False;
  aNewText := '';
  aError := '';
  lTokens := aUnit.Tokens;
  lEdits := TList<TTextEdit>.Create;
  try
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

    if not AddUsesEdit(aUnit, aText, aLineBreak, lEdits, aError) then
      Exit;
    aNewText := ApplyTextEdits(aText, lEdits);
    Result := True;
  finally
    lEdits.Free;
  end;
end;

function TConverterAccess.EditGlyphPasText(aUnit: TPasUnitInfo; const aText, aClassName: string; aListNames,
  aCollectionNames: TStringList; const aLineBreak: string; out aNewText, aError: string): Boolean;
var
  lEdits: TList<TTextEdit>;
  lEdit: TTextEdit;
  lTokens: TArray<TPasToken>;
  lBody, lLineStart, lHeaderStart: Integer;
  lIndent: string;
  sb: TStringBuilder;
begin
  Result := False;
  aNewText := '';
  aError := '';
  lTokens := aUnit.Tokens;
  lBody := FindClassBody(aUnit, aClassName, aError);
  if lBody < 0 then
    Exit;
  // the new fields go before the first member, i.e. into the published section the designer maintains
  lLineStart := LineStartAt(aText, lTokens[lBody].Pos);
  lIndent := Copy(aText, lLineStart, lTokens[lBody].Pos - lLineStart);
  if Trim(lIndent) <> '' then
  begin
    aError := Format('%s(%d): the first member of %s does not start its own line', [aUnit.FileName,
      lTokens[lBody].Line, aClassName]);
    Exit;
  end;
  if aUnit.IsIdent(lBody, 'private') or aUnit.IsIdent(lBody, 'protected') or aUnit.IsIdent(lBody, 'public') or
    aUnit.IsIdent(lBody, 'published') or aUnit.IsIdent(lBody, 'strict') or aUnit.IsIdent(lBody, 'end') then
  begin
    lHeaderStart := LineStartAt(aText, lTokens[lBody - 1].Pos);
    lIndent := LeadingWhitespace(Copy(aText, lHeaderStart, lTokens[lBody - 1].Pos - lHeaderStart)) + '  ';
  end;
  sb := TStringBuilder.Create;
  try
    for var i := 0 to aListNames.Count - 1 do
    begin
      // a list of another size over an existing collection has no collection of its own
      if aCollectionNames[i] <> '' then
        sb.Append(lIndent).Append(aCollectionNames[i]).Append(': TImageCollection;').Append(aLineBreak);
      sb.Append(lIndent).Append(aListNames[i]).Append(': TVirtualImageList;').Append(aLineBreak);
    end;
    lEdit.Text := sb.ToString;
  finally
    sb.Free;
  end;
  lEdit.Pos := lLineStart;
  lEdit.DeleteLen := 0;
  lEdits := TList<TTextEdit>.Create;
  try
    lEdits.Add(lEdit);
    if not AddUsesEdit(aUnit, aText, aLineBreak, lEdits, aError) then
      Exit;
    aNewText := ApplyTextEdits(aText, lEdits);
    Result := True;
  finally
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
      if lCandidate.fIsGlyph or lCandidate.fIsImage or (lCandidate.fFinding.Status <> icsConvertible) then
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

    // glyphs run after the lists so a file whose lists changed in this run is left for the next run
    lByDoc.Clear;
    for var lCandidate in State.fCandidates do
    begin
      if not lCandidate.fIsGlyph or (lCandidate.fFinding.Status <> icsConvertible) then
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
        ConvertGlyphDocument(lDoc, lList[0].fFileResult, lList);

    // images run last: a file whose lists or glyphs changed in this run is left for the next run
    lByDoc.Clear;
    for var lCandidate in State.fCandidates do
    begin
      if not lCandidate.fIsImage or (lCandidate.fFinding.Status <> icsConvertible) then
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
        ConvertImageDocument(lDoc, lList[0].fFileResult, lList);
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
    if not FinishDocument(aDoc, aFileResult, aCandidates, lPasContent, lNewDfm, lNewPas, lError) then
      FailAll(lError);
  finally
    lBlocks.Free;
    lCollectionNames.Free;
    lUsedNames.Free;
  end;
end;

function TConverterAccess.FinishDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult;
  aCandidates: TList<TCandidate>; const aPasContent: TTextFileContent; const aNewDfm, aNewPas: string;
  out aError: string): Boolean;
begin
  Result := False;
  aError := '';
  aFileResult.NewDfmBytes := EncodeTextLike(aDoc.Content, aNewDfm);
  aFileResult.NewPasBytes := EncodeTextLike(aPasContent, aNewPas);
  if not BytesEqual(EncodeTextLike(aDoc.Content, aDoc.Content.Text), aDoc.Content.Bytes) then
  begin
    aError := 'DFM encoding round trip failed';
    Exit;
  end;
  aFileResult.Status := ifsWouldChange;
  if fOwner.fOptions.Apply then
  begin
    try
      ApplyResult(aFileResult, aDoc.Content.Bytes, aPasContent.Bytes);
    except
      on e: Exception do
      begin
        aError := 'writing failed: ' + e.Message;
        Exit;
      end;
    end;
    aFileResult.Status := ifsWritten;
    for var c in aCandidates do
      c.fFinding.Status := icsConverted;
  end;
  Result := True;
end;

function LoadConverterRoot(const aBlocks: string): TConverterRoot;
var
  lInput: TBytesStream;
  lBinary: TMemoryStream;
  lReader: TReader;
begin
  // reads DFM object blocks through the real streaming code into a neutral root
  Result := TConverterRoot.Create(nil);
  try
    lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(
      'object ImageListConverterVerify: TConverterRoot'#13#10 + aBlocks + 'end'#13#10));
    lBinary := TMemoryStream.Create;
    try
      ObjectTextToBinary(lInput, lBinary);
      lBinary.Position := 0;
      lReader := TReader.Create(lBinary, 4096);
      try
        lReader.ReadRootComponent(Result);
      finally
        lReader.Free;
      end;
    finally
      lBinary.Free;
      lInput.Free;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function StreamToDfmText(aRoot: TComponent): string;
var
  lWritten, lText: TMemoryStream;
  lBytes: TBytes;
begin
  lWritten := TMemoryStream.Create;
  lText := TMemoryStream.Create;
  try
    lWritten.WriteComponent(aRoot);
    lWritten.Position := 0;
    ObjectBinaryToText(lWritten, lText);
    SetLength(lBytes, lText.Size);
    if lText.Size > 0 then
      Move(lText.Memory^, lBytes[0], lText.Size);
    Result := TEncoding.UTF8.GetString(lBytes);
    if (Result <> '') and (Result[1] = #$FEFF) then
      Delete(Result, 1, 1);
  finally
    lText.Free;
    lWritten.Free;
  end;
end;

function CompareListImages(aExpected: HIMAGELIST; aExpectedIndex: Integer; aActual: HIMAGELIST;
  aActualIndex, aWidth, aHeight: Integer; out aText: string): Integer;
var
  lExpBlack, lExpWhite, lActBlack, lActWhite: TPixelBuffer;
  lDiff: Integer;
begin
  // largest channel difference of the two images drawn on black and on white
  Result := 0;
  aText := '';
  RenderImageListImage(aExpected, aExpectedIndex, aWidth, aHeight, 0, lExpBlack);
  RenderImageListImage(aExpected, aExpectedIndex, aWidth, aHeight, 255, lExpWhite);
  RenderImageListImage(aActual, aActualIndex, aWidth, aHeight, 0, lActBlack);
  RenderImageListImage(aActual, aActualIndex, aWidth, aHeight, 255, lActWhite);
  for var k := 0 to High(lExpBlack) do
  begin
    lDiff := Max(Max(Abs(lExpBlack[k].rgbRed - lActBlack[k].rgbRed), Abs(lExpBlack[k].rgbGreen -
      lActBlack[k].rgbGreen)), Abs(lExpBlack[k].rgbBlue - lActBlack[k].rgbBlue));
    lDiff := Max(lDiff, Max(Max(Abs(lExpWhite[k].rgbRed - lActWhite[k].rgbRed), Abs(lExpWhite[k].rgbGreen -
      lActWhite[k].rgbGreen)), Abs(lExpWhite[k].rgbBlue - lActWhite[k].rgbBlue)));
    if lDiff > Result then
    begin
      Result := lDiff;
      aText := Format('largest difference %d at pixel (%d,%d)', [lDiff, k mod aWidth, k div aWidth]);
    end;
  end;
end;

function GlyphSize(aCandidate: TCandidate): TPoint;
begin
  Result := Point(aCandidate.fGlyph.Width div aCandidate.fNumGlyphs, aCandidate.fGlyph.Height);
end;

function CreateStateImageList(aCandidate: TCandidate; aState: Integer): TImageList;
var
  lState: TBitmap;
begin
  // the sub-glyph as the VCL puts it into the button's internal image list (see CreateGlyphStateBitmap)
  Result := TImageList.CreateSize(GlyphSize(aCandidate).X, GlyphSize(aCandidate).Y);
  try
    lState := CreateGlyphStateBitmap(aCandidate.fGlyph, aCandidate.fNumGlyphs, aState);
    try
      if Result.AddMasked(lState, clDefault) <> 0 then
        raise EImageListConversion.CreateFmt('adding sub-glyph %d of %s failed', [aState, aCandidate.fObj.Name]);
    finally
      lState.Free;
    end;
  except
    Result.Free;
    raise;
  end;
end;

procedure AddLineEdit(aEdits: TDictionary<Integer, TLineEdit>; aLine, aEndLine: Integer; const aText: string);
var
  lEdit: TLineEdit;
begin
  for var lPair in aEdits do
    if (aLine <= lPair.Value.EndLine) and (lPair.Key <= aEndLine) then
      raise EImageListConversion.CreateFmt('overlapping DFM edits at lines %d and %d', [aLine + 1, lPair.Key + 1]);
  lEdit.EndLine := aEndLine;
  lEdit.Text := aText;
  aEdits.Add(aLine, lEdit);
end;

function ApplyLineEdits(aDoc: TDfmDocument; aEdits: TDictionary<Integer, TLineEdit>; const aRootEndText: string): string;
var
  sb: TStringBuilder;
  lLine: Integer;
  lEdit: TLineEdit;
begin
  // aRootEndText goes before the line that closes the root object
  sb := TStringBuilder.Create;
  try
    lLine := 0;
    while lLine <= High(aDoc.Lines) do
    begin
      if lLine = aDoc.Root.EndLine then
        sb.Append(aRootEndText);
      if aEdits.TryGetValue(lLine, lEdit) then
      begin
        sb.Append(lEdit.Text);
        lLine := lEdit.EndLine + 1;
        Continue;
      end;
      sb.Append(aDoc.Lines[lLine]).Append(aDoc.Breaks[lLine]);
      Inc(lLine);
    end;
    Result := sb.ToString;
  finally
    sb.Free;
  end;
end;

procedure AppendCollectionItems(aDoc: TDfmDocument; aObj: TDfmObjectInfo; const aPropName, aItemsText: string;
  aEdits: TDictionary<Integer, TLineEdit>; const aLineBreak: string);
var
  lStart, lClose: Integer;
  lIndent: string;
begin
  // aItemsText: complete items whose last line is "end>"; the existing items stay untouched
  if not FindCollectionLines(aDoc, aObj, aPropName, lStart, lClose) then
    raise EImageListConversion.CreateFmt('%s.%s is not a readable collection', [aObj.Name, aPropName]);
  lIndent := LeadingWhitespace(aDoc.Lines[lStart]);
  if lClose = lStart then
    AddLineEdit(aEdits, lStart, lStart, lIndent + aPropName + ' = <' + aLineBreak + aItemsText)
  else
    AddLineEdit(aEdits, lClose, lClose, lIndent + '  end' + aLineBreak + aItemsText);
end;

const
  cTwinListSpacing = 48;

function BuildTwinListBlock(aDoc: TDfmDocument; aList: TDfmObjectInfo; const aTwinName: string; aSize: TPoint;
  aOffset: Integer; const aLineBreak: string): string;
var
  lOwnIndent, lText, lTrimmed: string;
  lLeft, lTop: Integer;
  sb: TStringBuilder;
begin
  // a copy of the list with another name and size: same collection, same items in the same order
  lOwnIndent := aList.Indent + '  ';
  lLeft := StrToIntDef(OwnPropertyValue(aDoc, aList, 'Left'), 0);
  lTop := StrToIntDef(OwnPropertyValue(aDoc, aList, 'Top'), 0);
  sb := TStringBuilder.Create;
  try
    sb.Append(aList.Indent).Append('object ').Append(aTwinName).Append(': ').Append(aList.ObjClassName)
      .Append(aLineBreak);
    for var i := aList.HeaderLine + 1 to aList.EndLine - 1 do
    begin
      lText := aDoc.Lines[i];
      if LeadingWhitespace(lText) = lOwnIndent then
      begin
        lTrimmed := Copy(lText, Length(lOwnIndent) + 1, MaxInt);
        if StartsText('Width =', lTrimmed) or StartsText('Height =', lTrimmed) or StartsText('Left =', lTrimmed) or
          StartsText('Top =', lTrimmed) then
          Continue;
      end;
      sb.Append(lText).Append(aLineBreak);
    end;
    sb.Append(lOwnIndent).Append('Width = ').Append(aSize.X).Append(aLineBreak);
    sb.Append(lOwnIndent).Append('Height = ').Append(aSize.Y).Append(aLineBreak);
    sb.Append(lOwnIndent).Append('Left = ').Append(lLeft + cTwinListSpacing * aOffset).Append(aLineBreak);
    sb.Append(lOwnIndent).Append('Top = ').Append(lTop).Append(aLineBreak);
    sb.Append(aList.Indent).Append('end').Append(aLineBreak);
    Result := sb.ToString;
  finally
    sb.Free;
  end;
end;

function SamePngs(const aLeft, aRight: TArray<TBytes>): Boolean;
begin
  Result := Length(aLeft) = Length(aRight);
  for var i := 0 to High(aLeft) do
    if Result then
      Result := (Length(aLeft[i]) = Length(aRight[i])) and ((Length(aLeft[i]) = 0) or
        CompareMem(@aLeft[i][0], @aRight[i][0], Length(aLeft[i])));
end;

function FindKnownImage(aKnown: TList<TKnownImage>; const aPngs: TArray<TBytes>; out aImage: TKnownImage): Boolean;
begin
  for var lImage in aKnown do
    if SamePngs(lImage.Pngs, aPngs) then
    begin
      aImage := lImage;
      Exit(True);
    end;
  Result := False;
end;

procedure AddGlyphVariant(aVariants: TObjectList<TList<TCandidate>>; aCandidate: TCandidate);
begin
  // Buttons of one action that show the same glyph (same size and sub-glyphs) share collection items. Glyphs of
  // other sizes get items of their own: a larger source would replace the picture of a smaller one at a higher
  // scale, and nothing proves that both show the same picture.
  for var lVariant in aVariants do
    if (lVariant[0].fNumGlyphs = aCandidate.fNumGlyphs) and (GlyphSize(lVariant[0]) = GlyphSize(aCandidate)) and
      (GlyphStatesKey(lVariant[0]) = GlyphStatesKey(aCandidate)) then
    begin
      lVariant.Add(aCandidate);
      Exit;
    end;
  aVariants.Add(TList<TCandidate>.Create);
  aVariants.Last.Add(aCandidate);
end;

procedure AppendListEntries(aDoc: TDfmDocument; aList: TDfmObjectInfo; aEntries: TList<TListEntry>;
  aEdits: TDictionary<Integer, TLineEdit>; const aLineBreak: string);
var
  lStart, lClose: Integer;
  lItemIndent, lText: string;
  sb: TStringBuilder;
begin
  if not FindCollectionLines(aDoc, aList, 'Images', lStart, lClose) then
    raise EImageListConversion.CreateFmt('%s.Images is not a readable collection', [aList.Name]);
  lItemIndent := LeadingWhitespace(aDoc.Lines[lStart]) + '  ';
  sb := TStringBuilder.Create;
  try
    for var lEntry in aEntries do
      sb.Append(lItemIndent).Append('item').Append(aLineBreak)
        .Append(lItemIndent).Append('  CollectionIndex = ').Append(lEntry.CollectionIndex).Append(aLineBreak)
        .Append(lItemIndent).Append('  CollectionName = ').Append(QuotedStr(lEntry.Name)).Append(aLineBreak)
        .Append(lItemIndent).Append('  Name = ').Append(QuotedStr(lEntry.Name)).Append(aLineBreak)
        .Append(lItemIndent).Append('end').Append(aLineBreak);
    lText := sb.ToString;
  finally
    sb.Free;
  end;
  // the last new item closes the collection
  lText := Copy(lText, 1, Length(lText) - Length(aLineBreak)) + '>' + aLineBreak;
  AppendCollectionItems(aDoc, aList, 'Images', lText, aEdits, aLineBreak);
end;

function MirrorsList(aTwin, aList: TVirtualImageList): Boolean;
begin
  // a twin scales like the list and resolves names, so a button bound to it behaves as on the list
  Result := (aTwin.Images.Count = aList.Images.Count) and not aTwin.AutoFill and (aTwin.Scaled = aList.Scaled) and
    aTwin.ImageNameAvailable;
  for var i := 0 to aList.Images.Count - 1 do
    if Result then
      Result := (aTwin.Images[i].CollectionIndex = aList.Images[i].CollectionIndex) and
        SameText(aTwin.Images[i].Name, aList.Images[i].Name) and
        (aTwin.Images[i].Disabled = aList.Images[i].Disabled);
end;

procedure TConverterAccess.BuildActionEdits(aDoc: TDfmDocument; aUnit: TPasUnitInfo; aCandidates: TList<TCandidate>;
  aUsedNames: TStringList; aEdits: TDictionary<Integer, TLineEdit>; aGroups: TObjectList<TActionImageGroup>;
  const aLineBreak: string);
var
  lGroup: TActionImageGroup;
  lRoot: TConverterRoot;
  lCollection, lNewItems: TImageCollection;
  lList, lTwin: TVirtualImageList;
  lActions: TList<TDfmObjectInfo>;
  lVariants: TObjectList<TList<TCandidate>>;
  lAppends: TObjectDictionary<TDfmObjectInfo, TCollectionAppend>;
  lAppend: TCollectionAppend;
  lEntries: TList<TListEntry>;
  lEntry: TListEntry;
  lTwinObjs: TList<TDfmObjectInfo>;
  lTwinClaims: TDictionary<TDfmObjectInfo, Integer>;
  lSource: TCandidate;
  sb: TStringBuilder;
  lName, lText, lIndent, lRootText: string;
  lListCount, lIndex, lStart, lClose, lLine: Integer;
  lRef: TImageList;
  lPng: TBytes;
  lPngs: TArray<TBytes>;
  lStream: TBytesStream;
  lSize: TPoint;
  lGenDoc: TDfmDocument;
  lKnown: TList<TKnownImage>;
  lImage: TKnownImage;
  lGenObj: TDfmObjectInfo;

  // the list of an action list is never another list's twin
  function IsGroupList(aObj: TDfmObjectInfo): Boolean;
  begin
    Result := False;
    for var g in aGroups do
      if g.Images = aObj then
        Result := True;
  end;

  function UniqueItemName(const aBase: string): string;
  var
    lCounter: Integer;
  begin
    Result := aBase;
    lCounter := 1;
    while (lCollection.GetIndexByName(Result) >= 0) or (lNewItems.GetIndexByName(Result) >= 0) or
      (lList.GetIndexByName(Result) >= 0) do
    begin
      Inc(lCounter);
      Result := aBase + IntToStr(lCounter);
    end;
  end;

begin
  // The glyphs of action-linked buttons go into the action list's TVirtualImageList (appended, so existing indexes
  // stay) and each button gets Images, ImageIndex and ImageName of its own glyph. The action stays unchanged: a
  // button with its own glyph never showed the action's image, and the VCL keeps a button's stored ImageIndex when
  // it loads the action. A button whose glyph size differs from the list uses a list of its size over the same
  // collection with the same items, so its index and name resolve to the same image. An image whose PNG data equals
  // an enabled image of the list (or one added before) reuses that item. Lists over the same collection share its
  // new items, which are appended once.
  for var c in aCandidates do
  begin
    lGroup := nil;
    for var g in aGroups do
      if g.Images = c.fActionImages then
        lGroup := g;
    if lGroup = nil then
    begin
      lGroup := TActionImageGroup.Create;
      aGroups.Add(lGroup);
      lGroup.Images := c.fActionImages;
      lGroup.Collection := c.fActionCollection;
    end;
    lGroup.Members.Add(c);
  end;

  // lists of other sizes an earlier run made: a list over the same collection that mirrors exactly one action
  // list; one that mirrors several is left alone, because the action lists would append different items to it
  lTwinClaims := TDictionary<TDfmObjectInfo, Integer>.Create;
  try
    for lGroup in aGroups do
    begin
      lTwinObjs := TList<TDfmObjectInfo>.Create;
      try
        lRootText := aDoc.ObjectText(lGroup.Collection) + aDoc.ObjectText(lGroup.Images);
        for var lObj in aDoc.Objects do
          if (lObj.Kind = dokObject) and SameText(lObj.ObjClassName, 'TVirtualImageList') and
            SameText(OwnPropertyValue(aDoc, lObj, 'ImageCollection'), lGroup.Collection.Name) and
            not IsGroupList(lObj) then
          begin
            lTwinObjs.Add(lObj);
            lRootText := lRootText + aDoc.ObjectText(lObj);
          end;
        if lTwinObjs.Count = 0 then
          Continue;
        lRoot := LoadConverterRoot(lRootText);
        try
          lList := lRoot.FindComponent(lGroup.Images.Name) as TVirtualImageList;
          if lList = nil then
            raise EImageListConversion.CreateFmt('%s could not be read', [lGroup.Images.Name]);
          for var lObj in lTwinObjs do
          begin
            lTwin := lRoot.FindComponent(lObj.Name) as TVirtualImageList;
            if (lTwin <> nil) and MirrorsList(lTwin, lList) then
            begin
              lGroup.ExistingTwins.Add(lObj);
              lGroup.ExistingTwinSizes.Add(TPoint.Create(lTwin.Width, lTwin.Height));
              if lTwinClaims.ContainsKey(lObj) then
                lTwinClaims[lObj] := lTwinClaims[lObj] + 1
              else
                lTwinClaims.Add(lObj, 1);
            end;
          end;
        finally
          lRoot.Free;
        end;
      finally
        lTwinObjs.Free;
      end;
    end;
    for lGroup in aGroups do
      for var i := lGroup.ExistingTwins.Count - 1 downto 0 do
        if lTwinClaims[lGroup.ExistingTwins[i]] > 1 then
        begin
          lGroup.ExistingTwins.Delete(i);
          lGroup.ExistingTwinSizes.Delete(i);
        end;
  finally
    lTwinClaims.Free;
  end;

  lAppends := TObjectDictionary<TDfmObjectInfo, TCollectionAppend>.Create([doOwnsValues]);
  try
    for lGroup in aGroups do
    begin
      if not lAppends.TryGetValue(lGroup.Collection, lAppend) then
      begin
        lAppend := TCollectionAppend.Create;
        lAppends.Add(lGroup.Collection, lAppend);
        lAppend.Root := LoadConverterRoot(aDoc.ObjectText(lGroup.Collection));
        lCollection := lAppend.Root.FindComponent(lGroup.Collection.Name) as TImageCollection;
        if lCollection = nil then
          raise EImageListConversion.CreateFmt('%s could not be read', [lGroup.Collection.Name]);
        lAppend.OldCount := lCollection.Count;
        lAppend.NewRoot := TConverterRoot.Create(nil);
        lAppend.NewRoot.Name := 'ImageListConverterRoot';
        lAppend.Items := TImageCollection.Create(lAppend.NewRoot);
        lAppend.Items.Name := lGroup.Collection.Name;
      end;
      lNewItems := lAppend.Items;

      // the list
      lRoot := LoadConverterRoot(aDoc.ObjectText(lGroup.Collection) + aDoc.ObjectText(lGroup.Images));
      try
        lCollection := lRoot.FindComponent(lGroup.Collection.Name) as TImageCollection;
        lList := lRoot.FindComponent(lGroup.Images.Name) as TVirtualImageList;
        if (lCollection = nil) or (lList = nil) then
          raise EImageListConversion.CreateFmt('%s or %s could not be read', [lGroup.Collection.Name,
            lGroup.Images.Name]);
        lGroup.OldItemCount := lAppend.OldCount;
        lGroup.OldListCount := lList.Images.Count;
        lGroup.ListWidth := lList.Width;
        lGroup.ListHeight := lList.Height;
        lListCount := lGroup.OldListCount;

        lActions := TList<TDfmObjectInfo>.Create;
        lKnown := TList<TKnownImage>.Create;
        lEntries := TList<TListEntry>.Create;
        try
          // the enabled images the list already holds; TWICImage writes the PNG data it was loaded from
          for var i := 0 to lList.Images.Count - 1 do
          begin
            lIndex := lList.Images[i].CollectionIndex;
            if lList.Images[i].Disabled or (lIndex < 0) or (lIndex >= lCollection.Count) then
              Continue;
            SetLength(lPngs, lCollection.Images[lIndex].SourceImages.Count);
            for var j := 0 to High(lPngs) do
            begin
              lStream := TBytesStream.Create;
              try
                lCollection.Images[lIndex].SourceImages[j].Image.SaveToStream(lStream);
                lPngs[j] := Copy(lStream.Bytes, 0, lStream.Size);
              finally
                lStream.Free;
              end;
            end;
            lImage.Pngs := lPngs;
            lImage.ListIndex := i;
            lImage.Name := lList.Images[i].Name;
            lKnown.Add(lImage);
          end;

          for var c in lGroup.Members do
            if not lActions.Contains(c.fAction) then
              lActions.Add(c.fAction);
          lActions.Sort(TComparer<TDfmObjectInfo>.Construct(
            function(const aLeft, aRight: TDfmObjectInfo): Integer
            begin
              Result := CompareValue(aLeft.HeaderLine, aRight.HeaderLine);
            end));

          for var lAction in lActions do
          begin
            lVariants := TObjectList<TList<TCandidate>>.Create;
            try
              for var c in lGroup.Members do
                if c.fAction = lAction then
                  AddGlyphVariant(lVariants, c);
              for var lVariant in lVariants do
              begin
                lSource := lVariant[0];
                for var s := 0 to lSource.fNumGlyphs - 1 do
                begin
                  // one image per state
                  lRef := CreateStateImageList(lSource, s);
                  try
                    if not ExportImageListPng(lRef, 0, lSource.fFinding, lPng) then
                      raise EImageListConversion.CreateFmt('%s: %s', [lSource.fObj.Name,
                        lSource.fFinding.ErrorMessage]);
                  finally
                    lRef.Free;
                  end;
                  lPngs := [lPng];
                  if not FindKnownImage(lKnown, lPngs, lImage) then
                  begin
                    lName := UniqueItemName(lAction.Name + cGlyphStateSuffixes[s]);
                    lStream := TBytesStream.Create(lPng);
                    try
                      lNewItems.Add(lName, lStream);
                    finally
                      lStream.Free;
                    end;
                    lEntry.CollectionIndex := lAppend.OldCount + lNewItems.GetIndexByName(lName);
                    lEntry.Name := lName;
                    lEntries.Add(lEntry);
                    lImage.Pngs := lPngs;
                    lImage.ListIndex := lListCount;
                    lImage.Name := lName;
                    lKnown.Add(lImage);
                    Inc(lListCount);
                  end;
                  for var c in lVariant do
                  begin
                    c.fImageIndexes[s] := lImage.ListIndex;
                    if s = 0 then
                      c.fTargetImageName := lImage.Name;
                  end;
                end;
              end;
            finally
              lVariants.Free;
            end;
          end;

          // the new items go into the list and into the lists of other sizes an earlier run made
          if lEntries.Count > 0 then
          begin
            AppendListEntries(aDoc, lGroup.Images, lEntries, aEdits, aLineBreak);
            for var lObj in lGroup.ExistingTwins do
              AppendListEntries(aDoc, lObj, lEntries, aEdits, aLineBreak);
          end;
        finally
          lEntries.Free;
          lKnown.Free;
          lActions.Free;
        end;
      finally
        lRoot.Free;
      end;

      // the list each button uses: the action list's images, or a list of the glyph size over the same collection
      for var c in lGroup.Members do
      begin
        lSize := GlyphSize(c);
        if (lSize.X = lGroup.ListWidth) and (lSize.Y = lGroup.ListHeight) then
          c.fTargetList := lGroup.Images.Name
        else if lGroup.ExistingTwinSizes.IndexOf(lSize) >= 0 then
          c.fTargetList := lGroup.ExistingTwins[lGroup.ExistingTwinSizes.IndexOf(lSize)].Name
        else begin
          lIndex := lGroup.TwinSizes.IndexOf(lSize);
          if lIndex < 0 then
          begin
            lName := lGroup.Images.Name + IntToStr(lSize.X);
            if lSize.X <> lSize.Y then
              lName := lName + 'x' + IntToStr(lSize.Y);
            lGroup.TwinNames.Add(UniqueComponentName(aUnit, lName, aUsedNames));
            lIndex := lGroup.TwinSizes.Add(lSize);
          end;
          c.fTargetList := lGroup.TwinNames[lIndex];
        end;
      end;

      // the buttons: Glyph.Data/NumGlyphs and the stored copies of the action's image become the new binding
      for var c in lGroup.Members do
      begin
        if c.fFinding.Status <> icsConvertible then
          Continue;
        lIndent := LeadingWhitespace(aDoc.Lines[c.fGlyphLine]);
        sb := TStringBuilder.Create;
        try
          sb.Append(lIndent).Append('Images = ').Append(c.fTargetList).Append(aLineBreak);
          sb.Append(lIndent).Append('ImageIndex = ').Append(c.fImageIndexes[0]).Append(aLineBreak);
          sb.Append(lIndent).Append('ImageName = ').Append(QuotedStr(c.fTargetImageName)).Append(aLineBreak);
          for var s := 1 to c.fNumGlyphs - 1 do
            sb.Append(lIndent).Append(cGlyphStateProperties[s]).Append(' = ').Append(c.fImageIndexes[s])
              .Append(aLineBreak);
          AddLineEdit(aEdits, c.fGlyphLine, c.fGlyphEndLine, sb.ToString);
        finally
          sb.Free;
        end;
        if c.fNumGlyphsLine >= 0 then
          AddLineEdit(aEdits, c.fNumGlyphsLine, c.fNumGlyphsLine, '');
        for var lPropName in TArray<string>.Create('ImageIndex', 'ImageName') do
        begin
          lLine := FindOwnPropertyLine(aDoc, c.fObj, lPropName);
          if lLine >= 0 then
            AddLineEdit(aEdits, lLine, lLine, '');
        end;
      end;
    end;

    // new collection items: streamed by the real component, appended once per collection
    for var lPair in lAppends do
    begin
      lAppend := lPair.Value;
      if lAppend.Items.Count = 0 then
        Continue;
      lGenDoc := TDfmDocument.Create('(generated)');
      try
        if not lGenDoc.ParseText(StreamToDfmText(lAppend.NewRoot)) then
          raise EImageListConversion.Create('generated collection text could not be parsed: ' + lGenDoc.ParseError);
        lGenObj := lGenDoc.FindObject(lPair.Key.Name);
        if (lGenObj = nil) or not FindCollectionLines(lGenDoc, lGenObj, 'Images', lStart, lClose) or
          (lClose = lStart) then
          raise EImageListConversion.Create('generated collection text misses its items');
        sb := TStringBuilder.Create;
        try
          for var i := lStart + 1 to lClose do
          begin
            lText := lGenDoc.Lines[i];
            if StartsStr(lGenObj.Indent, lText) then
              lText := lPair.Key.Indent + Copy(lText, Length(lGenObj.Indent) + 1, MaxInt);
            sb.Append(lText).Append(aLineBreak);
          end;
          lText := sb.ToString;
        finally
          sb.Free;
        end;
      finally
        lGenDoc.Free;
      end;
      AppendCollectionItems(aDoc, lPair.Key, 'Images', lText, aEdits, aLineBreak);
    end;
  finally
    lAppends.Free;
  end;
end;

function TConverterAccess.VerifyActionGroups(aDoc, aNewDoc: TDfmDocument; aGroups: TObjectList<TActionImageGroup>;
  const aLineBreak: string; out aTwinBlocks: string): Boolean;
var
  lOldRoot, lNewRoot: TConverterRoot;
  lImages, lCollection: TDfmObjectInfo;
  lOldList, lNewList, lTarget, lTwin: TVirtualImageList;
  lOldCollection, lNewCollection: TImageCollection;
  lBlocks, lText, lPath: string;
  lRef: TImageList;
  lDiff, lMaxDiff: Integer;
begin
  // reloads the converted collection, list and lists of other sizes from the new DFM text: the existing images keep
  // their index and rendering, every converted button state renders like its glyph
  Result := True;
  aTwinBlocks := '';
  for var lGroup in aGroups do
  begin
    lImages := aNewDoc.FindObject(lGroup.Images.Name);
    lCollection := aNewDoc.FindObject(lGroup.Collection.Name);
    if (lImages = nil) or (lCollection = nil) then
      raise EImageListConversion.CreateFmt('the converted DFM misses %s or %s', [lGroup.Images.Name,
        lGroup.Collection.Name]);
    lBlocks := '';
    for var i := 0 to lGroup.TwinNames.Count - 1 do
      lBlocks := lBlocks + BuildTwinListBlock(aNewDoc, lImages, lGroup.TwinNames[i], lGroup.TwinSizes[i], i + 1,
        aLineBreak);
    aTwinBlocks := aTwinBlocks + lBlocks;
    if aLineBreak <> #13#10 then
      lBlocks := StringReplace(lBlocks, aLineBreak, #13#10, [rfReplaceAll]);

    lText := '';
    for var lObj in lGroup.ExistingTwins do
    begin
      if aNewDoc.FindObject(lObj.Name) = nil then
        raise EImageListConversion.CreateFmt('the converted DFM misses %s', [lObj.Name]);
      lText := lText + aNewDoc.ObjectText(aNewDoc.FindObject(lObj.Name));
    end;
    lOldRoot := LoadConverterRoot(aDoc.ObjectText(lGroup.Collection) + aDoc.ObjectText(lGroup.Images));
    try
      lNewRoot := LoadConverterRoot(aNewDoc.ObjectText(lCollection) + aNewDoc.ObjectText(lImages) + lText + lBlocks);
      try
        lOldCollection := lOldRoot.FindComponent(lGroup.Collection.Name) as TImageCollection;
        lOldList := lOldRoot.FindComponent(lGroup.Images.Name) as TVirtualImageList;
        lNewCollection := lNewRoot.FindComponent(lGroup.Collection.Name) as TImageCollection;
        lNewList := lNewRoot.FindComponent(lGroup.Images.Name) as TVirtualImageList;
        if State.fUseThemedEmulation then
        begin
          lOldCollection.OnGetBitmap := fProvider.GetBitmap;
          lNewCollection.OnGetBitmap := fProvider.GetBitmap;
          lPath := 'TVirtualImageList with emulated visual-styles bitmap path (visual styles are inactive in this ' +
            'session)';
        end else
          lPath := 'TVirtualImageList with the VCL visual-styles bitmap path';
        lOldList.UpdateImageList;
        lNewList.UpdateImageList;

        if (lNewList.Images.Count < lGroup.OldListCount) or (lNewCollection.Count < lGroup.OldItemCount) then
          raise EImageListConversion.CreateFmt('%s lost images', [lGroup.Images.Name]);
        for var i := 0 to lGroup.OldListCount - 1 do
        begin
          if not SameText(lNewList.Images[i].Name, lOldList.Images[i].Name) or
            (lNewList.Images[i].CollectionIndex <> lOldList.Images[i].CollectionIndex) then
            raise EImageListConversion.CreateFmt('%s: the existing item %d changed', [lGroup.Images.Name, i]);
          lDiff := CompareListImages(lOldList.Handle, i, lNewList.Handle, i, lNewList.Width, lNewList.Height, lText);
          if lDiff > cMaxRoundingDiff then
            raise EImageListConversion.CreateFmt('%s: the existing image %d renders differently (%s)',
              [lGroup.Images.Name, i, lText]);
        end;
        for var i := 0 to lGroup.TwinNames.Count - 1 do
        begin
          lTwin := lNewRoot.FindComponent(lGroup.TwinNames[i]) as TVirtualImageList;
          if (lTwin = nil) or (lTwin.Images.Count <> lNewList.Images.Count) or
            (lTwin.Width <> lGroup.TwinSizes[i].X) or (lTwin.Height <> lGroup.TwinSizes[i].Y) then
            raise EImageListConversion.CreateFmt('%s does not mirror %s', [lGroup.TwinNames[i], lGroup.Images.Name]);
          for var k := 0 to lTwin.Images.Count - 1 do
            if (lTwin.Images[k].CollectionIndex <> lNewList.Images[k].CollectionIndex) or
              not SameText(lTwin.Images[k].Name, lNewList.Images[k].Name) then
              raise EImageListConversion.CreateFmt('%s: item %d differs from %s', [lGroup.TwinNames[i], k,
                lGroup.Images.Name]);
          lTwin.UpdateImageList;
        end;
        for var i := 0 to lGroup.ExistingTwins.Count - 1 do
        begin
          lTwin := lNewRoot.FindComponent(lGroup.ExistingTwins[i].Name) as TVirtualImageList;
          if (lTwin = nil) or not MirrorsList(lTwin, lNewList) then
            raise EImageListConversion.CreateFmt('%s does not mirror %s', [lGroup.ExistingTwins[i].Name,
              lGroup.Images.Name]);
          lTwin.UpdateImageList;
        end;

        for var c in lGroup.Members do
        begin
          if c.fFinding.Status <> icsConvertible then
            Continue;
          lTarget := lNewRoot.FindComponent(c.fTargetList) as TVirtualImageList;
          if lTarget = nil then
            raise EImageListConversion.CreateFmt('%s misses its list %s', [c.fObj.Name, c.fTargetList]);
          lMaxDiff := 0;
          for var s := 0 to c.fNumGlyphs - 1 do
          begin
            if (c.fImageIndexes[s] < 0) or (c.fImageIndexes[s] >= lTarget.Count) then
              raise EImageListConversion.CreateFmt('%s: image index %d is not in %s', [c.fObj.Name,
                c.fImageIndexes[s], c.fTargetList]);
            lRef := CreateStateImageList(c, s);
            try
              lDiff := CompareListImages(lRef.Handle, 0, lTarget.Handle, c.fImageIndexes[s], lRef.Width,
                lRef.Height, lText);
            finally
              lRef.Free;
            end;
            if lDiff > cMaxRoundingDiff then
            begin
              c.fFinding.MaxPixelDiff := lDiff;
              c.fFinding.Details.Add(lText);
              c.fFinding.MarkError(Format('sub-glyph %d renders differently in %s (max channel difference %d, ' +
                'allowed %d)', [s, c.fTargetList, lDiff, cMaxRoundingDiff]));
              Result := False;
              Break;
            end;
            lMaxDiff := Max(lMaxDiff, lDiff);
          end;
          if c.fFinding.Status <> icsConvertible then
            Continue;
          c.fFinding.TargetListName := c.fTargetList;
          c.fFinding.CollectionName := lGroup.Collection.Name;
          c.fFinding.MaxPixelDiff := lMaxDiff;
          c.fFinding.VerificationPath := lPath;
          c.fFinding.AddNote(Format('%s: %s, ImageName ''%s''', [c.fTargetList, GlyphIndexText(c),
            c.fTargetImageName]));
          if (c.fActionImageIndex >= 0) or (c.fActionImageName <> '') then
            c.fFinding.AddNote(Format('%s has its own image (ImageIndex %d, ImageName ''%s''); the button keeps its ' +
              'glyph, as before', [c.fAction.Name, c.fActionImageIndex, c.fActionImageName]));
          if not SameText(c.fTargetList, lGroup.Images.Name) then
            c.fFinding.AddNote(Format('%s holds the items of %s at %dx%d', [c.fTargetList, lGroup.Images.Name,
              GlyphSize(c).X, GlyphSize(c).Y]));
        end;
      finally
        lNewRoot.Free;
      end;
    finally
      lOldRoot.Free;
    end;
  end;
end;

procedure TConverterAccess.ConvertGlyphDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult;
  aCandidates: TList<TCandidate>);
var
  lUnit: TPasUnitInfo;
  lPasContent: TTextFileContent;
  lError, lNewDfm, lNewPas, lListName, lCollectionName, lKey, lBlock, lBlocks, lLineBreak, lIndent,
    lTwinBlocks: string;
  lSizes: TList<TPoint>;
  lSize: TPoint;
  lSource: TImageList;
  lStateImage: TBitmap;
  lItemNames: TList<string>;
  lKeys: TDictionary<string, Integer>;
  lUsedNames, lListNames, lCollectionNames: TStringList;
  lGroupFinding: TImageListFinding;
  lIndex: Integer;
  lFailed: Boolean;
  lPlain, lActionCandidates: TList<TCandidate>;
  lEdits: TDictionary<Integer, TLineEdit>;
  lGroups: TObjectList<TActionImageGroup>;
  lNewDoc: TDfmDocument;
  sb: TStringBuilder;

  procedure FailAll(const aMessage: string);
  begin
    aFileResult.Status := ifsError;
    aFileResult.ErrorMessage := aMessage;
    for var c in aCandidates do
      if c.fFinding.Status = icsConvertible then
        c.fFinding.MarkError('file not converted: ' + aMessage);
  end;

  function InGroup(aCandidate: TCandidate): Boolean;
  begin
    Result := (aCandidate.fGlyph.Width div aCandidate.fNumGlyphs = lSize.X) and
      (aCandidate.fGlyph.Height = lSize.Y);
  end;

begin
  if aFileResult.Status in [ifsWouldChange, ifsWritten, ifsError] then
  begin
    for var c in aCandidates do
      c.fFinding.AddSkip(isrListConversionPending, Format('%s: the image lists of this file change in this run',
        [aDoc.FileName]));
    Exit;
  end;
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
  lLineBreak := aDoc.Content.LineBreak;
  lSizes := TList<TPoint>.Create;
  lUsedNames := TStringList.Create;
  lListNames := TStringList.Create;
  lCollectionNames := TStringList.Create;
  lPlain := TList<TCandidate>.Create;
  lActionCandidates := TList<TCandidate>.Create;
  lEdits := TDictionary<Integer, TLineEdit>.Create;
  lGroups := TObjectList<TActionImageGroup>.Create;
  try
    lUsedNames.CaseSensitive := False;
    for var c in aCandidates do
      if c.fAction <> nil then
        lActionCandidates.Add(c)
      else
        lPlain.Add(c);
    // one TVirtualImageList per glyph size
    for var c in lPlain do
    begin
      lSize := Point(c.fGlyph.Width div c.fNumGlyphs, c.fGlyph.Height);
      if not lSizes.Contains(lSize) then
        lSizes.Add(lSize);
    end;
    lSizes.Sort(TComparer<TPoint>.Construct(
      function(const aLeft, aRight: TPoint): Integer
      begin
        Result := CompareValue(aLeft.X, aRight.X);
        if Result = 0 then
          Result := CompareValue(aLeft.Y, aRight.Y);
      end));

    lFailed := False;
    lBlocks := '';
    for var lGroupIndex := 0 to lSizes.Count - 1 do
    begin
      lSize := lSizes[lGroupIndex];
      lKey := aDoc.Root.Name + 'Glyphs' + IntToStr(lSize.X);
      if lSize.X <> lSize.Y then
        lKey := lKey + 'x' + IntToStr(lSize.Y);
      lListName := UniqueComponentName(lUnit, lKey, lUsedNames);
      lCollectionName := UniqueComponentName(lUnit, lListName + cCollectionSuffix, lUsedNames);
      lListNames.Add(lListName);
      lCollectionNames.Add(lCollectionName);
      lSource := TImageList.CreateSize(lSize.X, lSize.Y);
      lItemNames := TList<string>.Create;
      lKeys := TDictionary<string, Integer>.Create;
      lGroupFinding := TImageListFinding.Create;
      try
        try
          lSource.DesignInfo := MakeLong(Word(cGlyphListLeft + lGroupIndex * cGlyphListSpacing),
            Word(cGlyphListTop));
          // every distinct sub-glyph once, named after the first button that shows it
          for var c in lPlain do
          begin
            if not InGroup(c) then
              Continue;
            for var s := 0 to c.fNumGlyphs - 1 do
            begin
              lStateImage := CreateGlyphStateBitmap(c.fGlyph, c.fNumGlyphs, s);
              try
                lKey := GlyphPixelKey(lStateImage);
                if not lKeys.TryGetValue(lKey, lIndex) then
                begin
                  lIndex := lSource.AddMasked(lStateImage, clDefault);
                  if lIndex <> lItemNames.Count then
                    raise EImageListConversion.CreateFmt('adding sub-glyph %d of %s failed', [s, c.fObj.Name]);
                  lKeys.Add(lKey, lIndex);
                  lItemNames.Add(c.fObj.Name + cGlyphStateSuffixes[s]);
                end;
              finally
                lStateImage.Free;
              end;
              c.fImageIndexes[s] := lIndex;
            end;
          end;
          if BuildVirtualListBlock(lSource, lListName, lCollectionName, lItemNames.ToArray, aDoc.Root.Indent + '  ',
            lGroupFinding, lBlock) then
            lBlocks := lBlocks + lBlock
          else
            lFailed := True;
        except
          on e: Exception do
          begin
            lGroupFinding.MarkError(e.ClassName + ': ' + e.Message);
            lFailed := True;
          end;
        end;
        for var c in lPlain do
        begin
          if not InGroup(c) then
            Continue;
          if lGroupFinding.Status = icsError then
          begin
            c.fFinding.MarkError(Format('glyph list %s: %s', [lListName, lGroupFinding.ErrorMessage]));
            c.fFinding.Details.AddStrings(lGroupFinding.Details);
            Continue;
          end;
          c.fFinding.TargetListName := lListName;
          c.fFinding.CollectionName := lCollectionName;
          c.fFinding.MaxPixelDiff := lGroupFinding.MaxPixelDiff;
          c.fFinding.VerificationPath := lGroupFinding.VerificationPath;
          c.fFinding.AddNote(Format('%s: %s', [lListName, GlyphIndexText(c)]));
          for var lNote in lGroupFinding.Notes do
            c.fFinding.AddNote(lNote);
        end;
      finally
        lGroupFinding.Free;
        lKeys.Free;
        lItemNames.Free;
        lSource.Free;
      end;
    end;

    // action-linked buttons: their images go into the action list's TVirtualImageList
    if lActionCandidates.Count > 0 then
      try
        BuildActionEdits(aDoc, lUnit, lActionCandidates, lUsedNames, lEdits, lGroups, lLineBreak);
      except
        on e: Exception do
        begin
          for var c in lActionCandidates do
            if c.fFinding.Status = icsConvertible then
              c.fFinding.MarkError(e.ClassName + ': ' + e.Message);
          lFailed := True;
        end;
      end;
    if lFailed then
    begin
      aFileResult.Status := ifsError;
      aFileResult.ErrorMessage := 'at least one glyph list failed verification; nothing is written for this file';
      for var c in aCandidates do
        if c.fFinding.Status = icsConvertible then
          c.fFinding.AddNote('not written: another glyph list in this file failed');
      Exit;
    end;

    // new DFM text: Glyph.Data/NumGlyphs become Images and image indexes, the new components close the root
    if lLineBreak <> #13#10 then
      lBlocks := StringReplace(lBlocks, #13#10, lLineBreak, [rfReplaceAll]);
    try
      for var c in lPlain do
      begin
        lIndent := LeadingWhitespace(aDoc.Lines[c.fGlyphLine]);
        sb := TStringBuilder.Create;
        try
          sb.Append(lIndent).Append('Images = ').Append(c.fFinding.TargetListName).Append(lLineBreak);
          for var s := 0 to c.fNumGlyphs - 1 do
            sb.Append(lIndent).Append(cGlyphStateProperties[s]).Append(' = ').Append(c.fImageIndexes[s])
              .Append(lLineBreak);
          AddLineEdit(lEdits, c.fGlyphLine, c.fGlyphEndLine, sb.ToString);
        finally
          sb.Free;
        end;
        if c.fNumGlyphsLine >= 0 then
          AddLineEdit(lEdits, c.fNumGlyphsLine, c.fNumGlyphsLine, '');
      end;
      lNewDfm := ApplyLineEdits(aDoc, lEdits, lBlocks);
      if lGroups.Count > 0 then
      begin
        lNewDoc := TDfmDocument.Create(aDoc.FileName);
        try
          if not lNewDoc.ParseText(lNewDfm) then
            raise EImageListConversion.Create('the converted DFM cannot be read: ' + lNewDoc.ParseError);
          if not VerifyActionGroups(aDoc, lNewDoc, lGroups, lLineBreak, lTwinBlocks) then
          begin
            aFileResult.Status := ifsError;
            aFileResult.ErrorMessage := 'at least one action image failed verification; nothing is written for ' +
              'this file';
            for var c in aCandidates do
              if c.fFinding.Status = icsConvertible then
                c.fFinding.AddNote('not written: another button in this file failed');
            Exit;
          end;
          if lTwinBlocks <> '' then
          begin
            lEdits.Clear;
            lNewDfm := ApplyLineEdits(lNewDoc, lEdits, lTwinBlocks);
          end;
        finally
          lNewDoc.Free;
        end;
        for var lGroup in lGroups do
          for var i := 0 to lGroup.TwinNames.Count - 1 do
          begin
            lListNames.Add(lGroup.TwinNames[i]);
            lCollectionNames.Add('');
          end;
      end;
    except
      on e: Exception do
      begin
        FailAll(e.ClassName + ': ' + e.Message);
        Exit;
      end;
    end;
    if not ParseDfmTextToBinary(lNewDfm, lError) then
    begin
      FailAll('the converted DFM does not parse: ' + lError);
      Exit;
    end;
    if not EditGlyphPasText(lUnit, lPasContent.Text, aDoc.Root.ObjClassName, lListNames, lCollectionNames,
      lPasContent.LineBreak, lNewPas, lError) then
    begin
      FailAll(lError);
      Exit;
    end;
    if not FinishDocument(aDoc, aFileResult, aCandidates, lPasContent, lNewDfm, lNewPas, lError) then
      FailAll(lError);
  finally
    lGroups.Free;
    lEdits.Free;
    lActionCandidates.Free;
    lPlain.Free;
    lCollectionNames.Free;
    lListNames.Free;
    lUsedNames.Free;
    lSizes.Free;
  end;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TImage pictures (--images)                                                                                        }
{ ------------------------------------------------------------------------------------------------------------------ }

type
  // gives access to the protected TGraphic.ReadData, the code TPicture.ReadData runs for Picture.Data
  TGraphicAccess = class(TGraphic);

  // an own property of a DFM object: its first line and the deeper lines of a multi-line value
  TDfmPropGroup = record
    Name: string;
    FirstLine: Integer;
    LastLine: Integer;
  end;

  // ibmDfm: the converted block for the DFM; ibmVerifyNew/ibmVerifyOriginal: the converted and the original control
  // for the verification host, without events, references to other components and Visible
  TImageBlockMode = (ibmDfm, ibmVerifyNew, ibmVerifyOriginal);

function OwnPropertyGroups(aDoc: TDfmDocument; aObj: TDfmObjectInfo; out aGroups: TArray<TDfmPropGroup>;
  out aDetail: string): Boolean;
var
  lList: TList<TDfmPropGroup>;
  lGroup: TDfmPropGroup;
  lIndent, lLine, lTrimmed: string;
  lEqualPos: Integer;
begin
  aGroups := nil;
  aDetail := '';
  lIndent := aObj.Indent + '  ';
  lList := TList<TDfmPropGroup>.Create;
  try
    for var i := aObj.HeaderLine + 1 to aObj.EndLine - 1 do
    begin
      lLine := aDoc.Lines[i];
      if Trim(lLine) = '' then
        Continue;
      if LeadingWhitespace(lLine) = lIndent then
      begin
        lTrimmed := Copy(lLine, Length(lIndent) + 1, MaxInt);
        if StartsText('object ', lTrimmed) or StartsText('inherited ', lTrimmed) or StartsText('inline ', lTrimmed) then
          Exit(FailWith(aDetail, Format('%s(%d): %s has child components', [aDoc.FileName, i + 1, aObj.Name])));
        lEqualPos := Pos('=', lTrimmed);
        if lEqualPos <= 1 then
          Exit(FailWith(aDetail, Format('%s(%d): unexpected line in %s', [aDoc.FileName, i + 1, aObj.Name])));
        lGroup.Name := Trim(Copy(lTrimmed, 1, lEqualPos - 1));
        lGroup.FirstLine := i;
        lGroup.LastLine := i;
        lList.Add(lGroup);
      end else if (Length(LeadingWhitespace(lLine)) > Length(lIndent)) and (lList.Count > 0) then
      begin
        // continuation of a multi-line value (binary data, long strings, sets, collections)
        lGroup := lList.Last;
        lGroup.LastLine := i;
        lList[lList.Count - 1] := lGroup;
      end else
        Exit(FailWith(aDetail, Format('%s(%d): unexpected indentation in %s', [aDoc.FileName, i + 1, aObj.Name])));
    end;
    aGroups := lList.ToArray;
    Result := True;
  finally
    lList.Free;
  end;
end;

function HexNibble(c: Char; out aValue: Byte): Boolean;
begin
  Result := True;
  case c of
    '0' .. '9':
      aValue := Ord(c) - Ord('0');
    'A' .. 'F':
      aValue := Ord(c) - Ord('A') + 10;
    'a' .. 'f':
      aValue := Ord(c) - Ord('a') + 10;
  else
    Result := False;
  end;
end;

function ReadDfmBinaryValue(aDoc: TDfmDocument; aFirstLine, aLastLine: Integer; out aBytes: TBytes): Boolean;
var
  sb: TStringBuilder;
  lText: string;
  lOpen, lClose, lCount: Integer;
  lHigh, lLow: Byte;
  lHex: TStringBuilder;
begin
  // the hex digits between { and } of a binary property such as Picture.Data
  aBytes := nil;
  sb := TStringBuilder.Create;
  try
    for var i := aFirstLine to aLastLine do
      sb.Append(aDoc.Lines[i]);
    lText := sb.ToString;
  finally
    sb.Free;
  end;
  lOpen := Pos('{', lText);
  lClose := Pos('}', lText);
  if (lOpen = 0) or (lClose < lOpen) then
    Exit(False);
  lHex := TStringBuilder.Create;
  try
    for var i := lOpen + 1 to lClose - 1 do
      if not CharInSet(lText[i], [' ', #9, #13, #10]) then
        lHex.Append(lText[i]);
    lText := lHex.ToString;
  finally
    lHex.Free;
  end;
  if Odd(Length(lText)) then
    Exit(False);
  lCount := Length(lText) div 2;
  SetLength(aBytes, lCount);
  for var i := 0 to lCount - 1 do
  begin
    if not (HexNibble(lText[2 * i + 1], lHigh) and HexNibble(lText[2 * i + 2], lLow)) then
    begin
      aBytes := nil;
      Exit(False);
    end;
    aBytes[i] := (lHigh shl 4) or lLow;
  end;
  Result := True;
end;

function DfmBinaryProperty(const aName: string; const aBytes: TBytes; const aIndent, aLineBreak: string): string;
const
  cBytesPerLine = 32;
var
  sb: TStringBuilder;
  lIndex: Integer;
begin
  // the text form the IDE writes: "Name = {" and lines of 64 hex digits, the last one closed by "}"
  sb := TStringBuilder.Create;
  try
    sb.Append(aIndent).Append(aName).Append(' = {');
    if Length(aBytes) = 0 then
      sb.Append('}');
    sb.Append(aLineBreak);
    lIndex := 0;
    while lIndex < Length(aBytes) do
    begin
      sb.Append(aIndent).Append('  ');
      for var i := lIndex to Min(lIndex + cBytesPerLine, Length(aBytes)) - 1 do
        sb.Append(IntToHex(aBytes[i], 2));
      Inc(lIndex, cBytesPerLine);
      if lIndex >= Length(aBytes) then
        sb.Append('}');
      sb.Append(aLineBreak);
    end;
    Result := sb.ToString;
  finally
    sb.Free;
  end;
end;

function SplitPictureData(const aData: TBytes; out aClassName: string; out aGraphicData: TBytes): Boolean;
begin
  // TPicture.WriteData: the graphic's class name as a length-prefixed string, then the data of TGraphic.WriteData
  aClassName := '';
  aGraphicData := nil;
  Result := (Length(aData) >= 1) and (aData[0] > 0) and (Length(aData) >= 1 + aData[0]);
  if not Result then
    Exit;
  aClassName := TEncoding.UTF8.GetString(aData, 1, aData[0]);
  aGraphicData := Copy(aData, 1 + aData[0], MaxInt);
end;

function JvGifPayload(const aData: TBytes; out aGif: TBytes): Boolean;
var
  lSize: Integer;
begin
  // JvGIF.pas, TJvGIFImage.ReadData: an Int32 size, then a standard GIF file
  aGif := nil;
  Result := Length(aData) >= SizeOf(lSize);
  if not Result then
    Exit;
  Move(aData[0], lSize, SizeOf(lSize));
  Result := (lSize > 0) and (lSize <= Length(aData) - SizeOf(lSize));
  if Result then
    aGif := Copy(aData, SizeOf(lSize), lSize);
end;

function LoadPictureGraphic(const aClassName: string; const aData: TBytes; out aGraphic: TGraphic;
  out aDetail: string): Boolean;
var
  lStream: TBytesStream;
  lGif: TBytes;
begin
  // reads the graphic the way TPicture.ReadData does; a TJvGIFImage (JVCL) is read as the VCL TGIFImage
  aGraphic := nil;
  aDetail := '';
  if SameText(aClassName, 'TBitmap') then
    aGraphic := TBitmap.Create
  else if SameText(aClassName, 'TJPEGImage') then
    aGraphic := TJPEGImage.Create
  else if SameText(aClassName, 'TPngImage') then
    aGraphic := TPngImage.Create
  else if SameText(aClassName, 'TGIFImage') or SameText(aClassName, 'TJvGIFImage') then
    aGraphic := TGIFImage.Create
  else
    Exit(FailWith(aDetail, Format('graphic class %s is not supported', [aClassName])));
  try
    if SameText(aClassName, 'TJvGIFImage') then
    begin
      if not JvGifPayload(aData, lGif) then
        raise EImageListConversion.Create('the TJvGIFImage data has no valid size prefix');
      lStream := TBytesStream.Create(lGif);
      try
        aGraphic.LoadFromStream(lStream);
      finally
        lStream.Free;
      end;
    end else begin
      lStream := TBytesStream.Create(aData);
      try
        TGraphicAccess(aGraphic).ReadData(lStream);
      finally
        lStream.Free;
      end;
    end;
    if aGraphic.Empty or (aGraphic.Width <= 0) or (aGraphic.Height <= 0) then
      raise EImageListConversion.Create('the picture is empty');
  except
    on e: Exception do
    begin
      FreeAndNil(aGraphic);
      Exit(FailWith(aDetail, Format('the %s data cannot be read: %s', [aClassName, e.Message])));
    end;
  end;
  Result := True;
end;

function VerifyPictureData(const aClassName: string; const aData: TBytes): TBytes;
var
  lGif, lName: TBytes;
begin
  // Picture.Data for the verification host: a TJvGIFImage becomes the VCL TGIFImage, which needs no JVCL
  if SameText(aClassName, 'TJvGIFImage') and JvGifPayload(aData, lGif) then
  begin
    lName := TEncoding.UTF8.GetBytes('TGIFImage');
    Result := TBytes.Create(Byte(Length(lName))) + lName + lGif;
  end else begin
    lName := TEncoding.UTF8.GetBytes(aClassName);
    Result := TBytes.Create(Byte(Length(lName))) + lName + aData;
  end;
end;

function SaveRgbaPng(aWidth, aHeight: Integer; const aPixels: TPixelBuffer; out aPng: TBytes): Boolean;
var
  lPng: TPngImage;
  lRow: PRGBTriple;
  lHasAlpha: Boolean;
  lPixel: TRGBQuad;
begin
  // aPixels: straight (not premultiplied) colours, alpha in rgbReserved; an opaque picture becomes a 24-bit PNG
  lHasAlpha := False;
  for var k := 0 to High(aPixels) do
    if aPixels[k].rgbReserved <> 255 then
    begin
      lHasAlpha := True;
      Break;
    end;
  if lHasAlpha then
    lPng := TPngImage.CreateBlank(COLOR_RGBALPHA, 8, aWidth, aHeight)
  else
    lPng := TPngImage.CreateBlank(COLOR_RGB, 8, aWidth, aHeight);
  try
    for var y := 0 to aHeight - 1 do
    begin
      lRow := lPng.Scanline[y];
      for var x := 0 to aWidth - 1 do
      begin
        lPixel := aPixels[y * aWidth + x];
        lRow^.rgbtBlue := lPixel.rgbBlue;
        lRow^.rgbtGreen := lPixel.rgbGreen;
        lRow^.rgbtRed := lPixel.rgbRed;
        if lHasAlpha then
          lPng.AlphaScanline[y]^[x] := lPixel.rgbReserved;
        Inc(lRow);
      end;
    end;
    aPng := SavePngToBytes(lPng);
  finally
    lPng.Free;
  end;
  Result := True;
end;

function RenderGraphicOn(aGraphic: TGraphic; aBackground: TColor): TBitmap;
begin
  Result := TBitmap.Create;
  try
    Result.PixelFormat := pf32bit;
    Result.SetSize(aGraphic.Width, aGraphic.Height);
    Result.Canvas.Brush.Color := aBackground;
    Result.Canvas.FillRect(Rect(0, 0, aGraphic.Width, aGraphic.Height));
    Result.Canvas.Draw(0, 0, aGraphic);
  except
    Result.Free;
    raise;
  end;
end;

function RenderedGraphicToPng(aGraphic: TGraphic; out aPng: TBytes; out aDetail: string): Boolean;
var
  lBlack, lWhite: TBitmap;
  lPixels: TPixelBuffer;
  lB, lW: PRGBQuad;
  lPixel: TRGBQuad;
  lDiffR, lDiffG, lDiffB, a: Integer;
begin
  // The picture as the TImage draws it: drawn onto black and onto white, a pixel that differs is (partly)
  // transparent. A bitmap's transparent colour and the opaque pixels of a JPEG come out exactly.
  aPng := nil;
  aDetail := '';
  lBlack := RenderGraphicOn(aGraphic, clBlack);
  try
    lWhite := RenderGraphicOn(aGraphic, clWhite);
    try
      SetLength(lPixels, aGraphic.Width * aGraphic.Height);
      for var y := 0 to aGraphic.Height - 1 do
      begin
        lB := lBlack.ScanLine[y];
        lW := lWhite.ScanLine[y];
        for var x := 0 to aGraphic.Width - 1 do
        begin
          lPixel := Default(TRGBQuad);
          if (lB.rgbRed = lW.rgbRed) and (lB.rgbGreen = lW.rgbGreen) and (lB.rgbBlue = lW.rgbBlue) then
          begin
            lPixel := lB^;
            lPixel.rgbReserved := 255;
          end else begin
            lDiffR := lW.rgbRed - lB.rgbRed;
            lDiffG := lW.rgbGreen - lB.rgbGreen;
            lDiffB := lW.rgbBlue - lB.rgbBlue;
            if (Min(Min(lDiffR, lDiffG), lDiffB) < 0) or (Max(Max(lDiffR, lDiffG), lDiffB) -
              Min(Min(lDiffR, lDiffG), lDiffB) > 2) then
              Exit(FailWith(aDetail, Format('the transparency of pixel (%d,%d) cannot be derived', [x, y])));
            a := 255 - Round((lDiffR + lDiffG + lDiffB) / 3);
            if a > 0 then
            begin
              lPixel.rgbRed := Min(255, Round(lB.rgbRed * 255 / a));
              lPixel.rgbGreen := Min(255, Round(lB.rgbGreen * 255 / a));
              lPixel.rgbBlue := Min(255, Round(lB.rgbBlue * 255 / a));
              lPixel.rgbReserved := a;
            end;
          end;
          lPixels[y * aGraphic.Width + x] := lPixel;
          Inc(lB);
          Inc(lW);
        end;
      end;
    finally
      lWhite.Free;
    end;
  finally
    lBlack.Free;
  end;
  Result := SaveRgbaPng(aGraphic.Width, aGraphic.Height, lPixels, aPng);
end;

function PngHasChunk(const aPng: TBytes; const aChunkType: AnsiString): Boolean;
var
  lPos, lLength: Integer;
begin
  // walks the chunk list after the 8-byte signature: length (big endian), type, data, CRC
  lPos := 8;
  while lPos + 8 <= Length(aPng) do
  begin
    lLength := (aPng[lPos] shl 24) or (aPng[lPos + 1] shl 16) or (aPng[lPos + 2] shl 8) or aPng[lPos + 3];
    if (aPng[lPos + 4] = Ord(aChunkType[1])) and (aPng[lPos + 5] = Ord(aChunkType[2])) and
      (aPng[lPos + 6] = Ord(aChunkType[3])) and (aPng[lPos + 7] = Ord(aChunkType[4])) then
      Exit(True);
    if (lLength < 0) or (lLength > Length(aPng)) then
      Break;
    Inc(lPos, 12 + lLength);
  end;
  Result := False;
end;

function GammaPngToPng(aPng: TPngImage; out aPngBytes: TBytes; out aDetail: string): Boolean;
var
  lPixels: TPixelBuffer;
  lRow: PRGBTriple;
  lPixel: TRGBQuad;
  lHasAlpha: Boolean;
begin
  // TPngImage applies a gAMA chunk while decoding, WIC (the image collection) ignores it: the collection gets the
  // decoded pixels, which are the colours the TImage shows. Other colour types go through the rendering.
  if (aPng.Header.BitDepth <> 8) or not (aPng.Header.ColorType in [COLOR_RGB, COLOR_RGBALPHA]) then
    Exit(RenderedGraphicToPng(aPng, aPngBytes, aDetail));
  aDetail := '';
  lHasAlpha := aPng.Header.ColorType = COLOR_RGBALPHA;
  SetLength(lPixels, aPng.Width * aPng.Height);
  for var y := 0 to aPng.Height - 1 do
  begin
    lRow := aPng.Scanline[y];
    for var x := 0 to aPng.Width - 1 do
    begin
      lPixel.rgbBlue := lRow^.rgbtBlue;
      lPixel.rgbGreen := lRow^.rgbtGreen;
      lPixel.rgbRed := lRow^.rgbtRed;
      if lHasAlpha then
        lPixel.rgbReserved := aPng.AlphaScanline[y]^[x]
      else
        lPixel.rgbReserved := 255;
      lPixels[y * aPng.Width + x] := lPixel;
      Inc(lRow);
    end;
  end;
  Result := SaveRgbaPng(aPng.Width, aPng.Height, lPixels, aPngBytes);
end;

function GifToPng(aGif: TGIFImage; aTransparent: Boolean; out aPng: TBytes; out aDetail: string): Boolean;
var
  lFrame: TGIFFrame;
  lMap: TGIFColorMap;
  lPixels: TPixelBuffer;
  lTransIndex, lIndex: Integer;
  lColor: TColor;
  lPixel: TRGBQuad;
begin
  // Mirrors TJvGIFFrame.Draw (JvGIF.pas): the first frame in its palette colours; with TImage.Transparent the
  // pixels of the transparent index are left out (JVCL makes that colour unique in the palette first).
  aPng := nil;
  aDetail := '';
  lFrame := aGif.Images[0];
  if (lFrame.Left <> 0) or (lFrame.Top <> 0) or (lFrame.Width <> aGif.Width) or (lFrame.Height <> aGif.Height) then
    Exit(FailWith(aDetail, Format('the GIF frame (%d,%d %dx%d) does not cover the %dx%d picture', [lFrame.Left,
      lFrame.Top, lFrame.Width, lFrame.Height, aGif.Width, aGif.Height])));
  lMap := lFrame.ActiveColorMap;
  if lMap = nil then
    Exit(FailWith(aDetail, 'the GIF has no colour map'));
  lTransIndex := -1;
  if aTransparent and lFrame.Transparent and (lFrame.GraphicControlExtension <> nil) then
    lTransIndex := lFrame.GraphicControlExtension.TransparentColorIndex;
  SetLength(lPixels, lFrame.Width * lFrame.Height);
  for var y := 0 to lFrame.Height - 1 do
    for var x := 0 to lFrame.Width - 1 do
    begin
      lIndex := lFrame.Pixels[x, y];
      lPixel := Default(TRGBQuad);
      if lIndex <> lTransIndex then
      begin
        if lIndex >= lMap.Count then
          Exit(FailWith(aDetail, Format('pixel (%d,%d) uses colour %d of a %d-colour palette', [x, y, lIndex,
            lMap.Count])));
        lColor := lMap.Colors[lIndex];
        lPixel.rgbRed := GetRValue(lColor);
        lPixel.rgbGreen := GetGValue(lColor);
        lPixel.rgbBlue := GetBValue(lColor);
        lPixel.rgbReserved := 255;
      end;
      lPixels[y * lFrame.Width + x] := lPixel;
    end;
  Result := SaveRgbaPng(lFrame.Width, lFrame.Height, lPixels, aPng);
end;

function PngHasVisiblePixel(const aPng: TBytes): Boolean;

  // a palette or colour-key (tRNS) PNG: a pixel is visible when drawing changes black or white
  function DrawsAnything(aPng: TPngImage): Boolean;
  var
    lBlack, lWhite: TBitmap;
  begin
    lBlack := TBitmap.Create;
    lWhite := TBitmap.Create;
    try
      for var lBitmap in [lBlack, lWhite] do
      begin
        lBitmap.PixelFormat := pf24bit;
        lBitmap.SetSize(aPng.Width, aPng.Height);
      end;
      lBlack.Canvas.Brush.Color := clBlack;
      lBlack.Canvas.FillRect(Rect(0, 0, aPng.Width, aPng.Height));
      lWhite.Canvas.Brush.Color := clWhite;
      lWhite.Canvas.FillRect(Rect(0, 0, aPng.Width, aPng.Height));
      lBlack.Canvas.Draw(0, 0, aPng);
      lWhite.Canvas.Draw(0, 0, aPng);
      for var y := 0 to aPng.Height - 1 do
        for var x := 0 to aPng.Width - 1 do
          if (ColorToRGB(lBlack.Canvas.Pixels[x, y]) <> clBlack) or
            (ColorToRGB(lWhite.Canvas.Pixels[x, y]) <> clWhite) then
            Exit(True);
      Result := False;
    finally
      lWhite.Free;
      lBlack.Free;
    end;
  end;

var
  lPng: TPngImage;
  lStream: TBytesStream;
begin
  // a pixel with alpha above 0; without alpha channel, a PNG without tRNS transparency is fully opaque
  lPng := TPngImage.Create;
  lStream := TBytesStream.Create(aPng);
  try
    lPng.LoadFromStream(lStream);
    if (lPng.Width = 0) or (lPng.Height = 0) then
      Exit(False);
    if not (lPng.Header.ColorType in [COLOR_RGBALPHA, COLOR_GRAYSCALEALPHA]) then
      Exit((lPng.TransparencyMode = ptmNone) or DrawsAnything(lPng));
    for var y := 0 to lPng.Height - 1 do
      for var x := 0 to lPng.Width - 1 do
        if lPng.AlphaScanline[y]^[x] > 0 then
          Exit(True);
    Result := False;
  finally
    lStream.Free;
    lPng.Free;
  end;
end;

function IsImageVerifyExcluded(const aName: string): Boolean;
begin
  // events and references to other components cannot be read into the verification host; Visible would hide it
  Result := (StartsText('On', aName) and (Length(aName) > 2) and CharInSet(aName[3], ['A' .. 'Z'])) or
    SameText(aName, 'PopupMenu') or SameText(aName, 'CustomHint') or StartsText('Touch.', aName) or
    SameText(aName, 'Visible');
end;

function ImagePropertySupported(const aName: string): Boolean;
var
  lSegment: string;
  lDotPos: Integer;
begin
  if ArrayContainsText(cImageMappedProps, aName) or ArrayContainsText(cImageDefinedProps, aName) then
    Exit(True);
  lSegment := aName;
  lDotPos := Pos('.', lSegment);
  if lDotPos > 0 then
    lSegment := Copy(lSegment, 1, lDotPos - 1);
  Result := GetPropInfo(TVirtualImage, lSegment) <> nil;
end;

function ImageHeaderLine(const aHeader, aNewClassName: string): string;
var
  lColonPos, lPos: Integer;
begin
  // "  object imgLogo: TImage [2]" -> "  object imgLogo: TVirtualImage [2]"
  lColonPos := Pos(':', aHeader);
  lPos := lColonPos + 1;
  while (lPos <= Length(aHeader)) and CharInSet(aHeader[lPos], [' ', #9]) do
    Inc(lPos);
  while (lPos <= Length(aHeader)) and IsIdentChar(aHeader[lPos]) do
    Inc(lPos);
  Result := Copy(aHeader, 1, lColonPos) + ' ' + aNewClassName + Copy(aHeader, lPos, MaxInt);
end;

function BuildImageBlock(aCandidate: TCandidate; const aGroups: TArray<TDfmPropGroup>; aMode: TImageBlockMode;
  const aCollectionName, aLineBreak: string): string;
var
  sb, lBody: TStringBuilder;
  lDoc: TDfmDocument;
  lObj: TDfmObjectInfo;
  lIndent, lOwnIndent: string;
  lHasWidth, lHasHeight: Boolean;
begin
  lDoc := aCandidate.fDoc;
  lObj := aCandidate.fObj;
  if aMode = ibmDfm then
    lIndent := lObj.Indent
  else
    lIndent := '  ';
  lOwnIndent := lIndent + '  ';
  lHasWidth := False;
  lHasHeight := False;
  sb := TStringBuilder.Create;
  lBody := TStringBuilder.Create;
  try
    for var lGroup in aGroups do
    begin
      if (aMode <> ibmDfm) and IsImageVerifyExcluded(lGroup.Name) then
        Continue;
      // verification places the control at the origin of a host of its size, so the picture is always on screen
      if (aMode <> ibmDfm) and (SameText(lGroup.Name, 'Left') or SameText(lGroup.Name, 'Top') or
        SameText(lGroup.Name, 'ExplicitLeft') or SameText(lGroup.Name, 'ExplicitTop')) then
        Continue;
      if aMode = ibmVerifyOriginal then
      begin
        if SameText(lGroup.Name, 'Picture.Data') then
          lBody.Append(DfmBinaryProperty('Picture.Data', VerifyPictureData(aCandidate.fPictureClass,
            aCandidate.fPictureData), lOwnIndent, aLineBreak))
        else
          for var i := lGroup.FirstLine to lGroup.LastLine do
            lBody.Append(lOwnIndent).Append(TrimLeft(lDoc.Lines[i])).Append(aLineBreak);
        Continue;
      end;
      if SameText(lGroup.Name, 'Picture.Data') then
      begin
        // the picture becomes an item of the form's collection, drawn at its own size
        lBody.Append(lOwnIndent).Append('ImageCollection = ').Append(aCollectionName).Append(aLineBreak);
        lBody.Append(lOwnIndent).Append('ImageWidth = ').Append(aCandidate.fPictureSize.X).Append(aLineBreak);
        lBody.Append(lOwnIndent).Append('ImageHeight = ').Append(aCandidate.fPictureSize.Y).Append(aLineBreak);
        lBody.Append(lOwnIndent).Append('ImageIndex = ').Append(aCandidate.fItemIndex).Append(aLineBreak);
        lBody.Append(lOwnIndent).Append('ImageName = ').Append(QuotedStr(aCandidate.fItemName)).Append(aLineBreak);
        // TVirtualImage defaults to Proportional, which fits the picture into its rectangle by a computed aspect
        // ratio; an unstretched TImage draws it as it is
        lBody.Append(lOwnIndent).Append('Proportional = False').Append(aLineBreak);
      end else if ArrayContainsText(cImageMappedProps, lGroup.Name) then
        Continue
      else if SameText(lGroup.Name, 'Width') then
      begin
        lHasWidth := True;
        lBody.Append(lOwnIndent).Append('Width = ').Append(aCandidate.fNewWidth).Append(aLineBreak);
      end else if SameText(lGroup.Name, 'Height') then
      begin
        lHasHeight := True;
        lBody.Append(lOwnIndent).Append('Height = ').Append(aCandidate.fNewHeight).Append(aLineBreak);
      end else
        for var i := lGroup.FirstLine to lGroup.LastLine do
          if aMode = ibmDfm then
            lBody.Append(lDoc.Lines[i]).Append(aLineBreak)
          else
            lBody.Append(lOwnIndent).Append(TrimLeft(lDoc.Lines[i])).Append(aLineBreak);
    end;

    if aMode = ibmDfm then
      sb.Append(ImageHeaderLine(lDoc.Lines[lObj.HeaderLine], 'TVirtualImage')).Append(aLineBreak)
    else if aMode = ibmVerifyNew then
      sb.Append(lIndent).Append('object ').Append(lObj.Name).Append(': TVirtualImage').Append(aLineBreak)
    else
      sb.Append(lIndent).Append('object ').Append(lObj.Name).Append(': TImage').Append(aLineBreak);
    if aMode <> ibmDfm then
      sb.Append(lOwnIndent).Append('Left = 0').Append(aLineBreak).Append(lOwnIndent).Append('Top = 0')
        .Append(aLineBreak);
    // a size the TImage did not store (its default 105) is written when it changes
    if aMode <> ibmVerifyOriginal then
    begin
      if not lHasWidth and (aCandidate.fNewWidth <> 105) then
        sb.Append(lOwnIndent).Append('Width = ').Append(aCandidate.fNewWidth).Append(aLineBreak);
      if not lHasHeight and (aCandidate.fNewHeight <> 105) then
        sb.Append(lOwnIndent).Append('Height = ').Append(aCandidate.fNewHeight).Append(aLineBreak);
    end;
    sb.Append(lBody.ToString);
    sb.Append(lIndent).Append('end').Append(aLineBreak);
    Result := sb.ToString;
  finally
    lBody.Free;
    sb.Free;
  end;
end;

function BuildImageCollectionBlock(const aName: string; const aItemNames: TArray<string>; const aPngs: TArray<TBytes>;
  aDesignInfo: Integer; const aIndent: string; out aBlock, aError: string): Boolean;
var
  lRoot: TConverterRoot;
  lCollection: TImageCollection;
  lStream: TBytesStream;
  lGenerated, lLineText: string;
  lDoc: TDfmDocument;
  lChild: TDfmObjectInfo;
  sb: TStringBuilder;
begin
  // the collection is streamed by the VCL, as for image lists and glyphs
  aBlock := '';
  aError := '';
  lRoot := TConverterRoot.Create(nil);
  try
    lRoot.Name := 'ImageListConverterRoot';
    lCollection := TImageCollection.Create(lRoot);
    lCollection.Name := aName;
    lCollection.DesignInfo := aDesignInfo;
    for var i := 0 to High(aPngs) do
    begin
      lStream := TBytesStream.Create(aPngs[i]);
      try
        lCollection.Add(aItemNames[i], lStream);
      finally
        lStream.Free;
      end;
    end;
    lGenerated := StreamToDfmText(lRoot);
  finally
    lRoot.Free;
  end;
  lDoc := TDfmDocument.Create('(generated)');
  sb := TStringBuilder.Create;
  try
    if not lDoc.ParseText(lGenerated) then
      Exit(FailWith(aError, 'generated DFM text could not be parsed: ' + lDoc.ParseError));
    lChild := lDoc.FindObject(aName);
    if (lChild = nil) or (lChild.Parent <> lDoc.Root) then
      Exit(FailWith(aError, 'generated DFM text misses ' + aName));
    for var i := lChild.HeaderLine to lChild.EndLine do
    begin
      lLineText := lDoc.Lines[i];
      if StartsStr(lChild.Indent, lLineText) then
        lLineText := Copy(lLineText, Length(lChild.Indent) + 1, MaxInt);
      sb.Append(aIndent).Append(lLineText).Append(#13#10);
    end;
    aBlock := sb.ToString;
  finally
    sb.Free;
    lDoc.Free;
  end;
  Result := True;
end;

function RenderImageHost(const aBlocks: string; aWidth, aHeight: Integer; aBackground: TColor): TBitmap;
var
  lForm: TForm;
  lInput: TBytesStream;
  lBinary: TMemoryStream;
  lReader: TReader;
begin
  // reads the blocks onto a hidden borderless form and paints it with the VCL, image controls included
  lForm := TForm.CreateNew(nil);
  try
    lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(
      'object ImageListConverterHost: TForm'#13#10'  Left = 0'#13#10'  Top = 0'#13#10'  BorderStyle = bsNone'#13#10 +
      Format('  ClientWidth = %d'#13#10'  ClientHeight = %d'#13#10'  Color = %s'#13#10, [aWidth, aHeight,
      ColorToString(aBackground)]) + '  Scaled = False'#13#10 + aBlocks + 'end'#13#10));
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
    lForm.HandleNeeded;
    Result := TBitmap.Create;
    try
      Result.PixelFormat := pf32bit;
      Result.SetSize(aWidth, aHeight);
      lForm.PaintTo(Result.Canvas, 0, 0);
    except
      Result.Free;
      raise;
    end;
  finally
    lForm.Free;
  end;
end;

function CompareHostBitmaps(aExpected, aActual: TBitmap; out aText: string): Integer;
var
  lExpected, lActual: PRGBQuad;
  lDiff: Integer;
begin
  Result := 0;
  aText := '';
  for var y := 0 to aExpected.Height - 1 do
  begin
    lExpected := aExpected.ScanLine[y];
    lActual := aActual.ScanLine[y];
    for var x := 0 to aExpected.Width - 1 do
    begin
      lDiff := Max(Max(Abs(lExpected.rgbRed - lActual.rgbRed), Abs(lExpected.rgbGreen - lActual.rgbGreen)),
        Abs(lExpected.rgbBlue - lActual.rgbBlue));
      if lDiff > Result then
      begin
        Result := lDiff;
        aText := Format('largest difference %d at host pixel (%d,%d): original %d,%d,%d, converted %d,%d,%d', [lDiff,
          x, y, lExpected.rgbRed, lExpected.rgbGreen, lExpected.rgbBlue, lActual.rgbRed, lActual.rgbGreen,
          lActual.rgbBlue]);
      end;
      Inc(lExpected);
      Inc(lActual);
    end;
  end;
end;

function CountPixelsNot(aBitmap: TBitmap; aColor: TColor): Integer;
var
  lPixel: PRGBQuad;
begin
  Result := 0;
  for var y := 0 to aBitmap.Height - 1 do
  begin
    lPixel := aBitmap.ScanLine[y];
    for var x := 0 to aBitmap.Width - 1 do
    begin
      if (lPixel.rgbRed <> GetRValue(aColor)) or (lPixel.rgbGreen <> GetGValue(aColor)) or
        (lPixel.rgbBlue <> GetBValue(aColor)) then
        Inc(Result);
      Inc(lPixel);
    end;
  end;
end;

procedure TConverterAccess.CollectImageCandidate(aDoc: TDfmDocument; aObj: TDfmObjectInfo;
  aResult: TImageListFileResult);
var
  lPictureLine: Integer;
  lFinding: TImageListFinding;
  lCandidate: TCandidate;
  lList: TList<TCandidate>;
  lKey: string;
begin
  lPictureLine := FindOwnPropertyLine(aDoc, aObj, 'Picture.Data');
  if lPictureLine < 0 then
    Exit;
  lFinding := TImageListFinding.Create;
  aResult.Findings.Add(lFinding);
  lFinding.IsImage := True;
  lFinding.ListName := aObj.Name;
  lFinding.ListClass := aObj.ObjClassName;
  lFinding.OwnerName := aDoc.Root.Name;
  lFinding.OwnerClass := aDoc.Root.ObjClassName;
  lFinding.Line := aObj.HeaderLine + 1;
  if not SameText(aObj.ObjClassName, cImageClassName) then
  begin
    lFinding.Status := icsNotConverted;
    lFinding.Details.Add(Format('class %s has a Picture; only TImage pictures are converted', [aObj.ObjClassName]));
    Exit;
  end;
  if SameText(OwnPropertyValue(aDoc, aObj, 'Stretch'), 'True') then
  begin
    lFinding.Status := icsNotConverted;
    lFinding.Details.Add('Stretch = True: the picture already follows the size of the control');
    Exit;
  end;
  lFinding.Status := icsConvertible;
  lCandidate := TCandidate.Create;
  State.fCandidates.Add(lCandidate);
  lCandidate.fIsImage := True;
  for var lForced in fOwner.fOptions.ForceImages do
    if SameText(Trim(lForced), aDoc.Root.Name + '.' + aObj.Name) then
      lCandidate.fForced := True;
  lCandidate.fDoc := aDoc;
  lCandidate.fObj := aObj;
  lCandidate.fFinding := lFinding;
  lCandidate.fFileResult := aResult;
  lCandidate.fOwnerNames.Add(aDoc.Root.Name);
  lCandidate.fPictureLine := lPictureLine;
  for var i := lPictureLine to aObj.EndLine - 1 do
    if EndsStr('}', TrimRight(aDoc.Lines[i])) then
    begin
      lCandidate.fPictureEndLine := i;
      Break;
    end;
  lKey := LowerCase(aObj.Name);
  if not State.fCandidatesByName.TryGetValue(lKey, lList) then
  begin
    lList := TList<TCandidate>.Create;
    State.fCandidatesByName.Add(lKey, lList);
  end;
  lList.Add(lCandidate);
end;

procedure TConverterAccess.CheckProportionalBounds(aCandidate: TCandidate; aPictureWidth, aPictureHeight: Integer);
var
  lFinding: TImageListFinding;
  lWhere, lAlign, lAnchors: string;
  lMax: Integer;
begin
  // TImage shrinks a Proportional picture once the control is smaller than the picture; the converted control
  // (Proportional = False) would crop it. The picture fits now, so the control must keep its size: no Align, no
  // opposing anchors, no constraint below the picture. Code that changes the bounds is checked per occurrence.
  lFinding := aCandidate.fFinding;
  lWhere := Format('%s(%d): %s', [aCandidate.fDoc.FileName, aCandidate.fObj.HeaderLine + 1, aCandidate.fObj.Name]);
  lAlign := OwnPropertyValue(aCandidate.fDoc, aCandidate.fObj, 'Align');
  if (lAlign <> '') and not SameText(lAlign, 'alNone') then
    lFinding.AddSkip(isrProportionalResizable, Format('%s has Proportional with Align = %s', [lWhere, lAlign]));
  lAnchors := LowerCase(OwnPropertyValue(aCandidate.fDoc, aCandidate.fObj, 'Anchors'));
  if ((Pos('akleft', lAnchors) > 0) and (Pos('akright', lAnchors) > 0)) or
    ((Pos('aktop', lAnchors) > 0) and (Pos('akbottom', lAnchors) > 0)) then
    lFinding.AddSkip(isrProportionalResizable, Format('%s has Proportional with Anchors = %s', [lWhere,
      OwnPropertyValue(aCandidate.fDoc, aCandidate.fObj, 'Anchors')]));
  lMax := StrToIntDef(OwnPropertyValue(aCandidate.fDoc, aCandidate.fObj, 'Constraints.MaxWidth'), 0);
  if (lMax > 0) and (lMax < aPictureWidth) then
    lFinding.AddSkip(isrProportionalResizable, Format('%s has Proportional with Constraints.MaxWidth = %d', [lWhere,
      lMax]));
  lMax := StrToIntDef(OwnPropertyValue(aCandidate.fDoc, aCandidate.fObj, 'Constraints.MaxHeight'), 0);
  if (lMax > 0) and (lMax < aPictureHeight) then
    lFinding.AddSkip(isrProportionalResizable, Format('%s has Proportional with Constraints.MaxHeight = %d', [lWhere,
      lMax]));
end;

procedure TConverterAccess.PrepareImagePicture(aCandidate: TCandidate);
var
  lFinding: TImageListFinding;
  lDoc: TDfmDocument;
  lObj: TDfmObjectInfo;
  lGroups: TArray<TDfmPropGroup>;
  lDetail, lWhere, lAlign, lClassName: string;
  lData: TBytes;
  lGraphic: TGraphic;
  lAutoSize, lTransparent, lProportional: Boolean;
  lWidth, lHeight: Integer;
begin
  lFinding := aCandidate.fFinding;
  lDoc := aCandidate.fDoc;
  lObj := aCandidate.fObj;
  lWhere := Format('%s(%d)', [lDoc.FileName, lObj.HeaderLine + 1]);

  // every stored property must be mapped by the conversion or exist on TVirtualImage
  if not OwnPropertyGroups(lDoc, lObj, lGroups, lDetail) then
  begin
    lFinding.AddSkip(isrUnsupportedProperty, lDetail);
    Exit;
  end;
  for var lGroup in lGroups do
    if not ImagePropertySupported(lGroup.Name) then
      lFinding.AddSkip(isrUnsupportedProperty, Format('%s(%d): %s.%s is not a published property of TVirtualImage',
        [lDoc.FileName, lGroup.FirstLine + 1, lObj.Name, lGroup.Name]));

  if (aCandidate.fPictureEndLine < 0) or not ReadDfmBinaryValue(lDoc, aCandidate.fPictureLine,
    aCandidate.fPictureEndLine, lData) or not SplitPictureData(lData, lClassName, aCandidate.fPictureData) then
  begin
    lFinding.AddSkip(isrUnsupportedPicture, Format('%s(%d): Picture.Data of %s cannot be read', [lDoc.FileName,
      aCandidate.fPictureLine + 1, lObj.Name]));
    Exit;
  end;
  aCandidate.fPictureClass := lClassName;
  lFinding.ColorDepth := lClassName;
  if not LoadPictureGraphic(lClassName, aCandidate.fPictureData, lGraphic, lDetail) then
  begin
    lFinding.AddSkip(isrUnsupportedPicture, Format('%s: %s: %s', [lWhere, lObj.Name, lDetail]));
    Exit;
  end;
  try
    if (lGraphic is TGIFImage) and (TGIFImage(lGraphic).Images.Count > 1) then
    begin
      lFinding.AddSkip(isrAnimatedPicture, Format('%s: %s shows a GIF with %d frames', [lWhere, lObj.Name,
        TGIFImage(lGraphic).Images.Count]));
      Exit;
    end;
    aCandidate.fPictureSize := Point(lGraphic.Width, lGraphic.Height);
    lFinding.ImageCount := 1;
    lFinding.ImageWidth := lGraphic.Width;
    lFinding.ImageHeight := lGraphic.Height;

    // the bounds after loading: TImage.AutoSize sets the size to the picture in the dimensions Align leaves free
    lAutoSize := SameText(OwnPropertyValue(lDoc, lObj, 'AutoSize'), 'True');
    lTransparent := SameText(OwnPropertyValue(lDoc, lObj, 'Transparent'), 'True');
    lProportional := SameText(OwnPropertyValue(lDoc, lObj, 'Proportional'), 'True');
    lAlign := OwnPropertyValue(lDoc, lObj, 'Align');
    lWidth := StrToIntDef(OwnPropertyValue(lDoc, lObj, 'Width'), 105);
    lHeight := StrToIntDef(OwnPropertyValue(lDoc, lObj, 'Height'), 105);
    aCandidate.fNewWidth := lWidth;
    aCandidate.fNewHeight := lHeight;
    if lAutoSize then
    begin
      if (lAlign = '') or SameText(lAlign, 'alNone') then
      begin
        aCandidate.fNewWidth := lGraphic.Width;
        aCandidate.fNewHeight := lGraphic.Height;
      end else if SameText(lAlign, 'alTop') or SameText(lAlign, 'alBottom') then
        aCandidate.fNewHeight := lGraphic.Height
      else if SameText(lAlign, 'alLeft') or SameText(lAlign, 'alRight') then
        aCandidate.fNewWidth := lGraphic.Width
      else if not SameText(lAlign, 'alClient') then
        lFinding.AddSkip(isrUnsupportedProperty, Format('%s: %s has AutoSize with Align = %s', [lWhere, lObj.Name,
          lAlign]));
      if aCandidate.fNewWidth <> lWidth then
        lFinding.AddNote(Format('AutoSize: Width %d becomes the picture width %d', [lWidth, aCandidate.fNewWidth]));
      if aCandidate.fNewHeight <> lHeight then
        lFinding.AddNote(Format('AutoSize: Height %d becomes the picture height %d', [lHeight,
          aCandidate.fNewHeight]));
    end;
    if lProportional and ((lGraphic.Width > aCandidate.fNewWidth) or (lGraphic.Height > aCandidate.fNewHeight)) then
      lFinding.AddSkip(isrPictureShrunk, Format('%s: %s shrinks its %dx%d picture to %dx%d (Proportional)', [lWhere,
        lObj.Name, lGraphic.Width, lGraphic.Height, aCandidate.fNewWidth, aCandidate.fNewHeight]))
    else if lProportional then
      CheckProportionalBounds(aCandidate, lGraphic.Width, lGraphic.Height);
    aCandidate.fProportional := lProportional;

    // the PNG the collection stores
    if (lGraphic is TPngImage) and not PngHasChunk(aCandidate.fPictureData, 'gAMA') then
      aCandidate.fPng := Copy(aCandidate.fPictureData)
    else if lGraphic is TPngImage then
    begin
      if not GammaPngToPng(TPngImage(lGraphic), aCandidate.fPng, lDetail) then
        lFinding.AddSkip(isrUnsupportedPicture, Format('%s: %s: %s', [lWhere, lObj.Name, lDetail]));
    end else if lGraphic is TGIFImage then
    begin
      if not GifToPng(TGIFImage(lGraphic), lTransparent, aCandidate.fPng, lDetail) then
        lFinding.AddSkip(isrUnsupportedPicture, Format('%s: %s: %s', [lWhere, lObj.Name, lDetail]));
    end else begin
      // TImage.PictureChanged hands its Transparent to the graphic (a bitmap's colour key, tmAuto: bottom-left)
      lGraphic.Transparent := lTransparent;
      if not RenderedGraphicToPng(lGraphic, aCandidate.fPng, lDetail) then
        lFinding.AddSkip(isrUnsupportedPicture, Format('%s: %s: %s', [lWhere, lObj.Name, lDetail]));
    end;
  finally
    lGraphic.Free;
  end;
end;

procedure TConverterAccess.AnalyseImageCandidate(aCandidate: TCandidate);
var
  lFinding: TImageListFinding;
  lKey, lDetail, lEventName, lExposure: string;
  lUnit: TPasUnitInfo;
  lInherited: TStringList;
  lParts: TArray<string>;
  lResolved: Boolean;
  lOccurrences: TList<TCodeOccurrence>;
begin
  lFinding := aCandidate.fFinding;
  lKey := LowerCase(aCandidate.fObj.Name);

  if aCandidate.fObj.Kind <> dokObject then
    lFinding.AddSkip(isrVisualInheritance, Format('%s(%d): inherited %s overrides the picture of an ancestor; ' +
      'convert the ancestor', [aCandidate.fDoc.FileName, aCandidate.fObj.HeaderLine + 1, aCandidate.fObj.Name]))
  else if State.fInheritedImageObjects.TryGetValue(lKey, lInherited) then
    for var lEntry in lInherited do
    begin
      lParts := lEntry.Split(['|'], 3);
      if InheritanceScopeContains(lParts[0] = 'inline', lParts[1], aCandidate.fDoc.Root.ObjClassName,
        lParts[2], lResolved) then
        lFinding.AddSkip(isrVisualInheritance, Format('%s: inherited %s: TImage (descendant of %s)%s', [lParts[2],
          aCandidate.fObj.Name, aCandidate.fDoc.Root.ObjClassName, IfThen(lResolved, '',
          ' -- class ancestry not resolved in the scanned units')]));
    end;

  PrepareImagePicture(aCandidate);

  lUnit := nil;
  if aCandidate.fFileResult.PasFile = '' then
    lFinding.AddSkip(isrNoUnit, Format('%s: no .pas file next to the DFM', [aCandidate.fDoc.FileName]))
  else if not State.fUnitsByFile.TryGetValue(LowerCase(aCandidate.fFileResult.PasFile), lUnit) then
    lFinding.AddSkip(isrNoUnit, Format('%s: unit could not be scanned', [aCandidate.fFileResult.PasFile]))
  else if lUnit.Tokens = nil then
    lFinding.AddSkip(isrFieldDeclaration, Format('%s: %s is not mentioned in the unit', [lUnit.FileName,
      aCandidate.fObj.Name]))
  else begin
    aCandidate.fFieldTokenIndex := FindFieldDeclaration(aCandidate, lUnit, lDetail, cImageClassName);
    if aCandidate.fFieldTokenIndex < 0 then
      lFinding.AddSkip(isrFieldDeclaration, lDetail);
    if FindClassBody(lUnit, aCandidate.fDoc.Root.ObjClassName, lDetail) < 0 then
      lFinding.AddSkip(isrFieldDeclaration, lDetail);
    // global variables of the owner class count as qualifiers in other units
    for var i := 0 to High(lUnit.Tokens) - 2 do
      if lUnit.IsSymbol(i + 1, ':') and lUnit.IsIdent(i + 2, aCandidate.fDoc.Root.ObjClassName) and
        lUnit.IsSymbol(i + 3, ';') and (lUnit.Tokens[i].Kind = ptkIdent) then
        aCandidate.fOwnerNames.Add(lUnit.Tokens[i].Text);
  end;

  AnalyseImageDfmReferences(aCandidate);

  if State.fOccurrences.TryGetValue(lKey, lOccurrences) then
    for var lOcc in lOccurrences do
      if GlyphOccurrenceApplies(aCandidate, lOcc, lUnit) then
        AnalyseImageOccurrence(aCandidate, lOcc);

  // an event handler may reach the picture through its Sender: TImage(Sender).Picture, Sender as TImage. That
  // holds for an assigned event and for a handler the code calls with the image (FormCreate: SharedClick(imgA)).
  lExposure := '';
  if aCandidate.fObj.HasEventProperty(lEventName) then
    lExposure := Format('%s.%s is assigned', [aCandidate.fObj.Name, lEventName])
  else if aCandidate.fPassedToHandler <> '' then
    lExposure := Format('%s is passed to the event handler %s', [aCandidate.fObj.Name, aCandidate.fPassedToHandler]);
  if lExposure <> '' then
    for var lScanUnit in State.fUnits do
      if (lScanUnit = lUnit) or UnitDeclaresDescendant(lScanUnit, aCandidate.fDoc.Root.ObjClassName) then
        for var lLine in lScanUnit.ImageCasts do
          AddGlyphCodeSkip(aCandidate, isrEventSenderCast, Format('%s(%d): cast to TImage; %s', [lScanUnit.FileName,
            lLine, lExposure]));
end;

procedure TConverterAccess.AnalyseImageDfmReferences(aCandidate: TCandidate);
var
  lFinding: TImageListFinding;
  lIsLocal, lIsQualified: Boolean;
  lClass: TClass;
  lVia, lDetail, lWhere: string;
  lDotPos: Integer;
begin
  // a property of another component that holds the image must accept a TVirtualImage
  lFinding := aCandidate.fFinding;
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
          lIsQualified := aCandidate.fOwnerNames.IndexOf(Copy(lProp.Value, 1, lDotPos - 1)) >= 0;
        if not (lIsLocal or lIsQualified) then
          Continue;
        lWhere := Format('%s(%d): %s.%s = %s', [lDoc.FileName, lProp.Line + 1, lObj.Name, lProp.Path, lProp.Value]);
        if lProp.InCollectionItem then
        begin
          lFinding.AddSkip(isrUnknownReference, lWhere + ' (collection item property; needs manual review)');
          Continue;
        end;
        lClass := ResolveClassForRef(lObj.ObjClassName, lVia);
        if lClass = nil then
        begin
          lDetail := Format('class %s is not a known VCL class', [lObj.ObjClassName]);
          if fOwner.fOptions.AllowUnknownRefs then
            lFinding.AddNote('unknown reference allowed by --allow-unknown-refs: ' + lWhere + ' -- ' + lDetail)
          else
            lFinding.AddSkip(isrUnknownReference, lWhere + ' -- ' + lDetail);
          Continue;
        end;
        case CheckPropertyOnClass(lClass, lProp.Path, lDetail, TVirtualImage) of
          ircCompatible:
            lFinding.AddNote(lWhere + ' -- ' + lDetail);
          ircStrict:
            lFinding.AddSkip(isrUnknownReference, lWhere + ' -- ' + lDetail + ', which a TVirtualImage is not');
          ircUnknown:
            if fOwner.fOptions.AllowUnknownRefs then
              lFinding.AddNote('unknown reference allowed by --allow-unknown-refs: ' + lWhere + ' -- ' + lDetail)
            else
              lFinding.AddSkip(isrUnknownReference, lWhere + ' -- ' + lDetail);
        end;
      end;
  end;
end;

procedure TConverterAccess.AnalyseImageOccurrence(aCandidate: TCandidate; const aOcc: TCodeOccurrence);
var
  lUnit: TPasUnitInfo;
  lIndex, lStart, lBack, lDepth, lScan: Integer;
  lWhere, lMember, lRoutine, lTarget: string;
  lFinding: TImageListFinding;
begin
  lUnit := aOcc.UnitInfo;
  lIndex := aOcc.TokenIndex;
  lFinding := aCandidate.fFinding;
  lWhere := Format('%s(%d)', [lUnit.FileName, lUnit.Tokens[lIndex].Line]);

  // declarations (fields, variables, parameters) are not uses
  if lUnit.IsSymbol(lIndex + 1, ':') then
    Exit;

  // the expression starts at the qualifier chain: Form1.imgLogo, GetForm().imgLogo, Forms[i].imgLogo
  lStart := lIndex;
  while lUnit.IsSymbol(lStart - 1, '.') and (lStart >= 2) do
  begin
    lScan := lStart - 2;
    if lUnit.IsSymbol(lScan, ')') or lUnit.IsSymbol(lScan, ']') then
    begin
      lDepth := 0;
      while lScan >= 0 do
      begin
        if lUnit.IsSymbol(lScan, ')') or lUnit.IsSymbol(lScan, ']') then
          Inc(lDepth)
        else if lUnit.IsSymbol(lScan, '(') or lUnit.IsSymbol(lScan, '[') then
        begin
          Dec(lDepth);
          if lDepth = 0 then
            Break;
        end;
        Dec(lScan);
      end;
      if lScan < 0 then
        Break;
      if (lScan >= 1) and (lUnit.Tokens[lScan - 1].Kind = ptkIdent) then
        Dec(lScan);
    end else if lUnit.Tokens[lScan].Kind <> ptkIdent then
      Break;
    lStart := lScan;
  end;

  lBack := lStart - 1;
  while (lBack >= 0) and (lStart - lBack < 32) do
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
    if not ArrayContainsText(cImageHarmlessMembers, lMember) then
      AddGlyphCodeSkip(aCandidate, isrImageInCode, Format('%s: %s.%s', [lWhere, aCandidate.fObj.Name, lMember]))
    else if aCandidate.fProportional and ArrayContainsText(cImageBoundsMembers, lMember) then
      AddGlyphCodeSkip(aCandidate, isrProportionalResizable, Format('%s: %s.%s may make the Proportional image ' +
        'smaller than its picture', [lWhere, aCandidate.fObj.Name, lMember]));
    Exit;
  end;

  if lUnit.IsSymbol(lIndex + 1, ':=') then
  begin
    AddGlyphCodeSkip(aCandidate, isrImageInCode, Format('%s: %s is reassigned', [lWhere, aCandidate.fObj.Name]));
    Exit;
  end;

  if lUnit.IsSymbol(lStart - 1, ':=') then
  begin
    lTarget := '';
    if (lStart >= 2) and (lUnit.Tokens[lStart - 2].Kind = ptkIdent) then
      lTarget := lUnit.TokenText(lStart - 2);
    AddGlyphCodeSkip(aCandidate, isrImageInCode, Format('%s: %s := %s', [lWhere, IfThen(lTarget = '', '...',
      lTarget), aCandidate.fObj.Name]));
    Exit;
  end;

  if lUnit.IsSymbol(lStart - 1, '(') or lUnit.IsSymbol(lStart - 1, ',') or lUnit.IsSymbol(lStart - 1, '[') then
  begin
    lRoutine := '';
    lDepth := 0;
    lScan := lStart - 1;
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
      lRoutine := lUnit.TokenText(lScan - 1);
    if SameText(lRoutine, 'Assigned') or SameText(lRoutine, 'FreeAndNil') then
      Exit;
    // imgLogoClick(imgLogo): the handler gets the image as Sender, as for an assigned event; the TImage cast
    // check of AnalyseImageCandidate covers it
    if (lRoutine <> '') and IsFormEventHandler(aCandidate, lRoutine) then
    begin
      lFinding.AddNote(Format('%s: %s passed to the event handler %s', [lWhere, aCandidate.fObj.Name, lRoutine]));
      aCandidate.fPassedToHandler := lRoutine;
      Exit;
    end;
    AddGlyphCodeSkip(aCandidate, isrImageInCode, Format('%s: %s passed to %s', [lWhere, aCandidate.fObj.Name,
      IfThen(lRoutine = '', 'an expression', lRoutine)]));
  end;
end;

function TConverterAccess.VerifyImage(aCandidate: TCandidate; const aCollectionBlock,
  aCollectionName: string): Boolean;
const
  cBackgrounds: array [0 .. 1] of TColor = (clBlack, clWhite);
var
  lFinding: TImageListFinding;
  lGroups: TArray<TDfmPropGroup>;
  lOriginal, lConverted, lDetail, lDiffText: string;
  lWidth, lHeight, lDiff, lMaxDiff: Integer;
  lOld, lNew: TBitmap;
  lVisible: Boolean;
begin
  // the original TImage (a TJvGIFImage read as TGIFImage) and the converted TVirtualImage with its collection, both
  // loaded through the streaming system onto a host painted black and white, must look the same
  Result := False;
  lFinding := aCandidate.fFinding;
  if not OwnPropertyGroups(aCandidate.fDoc, aCandidate.fObj, lGroups, lDetail) then
  begin
    lFinding.MarkError(lDetail);
    Exit;
  end;
  lOriginal := BuildImageBlock(aCandidate, lGroups, ibmVerifyOriginal, aCollectionName, #13#10);
  lConverted := aCollectionBlock + BuildImageBlock(aCandidate, lGroups, ibmVerifyNew, aCollectionName, #13#10);
  // the host is as large as the control after loading, which sits at its origin (Left = 0, Top = 0): an aligned
  // control gets its stored size, and a position outside the form cannot hide the picture
  lWidth := Max(1, aCandidate.fNewWidth);
  lHeight := Max(1, aCandidate.fNewHeight);
  lMaxDiff := 0;
  lDiffText := '';
  lVisible := False;
  for var lBackground in cBackgrounds do
  begin
    lOld := RenderImageHost(lOriginal, lWidth, lHeight, lBackground);
    try
      lNew := RenderImageHost(lConverted, lWidth, lHeight, lBackground);
      try
        lDiff := CompareHostBitmaps(lOld, lNew, lDetail);
        if lDiff > lMaxDiff then
        begin
          lMaxDiff := lDiff;
          lDiffText := Format('on %s: %s', [ColorToString(lBackground), lDetail]);
        end;
        if CountPixelsNot(lOld, lBackground) > 0 then
          lVisible := True;
      finally
        lNew.Free;
      end;
    finally
      lOld.Free;
    end;
  end;
  lFinding.MaxPixelDiff := lMaxDiff;
  lFinding.VerificationPath := 'TImage and TVirtualImage painted on black and on white';
  if lMaxDiff > cMaxRoundingDiff then
  begin
    lFinding.Details.Add(lDiffText);
    lFinding.MarkError(Format('the converted image renders differently (max channel difference %d, allowed %d)',
      [lMaxDiff, cMaxRoundingDiff]));
    Exit;
  end;
  if lDiffText <> '' then
    lFinding.AddNote(lDiffText);
  if not lVisible and PngHasVisiblePixel(aCandidate.fPng) then
  begin
    lFinding.MarkError('the original TImage paints nothing on the verification host although its picture has ' +
      'visible pixels; nothing was compared');
    Exit;
  end;
  if not lVisible then
    lFinding.AddNote('the picture is fully transparent');
  Result := True;
end;

function TConverterAccess.EditImagePasText(aUnit: TPasUnitInfo; const aText, aClassName, aCollectionName: string;
  aCandidates: TList<TCandidate>; const aLineBreak: string; out aNewText, aError: string): Boolean;
var
  lEdits: TList<TTextEdit>;
  lEdit: TTextEdit;
  lTokens: TArray<TPasToken>;
  lBody, lLineStart, lHeaderStart, lTypeIndex: Integer;
  lIndent: string;
begin
  Result := False;
  aNewText := '';
  aError := '';
  lTokens := aUnit.Tokens;
  lBody := FindClassBody(aUnit, aClassName, aError);
  if lBody < 0 then
    Exit;
  // the collection field goes before the first member, as for glyph lists
  lLineStart := LineStartAt(aText, lTokens[lBody].Pos);
  lIndent := Copy(aText, lLineStart, lTokens[lBody].Pos - lLineStart);
  if Trim(lIndent) <> '' then
  begin
    aError := Format('%s(%d): the first member of %s does not start its own line', [aUnit.FileName,
      lTokens[lBody].Line, aClassName]);
    Exit;
  end;
  if aUnit.IsIdent(lBody, 'private') or aUnit.IsIdent(lBody, 'protected') or aUnit.IsIdent(lBody, 'public') or
    aUnit.IsIdent(lBody, 'published') or aUnit.IsIdent(lBody, 'strict') or aUnit.IsIdent(lBody, 'end') then
  begin
    lHeaderStart := LineStartAt(aText, lTokens[lBody - 1].Pos);
    lIndent := LeadingWhitespace(Copy(aText, lHeaderStart, lTokens[lBody - 1].Pos - lHeaderStart)) + '  ';
  end;
  lEdits := TList<TTextEdit>.Create;
  try
    lEdit.Pos := lLineStart;
    lEdit.DeleteLen := 0;
    lEdit.Text := lIndent + aCollectionName + ': TImageCollection;' + aLineBreak;
    lEdits.Add(lEdit);
    // imgLogo: TImage; -> imgLogo: TVirtualImage; (also a qualified Vcl.ExtCtrls.TImage)
    for var lCandidate in aCandidates do
    begin
      if lCandidate.fFieldTokenIndex < 0 then
      begin
        aError := 'field declaration index missing for ' + lCandidate.fObj.Name;
        Exit;
      end;
      lTypeIndex := lCandidate.fFieldTokenIndex + 2;
      while aUnit.IsSymbol(lTypeIndex + 1, '.') do
        Inc(lTypeIndex, 2);
      lEdit.Pos := lTokens[lCandidate.fFieldTokenIndex + 2].Pos;
      lEdit.DeleteLen := lTokens[lTypeIndex].Pos + lTokens[lTypeIndex].Len - lEdit.Pos;
      lEdit.Text := 'TVirtualImage';
      lEdits.Add(lEdit);
    end;
    if not AddUsesEdit(aUnit, aText, aLineBreak, lEdits, cImageRequiredUnits, aError) then
      Exit;
    aNewText := ApplyTextEdits(aText, lEdits);
    Result := True;
  finally
    lEdits.Free;
  end;
end;

procedure TConverterAccess.ConvertImageDocument(aDoc: TDfmDocument; aFileResult: TImageListFileResult;
  aCandidates: TList<TCandidate>);
var
  lUnit: TPasUnitInfo;
  lPasContent: TTextFileContent;
  lError, lNewDfm, lNewPas, lCollectionName, lCollectionBlock, lLineBreak, lBlock: string;
  lUsedNames: TStringList;
  lItemNames: TList<string>;
  lPngs: TList<TBytes>;
  lGroups: TArray<TDfmPropGroup>;
  lEdits: TDictionary<Integer, TLineEdit>;
  lOrdered: TList<TCandidate>;
  lFailed: Boolean;

  procedure FailAll(const aMessage: string);
  begin
    aFileResult.Status := ifsError;
    aFileResult.ErrorMessage := aMessage;
    for var c in aCandidates do
      if c.fFinding.Status = icsConvertible then
        c.fFinding.MarkError('file not converted: ' + aMessage);
  end;

begin
  if aFileResult.Status in [ifsWouldChange, ifsWritten, ifsError] then
  begin
    for var c in aCandidates do
      c.fFinding.AddSkip(isrImageConversionPending, Format('%s: the image lists or glyphs of this file change in ' +
        'this run', [aDoc.FileName]));
    Exit;
  end;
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
  lLineBreak := aDoc.Content.LineBreak;
  lUsedNames := TStringList.Create;
  lItemNames := TList<string>.Create;
  lPngs := TList<TBytes>.Create;
  lEdits := TDictionary<Integer, TLineEdit>.Create;
  lOrdered := TList<TCandidate>.Create;
  try
    lUsedNames.CaseSensitive := False;
    lCollectionName := UniqueComponentName(lUnit, aDoc.Root.Name + cImageCollectionSuffix, lUsedNames);
    // DFM order; an identical picture is stored once, under the name of its first image
    lOrdered.AddRange(aCandidates);
    lOrdered.Sort(TComparer<TCandidate>.Construct(
      function(const aLeft, aRight: TCandidate): Integer
      begin
        Result := CompareValue(aLeft.fObj.HeaderLine, aRight.fObj.HeaderLine);
      end));
    for var c in lOrdered do
    begin
      c.fItemIndex := -1;
      for var i := 0 to lPngs.Count - 1 do
        if BytesEqual(lPngs[i], c.fPng) then
        begin
          c.fItemIndex := i;
          c.fItemName := lItemNames[i];
          Break;
        end;
      if c.fItemIndex < 0 then
      begin
        c.fItemIndex := lPngs.Count;
        c.fItemName := c.fObj.Name;
        lPngs.Add(c.fPng);
        lItemNames.Add(c.fObj.Name);
      end;
      c.fFinding.CollectionName := lCollectionName;
      c.fFinding.TargetListName := c.fItemName;
    end;

    lFailed := False;
    try
      if not BuildImageCollectionBlock(lCollectionName, lItemNames.ToArray, lPngs.ToArray,
        MakeLong(Word(cImageCollectionLeft), Word(cImageCollectionTop)), aDoc.Root.Indent + '  ', lCollectionBlock,
        lError) then
      begin
        FailAll(lError);
        Exit;
      end;
      for var c in lOrdered do
      begin
        try
          if not VerifyImage(c, lCollectionBlock, lCollectionName) then
            lFailed := True;
        except
          on e: Exception do
          begin
            c.fFinding.MarkError('verification failed: ' + e.ClassName + ': ' + e.Message);
            lFailed := True;
          end;
        end;
      end;
      if lFailed then
      begin
        aFileResult.Status := ifsError;
        aFileResult.ErrorMessage := 'at least one image failed verification; nothing is written for this file';
        for var c in aCandidates do
          if c.fFinding.Status = icsConvertible then
            c.fFinding.AddNote('not written: another image in this file failed');
        Exit;
      end;

      // new DFM text: each TImage block becomes a TVirtualImage block, the collection closes the root
      for var c in lOrdered do
      begin
        if not OwnPropertyGroups(aDoc, c.fObj, lGroups, lError) then
          raise EImageListConversion.Create(lError);
        lBlock := BuildImageBlock(c, lGroups, ibmDfm, lCollectionName, lLineBreak);
        AddLineEdit(lEdits, c.fObj.HeaderLine, c.fObj.EndLine, lBlock);
      end;
      if lLineBreak <> #13#10 then
        lCollectionBlock := StringReplace(lCollectionBlock, #13#10, lLineBreak, [rfReplaceAll]);
      lNewDfm := ApplyLineEdits(aDoc, lEdits, lCollectionBlock);
    except
      on e: Exception do
      begin
        FailAll(e.ClassName + ': ' + e.Message);
        Exit;
      end;
    end;
    if not ParseDfmTextToBinary(lNewDfm, lError) then
    begin
      FailAll('the converted DFM does not parse: ' + lError);
      Exit;
    end;
    if not EditImagePasText(lUnit, lPasContent.Text, aDoc.Root.ObjClassName, lCollectionName, aCandidates,
      lPasContent.LineBreak, lNewPas, lError) then
    begin
      FailAll(lError);
      Exit;
    end;
    if not FinishDocument(aDoc, aFileResult, aCandidates, lPasContent, lNewDfm, lNewPas, lError) then
      FailAll(lError);
  finally
    lOrdered.Free;
    lEdits.Free;
    lPngs.Free;
    lItemNames.Free;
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
  RegisterClasses([TImageList, TImageCollection, TVirtualImageList, TConverterRoot, TImage, TVirtualImage]);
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
  TReportCounts = record
    Total, Convertible, Converted, Skipped, NotConverted, Errors: Integer;
    SkipCounts: array [TImageListSkipReason] of Integer;
  end;

  TReportTotals = record
    DfmFiles, BinaryDfms, FileErrors, FilesChanged: Integer;
    Lists: TReportCounts;
    Glyphs: TReportCounts;
    Images: TReportCounts;
  end;

procedure CountFinding(var aCounts: TReportCounts; aFinding: TImageListFinding);
begin
  if aFinding.Status = icsNotConverted then
  begin
    Inc(aCounts.NotConverted);
    Exit;
  end;
  Inc(aCounts.Total);
  case aFinding.Status of
    icsConvertible:
      Inc(aCounts.Convertible);
    icsConverted:
      Inc(aCounts.Converted);
    icsSkipped:
      Inc(aCounts.Skipped);
    icsError:
      Inc(aCounts.Errors);
  end;
  for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
    if lReason in aFinding.SkipReasons then
      Inc(aCounts.SkipCounts[lReason]);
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
      if lFinding.IsImage then
        CountFinding(Result.Images, lFinding)
      else if lFinding.IsGlyph then
        CountFinding(Result.Glyphs, lFinding)
      else
        CountFinding(Result.Lists, lFinding);
  end;
end;

procedure AppendCounts(sb: TStringBuilder; const aCounts: TReportCounts);
begin
  sb.AppendFormat('  convertible (verified): %d', [aCounts.Convertible]).AppendLine;
  sb.AppendFormat('  converted: %d', [aCounts.Converted]).AppendLine;
  sb.AppendFormat('  skipped: %d', [aCounts.Skipped]).AppendLine;
  for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
    if aCounts.SkipCounts[lReason] > 0 then
      sb.AppendFormat('    %s: %d', [ImageListSkipReasonText(lReason), aCounts.SkipCounts[lReason]]).AppendLine;
  sb.AppendFormat('  errors: %d', [aCounts.Errors]).AppendLine;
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
    if fOptions.ConvertImageLists then
    begin
      sb.AppendFormat('TImageList components: %d', [lTotals.Lists.Total]).AppendLine;
      AppendCounts(sb, lTotals.Lists);
      sb.AppendFormat('Other image-list classes (not converted): %d', [lTotals.Lists.NotConverted]).AppendLine;
    end;
    if fOptions.ConvertGlyphs then
    begin
      sb.AppendFormat('Button glyphs (TBitBtn, TSpeedButton): %d', [lTotals.Glyphs.Total]).AppendLine;
      AppendCounts(sb, lTotals.Glyphs);
      sb.AppendFormat('Other classes with a Glyph (not converted): %d', [lTotals.Glyphs.NotConverted]).AppendLine;
    end;
    if fOptions.ConvertImages then
    begin
      sb.AppendFormat('TImage pictures: %d', [lTotals.Images.Total]).AppendLine;
      AppendCounts(sb, lTotals.Images);
      sb.AppendFormat('Pictures not converted (Stretch = True or another class): %d',
        [lTotals.Images.NotConverted]).AppendLine;
    end;
    Result := sb.ToString;
  finally
    sb.Free;
  end;
end;

function MarkdownEscape(const aText: string): string;
begin
  Result := StringReplace(aText, '|', '\|', [rfReplaceAll]);
end;

function FindingReasons(aFinding: TImageListFinding): string;
begin
  Result := '';
  for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
    if lReason in aFinding.SkipReasons then
      Result := Result + IfThen(Result <> '', ', ', '') + ImageListSkipReasonKey(lReason);
  if aFinding.Status = icsError then
    Result := Result + IfThen(Result <> '', ', ', '') + 'error';
end;

function TImageListConverter.BuildMarkdownReport: string;
var
  sb: TStringBuilder;
begin
  sb := TStringBuilder.Create;
  try
    sb.AppendLine('# TImageList conversion report').AppendLine;
    sb.AppendLine('```text').Append(BuildSummaryText).AppendLine('```').AppendLine;
    if fOptions.ConvertImageLists then
    begin
      sb.AppendLine('## Lists').AppendLine;
      sb.AppendLine('| DFM | Line | Owner | Name | Class | Status | Images | Size | Depth | Max diff | Reasons |');
      sb.AppendLine('|---|---|---|---|---|---|---|---|---|---|---|');
      for var lResult in fResults do
        for var lFinding in lResult.Findings do
          if not (lFinding.IsGlyph or lFinding.IsImage) then
            sb.AppendFormat('| %s | %d | %s | %s | %s | %s | %d | %dx%d | %s | %d | %s |', [MarkdownEscape(
              lResult.DfmFile), lFinding.Line, lFinding.OwnerName, lFinding.ListName, lFinding.ListClass,
              ImageListStatusText(lFinding.Status), lFinding.ImageCount, lFinding.ImageWidth, lFinding.ImageHeight,
              lFinding.ColorDepth, lFinding.MaxPixelDiff, FindingReasons(lFinding)]).AppendLine;
      sb.AppendLine;
    end;
    if fOptions.ConvertGlyphs then
    begin
      sb.AppendLine('## Button glyphs').AppendLine;
      sb.AppendLine('| DFM | Line | Owner | Button | Class | Status | Glyphs | Size | List | Max diff | Reasons |');
      sb.AppendLine('|---|---|---|---|---|---|---|---|---|---|---|');
      for var lResult in fResults do
        for var lFinding in lResult.Findings do
          if lFinding.IsGlyph then
            sb.AppendFormat('| %s | %d | %s | %s | %s | %s | %d | %dx%d | %s | %d | %s |', [MarkdownEscape(
              lResult.DfmFile), lFinding.Line, lFinding.OwnerName, lFinding.ListName, lFinding.ListClass,
              ImageListStatusText(lFinding.Status), lFinding.ImageCount, lFinding.ImageWidth, lFinding.ImageHeight,
              lFinding.TargetListName, lFinding.MaxPixelDiff, FindingReasons(lFinding)]).AppendLine;
      sb.AppendLine;
    end;
    if fOptions.ConvertImages then
    begin
      sb.AppendLine('## Images').AppendLine;
      sb.AppendLine('| DFM | Line | Owner | Image | Class | Status | Picture | Size | Collection item | Max diff | ' +
        'Reasons |');
      sb.AppendLine('|---|---|---|---|---|---|---|---|---|---|---|');
      for var lResult in fResults do
        for var lFinding in lResult.Findings do
          if lFinding.IsImage then
            sb.AppendFormat('| %s | %d | %s | %s | %s | %s | %s | %dx%d | %s | %d | %s |', [MarkdownEscape(
              lResult.DfmFile), lFinding.Line, lFinding.OwnerName, lFinding.ListName, lFinding.ListClass,
              ImageListStatusText(lFinding.Status), lFinding.ColorDepth, lFinding.ImageWidth, lFinding.ImageHeight,
              IfThen(lFinding.TargetListName = '', '', lFinding.CollectionName + '.' + lFinding.TargetListName),
              lFinding.MaxPixelDiff, FindingReasons(lFinding)]).AppendLine;
      sb.AppendLine;
    end;
    sb.AppendLine('## Details').AppendLine;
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
        if lFinding.IsImage and (lFinding.TargetListName <> '') then
          sb.AppendFormat('  - collection item: %s', [lFinding.TargetListName]).AppendLine
        else if lFinding.TargetListName <> '' then
          sb.AppendFormat('  - image list: %s', [lFinding.TargetListName]).AppendLine;
        if lFinding.CollectionName <> '' then
          sb.AppendFormat('  - collection: %s; verified: %s; max channel difference %d', [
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

function CountsToJson(const aCounts: TReportCounts; const aTotalName, aOtherName: string): TJSONObject;
var
  lSkipObj: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair(aTotalName, TJSONNumber.Create(aCounts.Total));
  Result.AddPair('convertible', TJSONNumber.Create(aCounts.Convertible));
  Result.AddPair('converted', TJSONNumber.Create(aCounts.Converted));
  Result.AddPair('skipped', TJSONNumber.Create(aCounts.Skipped));
  Result.AddPair('errors', TJSONNumber.Create(aCounts.Errors));
  Result.AddPair(aOtherName, TJSONNumber.Create(aCounts.NotConverted));
  lSkipObj := TJSONObject.Create;
  Result.AddPair('skipReasons', lSkipObj);
  for var lReason := Low(TImageListSkipReason) to High(TImageListSkipReason) do
    lSkipObj.AddPair(ImageListSkipReasonKey(lReason), TJSONNumber.Create(aCounts.SkipCounts[lReason]));
end;

function TImageListConverter.BuildJsonReport: string;
var
  lRoot, lSummary, lFileObj, lListObj: TJSONObject;
  lFiles, lLists, lArray: TJSONArray;
  lTotals: TReportTotals;
begin
  lTotals := ComputeTotals(fResults);
  lRoot := TJSONObject.Create;
  try
    lRoot.AddPair('mode', IfThen(fOptions.Apply, 'apply', 'dry-run'));
    // list counts stay at the top level of "summary" for existing consumers; glyph counts get their own object
    lSummary := CountsToJson(lTotals.Lists, 'lists', 'otherImageListClasses');
    lRoot.AddPair('summary', lSummary);
    lSummary.AddPair('dfmFiles', TJSONNumber.Create(lTotals.DfmFiles));
    lSummary.AddPair('binaryDfms', TJSONNumber.Create(lTotals.BinaryDfms));
    lSummary.AddPair('fileErrors', TJSONNumber.Create(lTotals.FileErrors));
    lSummary.AddPair('filesChanged', TJSONNumber.Create(lTotals.FilesChanged));
    lSummary.AddPair('glyphs', CountsToJson(lTotals.Glyphs, 'buttons', 'otherGlyphClasses'));
    lSummary.AddPair('images', CountsToJson(lTotals.Images, 'images', 'notConvertedPictures'));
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
        lListObj.AddPair('isGlyph', TJSONBool.Create(lFinding.IsGlyph));
        lListObj.AddPair('isImage', TJSONBool.Create(lFinding.IsImage));
        lListObj.AddPair('owner', lFinding.OwnerName);
        lListObj.AddPair('ownerClass', lFinding.OwnerClass);
        lListObj.AddPair('line', TJSONNumber.Create(lFinding.Line));
        lListObj.AddPair('status', ImageListStatusText(lFinding.Status));
        lListObj.AddPair('imageCount', TJSONNumber.Create(lFinding.ImageCount));
        lListObj.AddPair('width', TJSONNumber.Create(lFinding.ImageWidth));
        lListObj.AddPair('height', TJSONNumber.Create(lFinding.ImageHeight));
        lListObj.AddPair('colorDepth', lFinding.ColorDepth);
        lListObj.AddPair('maxPixelDiff', TJSONNumber.Create(lFinding.MaxPixelDiff));
        if lFinding.TargetListName <> '' then
          lListObj.AddPair('targetList', lFinding.TargetListName);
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
