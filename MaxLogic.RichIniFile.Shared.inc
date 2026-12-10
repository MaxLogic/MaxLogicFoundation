interface

uses
  System.Classes, System.Generics.Collections, System.Generics.Defaults, System.IniFiles, System.SysUtils;

type
  {$IFDEF RICHINI_UTF8}
  TRichIniString = UTF8String;
  TRichIniStrings = TList<UTF8String>;
  {$ELSE}
  TRichIniString = UnicodeString;
  TRichIniStrings = TStrings;
  {$ENDIF}

  TEncodingMode = (
    eoAutoDetect,
    eoUTF8,
    eoAnsi,
    eoCustom
  );

  TBomPolicy = (
    bpAsSource,
    bpNone,
    bpForce
  );

  TNewlineMode = (
    nlPreserveInput,
    nlPlatform,
    nlWindowsCRLF,
    nlUnixLF
  );

  TCommentOwnership = (
    coNone,
    coAttachToNext,
    coAttachToPrev
  );

  TMissingBracketPolicy = (
    mbAcceptAsSection,
    mbTreatAsKey
  );

  TCaseSensitivity = (
    csCaseSensitive,
    csCaseInsensitive
  );

  TRichIniOptions = record
    LoadEncoding: TEncodingMode;
    SaveEncoding: TEncodingMode;
    CustomEncoding: TEncoding;
    BomPolicy: TBomPolicy;
    NewlineMode: TNewlineMode;
    CaseSensitivity: TCaseSensitivity;
    AcceptMissingBracket: TMissingBracketPolicy;
    CommentPrefixes: TArray<TRichIniString>;
    CommentOwnership: TCommentOwnership;
    KeyValueDelimiter: Char;
    BooleanTrueValues: TArray<TRichIniString>;
    BooleanTrueValue: TRichIniString;
    BooleanFalseValue: TRichIniString;
  end;

function DefaultRichIniOptions: TRichIniOptions;

type
  TRichIniLineKind = (
    lkSectionHeader,
    lkKeyValue,
    lkComment,
    lkBlank,
    lkUnparsed
  );

  TRichIniLine = class;
  TRichIniCommentLine = class;
  TRichIniKeyLine = class;
  TRichIniSectionBlock = class;

  TRichIniLine = class
  private
    fKind: TRichIniLineKind;
    fRawText: TRichIniString;
    fModified: Boolean;
    fSectionBlock: TRichIniSectionBlock;
    fOwnedComments: TObjectList<TRichIniCommentLine>;
    function GetOwnedComments: TObjectList<TRichIniCommentLine>;
  public
    constructor Create(const aKind: TRichIniLineKind; const aRawText: TRichIniString);
    destructor Destroy; override;
    procedure AttachComment(aComment: TRichIniCommentLine);
    procedure DetachComment(aComment: TRichIniCommentLine);
    procedure ClearOwnedComments;
    function OwnedCommentCount: Integer;
    property Kind: TRichIniLineKind read fKind;
    property RawText: TRichIniString read fRawText write fRawText;
    property Modified: Boolean read fModified write fModified;
    property SectionBlock: TRichIniSectionBlock read fSectionBlock write fSectionBlock;
    property OwnedComments: TObjectList<TRichIniCommentLine> read GetOwnedComments;
  end;

  TRichIniCommentLine = class(TRichIniLine)
  private
    fLeadingWhitespace: TRichIniString;
    fPrefix: TRichIniString;
    fText: TRichIniString;
    fOwnerLine: TRichIniLine;
  public
    constructor Create(const aRawText, aLeadingWhitespace, aPrefix, aCommentText: TRichIniString);
    property LeadingWhitespace: TRichIniString read fLeadingWhitespace write fLeadingWhitespace;
    property Prefix: TRichIniString read fPrefix write fPrefix;
    property CommentText: TRichIniString read fText write fText;
    property OwnerLine: TRichIniLine read fOwnerLine write fOwnerLine;
  end;

  TRichIniSectionLine = class(TRichIniLine)
  private
    fName: TRichIniString;
  public
    constructor Create(const aName, aRawText: TRichIniString);
    property Name: TRichIniString read fName write fName;
  end;

  TRichIniKeyLine = class(TRichIniLine)
  private
    fKey: TRichIniString;
    fValue: TRichIniString;
    fDelimiter: Char;
    fLookupKey: TRichIniString;
  public
    constructor Create(const aKey, aValue, aLookupKey: TRichIniString; const aDelimiter: Char; const aRawText: TRichIniString);
    property Key: TRichIniString read fKey write fKey;
    property Value: TRichIniString read fValue write fValue;
    property Delimiter: Char read fDelimiter write fDelimiter;
    property LookupKey: TRichIniString read fLookupKey write fLookupKey;
  end;

  TRichIniSectionBlock = class
  private
    fName: TRichIniString;
    fLookupName: TRichIniString;
    fNoHeader: Boolean;
    fHeaderLine: TRichIniSectionLine;
    fKeyMap: TObjectDictionary<TRichIniString, TObjectList<TRichIniKeyLine>>;
    fKeyOrder: TList<TRichIniKeyLine>;
    constructor CreateWithComparer(const aName, aLookupName: TRichIniString; const aNoHeader: Boolean;
      const aComparer: IEqualityComparer<TRichIniString>);
  public
    constructor Create(const aName, aLookupName: TRichIniString; const aNoHeader: Boolean);
    destructor Destroy; override;
    procedure AddKeyLine(aLine: TRichIniKeyLine);
    procedure RemoveKeyLine(aLine: TRichIniKeyLine);
    function KeyLines(const aToken: TRichIniString): TObjectList<TRichIniKeyLine>;
    property KeyOrder: TList<TRichIniKeyLine> read fKeyOrder;
    property Name: TRichIniString read fName write fName;
    property LookupName: TRichIniString read fLookupName write fLookupName;
    property NoHeader: Boolean read fNoHeader write fNoHeader;
    property HeaderLine: TRichIniSectionLine read fHeaderLine write fHeaderLine;
  end;

  TRichIniFile = class({$IFDEF RICHINI_UTF8}TObject{$ELSE}TCustomIniFile{$ENDIF})
  private const
    cLineFlagModified  = $01;
    cLineFlagDeleted   = $02;
    cLineFlagSrcText   = $04; // slices refer into fSourceText
    cLineFlagSrcRaw    = $08; // slices refer into RawStr
    cLineFlagCanonical = $10; // key line renders as Key + fDelimiterText + Value
    cLineFlagHasKeyStr = $20; // KeyStr is materialized / authoritative
    cLineFlagHasValStr = $40; // ValStr is materialized / authoritative
    cLineFlagHasRawStr = $80; // RawStr is materialized / authoritative
  private type
    TRichIniChar = {$IFDEF RICHINI_UTF8}AnsiChar{$ELSE}WideChar{$ENDIF};
    PRichIniChar = {$IFDEF RICHINI_UTF8}PAnsiChar{$ELSE}PWideChar{$ENDIF};
    TKeyHashSlot = record
      Hash: Cardinal;
      LastLineIdx: Integer;
    end;

    TSectionHashSlot = record
      Hash: Cardinal;
      HeadBlockIdx: Integer;
      TailBlockIdx: Integer;
    end;

    TLineRec = record
      Kind: TRichIniLineKind;
      Flags: Byte;
      Delimiter: Char;
      BlockIdx: Integer;
      // 0-based char offsets into fSourceText (when cLineFlagSrcText) or RawStr (when cLineFlagSrcRaw)
      RawStart: Integer;
      RawLen: Integer;
      KeyStart: Integer;
      KeyLen: Integer;
      ValStart: Integer;
      ValLen: Integer;
      // 1-based intrusive doubly-linked list for document order (0 = none)
      PrevDocIdx: Integer;
      NextDocIdx: Integer;
      // 1-based intrusive comment ownership links (0 = none)
      OwnerLineIdx: Integer;
      FirstCommentIdx: Integer;
      NextCommentIdx: Integer;
      // 1-based intrusive per-block key order list (0 = none)
      PrevBlockKeyIdx: Integer;
      NextBlockKeyIdx: Integer;
      // 1-based intrusive duplicate key chain within the same block (0 = none)
      PrevDupKeyIdx: Integer;
      NextDupKeyIdx: Integer;
      // Managed strings: stay nil during zero-copy Load; populated on mutation or lazy read cache
      RawStr: TRichIniString;
      KeyStr: TRichIniString;
      ValStr: TRichIniString;
    end;
    PLineRec = ^TLineRec;

    TSectionBlockRec = record
      Deleted: Boolean;
      NoHeader: Boolean;
      KeyIndexBuilt: Boolean;
      HasNameSlice: Boolean;
      NameStart: Integer;
      NameLen: Integer;
      NameHash: Cardinal;
      HeaderLineIdx: Integer;
      LastDocLineIdx: Integer;
      FirstKeyLineIdx: Integer;
      LastKeyLineIdx: Integer;
      KeyLineCount: Integer;
      KeyUniqueCount: Integer;
      PrevSameNameBlockIdx: Integer;
      NextSameNameBlockIdx: Integer;
      KeyBucketMask: Cardinal;
      NameStr: TRichIniString;
      KeyBuckets: TArray<TKeyHashSlot>;
    end;
    PSectionBlockRec = ^TSectionBlockRec;
  private
    fFileName: string;
    fOptions: TRichIniOptions;
    fDelimiterText: TRichIniString;
    fCaseInsensitive: Boolean;
    fSingleCharDelimiter: Boolean;
    fDefaultCommentPrefixes: Boolean;
    fDelimChar: {$IFDEF RICHINI_UTF8}AnsiChar{$ELSE}WideChar{$ENDIF};
    fSourceText: TRichIniString;
    fLines: TArray<TLineRec>;
    fNextLineSlot: Integer;
    fActiveLineCount: Integer;
    fFirstDocLine: Integer;
    fLastDocLine: Integer;
    fBlocks: TArray<TSectionBlockRec>;
    fNextBlockSlot: Integer;
    fActiveBlockCount: Integer;
    fSectionBuckets: TArray<TSectionHashSlot>;
    fSectionBucketMask: Cardinal;
    fSectionUniqueCount: Integer;
    // Single-entry cache for repeated lookups in the same section (2-hit hysteresis avoids refcount thrash on random access)
    fLastSectionQuery: TRichIniString;
    fLastSectionTailBlockIdx: Integer;
    fPrevMissSectionPtr: Pointer;
    fLastSectionValid: Boolean;
    fDirty: Boolean;
    fDetectedNewline: TRichIniString;
    fSourceEncoding: TEncoding;
    fSourceBom: Boolean;
    fHasSource: Boolean;
    procedure EnsureOptionsDefaults;
    procedure InvalidateSectionCache; inline;
    procedure ClearDocument;
    function AllocLineSlot: Integer;
    function AllocBlockSlot: Integer;
    procedure LinkDocEnd(aLineIdx: Integer); inline;
    procedure LinkDocBefore(aTargetIdx, aNewIdx: Integer);
    procedure LinkDocAfter(aTargetIdx, aNewIdx: Integer);
    procedure UnlinkDocLine(aLineIdx: Integer);
    procedure AttachCommentIdx(aOwnerIdx, aCommentIdx: Integer);
    procedure DetachCommentIdx(aCommentIdx: Integer);
    procedure ClearOwnedCommentsIdx(aLineIdx: Integer);
    procedure GetLineKeySlice(aLineIdx: Integer; out aPtr: Pointer; out aLen: Integer); inline;
    procedure GetLineValSlice(aLineIdx: Integer; out aPtr: Pointer; out aLen: Integer); inline;
    procedure GetLineRawSlice(aLineIdx: Integer; out aPtr: Pointer; out aLen: Integer); inline;
    procedure GetBlockNameSlice(aBlockIdx: Integer; out aPtr: Pointer; out aLen: Integer); inline;
    function GetLineKeyString(aLineIdx: Integer): TRichIniString;
    function GetLineValString(aLineIdx: Integer): TRichIniString;
    function GetBlockNameString(aBlockIdx: Integer): TRichIniString;
    function HashSlice(aPtr: Pointer; aLen: Integer): Cardinal;
    function HashStr(const aValue: TRichIniString): Cardinal;
    function SlicesEqual(aPtr1: Pointer; aLen1: Integer; aPtr2: Pointer; aLen2: Integer): Boolean;
    function SliceEqualsStr(aPtr: Pointer; aLen: Integer; const aRight: TRichIniString): Boolean;
    procedure GrowSectionBuckets(aMinCapacity: Integer);
    procedure RegisterBlockInSectionMap(aBlockIdx: Integer);
    procedure UnregisterBlockFromSectionMap(aBlockIdx: Integer);
    function FindSectionSlot(const aSection: TRichIniString; aHash: Cardinal): Integer;
    function FindSectionTailBlock(const aSection: TRichIniString): Integer;
    function FindSectionHeadBlock(const aSection: TRichIniString): Integer;
    procedure CreateGlobalSection;
    function CreateSectionBlockFromSlice(aHeaderLineIdx, aNameStart, aNameLen: Integer; aSrcText: Boolean): Integer;
    function CreateSectionBlockFromStr(const aSection: TRichIniString; aNoHeader: Boolean): Integer;
    procedure GrowBlockKeyBuckets(aBlockIdx, aMinCapacity: Integer);
    procedure InsertKeyIntoBlockBuckets(aBlockIdx, aLineIdx: Integer; aKeyHash: Cardinal);
    procedure RemoveKeyFromBlockBuckets(aBlockIdx, aLineIdx: Integer);
    procedure EnsureBlockKeyIndex(aBlockIdx: Integer);
    function FindLastKeyInBlock(aBlockIdx: Integer; const aKey: TRichIniString; aKeyHash: Cardinal): Integer;
    function FindLastKeyLineIdx(const aSection, aKey: TRichIniString): Integer;
    function FindKeyLineIdxByIndex(const aSection, aKey: TRichIniString; aKeyIndex: Integer): Integer;
    function EnsureSectionBlockForWrite(const aSection: TRichIniString): Integer;
    function FindBlockLastDocLine(aBlockIdx: Integer): Integer;
    procedure RemoveOwnedCommentsIdx(aLineIdx: Integer);
    procedure DeleteKeyLineIdx(aLineIdx: Integer);
    procedure DeleteNonKeyLineIdx(aLineIdx: Integer);
    procedure ParseSourceBuffer;
    procedure ParseStringArray(const aLines: TArray<TRichIniString>);
    procedure ParseSingleLineSlice(aLineIdx: Integer; aBase: Pointer; aStart, aLen: Integer; aIsSrcText: Boolean;
      var aCurBlockIdx, aLastContentIdx: Integer; var aPending: TArray<Integer>; var aPendingCount: Integer);
    function ResolveLoadEncodingFromPtr(aBuf: PByte; aBufLen: Integer; out aEncoding: TEncoding;
      out aHasBom: Boolean): TRichIniString;
    function PlatformNewline: TRichIniString;
    function ResolveNewline: TRichIniString;
    function DefaultCommentPrefix: TRichIniString;
    function IsTrueBooleanSlice(aPtr: Pointer; aLen: Integer): Boolean;
    function SplitToLines(const aText: TRichIniString): TArray<TRichIniString>;
    function CollectCommentTextIdx(aLineIdx: Integer): TRichIniString;
    function EncodeMultilineValue(const aValue: TRichIniString): TRichIniString;
    function DecodeMultilineValue(const aValue: TRichIniString): TRichIniString;
    procedure ResolveSaveEncoding(out aEncoding: TEncoding; out aWriteBom: Boolean);
    function RenderLineToString(aLineIdx: Integer): TRichIniString;
    function CreateTempFileName(const aTarget: string; aAttempt: Integer): string;
    procedure ReplaceFileAtomic(const aSource, aDestination: string);
    procedure WriteDocumentUtf8Direct(const aTargetFile: string; aWriteBom: Boolean; const aNewline: TRichIniString);
    procedure WriteDocumentWithEncoding(const aTargetFile: string; aEncoding: TEncoding; aWriteBom: Boolean;
      const aNewline: TRichIniString);
    procedure WriteBytesAtomic(const aTargetFile: string; aData: PByte; aByteCount: Integer);
    function IsKeyLineCanonical(aLineIdx: Integer; const aValue: TRichIniString): Boolean;
  protected
    function GetLineCount: Integer;
    function GetSectionBlockCount: Integer;
  public
    constructor Create(const aFileName: string; const aOptions: TRichIniOptions); reintroduce; overload;
    constructor CreateFromStrings(const aLines: TArray<TRichIniString>; const aOptions: TRichIniOptions); overload;
    destructor Destroy; override;

    procedure LoadFromText(const aText: TRichIniString; const aSourceEncoding: TEncoding = nil; aHasBom: Boolean = False);
    procedure LoadFromFile(const aFileName: string);
    procedure SaveToFile(const aFileName: string = '');
    procedure UpdateFile; {$IFNDEF RICHINI_UTF8}override;{$ENDIF}

    function ReadString(const aSection, aKey, aDefault: TRichIniString): TRichIniString; {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure WriteString(const aSection, aKey, aValue: TRichIniString); overload; {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure WriteString(const aSection, aKey, aValue: TRichIniString; aKeyIndex: Integer); reintroduce; overload;
    function ReadInteger(const aSection, aKey: TRichIniString; aDefault: Integer): Integer; {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure WriteInteger(const aSection, aKey: TRichIniString; aValue: Integer); {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    function ReadBool(const aSection, aKey: TRichIniString; aDefault: Boolean): Boolean; {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure WriteBool(const aSection, aKey: TRichIniString; aValue: Boolean); {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure DeleteKey(const aSection, aKey: TRichIniString); overload; {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure DeleteKey(const aSection, aKey: TRichIniString; aKeyIndex: Integer); reintroduce; overload;
    procedure EraseSection(const aSection: TRichIniString); {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure ReadSection(const aSection: TRichIniString; aStrings: TRichIniStrings); {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure ReadSections(aStrings: TRichIniStrings); {$IFNDEF RICHINI_UTF8}override;{$ENDIF}
    procedure ReadSectionValues(const aSection: TRichIniString; aStrings: TRichIniStrings); {$IFNDEF RICHINI_UTF8}override;{$ENDIF}

    function AppendKey(const aSection, aKey, aValue: TRichIniString): Integer;
    function LastKeyIndex(const aSection, aKey: TRichIniString): Integer;
    function KeyCount(const aSection, aKey: TRichIniString): Integer;
    procedure ReadAllKeyValues(const aSection, aKey: TRichIniString; out aValues: TArray<TRichIniString>);

    function ReadComment(const aSection, aKey: TRichIniString): TRichIniString;
    procedure WriteComment(const aSection, aKey, aComment: TRichIniString);
    procedure PurgeComments;

    procedure ConsolidateSection(const aSection: TRichIniString);
    procedure ConsolidateAll;

    procedure WriteMultilineString(const aSection, aKey, aValueWithLineBreaks: TRichIniString);
    function ReadMultilineString(const aSection, aKey, aDefault: TRichIniString): TRichIniString;

    property FileName: string read fFileName;
    property Options: TRichIniOptions read fOptions;
    property Dirty: Boolean read fDirty;
    property LineCount: Integer read GetLineCount;
    property SectionBlockCount: Integer read GetSectionBlockCount;
  end;
{$IFDEF RICHINI_UTF8}
type
  TRichIniFileUtf8 = TRichIniFile;
  TRichIniOptionsUtf8 = TRichIniOptions;
{$ENDIF}

implementation

uses
  System.Character, System.IOUtils, System.Math, System.SyncObjs
{$IFDEF MSWINDOWS}, Winapi.Windows{$ENDIF},
  AutoFree, MaxLogic.StrUtils;

type
  TRichIniChar = {$IFDEF RICHINI_UTF8}AnsiChar{$ELSE}WideChar{$ENDIF};
  PRichIniChar = {$IFDEF RICHINI_UTF8}PAnsiChar{$ELSE}PWideChar{$ENDIF};

{$IFDEF RICHINI_UTF8}
{$I MaxLogic.RichIniFile.Utf8.Helpers.inc}
{$ELSE}
type
  TRichIniBuilder = TStringBuilder;
{$ENDIF}

const
  cDefaultCommentPrefixes: array[0..2] of TRichIniString = (';', '#', '//');
  cDefaultBooleanTrueValues: array[0..5] of TRichIniString = ('1', 'y', 'yes', 'on', 'enabled', 'true');
  cDefaultBooleanTrueValue = '1';
  cDefaultBooleanFalseValue = '0';

  cFnvOffsetBasis32 = Cardinal($811C9DC5);
  cFnvPrime32 = Cardinal($01000193);

var
  gTempFileSeq: Integer = 0;
  gUpperByteTable: array[Byte] of Byte;
  gUpperLatin1Table: array[Byte] of Word;
  gTablesInit: Boolean = False;

procedure InitUpperTables;
var
  i: Integer;
begin
  if gTablesInit then
    Exit;
  for i := 0 to 255 do
  begin
    if (i >= Ord('a')) and (i <= Ord('z')) then
      gUpperByteTable[i] := Byte(i - 32)
    else
      gUpperByteTable[i] := Byte(i);
    gUpperLatin1Table[i] := Ord(Char(i).ToUpper);
  end;
  gTablesInit := True;
end;

function NextPowerOfTwo(aValue: Integer): Integer; inline;
begin
  Result := 8;
  while (Result < aValue) and (Result < (1 shl 30)) do
    Result := Result shl 1;
end;

{$IFDEF RICHINI_UTF8}
function ReadUtf8CodePointPtr(aPtr, aEnd: PAnsiChar; var aCur: PAnsiChar): Cardinal; inline;
var
  b, c, lMin: Cardinal;
  n, i: Integer;
  p: PAnsiChar;
begin
  p := aCur;
  b := Byte(p^);
  Inc(p);
  if b < $80 then
  begin
    aCur := p;
    Exit(b);
  end;
  if (b >= $C2) and (b <= $DF) then
  begin
    n := 1;
    Result := b and $1F;
    lMin := $80;
  end else if (b >= $E0) and (b <= $EF) then
  begin
    n := 2;
    Result := b and $0F;
    lMin := $800;
  end else if (b >= $F0) and (b <= $F4) then
  begin
    n := 3;
    Result := b and $07;
    lMin := $10000;
  end else begin
    aCur := p;
    Exit($110000 + b);
  end;
  if NativeInt(aEnd - p) < n then
  begin
    aCur := p;
    Exit($110000 + b);
  end;
  for i := 0 to n - 1 do
  begin
    c := Byte(p[i]);
    if (c and $C0) <> $80 then
    begin
      aCur := p;
      Exit($110000 + b);
    end;
    Result := (Result shl 6) or (c and $3F);
  end;
  if (Result < lMin) or (Result > $10FFFF) or ((Result >= $D800) and (Result <= $DFFF)) then
  begin
    aCur := p;
    Exit($110000 + b);
  end;
  aCur := p + n;
end;

function FoldUtf8Scalar(aCp: Cardinal): Cardinal; inline;
begin
  if aCp <= 255 then
    Exit(gUpperLatin1Table[aCp]);
  if aCp <= $FFFF then
    Exit(Ord(Char(aCp).ToUpper));
  Result := aCp;
end;

function HashSliceUtf8(aPtr: PAnsiChar; aLen: Integer; aCaseInsensitive: Boolean): Cardinal;
var
  lCur, lEnd: PAnsiChar;
  lHash, cp: Cardinal;
  b: Byte;
begin
{$IFOPT Q+}
  {$DEFINE RICHINI_HASH_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE RICHINI_HASH_RPLUS}
  {$R-}
{$ENDIF}
  lHash := cFnvOffsetBasis32;
  if aLen > 0 then
  begin
    lCur := aPtr;
    lEnd := aPtr + aLen;
    if not aCaseInsensitive then
    begin
      while NativeInt(lEnd - lCur) >= 4 do
      begin
        lHash := (lHash xor PCardinal(lCur)^) * cFnvPrime32;
        Inc(lCur, 4);
      end;
      while lCur < lEnd do
      begin
        lHash := (lHash xor Byte(lCur^)) * cFnvPrime32;
        Inc(lCur);
      end;
    end else begin
      while lCur < lEnd do
      begin
        b := Byte(lCur^);
        if b < $80 then
        begin
          lHash := (lHash xor gUpperByteTable[b]) * cFnvPrime32;
          Inc(lCur);
        end else begin
          cp := FoldUtf8Scalar(ReadUtf8CodePointPtr(aPtr, lEnd, lCur));
          if (cp > $FFFF) and (cp <= $10FFFF) then
          begin
            Dec(cp, $10000);
            lHash := (lHash xor ($D800 + (cp shr 10))) * cFnvPrime32;
            cp := $DC00 + (cp and $3FF);
          end;
          lHash := (lHash xor cp) * cFnvPrime32;
        end;
      end;
    end;
    // Avalanche mix so low bits distribute cleanly across power-of-2 buckets
    lHash := lHash xor (lHash shr 16);
    lHash := lHash * $85EBCA6B;
    lHash := lHash xor (lHash shr 13);
  end;
  if lHash = 0 then
    lHash := 1;
  Result := lHash;
{$IFDEF RICHINI_HASH_RPLUS}
  {$UNDEF RICHINI_HASH_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF RICHINI_HASH_QPLUS}
  {$UNDEF RICHINI_HASH_QPLUS}
  {$Q+}
{$ENDIF}
end;

function SlicesEqualUtf8(aPtr1: PAnsiChar; aLen1: Integer; aPtr2: PAnsiChar; aLen2: Integer;
  aCaseInsensitive: Boolean): Boolean;
var
  lCur1, lEnd1, lCur2, lEnd2: PAnsiChar;
  b1, b2: Byte;
  cp1, cp2: Cardinal;
begin
  if not aCaseInsensitive then
  begin
    if aLen1 <> aLen2 then
      Exit(False);
    if (aLen1 = 0) or (aPtr1 = aPtr2) then
      Exit(True);
    Exit(CompareMem(aPtr1, aPtr2, aLen1));
  end;

  if (aPtr1 = aPtr2) and (aLen1 = aLen2) then
    Exit(True);
  lCur1 := aPtr1;
  lEnd1 := aPtr1 + aLen1;
  lCur2 := aPtr2;
  lEnd2 := aPtr2 + aLen2;
  while (lCur1 < lEnd1) and (lCur2 < lEnd2) do
  begin
    b1 := Byte(lCur1^);
    b2 := Byte(lCur2^);
    if (b1 < $80) and (b2 < $80) then
    begin
      if gUpperByteTable[b1] <> gUpperByteTable[b2] then
        Exit(False);
      Inc(lCur1);
      Inc(lCur2);
    end else begin
      cp1 := FoldUtf8Scalar(ReadUtf8CodePointPtr(aPtr1, lEnd1, lCur1));
      cp2 := FoldUtf8Scalar(ReadUtf8CodePointPtr(aPtr2, lEnd2, lCur2));
      if cp1 <> cp2 then
        Exit(False);
    end;
  end;
  Result := (lCur1 = lEnd1) and (lCur2 = lEnd2);
end;

function ParseIntFromSliceUtf8(aPtr: PAnsiChar; aLen, aDefault: Integer): Integer;
var
  i, lBase, lDigit, lStart: Integer;
  lNegative: Boolean;
  lNumber, lLimit: UInt64;
  lSigned: Int64;
  c: AnsiChar;
begin
  Result := aDefault;
  i := 0;
  while (i < aLen) and (aPtr[i] = ' ') do
    Inc(i);
  if i >= aLen then
    Exit;
  lNegative := aPtr[i] = '-';
  if lNegative or (aPtr[i] = '+') then
    Inc(i);
  lBase := 10;
  if (i + 1 < aLen) and (aPtr[i] = '0') and ((aPtr[i + 1] = 'x') or (aPtr[i + 1] = 'X')) then
    Inc(i);
  if (i < aLen) and ((aPtr[i] = '$') or (aPtr[i] = 'x') or (aPtr[i] = 'X')) then
  begin
    lBase := 16;
    Inc(i);
  end;
  if lBase = 16 then
    lLimit := High(Cardinal)
  else
    lLimit := UInt64(High(Integer)) + UInt64(Ord(lNegative));
  lNumber := 0;
  lStart := i;
  while (i < aLen) and (aPtr[i] <> #0) do
  begin
    c := aPtr[i];
    case c of
      '0'..'9': lDigit := Ord(c) - Ord('0');
      'a'..'f': lDigit := Ord(c) - Ord('a') + 10;
      'A'..'F': lDigit := Ord(c) - Ord('A') + 10;
    else
      Exit;
    end;
    if lDigit >= lBase then
      Exit;
    lNumber := lNumber * UInt64(lBase) + UInt64(lDigit);
    if lNumber > lLimit then
      Exit;
    Inc(i);
  end;
  if i = lStart then
    Exit;
  lSigned := Int64(lNumber);
  if lNegative then
    lSigned := -lSigned;
  if lSigned > High(Integer) then
    Dec(lSigned, Int64(High(Cardinal)) + 1)
  else if lSigned < Low(Integer) then
    Inc(lSigned, Int64(High(Cardinal)) + 1);
  Result := Integer(lSigned);
end;
{$ELSE}
function FoldWideChar(aChar: WideChar): Word; inline;
var
  w: Word;
begin
  w := Word(aChar);
  if w <= 255 then
    Exit(gUpperLatin1Table[w]);
  Result := Ord(aChar.ToUpper);
end;

function HashSliceWide(aPtr: PWideChar; aLen: Integer; aCaseInsensitive: Boolean): Cardinal;
var
  lCur, lEnd: PWideChar;
  lHash, lPair, lFolded: Cardinal;
  w1, w2: Word;
begin
{$IFOPT Q+}
  {$DEFINE RICHINI_WHASH_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE RICHINI_WHASH_RPLUS}
  {$R-}
{$ENDIF}
  lHash := cFnvOffsetBasis32;
  if aLen > 0 then
  begin
    lCur := aPtr;
    lEnd := aPtr + aLen;
    if not aCaseInsensitive then
    begin
      while NativeInt(lEnd - lCur) >= 2 do
      begin
        lHash := (lHash xor PCardinal(lCur)^) * cFnvPrime32;
        Inc(lCur, 2);
      end;
      if lCur < lEnd then
        lHash := (lHash xor Word(lCur^)) * cFnvPrime32;
    end else begin
      while NativeInt(lEnd - lCur) >= 2 do
      begin
        lPair := PCardinal(lCur)^;
        if (lPair and $FF00FF00) = 0 then
        begin
          lFolded := Cardinal(gUpperLatin1Table[lPair and $FF]) or
            (Cardinal(gUpperLatin1Table[(lPair shr 16) and $FF]) shl 16);
        end else begin
          w1 := FoldWideChar(WideChar(lPair and $FFFF));
          w2 := FoldWideChar(WideChar(lPair shr 16));
          lFolded := Cardinal(w1) or (Cardinal(w2) shl 16);
        end;
        lHash := (lHash xor lFolded) * cFnvPrime32;
        Inc(lCur, 2);
      end;
      if lCur < lEnd then
        lHash := (lHash xor FoldWideChar(lCur^)) * cFnvPrime32;
    end;
    lHash := lHash xor (lHash shr 16);
    lHash := lHash * $85EBCA6B;
    lHash := lHash xor (lHash shr 13);
  end;
  if lHash = 0 then
    lHash := 1;
  Result := lHash;
{$IFDEF RICHINI_WHASH_RPLUS}
  {$UNDEF RICHINI_WHASH_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF RICHINI_WHASH_QPLUS}
  {$UNDEF RICHINI_WHASH_QPLUS}
  {$Q+}
{$ENDIF}
end;

function SlicesEqualWide(aPtr1: PWideChar; aLen1: Integer; aPtr2: PWideChar; aLen2: Integer;
  aCaseInsensitive: Boolean): Boolean;
var
  lCur1, lEnd1, lCur2: PWideChar;
  lPair1, lPair2, lFold1, lFold2: Cardinal;
begin
  if aLen1 <> aLen2 then
    Exit(False);
  if (aLen1 = 0) or (aPtr1 = aPtr2) then
    Exit(True);
  lCur1 := aPtr1;
  lEnd1 := aPtr1 + aLen1;
  lCur2 := aPtr2;
  if not aCaseInsensitive then
  begin
    {$IFDEF CPUX64}
    while NativeInt(lEnd1 - lCur1) >= 4 do
    begin
      if PUInt64(lCur1)^ <> PUInt64(lCur2)^ then
        Exit(False);
      Inc(lCur1, 4);
      Inc(lCur2, 4);
    end;
    {$ENDIF}
    {$IFDEF CPUX64}
  while NativeInt(lEnd1 - lCur1) >= 4 do
  begin
    if PUInt64(lCur1)^ = PUInt64(lCur2)^ then
    begin
      Inc(lCur1, 4);
      Inc(lCur2, 4);
      Continue;
    end;
    Break;
  end;
  {$ENDIF}
  while NativeInt(lEnd1 - lCur1) >= 2 do
    begin
      if PCardinal(lCur1)^ <> PCardinal(lCur2)^ then
        Exit(False);
      Inc(lCur1, 2);
      Inc(lCur2, 2);
    end;
    if lCur1 < lEnd1 then
      Exit(Word(lCur1^) = Word(lCur2^));
    Exit(True);
  end;

  {$IFDEF CPUX64}
  while NativeInt(lEnd1 - lCur1) >= 4 do
  begin
    if PUInt64(lCur1)^ = PUInt64(lCur2)^ then
    begin
      Inc(lCur1, 4);
      Inc(lCur2, 4);
      Continue;
    end;
    Break;
  end;
  {$ENDIF}
  while NativeInt(lEnd1 - lCur1) >= 2 do
  begin
    lPair1 := PCardinal(lCur1)^;
    lPair2 := PCardinal(lCur2)^;
    if lPair1 <> lPair2 then
    begin
      if ((lPair1 or lPair2) and $FF00FF00) = 0 then
      begin
        lFold1 := Cardinal(gUpperLatin1Table[lPair1 and $FF]) or
          (Cardinal(gUpperLatin1Table[(lPair1 shr 16) and $FF]) shl 16);
        lFold2 := Cardinal(gUpperLatin1Table[lPair2 and $FF]) or
          (Cardinal(gUpperLatin1Table[(lPair2 shr 16) and $FF]) shl 16);
        if lFold1 <> lFold2 then
          Exit(False);
      end else begin
        if (FoldWideChar(WideChar(lPair1 and $FFFF)) <> FoldWideChar(WideChar(lPair2 and $FFFF))) or
           (FoldWideChar(WideChar(lPair1 shr 16)) <> FoldWideChar(WideChar(lPair2 shr 16))) then
          Exit(False);
      end;
    end;
    Inc(lCur1, 2);
    Inc(lCur2, 2);
  end;
  if lCur1 < lEnd1 then
    if (lCur1^ <> lCur2^) and (FoldWideChar(lCur1^) <> FoldWideChar(lCur2^)) then
      Exit(False);
  Result := True;
end;

function TryDecodeAsciiToWide(aSrc: PByte; aLen: Integer; out aDest: UnicodeString): Boolean;
var
  lSrc, lEnd: PByte;
  lDst: PWideChar;
  lQuad: Cardinal;
  b: Byte;
begin
  if aLen = 0 then
  begin
    aDest := '';
    Exit(True);
  end;
  SetLength(aDest, aLen);
  lSrc := aSrc;
  lEnd := aSrc + aLen;
  lDst := PWideChar(aDest);
  while NativeInt(lEnd - lSrc) >= 4 do
  begin
    lQuad := PCardinal(lSrc)^;
    if (lQuad and $80808080) <> 0 then
    begin
      aDest := '';
      Exit(False);
    end;
    lDst[0] := WideChar(lQuad and $FF);
    lDst[1] := WideChar((lQuad shr 8) and $FF);
    lDst[2] := WideChar((lQuad shr 16) and $FF);
    lDst[3] := WideChar(lQuad shr 24);
    Inc(lSrc, 4);
    Inc(lDst, 4);
  end;
  while lSrc < lEnd do
  begin
    b := lSrc^;
    if b >= $80 then
    begin
      aDest := '';
      Exit(False);
    end;
    lDst^ := WideChar(b);
    Inc(lSrc);
    Inc(lDst);
  end;
  Result := True;
end;

function EncodeWideSliceToUtf8(aSrc: PWideChar; aLen: Integer; aDst: PByte): Integer; inline;
var
  i: Integer;
  w, w1, w2, w3: Word;
  cp: Cardinal;
  p: PByte;
begin
  p := aDst;
  i := 0;
  while i + 4 <= aLen do
  begin
    w := Word(aSrc[i]);
    w1 := Word(aSrc[i + 1]);
    w2 := Word(aSrc[i + 2]);
    w3 := Word(aSrc[i + 3]);
    if ((w or w1 or w2 or w3) and $FF80) = 0 then
    begin
      p[0] := Byte(w);
      p[1] := Byte(w1);
      p[2] := Byte(w2);
      p[3] := Byte(w3);
      Inc(p, 4);
      Inc(i, 4);
    end else
      Break;
  end;
  while i < aLen do
  begin
    w := Word(aSrc[i]);
    if w < $80 then
    begin
      p^ := Byte(w);
      Inc(p);
    end else if w < $800 then
    begin
      p[0] := Byte($C0 or (w shr 6));
      p[1] := Byte($80 or (w and $3F));
      Inc(p, 2);
    end else if (w >= $D800) and (w <= $DBFF) and (i + 1 < aLen) then
    begin
      w2 := Word(aSrc[i + 1]);
      if (w2 >= $DC00) and (w2 <= $DFFF) then
      begin
        cp := $10000 + ((Cardinal(w - $D800) shl 10) or Cardinal(w2 - $DC00));
        p[0] := Byte($F0 or (cp shr 18));
        p[1] := Byte($80 or ((cp shr 12) and $3F));
        p[2] := Byte($80 or ((cp shr 6) and $3F));
        p[3] := Byte($80 or (cp and $3F));
        Inc(p, 4);
        Inc(i);
      end else begin
        p[0] := Byte($E0 or (w shr 12));
        p[1] := Byte($80 or ((w shr 6) and $3F));
        p[2] := Byte($80 or (w and $3F));
        Inc(p, 3);
      end;
    end else begin
      p[0] := Byte($E0 or (w shr 12));
      p[1] := Byte($80 or ((w shr 6) and $3F));
      p[2] := Byte($80 or (w and $3F));
      Inc(p, 3);
    end;
    Inc(i);
  end;
  Result := Integer(p - aDst);
end;

function ParseIntFromSliceWide(aPtr: PWideChar; aLen, aDefault: Integer): Integer;
var
  i, lBase, lDigit, lStart: Integer;
  lNegative: Boolean;
  lNumber, lLimit: UInt64;
  lSigned: Int64;
  c: WideChar;
begin
  Result := aDefault;
  i := 0;
  while (i < aLen) and (aPtr[i] = ' ') do
    Inc(i);
  if i >= aLen then
    Exit;
  lNegative := aPtr[i] = '-';
  if lNegative or (aPtr[i] = '+') then
    Inc(i);
  lBase := 10;
  if (i + 1 < aLen) and (aPtr[i] = '0') and ((aPtr[i + 1] = 'x') or (aPtr[i + 1] = 'X')) then
    Inc(i);
  if (i < aLen) and ((aPtr[i] = '$') or (aPtr[i] = 'x') or (aPtr[i] = 'X')) then
  begin
    lBase := 16;
    Inc(i);
  end;
  if lBase = 16 then
    lLimit := High(Cardinal)
  else
    lLimit := UInt64(High(Integer)) + UInt64(Ord(lNegative));
  lNumber := 0;
  lStart := i;
  while (i < aLen) and (aPtr[i] <> #0) do
  begin
    c := aPtr[i];
    if (c >= '0') and (c <= '9') then
      lDigit := Ord(c) - Ord('0')
    else if (c >= 'a') and (c <= 'f') then
      lDigit := Ord(c) - Ord('a') + 10
    else if (c >= 'A') and (c <= 'F') then
      lDigit := Ord(c) - Ord('A') + 10
    else
      Exit;
    if lDigit >= lBase then
      Exit;
    lNumber := lNumber * UInt64(lBase) + UInt64(lDigit);
    if lNumber > lLimit then
      Exit;
    Inc(i);
  end;
  if i = lStart then
    Exit;
  lSigned := Int64(lNumber);
  if lNegative then
    lSigned := -lSigned;
  if lSigned > High(Integer) then
    Dec(lSigned, Int64(High(Cardinal)) + 1)
  else if lSigned < Low(Integer) then
    Inc(lSigned, Int64(High(Cardinal)) + 1);
  Result := Integer(lSigned);
end;
{$ENDIF}

function DefaultRichIniOptions: TRichIniOptions;
var
  lIndex: Integer;
begin
  Result.LoadEncoding := eoAutoDetect;
  Result.SaveEncoding := eoUTF8;
  Result.CustomEncoding := nil;
  Result.BomPolicy := bpAsSource;
  Result.NewlineMode := nlPlatform;
  Result.CaseSensitivity := csCaseSensitive;
  Result.AcceptMissingBracket := mbTreatAsKey;
  Result.CommentOwnership := coAttachToNext;
  Result.KeyValueDelimiter := '=';
  SetLength(Result.CommentPrefixes, Length(cDefaultCommentPrefixes));
  for lIndex := Low(cDefaultCommentPrefixes) to High(cDefaultCommentPrefixes) do
    Result.CommentPrefixes[lIndex] := cDefaultCommentPrefixes[lIndex];
  SetLength(Result.BooleanTrueValues, Length(cDefaultBooleanTrueValues));
  for lIndex := Low(cDefaultBooleanTrueValues) to High(cDefaultBooleanTrueValues) do
    Result.BooleanTrueValues[lIndex] := cDefaultBooleanTrueValues[lIndex];
  Result.BooleanTrueValue := cDefaultBooleanTrueValue;
  Result.BooleanFalseValue := cDefaultBooleanFalseValue;
end;

{ TRichIniLine }

constructor TRichIniLine.Create(const aKind: TRichIniLineKind; const aRawText: TRichIniString);
begin
  inherited Create;
  fKind := aKind;
  fRawText := aRawText;
end;

destructor TRichIniLine.Destroy;
begin
  ClearOwnedComments;
  fOwnedComments.Free;
  inherited;
end;

procedure TRichIniLine.AttachComment(aComment: TRichIniCommentLine);
begin
  if aComment = nil then
    Exit;
  if OwnedComments.IndexOf(aComment) < 0 then
  begin
    OwnedComments.Add(aComment);
    aComment.OwnerLine := Self;
  end;
end;

procedure TRichIniLine.ClearOwnedComments;
var
  i: Integer;
begin
  if fOwnedComments = nil then
    Exit;
  for i := 0 to fOwnedComments.Count - 1 do
    fOwnedComments[i].OwnerLine := nil;
  fOwnedComments.Clear;
end;

procedure TRichIniLine.DetachComment(aComment: TRichIniCommentLine);
begin
  if (fOwnedComments = nil) or (aComment = nil) then
    Exit;
  if fOwnedComments.Remove(aComment) >= 0 then
    aComment.OwnerLine := nil;
end;

function TRichIniLine.GetOwnedComments: TObjectList<TRichIniCommentLine>;
begin
  if fOwnedComments = nil then
    fOwnedComments := TObjectList<TRichIniCommentLine>.Create(False);
  Result := fOwnedComments;
end;

function TRichIniLine.OwnedCommentCount: Integer;
begin
  if fOwnedComments = nil then
    Result := 0
  else
    Result := fOwnedComments.Count;
end;

{ TRichIniCommentLine }

constructor TRichIniCommentLine.Create(const aRawText, aLeadingWhitespace, aPrefix, aCommentText: TRichIniString);
begin
  inherited Create(lkComment, aRawText);
  fLeadingWhitespace := aLeadingWhitespace;
  fPrefix := aPrefix;
  fText := aCommentText;
end;

{ TRichIniSectionLine }

constructor TRichIniSectionLine.Create(const aName, aRawText: TRichIniString);
begin
  inherited Create(lkSectionHeader, aRawText);
  fName := aName;
end;

{ TRichIniKeyLine }

constructor TRichIniKeyLine.Create(const aKey, aValue, aLookupKey: TRichIniString; const aDelimiter: Char;
  const aRawText: TRichIniString);
begin
  inherited Create(lkKeyValue, aRawText);
  fKey := aKey;
  fValue := aValue;
  fLookupKey := aLookupKey;
  fDelimiter := aDelimiter;
end;

{ TRichIniSectionBlock }

constructor TRichIniSectionBlock.Create(const aName, aLookupName: TRichIniString; const aNoHeader: Boolean);
begin
  CreateWithComparer(aName, aLookupName, aNoHeader, TFastCaseAwareComparer.{$IFDEF RICHINI_UTF8}OrdinalUtf8{$ELSE}Ordinal{$ENDIF});
end;

constructor TRichIniSectionBlock.CreateWithComparer(const aName, aLookupName: TRichIniString; const aNoHeader: Boolean;
  const aComparer: IEqualityComparer<TRichIniString>);
begin
  inherited Create;
  fName := aName;
  fLookupName := aLookupName;
  fNoHeader := aNoHeader;
  fKeyMap := TObjectDictionary<TRichIniString, TObjectList<TRichIniKeyLine>>.Create([doOwnsValues], aComparer);
  fKeyOrder := TList<TRichIniKeyLine>.Create;
end;

destructor TRichIniSectionBlock.Destroy;
begin
  fKeyOrder.Free;
  fKeyMap.Free;
  inherited;
end;

procedure TRichIniSectionBlock.AddKeyLine(aLine: TRichIniKeyLine);
var
  lList: TObjectList<TRichIniKeyLine>;
begin
  if not fKeyMap.TryGetValue(aLine.LookupKey, lList) then
  begin
    lList := TObjectList<TRichIniKeyLine>.Create(False);
    fKeyMap.Add(aLine.LookupKey, lList);
  end;
  lList.Add(aLine);
  fKeyOrder.Add(aLine);
end;

function TRichIniSectionBlock.KeyLines(const aToken: TRichIniString): TObjectList<TRichIniKeyLine>;
begin
  if not fKeyMap.TryGetValue(aToken, Result) then
    Result := nil;
end;

procedure TRichIniSectionBlock.RemoveKeyLine(aLine: TRichIniKeyLine);
var
  lList: TObjectList<TRichIniKeyLine>;
begin
  if not fKeyMap.TryGetValue(aLine.LookupKey, lList) then
    Exit;
  lList.Remove(aLine);
  if lList.Count = 0 then
    fKeyMap.Remove(aLine.LookupKey);
  fKeyOrder.Remove(aLine);
end;

{ TRichIniFile }

constructor TRichIniFile.Create(const aFileName: string; const aOptions: TRichIniOptions);
begin
  inherited Create{$IFNDEF RICHINI_UTF8}(aFileName){$ENDIF};
  InitUpperTables;
  fFileName := aFileName;
  fOptions := aOptions;
  EnsureOptionsDefaults;
  ClearDocument;
end;

constructor TRichIniFile.CreateFromStrings(const aLines: TArray<TRichIniString>; const aOptions: TRichIniOptions);
begin
  inherited Create{$IFNDEF RICHINI_UTF8}(''){$ENDIF};
  InitUpperTables;
  fFileName := '';
  fOptions := aOptions;
  EnsureOptionsDefaults;
  ClearDocument;
  fHasSource := False;
  fSourceEncoding := TEncoding.UTF8;
  fSourceBom := False;
  fDetectedNewline := PlatformNewline;
  ParseStringArray(aLines);
  fSourceEncoding := TEncoding.UTF8;
  fSourceBom := False;
  fHasSource := True;
  fDirty := False;
end;

destructor TRichIniFile.Destroy;
begin
  // Flat arrays own all slots; finalizing them performs zero allocations and never writes to freed objects.
  inherited;
end;

procedure TRichIniFile.EnsureOptionsDefaults;
var
  lIndex: Integer;
begin
  if Length(fOptions.CommentPrefixes) = 0 then
  begin
    SetLength(fOptions.CommentPrefixes, Length(cDefaultCommentPrefixes));
    for lIndex := Low(cDefaultCommentPrefixes) to High(cDefaultCommentPrefixes) do
      fOptions.CommentPrefixes[lIndex] := cDefaultCommentPrefixes[lIndex];
  end;
  fDefaultCommentPrefixes := (Length(fOptions.CommentPrefixes) = 3) and
    (fOptions.CommentPrefixes[0] = ';') and
    (fOptions.CommentPrefixes[1] = '#') and
    (fOptions.CommentPrefixes[2] = '//');

  if fOptions.KeyValueDelimiter = #0 then
    fOptions.KeyValueDelimiter := '=';
  if fOptions.KeyValueDelimiter = '=' then
  begin
    fDelimiterText := '=';
    fSingleCharDelimiter := True;
    fDelimChar := '=';
  end else begin
    fDelimiterText := TRichIniString(string(fOptions.KeyValueDelimiter));
    fSingleCharDelimiter := Length(fDelimiterText) = 1;
    if fSingleCharDelimiter then
      fDelimChar := fDelimiterText[1]
    else
      fDelimChar := #0;
  end;
  fCaseInsensitive := fOptions.CaseSensitivity = csCaseInsensitive;

  if Length(fOptions.BooleanTrueValues) = 0 then
  begin
    SetLength(fOptions.BooleanTrueValues, Length(cDefaultBooleanTrueValues));
    for lIndex := Low(cDefaultBooleanTrueValues) to High(cDefaultBooleanTrueValues) do
      fOptions.BooleanTrueValues[lIndex] := cDefaultBooleanTrueValues[lIndex];
  end;
  if fOptions.BooleanTrueValue = '' then
    fOptions.BooleanTrueValue := cDefaultBooleanTrueValue;
  if fOptions.BooleanFalseValue = '' then
    fOptions.BooleanFalseValue := cDefaultBooleanFalseValue;
end;

procedure TRichIniFile.InvalidateSectionCache;
begin
  fLastSectionValid := False;
  fLastSectionTailBlockIdx := 0;
  fPrevMissSectionPtr := nil;
  fLastSectionQuery := '';
end;

procedure TRichIniFile.ClearDocument;
begin
  if (fActiveLineCount = 0) and (fNextLineSlot = 1) and (fActiveBlockCount = 1) and (fNextBlockSlot = 2) and
     (fSourceText = '') and (not fHasSource) and (not fDirty) then
    Exit;
  InvalidateSectionCache;
  fSourceText := '';
  fLines := nil;
  fNextLineSlot := 1;
  fActiveLineCount := 0;
  fFirstDocLine := 0;
  fLastDocLine := 0;
  fBlocks := nil;
  fNextBlockSlot := 1;
  fActiveBlockCount := 0;
  fSectionBuckets := nil;
  fSectionBucketMask := 0;
  fSectionUniqueCount := 0;
  fDirty := False;
  fDetectedNewline := '';
  fSourceEncoding := nil;
  fSourceBom := False;
  fHasSource := False;
  CreateGlobalSection;
end;

function TRichIniFile.AllocLineSlot: Integer;
var
  lNewCap: Integer;
begin
  if fNextLineSlot >= Length(fLines) then
  begin
    lNewCap := Length(fLines) * 2;
    if lNewCap < 32 then
      lNewCap := 32;
    if lNewCap <= fNextLineSlot then
      lNewCap := fNextLineSlot + 16;
    SetLength(fLines, lNewCap);
  end;
  Result := fNextLineSlot;
  Inc(fNextLineSlot);
end;

function TRichIniFile.AllocBlockSlot: Integer;
var
  lNewCap: Integer;
begin
  if fNextBlockSlot >= Length(fBlocks) then
  begin
    lNewCap := Length(fBlocks) * 2;
    if lNewCap < 8 then
      lNewCap := 8;
    if lNewCap <= fNextBlockSlot then
      lNewCap := fNextBlockSlot + 8;
    SetLength(fBlocks, lNewCap);
  end;
  Result := fNextBlockSlot;
  Inc(fNextBlockSlot);
end;

procedure TRichIniFile.LinkDocEnd(aLineIdx: Integer);
begin
  fLines[aLineIdx].PrevDocIdx := fLastDocLine;
  fLines[aLineIdx].NextDocIdx := 0;
  if fLastDocLine <> 0 then
    fLines[fLastDocLine].NextDocIdx := aLineIdx
  else
    fFirstDocLine := aLineIdx;
  fLastDocLine := aLineIdx;
  Inc(fActiveLineCount);
end;

procedure TRichIniFile.LinkDocBefore(aTargetIdx, aNewIdx: Integer);
var
  lPrev: Integer;
begin
  if aTargetIdx = 0 then
  begin
    LinkDocEnd(aNewIdx);
    Exit;
  end;
  lPrev := fLines[aTargetIdx].PrevDocIdx;
  fLines[aNewIdx].PrevDocIdx := lPrev;
  fLines[aNewIdx].NextDocIdx := aTargetIdx;
  fLines[aTargetIdx].PrevDocIdx := aNewIdx;
  if lPrev <> 0 then
    fLines[lPrev].NextDocIdx := aNewIdx
  else
    fFirstDocLine := aNewIdx;
  Inc(fActiveLineCount);
end;

procedure TRichIniFile.LinkDocAfter(aTargetIdx, aNewIdx: Integer);
var
  lNext: Integer;
begin
  if aTargetIdx = 0 then
  begin
    // Insert at document beginning
    fLines[aNewIdx].PrevDocIdx := 0;
    fLines[aNewIdx].NextDocIdx := fFirstDocLine;
    if fFirstDocLine <> 0 then
      fLines[fFirstDocLine].PrevDocIdx := aNewIdx
    else
      fLastDocLine := aNewIdx;
    fFirstDocLine := aNewIdx;
    Inc(fActiveLineCount);
    Exit;
  end;
  lNext := fLines[aTargetIdx].NextDocIdx;
  fLines[aNewIdx].PrevDocIdx := aTargetIdx;
  fLines[aNewIdx].NextDocIdx := lNext;
  fLines[aTargetIdx].NextDocIdx := aNewIdx;
  if lNext <> 0 then
    fLines[lNext].PrevDocIdx := aNewIdx
  else
    fLastDocLine := aNewIdx;
  Inc(fActiveLineCount);
end;

procedure TRichIniFile.UnlinkDocLine(aLineIdx: Integer);
var
  lPrev, lNext, lBlockIdx: Integer;
begin
  if (fLines[aLineIdx].Flags and cLineFlagDeleted) <> 0 then
    Exit;
  fLines[aLineIdx].Flags := fLines[aLineIdx].Flags or cLineFlagDeleted;
  lPrev := fLines[aLineIdx].PrevDocIdx;
  lNext := fLines[aLineIdx].NextDocIdx;
  if lPrev <> 0 then
    fLines[lPrev].NextDocIdx := lNext
  else
    fFirstDocLine := lNext;
  if lNext <> 0 then
    fLines[lNext].PrevDocIdx := lPrev
  else
    fLastDocLine := lPrev;
  fLines[aLineIdx].PrevDocIdx := 0;
  fLines[aLineIdx].NextDocIdx := 0;
  Dec(fActiveLineCount);

  lBlockIdx := fLines[aLineIdx].BlockIdx;
  if (lBlockIdx <> 0) and (fBlocks[lBlockIdx].LastDocLineIdx = aLineIdx) then
  begin
    // Step back to keep LastDocLineIdx accurate when the tail line of a block is removed.
    while (lPrev <> 0) and (fLines[lPrev].BlockIdx <> lBlockIdx) do
      lPrev := fLines[lPrev].PrevDocIdx;
    fBlocks[lBlockIdx].LastDocLineIdx := lPrev;
  end;
end;

procedure TRichIniFile.AttachCommentIdx(aOwnerIdx, aCommentIdx: Integer);
var
  lCur: Integer;
begin
  if (aOwnerIdx = 0) or (aCommentIdx = 0) then
    Exit;
  if fLines[aCommentIdx].OwnerLineIdx = aOwnerIdx then
    Exit;
  if fLines[aCommentIdx].OwnerLineIdx <> 0 then
    DetachCommentIdx(aCommentIdx);
  fLines[aCommentIdx].OwnerLineIdx := aOwnerIdx;
  fLines[aCommentIdx].NextCommentIdx := 0;
  lCur := fLines[aOwnerIdx].FirstCommentIdx;
  if lCur = 0 then
  begin
    fLines[aOwnerIdx].FirstCommentIdx := aCommentIdx;
  end else begin
    while fLines[lCur].NextCommentIdx <> 0 do
      lCur := fLines[lCur].NextCommentIdx;
    fLines[lCur].NextCommentIdx := aCommentIdx;
  end;
end;

procedure TRichIniFile.DetachCommentIdx(aCommentIdx: Integer);
var
  lOwner, lCur, lPrev: Integer;
begin
  if aCommentIdx = 0 then
    Exit;
  lOwner := fLines[aCommentIdx].OwnerLineIdx;
  if lOwner = 0 then
    Exit;
  lPrev := 0;
  lCur := fLines[lOwner].FirstCommentIdx;
  while (lCur <> 0) and (lCur <> aCommentIdx) do
  begin
    lPrev := lCur;
    lCur := fLines[lCur].NextCommentIdx;
  end;
  if lCur = aCommentIdx then
  begin
    if lPrev <> 0 then
      fLines[lPrev].NextCommentIdx := fLines[aCommentIdx].NextCommentIdx
    else
      fLines[lOwner].FirstCommentIdx := fLines[aCommentIdx].NextCommentIdx;
  end;
  fLines[aCommentIdx].OwnerLineIdx := 0;
  fLines[aCommentIdx].NextCommentIdx := 0;
end;

procedure TRichIniFile.ClearOwnedCommentsIdx(aLineIdx: Integer);
var
  lCur, lNext: Integer;
begin
  lCur := fLines[aLineIdx].FirstCommentIdx;
  while lCur <> 0 do
  begin
    lNext := fLines[lCur].NextCommentIdx;
    fLines[lCur].OwnerLineIdx := 0;
    fLines[lCur].NextCommentIdx := 0;
    lCur := lNext;
  end;
  fLines[aLineIdx].FirstCommentIdx := 0;
end;

procedure TRichIniFile.GetLineKeySlice(aLineIdx: Integer; out aPtr: Pointer; out aLen: Integer);
var
  lLine: PLineRec;
begin
  lLine := @fLines[aLineIdx];
  if (lLine^.Flags and cLineFlagHasKeyStr) <> 0 then
  begin
    aPtr := PRichIniChar(lLine^.KeyStr);
    aLen := Length(lLine^.KeyStr);
  end else if (lLine^.Flags and cLineFlagSrcText) <> 0 then
  begin
    aLen := lLine^.KeyLen;
    if aLen > 0 then
      aPtr := PRichIniChar(fSourceText) + lLine^.KeyStart
    else
      aPtr := nil;
  end else begin
    aLen := lLine^.KeyLen;
    if aLen > 0 then
      aPtr := PRichIniChar(lLine^.RawStr) + lLine^.KeyStart
    else
      aPtr := nil;
  end;
end;

procedure TRichIniFile.GetLineValSlice(aLineIdx: Integer; out aPtr: Pointer; out aLen: Integer);
var
  lLine: PLineRec;
begin
  lLine := @fLines[aLineIdx];
  if (lLine^.Flags and cLineFlagHasValStr) <> 0 then
  begin
    aPtr := PRichIniChar(lLine^.ValStr);
    aLen := Length(lLine^.ValStr);
  end else if (lLine^.Flags and cLineFlagSrcText) <> 0 then
  begin
    aLen := lLine^.ValLen;
    if aLen > 0 then
      aPtr := PRichIniChar(fSourceText) + lLine^.ValStart
    else
      aPtr := nil;
  end else begin
    aLen := lLine^.ValLen;
    if aLen > 0 then
      aPtr := PRichIniChar(lLine^.RawStr) + lLine^.ValStart
    else
      aPtr := nil;
  end;
end;

procedure TRichIniFile.GetLineRawSlice(aLineIdx: Integer; out aPtr: Pointer; out aLen: Integer);
var
  lLine: PLineRec;
begin
  lLine := @fLines[aLineIdx];
  if (lLine^.Flags and cLineFlagHasRawStr) <> 0 then
  begin
    aPtr := PRichIniChar(lLine^.RawStr);
    aLen := Length(lLine^.RawStr);
  end else if (lLine^.Flags and cLineFlagSrcText) <> 0 then
  begin
    aLen := lLine^.RawLen;
    if aLen > 0 then
      aPtr := PRichIniChar(fSourceText) + lLine^.RawStart
    else
      aPtr := nil;
  end else begin
    aPtr := PRichIniChar(lLine^.RawStr);
    aLen := Length(lLine^.RawStr);
  end;
end;

procedure TRichIniFile.GetBlockNameSlice(aBlockIdx: Integer; out aPtr: Pointer; out aLen: Integer);
var
  lBlock: PSectionBlockRec;
  lHdrIdx: Integer;
begin
  lBlock := @fBlocks[aBlockIdx];
  if not lBlock^.HasNameSlice then
  begin
    aPtr := PRichIniChar(lBlock^.NameStr);
    aLen := Length(lBlock^.NameStr);
  end else begin
    aLen := lBlock^.NameLen;
    if aLen = 0 then
    begin
      aPtr := nil;
      Exit;
    end;
    lHdrIdx := lBlock^.HeaderLineIdx;
    if (lHdrIdx <> 0) and ((fLines[lHdrIdx].Flags and cLineFlagSrcText) = 0) then
      aPtr := PRichIniChar(fLines[lHdrIdx].RawStr) + lBlock^.NameStart
    else
      aPtr := PRichIniChar(fSourceText) + lBlock^.NameStart;
  end;
end;

function TRichIniFile.GetLineKeyString(aLineIdx: Integer): TRichIniString;
var
  lLine: PLineRec;
  p: Pointer;
  n: Integer;
begin
  lLine := @fLines[aLineIdx];
  if (lLine^.Flags and cLineFlagHasKeyStr) = 0 then
  begin
    GetLineKeySlice(aLineIdx, p, n);
    if n > 0 then
      SetString(lLine^.KeyStr, PRichIniChar(p), n)
    else
      lLine^.KeyStr := '';
    lLine^.Flags := lLine^.Flags or cLineFlagHasKeyStr;
  end;
  Result := lLine^.KeyStr;
end;

function TRichIniFile.GetLineValString(aLineIdx: Integer): TRichIniString;
var
  lLine: PLineRec;
  p: Pointer;
  n: Integer;
begin
  lLine := @fLines[aLineIdx];
  if (lLine^.Flags and cLineFlagHasValStr) = 0 then
  begin
    GetLineValSlice(aLineIdx, p, n);
    if n > 0 then
      SetString(lLine^.ValStr, PRichIniChar(p), n)
    else
      lLine^.ValStr := '';
    lLine^.Flags := lLine^.Flags or cLineFlagHasValStr;
  end;
  Result := lLine^.ValStr;
end;

function TRichIniFile.GetBlockNameString(aBlockIdx: Integer): TRichIniString;
var
  lBlock: PSectionBlockRec;
  p: Pointer;
  n: Integer;
begin
  lBlock := @fBlocks[aBlockIdx];
  if lBlock^.HasNameSlice then
  begin
    GetBlockNameSlice(aBlockIdx, p, n);
    if n > 0 then
      SetString(lBlock^.NameStr, PRichIniChar(p), n)
    else
      lBlock^.NameStr := '';
    lBlock^.HasNameSlice := False;
  end;
  Result := lBlock^.NameStr;
end;

function TRichIniFile.HashSlice(aPtr: Pointer; aLen: Integer): Cardinal;
begin
  {$IFDEF RICHINI_UTF8}
  Result := HashSliceUtf8(PAnsiChar(aPtr), aLen, fCaseInsensitive);
  {$ELSE}
  Result := HashSliceWide(PWideChar(aPtr), aLen, fCaseInsensitive);
  {$ENDIF}
end;

function TRichIniFile.HashStr(const aValue: TRichIniString): Cardinal;
begin
  Result := HashSlice(PRichIniChar(aValue), Length(aValue));
end;

function TRichIniFile.SlicesEqual(aPtr1: Pointer; aLen1: Integer; aPtr2: Pointer; aLen2: Integer): Boolean;
begin
  {$IFDEF RICHINI_UTF8}
  Result := SlicesEqualUtf8(PAnsiChar(aPtr1), aLen1, PAnsiChar(aPtr2), aLen2, fCaseInsensitive);
  {$ELSE}
  Result := SlicesEqualWide(PWideChar(aPtr1), aLen1, PWideChar(aPtr2), aLen2, fCaseInsensitive);
  {$ENDIF}
end;

function TRichIniFile.SliceEqualsStr(aPtr: Pointer; aLen: Integer; const aRight: TRichIniString): Boolean;
begin
  Result := SlicesEqual(aPtr, aLen, PRichIniChar(aRight), Length(aRight));
end;

procedure TRichIniFile.GrowSectionBuckets(aMinCapacity: Integer);
var
  lOld: TArray<TSectionHashSlot>;
  lNewCap, i: Integer;
  lMask, lSlot: Cardinal;
begin
  lNewCap := NextPowerOfTwo(aMinCapacity);
  lOld := fSectionBuckets;
  fSectionBuckets := nil;
  SetLength(fSectionBuckets, lNewCap);
  lMask := Cardinal(lNewCap - 1);
  fSectionBucketMask := lMask;
  for i := 0 to High(lOld) do
  begin
    if lOld[i].Hash = 0 then
      Continue;
    lSlot := lOld[i].Hash and lMask;
    while fSectionBuckets[lSlot].Hash <> 0 do
      lSlot := (lSlot + 1) and lMask;
    fSectionBuckets[lSlot] := lOld[i];
  end;
end;

procedure TRichIniFile.RegisterBlockInSectionMap(aBlockIdx: Integer);
var
  lHash, lSlot, lMask: Cardinal;
  lPtr, lSlotPtr: Pointer;
  lLen, lSlotLen, lTail: Integer;
begin
  InvalidateSectionCache;
  if (Length(fSectionBuckets) = 0) or ((fSectionUniqueCount + 1) * 2 > Length(fSectionBuckets)) then
    GrowSectionBuckets(Max(16, (fSectionUniqueCount + 1) * 2));

  GetBlockNameSlice(aBlockIdx, lPtr, lLen);
  lHash := fBlocks[aBlockIdx].NameHash;
  if lHash = 0 then
  begin
    lHash := HashSlice(lPtr, lLen);
    fBlocks[aBlockIdx].NameHash := lHash;
  end;

  lMask := fSectionBucketMask;
  lSlot := lHash and lMask;
  while True do
  begin
    if fSectionBuckets[lSlot].Hash = 0 then
    begin
      fSectionBuckets[lSlot].Hash := lHash;
      fSectionBuckets[lSlot].HeadBlockIdx := aBlockIdx;
      fSectionBuckets[lSlot].TailBlockIdx := aBlockIdx;
      Inc(fSectionUniqueCount);
      Exit;
    end;
    if fSectionBuckets[lSlot].Hash = lHash then
    begin
      GetBlockNameSlice(fSectionBuckets[lSlot].HeadBlockIdx, lSlotPtr, lSlotLen);
      if SlicesEqual(lPtr, lLen, lSlotPtr, lSlotLen) then
      begin
        lTail := fSectionBuckets[lSlot].TailBlockIdx;
        fBlocks[lTail].NextSameNameBlockIdx := aBlockIdx;
        fBlocks[aBlockIdx].PrevSameNameBlockIdx := lTail;
        fSectionBuckets[lSlot].TailBlockIdx := aBlockIdx;
        Exit;
      end;
    end;
    lSlot := (lSlot + 1) and lMask;
  end;
end;

procedure TRichIniFile.UnregisterBlockFromSectionMap(aBlockIdx: Integer);
var
  lHash, lSlot, lMask, lNextSlot, lIdeal: Cardinal;
  lPtr, lSlotPtr: Pointer;
  lLen, lSlotLen, lPrev, lNext: Integer;
begin
  InvalidateSectionCache;
  if Length(fSectionBuckets) = 0 then
    Exit;
  GetBlockNameSlice(aBlockIdx, lPtr, lLen);
  lHash := fBlocks[aBlockIdx].NameHash;
  lMask := fSectionBucketMask;
  lSlot := lHash and lMask;
  while fSectionBuckets[lSlot].Hash <> 0 do
  begin
    if fSectionBuckets[lSlot].Hash = lHash then
    begin
      GetBlockNameSlice(fSectionBuckets[lSlot].HeadBlockIdx, lSlotPtr, lSlotLen);
      if SlicesEqual(lPtr, lLen, lSlotPtr, lSlotLen) then
      begin
        lPrev := fBlocks[aBlockIdx].PrevSameNameBlockIdx;
        lNext := fBlocks[aBlockIdx].NextSameNameBlockIdx;
        if lPrev <> 0 then
          fBlocks[lPrev].NextSameNameBlockIdx := lNext
        else
          fSectionBuckets[lSlot].HeadBlockIdx := lNext;
        if lNext <> 0 then
          fBlocks[lNext].PrevSameNameBlockIdx := lPrev
        else
          fSectionBuckets[lSlot].TailBlockIdx := lPrev;
        fBlocks[aBlockIdx].PrevSameNameBlockIdx := 0;
        fBlocks[aBlockIdx].NextSameNameBlockIdx := 0;

        if fSectionBuckets[lSlot].HeadBlockIdx = 0 then
        begin
          // Backward-shift deletion keeps probe clusters dense with zero tombstones.
          Dec(fSectionUniqueCount);
          lNextSlot := (lSlot + 1) and lMask;
          while fSectionBuckets[lNextSlot].Hash <> 0 do
          begin
            lIdeal := fSectionBuckets[lNextSlot].Hash and lMask;
            if ((lNextSlot > lSlot) and ((lIdeal <= lSlot) or (lIdeal > lNextSlot))) or
               ((lNextSlot < lSlot) and ((lIdeal <= lSlot) and (lIdeal > lNextSlot))) then
            begin
              fSectionBuckets[lSlot] := fSectionBuckets[lNextSlot];
              lSlot := lNextSlot;
            end;
            lNextSlot := (lNextSlot + 1) and lMask;
          end;
          fSectionBuckets[lSlot].Hash := 0;
          fSectionBuckets[lSlot].HeadBlockIdx := 0;
          fSectionBuckets[lSlot].TailBlockIdx := 0;
        end;
        Exit;
      end;
    end;
    lSlot := (lSlot + 1) and lMask;
  end;
end;

function TRichIniFile.FindSectionSlot(const aSection: TRichIniString; aHash: Cardinal): Integer;
var
  lSlot, lMask: Cardinal;
  lSlotPtr: Pointer;
  lSlotLen, lSecLen: Integer;
  lSecPtr: PRichIniChar;
begin
  if Length(fSectionBuckets) = 0 then
    Exit(-1);
  lSecPtr := PRichIniChar(aSection);
  lSecLen := Length(aSection);
  lMask := fSectionBucketMask;
  lSlot := aHash and lMask;
  while fSectionBuckets[lSlot].Hash <> 0 do
  begin
    if fSectionBuckets[lSlot].Hash = aHash then
    begin
      GetBlockNameSlice(fSectionBuckets[lSlot].HeadBlockIdx, lSlotPtr, lSlotLen);
      {$IFDEF RICHINI_UTF8}
      if SlicesEqualUtf8(PAnsiChar(lSlotPtr), lSlotLen, lSecPtr, lSecLen, fCaseInsensitive) then
        Exit(Integer(lSlot));
      {$ELSE}
      if SlicesEqualWide(PWideChar(lSlotPtr), lSlotLen, lSecPtr, lSecLen, fCaseInsensitive) then
        Exit(Integer(lSlot));
      {$ENDIF}
    end;
    lSlot := (lSlot + 1) and lMask;
  end;
  Result := -1;
end;

function TRichIniFile.FindSectionTailBlock(const aSection: TRichIniString): Integer;
var
  lSlot: Integer;
  lHash: Cardinal;
  lSecPtr: Pointer;
begin
  lSecPtr := Pointer(aSection);
  if fLastSectionValid and (lSecPtr = Pointer(fLastSectionQuery)) then
    Exit(fLastSectionTailBlockIdx);
  {$IFDEF RICHINI_UTF8}
  lHash := HashSliceUtf8(PAnsiChar(aSection), Length(aSection), fCaseInsensitive);
  {$ELSE}
  lHash := HashSliceWide(PWideChar(aSection), Length(aSection), fCaseInsensitive);
  {$ENDIF}
  lSlot := FindSectionSlot(aSection, lHash);
  if lSlot < 0 then
    Exit(0);
  Result := fSectionBuckets[lSlot].TailBlockIdx;
  if lSecPtr = fPrevMissSectionPtr then
  begin
    // Cache only heap-owned strings with matching code page so assignment only bumps refcount (zero allocs).
    if (aSection <> '') and (StringRefCount(aSection) > 0)
       {$IFDEF RICHINI_UTF8}and (StringCodePage(aSection) = CP_UTF8){$ENDIF} then
    begin
      fLastSectionQuery := aSection;
      fLastSectionTailBlockIdx := Result;
      fLastSectionValid := True;
    end;
  end else
    fPrevMissSectionPtr := lSecPtr;
end;

function TRichIniFile.FindSectionHeadBlock(const aSection: TRichIniString): Integer;
var
  lSlot: Integer;
begin
  lSlot := FindSectionSlot(aSection, HashStr(aSection));
  if lSlot < 0 then
    Exit(0);
  Result := fSectionBuckets[lSlot].HeadBlockIdx;
end;

procedure TRichIniFile.CreateGlobalSection;
begin
  CreateSectionBlockFromStr('', True);
end;

function TRichIniFile.CreateSectionBlockFromSlice(aHeaderLineIdx, aNameStart, aNameLen: Integer;
  aSrcText: Boolean): Integer;
var
  lBlock: PSectionBlockRec;
begin
  Result := AllocBlockSlot;
  lBlock := @fBlocks[Result];
  lBlock^.Deleted := False;
  lBlock^.NoHeader := False;
  lBlock^.KeyIndexBuilt := False;
  lBlock^.HasNameSlice := True;
  lBlock^.NameStart := aNameStart;
  lBlock^.NameLen := aNameLen;
  lBlock^.HeaderLineIdx := aHeaderLineIdx;
  lBlock^.LastDocLineIdx := aHeaderLineIdx;
  if aNameLen > 0 then
  begin
    if aSrcText then
      lBlock^.NameHash := HashSlice(PRichIniChar(fSourceText) + aNameStart, aNameLen)
    else
      lBlock^.NameHash := HashSlice(PRichIniChar(fLines[aHeaderLineIdx].RawStr) + aNameStart, aNameLen);
  end else
    lBlock^.NameHash := HashSlice(nil, 0);
  Inc(fActiveBlockCount);
  RegisterBlockInSectionMap(Result);
end;

function TRichIniFile.CreateSectionBlockFromStr(const aSection: TRichIniString; aNoHeader: Boolean): Integer;
var
  lBlock: PSectionBlockRec;
begin
  Result := AllocBlockSlot;
  lBlock := @fBlocks[Result];
  lBlock^.Deleted := False;
  lBlock^.NoHeader := aNoHeader;
  lBlock^.KeyIndexBuilt := False;
  lBlock^.HasNameSlice := False;
  lBlock^.NameStr := aSection;
  lBlock^.NameHash := HashStr(aSection);
  Inc(fActiveBlockCount);
  RegisterBlockInSectionMap(Result);
end;

procedure TRichIniFile.GrowBlockKeyBuckets(aBlockIdx, aMinCapacity: Integer);
var
  lBlock: PSectionBlockRec;
  lOld: TArray<TKeyHashSlot>;
  lNewCap, i: Integer;
  lMask, lSlot: Cardinal;
begin
  lBlock := @fBlocks[aBlockIdx];
  lNewCap := NextPowerOfTwo(aMinCapacity);
  lOld := lBlock^.KeyBuckets;
  lBlock^.KeyBuckets := nil;
  SetLength(lBlock^.KeyBuckets, lNewCap);
  lMask := Cardinal(lNewCap - 1);
  lBlock^.KeyBucketMask := lMask;
  for i := 0 to High(lOld) do
  begin
    if lOld[i].Hash = 0 then
      Continue;
    lSlot := lOld[i].Hash and lMask;
    while lBlock^.KeyBuckets[lSlot].Hash <> 0 do
      lSlot := (lSlot + 1) and lMask;
    lBlock^.KeyBuckets[lSlot] := lOld[i];
  end;
end;

procedure TRichIniFile.InsertKeyIntoBlockBuckets(aBlockIdx, aLineIdx: Integer; aKeyHash: Cardinal);
var
  lBlock: PSectionBlockRec;
  lMask, lSlot: Cardinal;
  lKeyPtr, lSlotPtr: Pointer;
  lKeyLen, lSlotLen, lPrevLast: Integer;
begin
  lBlock := @fBlocks[aBlockIdx];
  if (Length(lBlock^.KeyBuckets) = 0) or ((lBlock^.KeyUniqueCount + 1) * 2 > Length(lBlock^.KeyBuckets)) then
    GrowBlockKeyBuckets(aBlockIdx, Max(8, (lBlock^.KeyUniqueCount + 1) * 2));

  GetLineKeySlice(aLineIdx, lKeyPtr, lKeyLen);
  lMask := lBlock^.KeyBucketMask;
  lSlot := aKeyHash and lMask;
  while True do
  begin
    if lBlock^.KeyBuckets[lSlot].Hash = 0 then
    begin
      lBlock^.KeyBuckets[lSlot].Hash := aKeyHash;
      lBlock^.KeyBuckets[lSlot].LastLineIdx := aLineIdx;
      fLines[aLineIdx].PrevDupKeyIdx := 0;
      fLines[aLineIdx].NextDupKeyIdx := 0;
      Inc(lBlock^.KeyUniqueCount);
      Exit;
    end;
    if lBlock^.KeyBuckets[lSlot].Hash = aKeyHash then
    begin
      lPrevLast := lBlock^.KeyBuckets[lSlot].LastLineIdx;
      GetLineKeySlice(lPrevLast, lSlotPtr, lSlotLen);
      if SlicesEqual(lKeyPtr, lKeyLen, lSlotPtr, lSlotLen) then
      begin
        fLines[lPrevLast].NextDupKeyIdx := aLineIdx;
        fLines[aLineIdx].PrevDupKeyIdx := lPrevLast;
        fLines[aLineIdx].NextDupKeyIdx := 0;
        lBlock^.KeyBuckets[lSlot].LastLineIdx := aLineIdx;
        Exit;
      end;
    end;
    lSlot := (lSlot + 1) and lMask;
  end;
end;

procedure TRichIniFile.RemoveKeyFromBlockBuckets(aBlockIdx, aLineIdx: Integer);
var
  lBlock: PSectionBlockRec;
  lPrevDup, lNextDup, lKeyLen, lSlotLen: Integer;
  lKeyPtr, lSlotPtr: Pointer;
  lHash, lMask, lSlot, lNextSlot, lIdeal: Cardinal;
begin
  lBlock := @fBlocks[aBlockIdx];
  if not lBlock^.KeyIndexBuilt then
    Exit;

  lPrevDup := fLines[aLineIdx].PrevDupKeyIdx;
  lNextDup := fLines[aLineIdx].NextDupKeyIdx;
  if lPrevDup <> 0 then
    fLines[lPrevDup].NextDupKeyIdx := lNextDup;
  if lNextDup <> 0 then
  begin
    fLines[lNextDup].PrevDupKeyIdx := lPrevDup;
    fLines[aLineIdx].PrevDupKeyIdx := 0;
    fLines[aLineIdx].NextDupKeyIdx := 0;
    // aLineIdx was not the last occurrence; the bucket still points to the last occurrence.
    Exit;
  end;

  fLines[aLineIdx].PrevDupKeyIdx := 0;
  fLines[aLineIdx].NextDupKeyIdx := 0;

  if Length(lBlock^.KeyBuckets) = 0 then
    Exit;
  GetLineKeySlice(aLineIdx, lKeyPtr, lKeyLen);
  lHash := HashSlice(lKeyPtr, lKeyLen);
  lMask := lBlock^.KeyBucketMask;
  lSlot := lHash and lMask;
  while lBlock^.KeyBuckets[lSlot].Hash <> 0 do
  begin
    if lBlock^.KeyBuckets[lSlot].Hash = lHash then
    begin
      if lBlock^.KeyBuckets[lSlot].LastLineIdx = aLineIdx then
      begin
        if lPrevDup <> 0 then
        begin
          lBlock^.KeyBuckets[lSlot].LastLineIdx := lPrevDup;
          Exit;
        end;
        Dec(lBlock^.KeyUniqueCount);
        lNextSlot := (lSlot + 1) and lMask;
        while lBlock^.KeyBuckets[lNextSlot].Hash <> 0 do
        begin
          lIdeal := lBlock^.KeyBuckets[lNextSlot].Hash and lMask;
          if ((lNextSlot > lSlot) and ((lIdeal <= lSlot) or (lIdeal > lNextSlot))) or
             ((lNextSlot < lSlot) and ((lIdeal <= lSlot) and (lIdeal > lNextSlot))) then
          begin
            lBlock^.KeyBuckets[lSlot] := lBlock^.KeyBuckets[lNextSlot];
            lSlot := lNextSlot;
          end;
          lNextSlot := (lNextSlot + 1) and lMask;
        end;
        lBlock^.KeyBuckets[lSlot].Hash := 0;
        lBlock^.KeyBuckets[lSlot].LastLineIdx := 0;
        Exit;
      end else begin
        GetLineKeySlice(lBlock^.KeyBuckets[lSlot].LastLineIdx, lSlotPtr, lSlotLen);
        if SlicesEqual(lKeyPtr, lKeyLen, lSlotPtr, lSlotLen) then
          Exit;
      end;
    end;
    lSlot := (lSlot + 1) and lMask;
  end;
end;

procedure TRichIniFile.EnsureBlockKeyIndex(aBlockIdx: Integer);
var
  lBlock: PSectionBlockRec;
  lLineIdx, lKeyLen: Integer;
  lKeyPtr: Pointer;
  lHash: Cardinal;
begin
  lBlock := @fBlocks[aBlockIdx];
  if lBlock^.KeyIndexBuilt then
    Exit;
  lBlock^.KeyIndexBuilt := True;
  lBlock^.KeyUniqueCount := 0;
  if lBlock^.KeyLineCount = 0 then
    Exit;

  GrowBlockKeyBuckets(aBlockIdx, Max(8, lBlock^.KeyLineCount * 2));
  lLineIdx := lBlock^.FirstKeyLineIdx;
  while lLineIdx <> 0 do
  begin
    GetLineKeySlice(lLineIdx, lKeyPtr, lKeyLen);
    lHash := HashSlice(lKeyPtr, lKeyLen);
    InsertKeyIntoBlockBuckets(aBlockIdx, lLineIdx, lHash);
    lLineIdx := fLines[lLineIdx].NextBlockKeyIdx;
  end;
end;

function TRichIniFile.FindLastKeyInBlock(aBlockIdx: Integer; const aKey: TRichIniString; aKeyHash: Cardinal): Integer;
var
  lBlock: PSectionBlockRec;
  lMask, lSlot: Cardinal;
  lCandIdx, lCandLen, lKeyLen: Integer;
  lCandPtr: Pointer;
  lKeyPtr: PRichIniChar;
begin
  lBlock := @fBlocks[aBlockIdx];
  if lBlock^.KeyLineCount = 0 then
    Exit(0);
  if not lBlock^.KeyIndexBuilt then
    EnsureBlockKeyIndex(aBlockIdx);
  if Length(lBlock^.KeyBuckets) = 0 then
    Exit(0);
  lKeyPtr := PRichIniChar(aKey);
  lKeyLen := Length(aKey);
  lMask := lBlock^.KeyBucketMask;
  lSlot := aKeyHash and lMask;
  while lBlock^.KeyBuckets[lSlot].Hash <> 0 do
  begin
    if lBlock^.KeyBuckets[lSlot].Hash = aKeyHash then
    begin
      lCandIdx := lBlock^.KeyBuckets[lSlot].LastLineIdx;
      GetLineKeySlice(lCandIdx, lCandPtr, lCandLen);
      {$IFDEF RICHINI_UTF8}
      if SlicesEqualUtf8(PAnsiChar(lCandPtr), lCandLen, lKeyPtr, lKeyLen, fCaseInsensitive) then
        Exit(lCandIdx);
      {$ELSE}
      if SlicesEqualWide(PWideChar(lCandPtr), lCandLen, lKeyPtr, lKeyLen, fCaseInsensitive) then
        Exit(lCandIdx);
      {$ENDIF}
    end;
    lSlot := (lSlot + 1) and lMask;
  end;
  Result := 0;
end;

function TRichIniFile.FindLastKeyLineIdx(const aSection, aKey: TRichIniString): Integer;
var
  lBlockIdx: Integer;
  lKeyHash: Cardinal;
begin
  if fLastSectionValid and (Pointer(aSection) = Pointer(fLastSectionQuery)) then
    lBlockIdx := fLastSectionTailBlockIdx
  else
    lBlockIdx := FindSectionTailBlock(aSection);
  if lBlockIdx = 0 then
    Exit(0);
  {$IFDEF RICHINI_UTF8}
  lKeyHash := HashSliceUtf8(PAnsiChar(aKey), Length(aKey), fCaseInsensitive);
  {$ELSE}
  lKeyHash := HashSliceWide(PWideChar(aKey), Length(aKey), fCaseInsensitive);
  {$ENDIF}
  while lBlockIdx <> 0 do
  begin
    Result := FindLastKeyInBlock(lBlockIdx, aKey, lKeyHash);
    if Result <> 0 then
      Exit;
    lBlockIdx := fBlocks[lBlockIdx].PrevSameNameBlockIdx;
  end;
  Result := 0;
end;

function TRichIniFile.FindKeyLineIdxByIndex(const aSection, aKey: TRichIniString; aKeyIndex: Integer): Integer;
var
  lBlockIdx, lLastIdx, lCurIdx, lBlockMatches, lSeen, lSkip: Integer;
  lKeyHash: Cardinal;
begin
  Result := 0;
  if aKeyIndex < 0 then
    Exit;
  lBlockIdx := FindSectionHeadBlock(aSection);
  if lBlockIdx = 0 then
    Exit;
  lKeyHash := HashStr(aKey);
  lSeen := 0;
  while lBlockIdx <> 0 do
  begin
    lLastIdx := FindLastKeyInBlock(lBlockIdx, aKey, lKeyHash);
    if lLastIdx <> 0 then
    begin
      lBlockMatches := 0;
      lCurIdx := lLastIdx;
      while lCurIdx <> 0 do
      begin
        Inc(lBlockMatches);
        lCurIdx := fLines[lCurIdx].PrevDupKeyIdx;
      end;
      if aKeyIndex < lSeen + lBlockMatches then
      begin
        // Target is (lSeen + lBlockMatches - 1 - aKeyIndex) steps back from lLastIdx.
        lSkip := (lSeen + lBlockMatches - 1) - aKeyIndex;
        lCurIdx := lLastIdx;
        while lSkip > 0 do
        begin
          lCurIdx := fLines[lCurIdx].PrevDupKeyIdx;
          Dec(lSkip);
        end;
        Exit(lCurIdx);
      end;
      Inc(lSeen, lBlockMatches);
    end;
    lBlockIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
  end;
end;

function TRichIniFile.EnsureSectionBlockForWrite(const aSection: TRichIniString): Integer;
var
  lHeaderIdx: Integer;
  lLine: PLineRec;
begin
  Result := FindSectionTailBlock(aSection);
  if Result <> 0 then
    Exit;

  if aSection = '' then
  begin
    Result := CreateSectionBlockFromStr('', True);
    Exit;
  end;

  Result := CreateSectionBlockFromStr(aSection, False);
  lHeaderIdx := AllocLineSlot;
  lLine := @fLines[lHeaderIdx];
  lLine^.Kind := lkSectionHeader;
  lLine^.Flags := cLineFlagModified or cLineFlagHasKeyStr or cLineFlagHasRawStr;
  lLine^.BlockIdx := Result;
  lLine^.KeyStr := aSection;
  lLine^.RawStr := '[' + aSection + ']';
  LinkDocEnd(lHeaderIdx);
  fBlocks[Result].HeaderLineIdx := lHeaderIdx;
  fBlocks[Result].LastDocLineIdx := lHeaderIdx;
  fDirty := True;
end;

function TRichIniFile.FindBlockLastDocLine(aBlockIdx: Integer): Integer;
var
  lIdx: Integer;
begin
  if aBlockIdx = 0 then
    Exit(fLastDocLine);
  lIdx := fBlocks[aBlockIdx].LastDocLineIdx;
  if (lIdx <> 0) and ((fLines[lIdx].Flags and cLineFlagDeleted) = 0) and (fLines[lIdx].BlockIdx = aBlockIdx) then
    Exit(lIdx);
  lIdx := fLastDocLine;
  while lIdx <> 0 do
  begin
    if fLines[lIdx].BlockIdx = aBlockIdx then
    begin
      fBlocks[aBlockIdx].LastDocLineIdx := lIdx;
      Exit(lIdx);
    end;
    lIdx := fLines[lIdx].PrevDocIdx;
  end;
  Result := 0;
end;

procedure TRichIniFile.RemoveOwnedCommentsIdx(aLineIdx: Integer);
var
  lCommentIdx: Integer;
begin
  if aLineIdx = 0 then
    Exit;
  while fLines[aLineIdx].FirstCommentIdx <> 0 do
  begin
    lCommentIdx := fLines[aLineIdx].FirstCommentIdx;
    DetachCommentIdx(lCommentIdx);
    if (fLines[lCommentIdx].Flags and cLineFlagDeleted) = 0 then
    begin
      UnlinkDocLine(lCommentIdx);
      fDirty := True;
    end;
  end;
end;

procedure TRichIniFile.DeleteKeyLineIdx(aLineIdx: Integer);
var
  lBlockIdx, lPrevKey, lNextKey: Integer;
begin
  if (aLineIdx = 0) or ((fLines[aLineIdx].Flags and cLineFlagDeleted) <> 0) then
    Exit;
  RemoveOwnedCommentsIdx(aLineIdx);
  lBlockIdx := fLines[aLineIdx].BlockIdx;
  if lBlockIdx <> 0 then
  begin
    RemoveKeyFromBlockBuckets(lBlockIdx, aLineIdx);
    lPrevKey := fLines[aLineIdx].PrevBlockKeyIdx;
    lNextKey := fLines[aLineIdx].NextBlockKeyIdx;
    if lPrevKey <> 0 then
      fLines[lPrevKey].NextBlockKeyIdx := lNextKey
    else
      fBlocks[lBlockIdx].FirstKeyLineIdx := lNextKey;
    if lNextKey <> 0 then
      fLines[lNextKey].PrevBlockKeyIdx := lPrevKey
    else
      fBlocks[lBlockIdx].LastKeyLineIdx := lPrevKey;
    fLines[aLineIdx].PrevBlockKeyIdx := 0;
    fLines[aLineIdx].NextBlockKeyIdx := 0;
    Dec(fBlocks[lBlockIdx].KeyLineCount);
  end;
  UnlinkDocLine(aLineIdx);
  fDirty := True;
end;

procedure TRichIniFile.DeleteNonKeyLineIdx(aLineIdx: Integer);
begin
  if (aLineIdx = 0) or ((fLines[aLineIdx].Flags and cLineFlagDeleted) <> 0) then
    Exit;
  if fLines[aLineIdx].Kind = lkComment then
    DetachCommentIdx(aLineIdx)
  else
    ClearOwnedCommentsIdx(aLineIdx);
  UnlinkDocLine(aLineIdx);
  fDirty := True;
end;

procedure TRichIniFile.ParseSingleLineSlice(aLineIdx: Integer; aBase: Pointer; aStart, aLen: Integer;
  aIsSrcText: Boolean; var aCurBlockIdx, aLastContentIdx: Integer; var aPending: TArray<Integer>;
  var aPendingCount: Integer);
var
  p: PRichIniChar;
  lLine: PLineRec;
  lBlock: PSectionBlockRec;
  lTrimStart, lTrimEnd, lTrimLen, lEndOff, i: Integer;
  lSrcFlag: Byte;
  c: TRichIniChar;
  lPrefixLen, lCommentStart: Integer;
  lPrefix: TRichIniString;
  lMatchedComment: Boolean;
  lClosingPos, lSecStart, lSecEnd: Integer;
  lDelimPos, lDelimLen, lKeyStart, lKeyEnd, lValStart, lValEnd, lPrevKey: Integer;
begin
  p := PRichIniChar(aBase);
  lLine := @fLines[aLineIdx];
  if aIsSrcText then
    lSrcFlag := cLineFlagSrcText
  else
    lSrcFlag := cLineFlagSrcRaw;
  lLine^.RawStart := aStart;
  lLine^.RawLen := aLen;
  lLine^.Flags := lSrcFlag;

  lEndOff := aStart + aLen - 1;
  lTrimStart := aStart;
  while (lTrimStart <= lEndOff) and ((p[lTrimStart] = ' ') or (p[lTrimStart] = #9)) do
    Inc(lTrimStart);

  if lTrimStart > lEndOff then
  begin
    lLine^.Kind := lkBlank;
    lLine^.BlockIdx := aCurBlockIdx;
    fBlocks[aCurBlockIdx].LastDocLineIdx := aLineIdx;
    Exit;
  end;

  lTrimEnd := lEndOff;
  while (lTrimEnd >= lTrimStart) and ((p[lTrimEnd] = ' ') or (p[lTrimEnd] = #9)) do
    Dec(lTrimEnd);
  lTrimLen := lTrimEnd - lTrimStart + 1;

  c := p[lTrimStart];
  lMatchedComment := False;
  lPrefixLen := 0;
  if fDefaultCommentPrefixes then
  begin
    if (c = ';') or (c = '#') then
    begin
      lMatchedComment := True;
      lPrefixLen := 1;
    end else if (c = '/') and (lTrimLen >= 2) and (p[lTrimStart + 1] = '/') then
    begin
      lMatchedComment := True;
      lPrefixLen := 2;
    end;
  end else begin
    for i := 0 to High(fOptions.CommentPrefixes) do
    begin
      lPrefix := fOptions.CommentPrefixes[i];
      lPrefixLen := Length(lPrefix);
      if (lPrefixLen > 0) and (lTrimLen >= lPrefixLen) and (c = lPrefix[1]) and
         ((lPrefixLen = 1) or CompareMem(p + lTrimStart, PRichIniChar(lPrefix), lPrefixLen * SizeOf(TRichIniChar))) then
      begin
        lMatchedComment := True;
        Break;
      end;
    end;
  end;

  if lMatchedComment then
  begin
    lCommentStart := lTrimStart + lPrefixLen;
    while (lCommentStart <= lEndOff) and ((p[lCommentStart] = ' ') or (p[lCommentStart] = #9)) do
      Inc(lCommentStart);
    lLine^.Kind := lkComment;
    lLine^.BlockIdx := aCurBlockIdx;
    lLine^.KeyStart := lTrimStart;
    lLine^.KeyLen := lPrefixLen;
    if lCommentStart <= lEndOff then
    begin
      lLine^.ValStart := lCommentStart;
      lLine^.ValLen := lEndOff - lCommentStart + 1;
    end else begin
      lLine^.ValStart := 0;
      lLine^.ValLen := 0;
    end;
    fBlocks[aCurBlockIdx].LastDocLineIdx := aLineIdx;

    case fOptions.CommentOwnership of
      coAttachToNext:
        begin
          if aPendingCount >= Length(aPending) then
          begin
            if Length(aPending) = 0 then
              SetLength(aPending, 8)
            else
              SetLength(aPending, Length(aPending) * 2);
          end;
          aPending[aPendingCount] := aLineIdx;
          Inc(aPendingCount);
        end;
      coAttachToPrev:
        if aLastContentIdx <> 0 then
          AttachCommentIdx(aLastContentIdx, aLineIdx);
    end;
    Exit;
  end;

  if c = '[' then
  begin
    lClosingPos := -1;
    for i := lTrimStart + 1 to lEndOff do
      if p[i] = ']' then
      begin
        lClosingPos := i;
        Break;
      end;
    if (lClosingPos > lTrimStart) or
       ((lClosingPos < 0) and (fOptions.AcceptMissingBracket = mbAcceptAsSection)) then
    begin
      lSecStart := lTrimStart + 1;
      if lClosingPos > lTrimStart then
        lSecEnd := lClosingPos - 1
      else
        lSecEnd := lEndOff;
      while (lSecStart <= lSecEnd) and ((p[lSecStart] = ' ') or (p[lSecStart] = #9)) do
        Inc(lSecStart);
      while (lSecEnd >= lSecStart) and ((p[lSecEnd] = ' ') or (p[lSecEnd] = #9)) do
        Dec(lSecEnd);

      lLine^.Kind := lkSectionHeader;
      if lSecStart <= lSecEnd then
      begin
        lLine^.KeyStart := lSecStart;
        lLine^.KeyLen := lSecEnd - lSecStart + 1;
      end else begin
        lLine^.KeyStart := 0;
        lLine^.KeyLen := 0;
      end;
      aCurBlockIdx := CreateSectionBlockFromSlice(aLineIdx, lLine^.KeyStart, lLine^.KeyLen, aIsSrcText);
      // Re-fetch lLine pointer in case future code resizes fLines (CreateSectionBlock only touches fBlocks).
      fLines[aLineIdx].BlockIdx := aCurBlockIdx;
      if aPendingCount > 0 then
      begin
        for i := 0 to aPendingCount - 1 do
          AttachCommentIdx(aLineIdx, aPending[i]);
        aPendingCount := 0;
      end;
      aLastContentIdx := aLineIdx;
      Exit;
    end;
  end;

  // Key=Value line (dominant hot path)
  lDelimPos := -1;
  if fSingleCharDelimiter then
  begin
    lDelimLen := 1;
    for i := lTrimStart to lEndOff do
      if p[i] = fDelimChar then
      begin
        lDelimPos := i;
        Break;
      end;
  end else begin
    lDelimLen := Length(fDelimiterText);
    for i := lTrimStart to lEndOff - lDelimLen + 1 do
      if (p[i] = fDelimiterText[1]) and
         CompareMem(p + i, PRichIniChar(fDelimiterText), lDelimLen * SizeOf(TRichIniChar)) then
      begin
        lDelimPos := i;
        Break;
      end;
  end;

  lKeyStart := lTrimStart;
  if lDelimPos >= 0 then
    lKeyEnd := lDelimPos - 1
  else
    lKeyEnd := lTrimEnd;
  while (lKeyEnd >= lKeyStart) and ((p[lKeyEnd] = ' ') or (p[lKeyEnd] = #9)) do
    Dec(lKeyEnd);

  if lKeyStart <= lKeyEnd then
  begin
    lLine^.KeyStart := lKeyStart;
    lLine^.KeyLen := lKeyEnd - lKeyStart + 1;
  end else begin
    lLine^.KeyStart := 0;
    lLine^.KeyLen := 0;
  end;

  if lDelimPos >= 0 then
  begin
    lValStart := lDelimPos + lDelimLen;
    while (lValStart <= lEndOff) and ((p[lValStart] = ' ') or (p[lValStart] = #9)) do
      Inc(lValStart);
    lValEnd := lEndOff;
    while (lValEnd >= lValStart) and ((p[lValEnd] = ' ') or (p[lValEnd] = #9)) do
      Dec(lValEnd);
    if lValStart <= lValEnd then
    begin
      lLine^.ValStart := lValStart;
      lLine^.ValLen := lValEnd - lValStart + 1;
    end else begin
      lLine^.ValStart := 0;
      lLine^.ValLen := 0;
    end;
  end else begin
    lLine^.ValStart := 0;
    lLine^.ValLen := 0;
  end;

  lLine^.Kind := lkKeyValue;
  lLine^.Delimiter := fOptions.KeyValueDelimiter;
  lLine^.BlockIdx := aCurBlockIdx;

  // Append to block's key list (lazy key hash index is built on first lookup in this block).
  lBlock := @fBlocks[aCurBlockIdx];
  lPrevKey := lBlock^.LastKeyLineIdx;
  lLine^.PrevBlockKeyIdx := lPrevKey;
  if lPrevKey <> 0 then
    fLines[lPrevKey].NextBlockKeyIdx := aLineIdx
  else
    lBlock^.FirstKeyLineIdx := aLineIdx;
  lBlock^.LastKeyLineIdx := aLineIdx;
  lBlock^.LastDocLineIdx := aLineIdx;
  Inc(lBlock^.KeyLineCount);

  if aPendingCount > 0 then
  begin
    for i := 0 to aPendingCount - 1 do
      AttachCommentIdx(aLineIdx, aPending[i]);
    aPendingCount := 0;
  end;
  aLastContentIdx := aLineIdx;
end;

procedure TRichIniFile.ParseSourceBuffer;
var
  lLen, lSampleLen, lSampleLines, lEstimatedLines, lLinesCap: Integer;
  lIdx, lLineStart, lLineIdx, lTrimStart, lDelimPos, lKeyEnd, lValStart, lValEnd, lPrevKey, i: Integer;
  lCurBlockIdx, lLastContentIdx, lPendingCount: Integer;
  lPending: TArray<Integer>;
  p: PRichIniChar;
  lLine: PLineRec;
  lBlock: PSectionBlockRec;
  lNewlineFound, lFastMode: Boolean;
  lDelim: TRichIniChar;
  c: TRichIniChar;
begin
  if fActiveBlockCount = 0 then
    CreateGlobalSection;
  lCurBlockIdx := 1;
  lLastContentIdx := 0;
  lPendingCount := 0;
  lLen := Length(fSourceText);
  p := PRichIniChar(fSourceText);

  if lLen = 0 then
  begin
    SetLength(fLines, 4);
    lLineIdx := AllocLineSlot;
    LinkDocEnd(lLineIdx);
    ParseSingleLineSlice(lLineIdx, p, 0, 0, True, lCurBlockIdx, lLastContentIdx, lPending, lPendingCount);
    Exit;
  end;

  // Estimate line count from the first 4 KB with a 6.25% safety margin to avoid late 2x realloc.
  lSampleLen := lLen;
  if lSampleLen > 4096 then
    lSampleLen := 4096;
  lSampleLines := 1;
  lIdx := 0;
  while lIdx < lSampleLen do
  begin
    if p[lIdx] = #10 then
      Inc(lSampleLines)
    else if p[lIdx] = #13 then
    begin
      Inc(lSampleLines);
      if (lIdx + 1 < lSampleLen) and (p[lIdx + 1] = #10) then
        Inc(lIdx);
    end;
    Inc(lIdx);
  end;
  if lSampleLen < lLen then
  begin
    lEstimatedLines := Integer((Int64(lLen) * lSampleLines) div lSampleLen);
    lEstimatedLines := lEstimatedLines + (lEstimatedLines shr 4) + 32;
  end else
    lEstimatedLines := lSampleLines + 4;

  SetLength(fLines, lEstimatedLines + 2);
  lLinesCap := Length(fLines);
  if lEstimatedLines >= 128 then
    SetLength(fBlocks, Max(16, lEstimatedLines div 32));

  lFastMode := fSingleCharDelimiter and fDefaultCommentPrefixes;
  lDelim := fDelimChar;
  lNewlineFound := False;
  lIdx := 0;
  while lIdx < lLen do
  begin
    lLineStart := lIdx;
    if lFastMode then
    begin
      lTrimStart := lIdx;
      while (lTrimStart < lLen) and ((p[lTrimStart] = ' ') or (p[lTrimStart] = #9)) do
        Inc(lTrimStart);
      if lTrimStart < lLen then
      begin
        c := p[lTrimStart];
        if (c <> #13) and (c <> #10) and (c <> ';') and (c <> '#') and (c <> '/') and (c <> '[') then
        begin
          // Fast single-pass key=value path: touches each character once, zero helper calls.
          lDelimPos := -1;
          lIdx := lTrimStart;
          while lIdx < lLen do
          begin
            c := p[lIdx];
            if (c = #13) or (c = #10) then
              Break;
            if (c = lDelim) and (lDelimPos < 0) then
              lDelimPos := lIdx;
            Inc(lIdx);
          end;

          if fNextLineSlot >= lLinesCap then
          begin
            lLinesCap := lLinesCap * 2;
            SetLength(fLines, lLinesCap);
          end;
          lLineIdx := fNextLineSlot;
          Inc(fNextLineSlot);
          lLine := @fLines[lLineIdx];
          lLine^.PrevDocIdx := fLastDocLine;
          if fLastDocLine <> 0 then
            fLines[fLastDocLine].NextDocIdx := lLineIdx
          else
            fFirstDocLine := lLineIdx;
          fLastDocLine := lLineIdx;
          Inc(fActiveLineCount);

          lLine^.Kind := lkKeyValue;
          lLine^.Flags := cLineFlagSrcText;
          lLine^.Delimiter := fOptions.KeyValueDelimiter;
          lLine^.BlockIdx := lCurBlockIdx;
          lLine^.RawStart := lLineStart;
          lLine^.RawLen := lIdx - lLineStart;

          if lDelimPos >= 0 then
          begin
            lKeyEnd := lDelimPos - 1;
            while (lKeyEnd >= lTrimStart) and ((p[lKeyEnd] = ' ') or (p[lKeyEnd] = #9)) do
              Dec(lKeyEnd);
            if lTrimStart <= lKeyEnd then
            begin
              lLine^.KeyStart := lTrimStart;
              lLine^.KeyLen := lKeyEnd - lTrimStart + 1;
            end;
            lValStart := lDelimPos + 1;
            while (lValStart < lIdx) and ((p[lValStart] = ' ') or (p[lValStart] = #9)) do
              Inc(lValStart);
            lValEnd := lIdx - 1;
            while (lValEnd >= lValStart) and ((p[lValEnd] = ' ') or (p[lValEnd] = #9)) do
              Dec(lValEnd);
            if lValStart <= lValEnd then
            begin
              lLine^.ValStart := lValStart;
              lLine^.ValLen := lValEnd - lValStart + 1;
            end;
          end else begin
            lKeyEnd := lIdx - 1;
            while (lKeyEnd >= lTrimStart) and ((p[lKeyEnd] = ' ') or (p[lKeyEnd] = #9)) do
              Dec(lKeyEnd);
            if lTrimStart <= lKeyEnd then
            begin
              lLine^.KeyStart := lTrimStart;
              lLine^.KeyLen := lKeyEnd - lTrimStart + 1;
            end;
          end;

          lBlock := @fBlocks[lCurBlockIdx];
          lPrevKey := lBlock^.LastKeyLineIdx;
          lLine^.PrevBlockKeyIdx := lPrevKey;
          if lPrevKey <> 0 then
            fLines[lPrevKey].NextBlockKeyIdx := lLineIdx
          else
            lBlock^.FirstKeyLineIdx := lLineIdx;
          lBlock^.LastKeyLineIdx := lLineIdx;
          lBlock^.LastDocLineIdx := lLineIdx;
          Inc(lBlock^.KeyLineCount);

          if lPendingCount > 0 then
          begin
            for i := 0 to lPendingCount - 1 do
              AttachCommentIdx(lLineIdx, lPending[i]);
            lPendingCount := 0;
          end;
          lLastContentIdx := lLineIdx;

          if lIdx < lLen then
          begin
            if not lNewlineFound then
            begin
              lNewlineFound := True;
              if p[lIdx] = #13 then
              begin
                if (lIdx + 1 < lLen) and (p[lIdx + 1] = #10) then
                  fDetectedNewline := #13#10
                else
                  fDetectedNewline := #13;
              end else
                fDetectedNewline := #10;
            end;
            if (p[lIdx] = #13) and (lIdx + 1 < lLen) and (p[lIdx + 1] = #10) then
              Inc(lIdx, 2)
            else
              Inc(lIdx);
          end;
          Continue;
        end;
      end;
    end;

    // General path (blank, comment, section header, or custom delimiter/prefixes)
    while (lIdx < lLen) and (p[lIdx] <> #13) and (p[lIdx] <> #10) do
      Inc(lIdx);

    if fNextLineSlot >= lLinesCap then
    begin
      lLinesCap := lLinesCap * 2;
      SetLength(fLines, lLinesCap);
    end;
    lLineIdx := fNextLineSlot;
    Inc(fNextLineSlot);
    LinkDocEnd(lLineIdx);
    ParseSingleLineSlice(lLineIdx, p, lLineStart, lIdx - lLineStart, True, lCurBlockIdx, lLastContentIdx,
      lPending, lPendingCount);

    if lIdx < lLen then
    begin
      if not lNewlineFound then
      begin
        lNewlineFound := True;
        if p[lIdx] = #13 then
        begin
          if (lIdx + 1 < lLen) and (p[lIdx + 1] = #10) then
            fDetectedNewline := #13#10
          else
            fDetectedNewline := #13;
        end else
          fDetectedNewline := #10;
      end;
      if (p[lIdx] = #13) and (lIdx + 1 < lLen) and (p[lIdx + 1] = #10) then
        Inc(lIdx, 2)
      else
        Inc(lIdx);
    end;
  end;
end;

procedure TRichIniFile.ParseStringArray(const aLines: TArray<TRichIniString>);
var
  lCount, i, j, lLineIdx, lLineLen, lTrimStart, lDelimPos, lKeyEnd, lValStart, lValEnd, lPrevKey: Integer;
  lCurBlockIdx, lLastContentIdx, lPendingCount: Integer;
  lPending: TArray<Integer>;
  lFastMode: Boolean;
  lDelim, c: TRichIniChar;
  p: PRichIniChar;
  lLine: PLineRec;
  lBlock: PSectionBlockRec;
begin
  if fActiveBlockCount = 0 then
    CreateGlobalSection;
  lCount := Length(aLines);
  if lCount = 0 then
    Exit;

  SetLength(fLines, lCount + 2);
  if lCount >= 128 then
    SetLength(fBlocks, Max(16, lCount div 32));

  lFastMode := fSingleCharDelimiter and fDefaultCommentPrefixes;
  lDelim := fDelimChar;
  lCurBlockIdx := 1;
  lLastContentIdx := 0;
  lPendingCount := 0;
  for i := 0 to lCount - 1 do
  begin
    lLineIdx := fNextLineSlot;
    Inc(fNextLineSlot);
    lLine := @fLines[lLineIdx];
    lLine^.PrevDocIdx := fLastDocLine;
    if fLastDocLine <> 0 then
      fLines[fLastDocLine].NextDocIdx := lLineIdx
    else
      fFirstDocLine := lLineIdx;
    fLastDocLine := lLineIdx;
    Inc(fActiveLineCount);

    lLine^.RawStr := aLines[i];
    lLineLen := Length(aLines[i]);
    p := PRichIniChar(aLines[i]);

    if lFastMode and (lLineLen > 0) then
    begin
      lTrimStart := 0;
      while (lTrimStart < lLineLen) and ((p[lTrimStart] = ' ') or (p[lTrimStart] = #9)) do
        Inc(lTrimStart);
      if lTrimStart < lLineLen then
      begin
        c := p[lTrimStart];
        if (c <> ';') and (c <> '#') and (c <> '/') and (c <> '[') then
        begin
          lDelimPos := -1;
          for j := lTrimStart to lLineLen - 1 do
            if p[j] = lDelim then
            begin
              lDelimPos := j;
              Break;
            end;

          lLine^.Kind := lkKeyValue;
          lLine^.Flags := cLineFlagSrcRaw;
          lLine^.Delimiter := fOptions.KeyValueDelimiter;
          lLine^.BlockIdx := lCurBlockIdx;
          lLine^.RawLen := lLineLen;

          if lDelimPos >= 0 then
          begin
            lKeyEnd := lDelimPos - 1;
            while (lKeyEnd >= lTrimStart) and ((p[lKeyEnd] = ' ') or (p[lKeyEnd] = #9)) do
              Dec(lKeyEnd);
            if lTrimStart <= lKeyEnd then
            begin
              lLine^.KeyStart := lTrimStart;
              lLine^.KeyLen := lKeyEnd - lTrimStart + 1;
            end;
            lValStart := lDelimPos + 1;
            while (lValStart < lLineLen) and ((p[lValStart] = ' ') or (p[lValStart] = #9)) do
              Inc(lValStart);
            lValEnd := lLineLen - 1;
            while (lValEnd >= lValStart) and ((p[lValEnd] = ' ') or (p[lValEnd] = #9)) do
              Dec(lValEnd);
            if lValStart <= lValEnd then
            begin
              lLine^.ValStart := lValStart;
              lLine^.ValLen := lValEnd - lValStart + 1;
            end;
          end else begin
            lKeyEnd := lLineLen - 1;
            while (lKeyEnd >= lTrimStart) and ((p[lKeyEnd] = ' ') or (p[lKeyEnd] = #9)) do
              Dec(lKeyEnd);
            if lTrimStart <= lKeyEnd then
            begin
              lLine^.KeyStart := lTrimStart;
              lLine^.KeyLen := lKeyEnd - lTrimStart + 1;
            end;
          end;

          lBlock := @fBlocks[lCurBlockIdx];
          lPrevKey := lBlock^.LastKeyLineIdx;
          lLine^.PrevBlockKeyIdx := lPrevKey;
          if lPrevKey <> 0 then
            fLines[lPrevKey].NextBlockKeyIdx := lLineIdx
          else
            lBlock^.FirstKeyLineIdx := lLineIdx;
          lBlock^.LastKeyLineIdx := lLineIdx;
          lBlock^.LastDocLineIdx := lLineIdx;
          Inc(lBlock^.KeyLineCount);

          if lPendingCount > 0 then
          begin
            for j := 0 to lPendingCount - 1 do
              AttachCommentIdx(lLineIdx, lPending[j]);
            lPendingCount := 0;
          end;
          lLastContentIdx := lLineIdx;
          Continue;
        end;
      end;
    end;

    ParseSingleLineSlice(lLineIdx, p, 0, lLineLen, False, lCurBlockIdx, lLastContentIdx, lPending, lPendingCount);
  end;
end;

function TRichIniFile.ResolveLoadEncodingFromPtr(aBuf: PByte; aBufLen: Integer; out aEncoding: TEncoding;
  out aHasBom: Boolean): TRichIniString;
var
  lOffset, lPreambleLen, i: Integer;
  lPreamble, lBytes: TBytes;
  lBomMatch: Boolean;
begin
  Result := '';
  aHasBom := False;
  lOffset := 0;

  case fOptions.LoadEncoding of
    eoUTF8:
      begin
        aEncoding := TEncoding.UTF8;
        if (aBufLen >= 3) and (aBuf[0] = $EF) and (aBuf[1] = $BB) and (aBuf[2] = $BF) then
        begin
          lOffset := 3;
          aHasBom := True;
        end;
        if aBufLen <= lOffset then
          Exit('');
        {$IFDEF RICHINI_UTF8}
        SetString(Result, PAnsiChar(aBuf + lOffset), aBufLen - lOffset);
        {$ELSE}
        if not TryDecodeAsciiToWide(aBuf + lOffset, aBufLen - lOffset, Result) then
        begin
          SetLength(lBytes, aBufLen - lOffset);
          Move((aBuf + lOffset)^, lBytes[0], aBufLen - lOffset);
          Result := TEncoding.UTF8.GetString(lBytes);
        end;
        {$ENDIF}
      end;
    eoAnsi:
      begin
        aEncoding := TEncoding.ANSI;
        aHasBom := False;
        if aBufLen = 0 then
          Exit('');
        {$IFDEF RICHINI_UTF8}
        SetLength(lBytes, aBufLen);
        Move(aBuf^, lBytes[0], aBufLen);
        Result := IniDecode(aEncoding, lBytes);
        {$ELSE}
        if not TryDecodeAsciiToWide(aBuf, aBufLen, Result) then
        begin
          SetLength(lBytes, aBufLen);
          Move(aBuf^, lBytes[0], aBufLen);
          Result := TEncoding.ANSI.GetString(lBytes);
        end;
        {$ENDIF}
      end;
    eoCustom:
      begin
        if fOptions.CustomEncoding = nil then
          raise EArgumentException.Create('CustomEncoding must be assigned when LoadEncoding = eoCustom');
        aEncoding := fOptions.CustomEncoding;
        lPreamble := aEncoding.GetPreamble;
        lPreambleLen := Length(lPreamble);
        if (lPreambleLen > 0) and (aBufLen >= lPreambleLen) then
        begin
          lBomMatch := True;
          for i := 0 to lPreambleLen - 1 do
            if aBuf[i] <> lPreamble[i] then
            begin
              lBomMatch := False;
              Break;
            end;
          if lBomMatch then
          begin
            lOffset := lPreambleLen;
            aHasBom := True;
          end;
        end;
        if aBufLen <= lOffset then
          Exit('');
        SetLength(lBytes, aBufLen - lOffset);
        Move((aBuf + lOffset)^, lBytes[0], aBufLen - lOffset);
        Result := TRichIniString(aEncoding.GetString(lBytes));
      end;
  else
    // eoAutoDetect: check UTF-8, UTF-16 LE, UTF-16 BE BOMs directly before falling back.
    if (aBufLen >= 3) and (aBuf[0] = $EF) and (aBuf[1] = $BB) and (aBuf[2] = $BF) then
    begin
      aEncoding := TEncoding.UTF8;
      lOffset := 3;
      aHasBom := True;
      if aBufLen <= lOffset then
        Exit('');
      {$IFDEF RICHINI_UTF8}
      SetString(Result, PAnsiChar(aBuf + lOffset), aBufLen - lOffset);
      {$ELSE}
      if not TryDecodeAsciiToWide(aBuf + lOffset, aBufLen - lOffset, Result) then
      begin
        SetLength(lBytes, aBufLen - lOffset);
        Move((aBuf + lOffset)^, lBytes[0], aBufLen - lOffset);
        try
          Result := TEncoding.UTF8.GetString(lBytes);
        except
          on E: EEncodingError do
          begin
            aEncoding := TEncoding.ANSI;
            SetLength(lBytes, aBufLen);
            Move(aBuf^, lBytes[0], aBufLen);
            Result := TEncoding.ANSI.GetString(lBytes);
            aHasBom := False;
          end;
        end;
      end;
      {$ENDIF}
    end else if (aBufLen >= 2) and (aBuf[0] = $FF) and (aBuf[1] = $FE) then
    begin
      aEncoding := TEncoding.Unicode;
      lOffset := 2;
      aHasBom := True;
      if aBufLen <= lOffset then
        Exit('');
      SetLength(lBytes, aBufLen - lOffset);
      Move((aBuf + lOffset)^, lBytes[0], aBufLen - lOffset);
      Result := {$IFDEF RICHINI_UTF8}IniDecode(aEncoding, lBytes){$ELSE}aEncoding.GetString(lBytes){$ENDIF};
    end else if (aBufLen >= 2) and (aBuf[0] = $FE) and (aBuf[1] = $FF) then
    begin
      aEncoding := TEncoding.BigEndianUnicode;
      lOffset := 2;
      aHasBom := True;
      if aBufLen <= lOffset then
        Exit('');
      SetLength(lBytes, aBufLen - lOffset);
      Move((aBuf + lOffset)^, lBytes[0], aBufLen - lOffset);
      Result := {$IFDEF RICHINI_UTF8}IniDecode(aEncoding, lBytes){$ELSE}aEncoding.GetString(lBytes){$ENDIF};
    end else begin
      aHasBom := False;
      {$IFDEF RICHINI_UTF8}
      // UTF-8 mode preserves no-BOM bytes directly as UTF-8 without system code page conversion.
      aEncoding := TEncoding.UTF8;
      if aBufLen > 0 then
        SetString(Result, PAnsiChar(aBuf), aBufLen);
      {$ELSE}
      // Match TEncoding.GetBufferEncoding(lBytes, lDetectedEncoding) default in Unicode mode.
      aEncoding := TEncoding.Default;
      if aBufLen = 0 then
        Exit('');
      if not TryDecodeAsciiToWide(aBuf, aBufLen, Result) then
      begin
        SetLength(lBytes, aBufLen);
        Move(aBuf^, lBytes[0], aBufLen);
        try
          Result := aEncoding.GetString(lBytes);
        except
          on E: EEncodingError do
          begin
            aEncoding := TEncoding.ANSI;
            Result := TEncoding.ANSI.GetString(lBytes);
            aHasBom := False;
          end;
        end;
      end;
      {$ENDIF}
    end;
  end;
end;

procedure TRichIniFile.LoadFromFile(const aFileName: string);
const
  cStackBufSize = 32768;
var
  lEncoding: TEncoding;
  lText: TRichIniString;
  lHasBom: Boolean;
  {$IFDEF MSWINDOWS}
  lHandle: THandle;
  lErr: DWORD;
  lFileSize: Int64;
  lBytesRead, lTotalRead, lToRead: DWORD;
  lStackBuf: array[0..cStackBufSize - 1] of Byte;
  lHeapBuf: TBytes;
  lBufPtr: PByte;
  {$ELSE}
  lBuffer: TBytes;
  {$ENDIF}
begin
  fFileName := aFileName;
  if aFileName = '' then
  begin
    ClearDocument;
    Exit;
  end;

  {$IFDEF MSWINDOWS}
  lHandle := CreateFileW(PWideChar(aFileName), GENERIC_READ, FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
    nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL or FILE_FLAG_SEQUENTIAL_SCAN, 0);
  if lHandle = INVALID_HANDLE_VALUE then
  begin
    lErr := GetLastError;
    if (lErr = ERROR_FILE_NOT_FOUND) or (lErr = ERROR_PATH_NOT_FOUND) then
    begin
      ClearDocument;
      Exit;
    end;
    RaiseLastOSError(lErr);
  end;
  try
    if not GetFileSizeEx(lHandle, lFileSize) then
      RaiseLastOSError;
    if lFileSize > High(Integer) then
      raise EOutOfMemory.Create('INI file exceeds maximum supported size');
    if lFileSize <= cStackBufSize then
    begin
      lBufPtr := @lStackBuf[0];
    end else begin
      SetLength(lHeapBuf, Integer(lFileSize));
      lBufPtr := @lHeapBuf[0];
    end;

    lTotalRead := 0;
    while Int64(lTotalRead) < lFileSize do
    begin
      lToRead := DWORD(lFileSize - Int64(lTotalRead));
      lBytesRead := 0;
      if not ReadFile(lHandle, (lBufPtr + lTotalRead)^, lToRead, lBytesRead, nil) then
        RaiseLastOSError;
      if lBytesRead = 0 then
        Break;
      Inc(lTotalRead, lBytesRead);
    end;
  finally
    CloseHandle(lHandle);
  end;
  lText := ResolveLoadEncodingFromPtr(lBufPtr, Integer(lTotalRead), lEncoding, lHasBom);
  {$ELSE}
  if not TFile.Exists(aFileName) then
  begin
    ClearDocument;
    Exit;
  end;
  lBuffer := TFile.ReadAllBytes(aFileName);
  if Length(lBuffer) > 0 then
    lText := ResolveLoadEncodingFromPtr(@lBuffer[0], Length(lBuffer), lEncoding, lHasBom)
  else
    lText := ResolveLoadEncodingFromPtr(nil, 0, lEncoding, lHasBom);
  {$ENDIF}

  LoadFromText(lText, lEncoding, lHasBom);
end;

procedure TRichIniFile.LoadFromText(const aText: TRichIniString; const aSourceEncoding: TEncoding; aHasBom: Boolean);
begin
  ClearDocument;
  fSourceText := aText;
  ParseSourceBuffer;
  if aSourceEncoding <> nil then
    fSourceEncoding := aSourceEncoding
  else
    fSourceEncoding := TEncoding.UTF8;
  fSourceBom := aHasBom;
  fHasSource := True;
  fDirty := False;
end;

function TRichIniFile.GetLineCount: Integer;
begin
  Result := fActiveLineCount;
end;

function TRichIniFile.GetSectionBlockCount: Integer;
begin
  Result := fActiveBlockCount;
end;

function TRichIniFile.PlatformNewline: TRichIniString;
begin
  {$IFDEF MSWINDOWS}
  Result := sLineBreak;
  {$ELSE}
  Result := #10;
  {$ENDIF}
end;

function TRichIniFile.ResolveNewline: TRichIniString;
begin
  case fOptions.NewlineMode of
    nlPreserveInput:
      if fDetectedNewline <> '' then
        Result := fDetectedNewline
      else
        Result := PlatformNewline;
    nlPlatform:
      Result := PlatformNewline;
    nlWindowsCRLF:
      Result := #13#10;
    nlUnixLF:
      Result := #10;
  else
    Result := PlatformNewline;
  end;
end;

function TRichIniFile.DefaultCommentPrefix: TRichIniString;
begin
  if Length(fOptions.CommentPrefixes) > 0 then
    Result := fOptions.CommentPrefixes[0]
  else
    Result := ';';
end;

function TRichIniFile.IsTrueBooleanSlice(aPtr: Pointer; aLen: Integer): Boolean;
var
  p: PRichIniChar;
  lStart, lEnd, lTrimLen, i: Integer;
begin
  p := PRichIniChar(aPtr);
  lStart := 0;
  lEnd := aLen - 1;
  while (lStart <= lEnd) and (p[lStart] <= #32) do
    Inc(lStart);
  while (lEnd >= lStart) and (p[lEnd] <= #32) do
    Dec(lEnd);
  lTrimLen := lEnd - lStart + 1;
  if lTrimLen <= 0 then
    Exit(False);

  for i := 0 to High(fOptions.BooleanTrueValues) do
  begin
    {$IFDEF RICHINI_UTF8}
    if SlicesEqualUtf8(p + lStart, lTrimLen, PAnsiChar(fOptions.BooleanTrueValues[i]),
         Length(fOptions.BooleanTrueValues[i]), True) then
      Exit(True);
    {$ELSE}
    if SlicesEqualWide(p + lStart, lTrimLen, PWideChar(fOptions.BooleanTrueValues[i]),
         Length(fOptions.BooleanTrueValues[i]), True) then
      Exit(True);
    {$ENDIF}
  end;
  Result := False;
end;

function TRichIniFile.SplitToLines(const aText: TRichIniString): TArray<TRichIniString>;
var
  lNormalized: TRichIniString;
  lList: TList<TRichIniString>;
  lStart, i: Integer;
begin
  lNormalized := {$IFDEF RICHINI_UTF8}IniReplace{$ELSE}StringReplace{$ENDIF}(aText, sLineBreak, #10, [rfReplaceAll]);
  lNormalized := {$IFDEF RICHINI_UTF8}IniReplace{$ELSE}StringReplace{$ENDIF}(lNormalized, #13, #10, [rfReplaceAll]);
  lList := TList<TRichIniString>.Create;
  try
    lStart := 1;
    for i := 1 to Length(lNormalized) do
      if lNormalized[i] = #10 then
      begin
        lList.Add(Copy(lNormalized, lStart, i - lStart));
        lStart := i + 1;
      end;
    lList.Add(Copy(lNormalized, lStart, Length(lNormalized) - lStart + 1));
    Result := lList.ToArray;
  finally
    lList.Free;
  end;
end;

function TRichIniFile.CollectCommentTextIdx(aLineIdx: Integer): TRichIniString;
var
  lBuilder: TRichIniBuilder;
  lCur, lCount: Integer;
begin
  if (aLineIdx = 0) or (fLines[aLineIdx].FirstCommentIdx = 0) then
    Exit('');
  lCur := fLines[aLineIdx].FirstCommentIdx;
  if fLines[lCur].NextCommentIdx = 0 then
    Exit(GetLineValString(lCur));

  lBuilder := TRichIniBuilder.Create;
  try
    lCount := 0;
    while lCur <> 0 do
    begin
      if lCount > 0 then
        lBuilder.Append(sLineBreak);
      lBuilder.Append(GetLineValString(lCur));
      Inc(lCount);
      lCur := fLines[lCur].NextCommentIdx;
    end;
    Result := lBuilder.ToString;
  finally
    lBuilder.Free;
  end;
end;

function TRichIniFile.EncodeMultilineValue(const aValue: TRichIniString): TRichIniString;
var
  lBuilder: TRichIniBuilder;
  i: Integer;
begin
  lBuilder := TRichIniBuilder.Create;
  try
    i := 1;
    while i <= Length(aValue) do
    begin
      case aValue[i] of
        #13:
          begin
            if (i < Length(aValue)) and (aValue[i + 1] = #10) then
              Inc(i);
            lBuilder.Append('\n');
          end;
        #10:
          lBuilder.Append('\n');
        '\':
          lBuilder.Append('\\');
      else
        lBuilder.Append(aValue[i]);
      end;
      Inc(i);
    end;
    Result := lBuilder.ToString;
  finally
    lBuilder.Free;
  end;
end;

function TRichIniFile.DecodeMultilineValue(const aValue: TRichIniString): TRichIniString;
var
  lBuilder: TRichIniBuilder;
  i: Integer;
begin
  lBuilder := TRichIniBuilder.Create;
  try
    i := 1;
    while i <= Length(aValue) do
    begin
      if (aValue[i] = '\') and (i < Length(aValue)) then
      begin
        case aValue[i + 1] of
          'n':
            begin
              lBuilder.Append(sLineBreak);
              Inc(i);
            end;
          '\':
            begin
              lBuilder.Append('\');
              Inc(i);
            end;
        else
          lBuilder.Append(aValue[i + 1]);
          Inc(i);
        end;
      end else
        lBuilder.Append(aValue[i]);
      Inc(i);
    end;
    Result := lBuilder.ToString;
  finally
    lBuilder.Free;
  end;
end;

procedure TRichIniFile.ResolveSaveEncoding(out aEncoding: TEncoding; out aWriteBom: Boolean);
begin
  case fOptions.SaveEncoding of
    eoUTF8:
      aEncoding := TEncoding.UTF8;
    eoAnsi:
      aEncoding := TEncoding.ANSI;
    eoCustom:
      begin
        if fOptions.CustomEncoding = nil then
          raise EArgumentException.Create('CustomEncoding must be assigned when SaveEncoding = eoCustom');
        aEncoding := fOptions.CustomEncoding;
      end;
  else
    begin
      if fHasSource and (fSourceEncoding <> nil) then
        aEncoding := fSourceEncoding
      else
        aEncoding := TEncoding.UTF8;
    end;
  end;

  case fOptions.BomPolicy of
    bpNone:
      aWriteBom := False;
    bpForce:
      aWriteBom := True;
  else
    begin
      if fHasSource then
        aWriteBom := fSourceBom
      else
        aWriteBom := False;
    end;
  end;

  if aEncoding = TEncoding.ANSI then
    aWriteBom := False;
end;

function TRichIniFile.RenderLineToString(aLineIdx: Integer): TRichIniString;
var
  lLine: PLineRec;
  lPtr: Pointer;
  lLen: Integer;
  lCommentText: TRichIniString;
begin
  lLine := @fLines[aLineIdx];
  if (lLine^.Flags and cLineFlagModified) = 0 then
  begin
    if (lLine^.Flags and cLineFlagCanonical) <> 0 then
      Exit(GetLineKeyString(aLineIdx) + fDelimiterText + GetLineValString(aLineIdx));
    GetLineRawSlice(aLineIdx, lPtr, lLen);
    if lLen > 0 then
      SetString(Result, PRichIniChar(lPtr), lLen)
    else
      Result := '';
    Exit;
  end;

  case lLine^.Kind of
    lkSectionHeader:
      Result := '[' + GetLineKeyString(aLineIdx) + ']';
    lkKeyValue:
      begin
        Result := GetLineKeyString(aLineIdx) + fDelimiterText + GetLineValString(aLineIdx);
        lLine^.Delimiter := fOptions.KeyValueDelimiter;
        lLine^.Flags := (lLine^.Flags or cLineFlagCanonical) and not cLineFlagModified;
        Exit;
      end;
    lkComment:
      begin
        lCommentText := GetLineValString(aLineIdx);
        Result := GetLineKeyString(aLineIdx);
        if lCommentText <> '' then
          Result := Result + ' ' + lCommentText;
      end;
  else
    GetLineRawSlice(aLineIdx, lPtr, lLen);
    if lLen > 0 then
      SetString(Result, PRichIniChar(lPtr), lLen)
    else
      Result := '';
  end;
  lLine^.RawStr := Result;
  lLine^.Flags := (lLine^.Flags or cLineFlagHasRawStr) and not cLineFlagModified;
end;

function TRichIniFile.CreateTempFileName(const aTarget: string; aAttempt: Integer): string;
var
  lDir, lFileName: string;
  lSeq: Cardinal;
  {$IFDEF MSWINDOWS}
  lPid: Cardinal;
  {$ENDIF}
begin
  lDir := TPath.GetDirectoryName(aTarget);
  if lDir = '' then
    lDir := TDirectory.GetCurrentDirectory;
  lFileName := TPath.GetFileName(aTarget);
  lSeq := Cardinal(TInterlocked.Increment(gTempFileSeq)) + Cardinal(aAttempt shl 20);
  {$IFDEF MSWINDOWS}
  lPid := GetCurrentProcessId;
  Result := TPath.Combine(lDir, '.~' + lFileName + '.' + IntToHex(lPid, 4) + IntToHex(lSeq, 8) + '.tmp');
  {$ELSE}
  Result := TPath.Combine(lDir, '.~' + lFileName + '.' + IntToHex(lSeq, 8) + '.tmp');
  {$ENDIF}
end;

procedure TRichIniFile.ReplaceFileAtomic(const aSource, aDestination: string);
begin
  {$IFDEF MSWINDOWS}
  // Same-volume MoveFileEx with MOVEFILE_REPLACE_EXISTING is an atomic NTFS rename without fsync stall.
  if not MoveFileExW(PWideChar(aSource), PWideChar(aDestination), MOVEFILE_REPLACE_EXISTING) then
    RaiseLastOSError;
  {$ELSE}
  if TFile.Exists(aDestination) then
    TFile.Delete(aDestination);
  TFile.Move(aSource, aDestination);
  {$ENDIF}
end;

procedure TRichIniFile.WriteBytesAtomic(const aTargetFile: string; aData: PByte; aByteCount: Integer);
var
  lTempFile, lDirectory: string;
  {$IFDEF MSWINDOWS}
  lHandle: THandle;
  lErr, lWritten, lTotalWritten: DWORD;
  lAttempt: Integer;
  lDirCreated: Boolean;
  {$ELSE}
  lStream: TFileStream;
  {$ENDIF}
begin
  {$IFDEF MSWINDOWS}
  lDirCreated := False;
  lAttempt := 0;
  while True do
  begin
    lTempFile := CreateTempFileName(aTargetFile, lAttempt);
    lHandle := CreateFileW(PWideChar(lTempFile), GENERIC_WRITE, 0, nil, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
    if lHandle <> INVALID_HANDLE_VALUE then
      Break;
    lErr := GetLastError;
    if (lErr = ERROR_PATH_NOT_FOUND) and not lDirCreated then
    begin
      lDirectory := TPath.GetDirectoryName(aTargetFile);
      if lDirectory <> '' then
        ForceDirectories(lDirectory);
      lDirCreated := True;
      Continue;
    end;
    if (lErr = ERROR_FILE_EXISTS) and (lAttempt < 64) then
    begin
      Inc(lAttempt);
      Continue;
    end;
    RaiseLastOSError(lErr);
  end;

  try
    try
      lTotalWritten := 0;
      while Integer(lTotalWritten) < aByteCount do
      begin
        lWritten := 0;
        if not WriteFile(lHandle, (aData + lTotalWritten)^, DWORD(aByteCount - Integer(lTotalWritten)), lWritten, nil) then
          RaiseLastOSError;
        Inc(lTotalWritten, lWritten);
      end;
    finally
      CloseHandle(lHandle);
    end;
    ReplaceFileAtomic(lTempFile, aTargetFile);
  except
    DeleteFileW(PWideChar(lTempFile));
    raise;
  end;
  {$ELSE}
  lDirectory := TPath.GetDirectoryName(aTargetFile);
  if lDirectory <> '' then
    ForceDirectories(lDirectory);
  lTempFile := CreateTempFileName(aTargetFile, 0);
  try
    lStream := TFileStream.Create(lTempFile, fmCreate or fmShareExclusive);
    try
      if aByteCount > 0 then
        lStream.WriteBuffer(aData^, aByteCount);
    finally
      lStream.Free;
    end;
    ReplaceFileAtomic(lTempFile, aTargetFile);
  except
    if TFile.Exists(lTempFile) then
      TFile.Delete(lTempFile);
    raise;
  end;
  {$ENDIF}
end;

procedure TRichIniFile.WriteDocumentUtf8Direct(const aTargetFile: string; aWriteBom: Boolean;
  const aNewline: TRichIniString);
const
  cStackBufSize = 32768;
var
  lIdx, lNewlineLen, lDelimLen, lCap, lNeeded, lWritten, lLen, lKeyLen, lValLen: Integer;
  lLine: PLineRec;
  lPtr, lKeyPtr, lValPtr: Pointer;
  lStackBuf: array[0..cStackBufSize - 1] of Byte;
  lHeapBuf: PByte;
  lDst: PByte;
  lFirst: Boolean;
  lRenderMode: Byte;
  lRendered: TRichIniString;
  {$IFDEF RICHINI_UTF8}
  lNewlinePtr, lDelimPtr: PAnsiChar;
  {$ELSE}
  lNewlineUtf8: array[0..3] of Byte;
  lNewlineUtf8Len: Integer;
  lDelimUtf8: array[0..7] of Byte;
  lDelimUtf8Len: Integer;
  {$ENDIF}
begin
  lNewlineLen := Length(aNewline);
  lDelimLen := Length(fDelimiterText);
  {$IFDEF RICHINI_UTF8}
  lNewlinePtr := PAnsiChar(aNewline);
  lDelimPtr := PAnsiChar(fDelimiterText);
  {$ELSE}
  lNewlineUtf8Len := EncodeWideSliceToUtf8(PWideChar(aNewline), lNewlineLen, @lNewlineUtf8[0]);
  lDelimUtf8Len := EncodeWideSliceToUtf8(PWideChar(fDelimiterText), lDelimLen, @lDelimUtf8[0]);
  {$ENDIF}

  // Estimate output size without a second pass or zero-filling: start from stack buffer or source size.
  lHeapBuf := nil;
  if Length(fSourceText) > 0 then
    lCap := Length(fSourceText) + (Length(fSourceText) shr 3) + 256
  else
    lCap := fActiveLineCount * 32 + 256;
  if lCap <= cStackBufSize then
  begin
    lDst := @lStackBuf[0];
    lCap := cStackBufSize;
  end else begin
    GetMem(lHeapBuf, lCap);
    lDst := lHeapBuf;
  end;

  try
    lWritten := 0;
    if aWriteBom then
    begin
      lDst[0] := $EF;
      lDst[1] := $BB;
      lDst[2] := $BF;
      lWritten := 3;
    end;

    lFirst := True;
    lIdx := fFirstDocLine;
    while lIdx <> 0 do
    begin
      lLine := @fLines[lIdx];

      // Determine worst-case bytes needed for this line + newline and grow buffer if needed.
      if ((lLine^.Flags and cLineFlagModified) = 0) and ((lLine^.Flags and cLineFlagCanonical) = 0) then
      begin
        lRenderMode := 0;
        GetLineRawSlice(lIdx, lPtr, lLen);
        {$IFDEF RICHINI_UTF8}
        lNeeded := lLen + lNewlineLen;
        {$ELSE}
        lNeeded := lLen * 3 + lNewlineUtf8Len;
        {$ENDIF}
      end else if lLine^.Kind = lkKeyValue then
      begin
        lRenderMode := 1;
        GetLineKeySlice(lIdx, lKeyPtr, lKeyLen);
        GetLineValSlice(lIdx, lValPtr, lValLen);
        {$IFDEF RICHINI_UTF8}
        lNeeded := lKeyLen + lDelimLen + lValLen + lNewlineLen;
        {$ELSE}
        lNeeded := (lKeyLen + lValLen) * 3 + lDelimUtf8Len + lNewlineUtf8Len;
        {$ENDIF}
      end else begin
        lRenderMode := 2;
        lRendered := RenderLineToString(lIdx);
        {$IFDEF RICHINI_UTF8}
        lNeeded := Length(lRendered) + lNewlineLen;
        {$ELSE}
        lNeeded := Length(lRendered) * 3 + lNewlineUtf8Len;
        {$ENDIF}
      end;

      if lWritten + lNeeded > lCap then
      begin
        repeat
          lCap := lCap * 2;
        until lCap >= lWritten + lNeeded;
        if lHeapBuf = nil then
        begin
          GetMem(lHeapBuf, lCap);
          if lWritten > 0 then
            Move(lStackBuf[0], lHeapBuf^, lWritten);
        end else
          ReallocMem(lHeapBuf, lCap);
        lDst := lHeapBuf;
      end;

      if not lFirst then
      begin
        {$IFDEF RICHINI_UTF8}
        if lNewlineLen > 0 then
        begin
          Move(lNewlinePtr^, (lDst + lWritten)^, lNewlineLen);
          Inc(lWritten, lNewlineLen);
        end;
        {$ELSE}
        if lNewlineUtf8Len > 0 then
        begin
          Move(lNewlineUtf8[0], (lDst + lWritten)^, lNewlineUtf8Len);
          Inc(lWritten, lNewlineUtf8Len);
        end;
        {$ENDIF}
      end else
        lFirst := False;

      if lRenderMode = 0 then
      begin
        if lLen > 0 then
        begin
          {$IFDEF RICHINI_UTF8}
          Move(PAnsiChar(lPtr)^, (lDst + lWritten)^, lLen);
          Inc(lWritten, lLen);
          {$ELSE}
          Inc(lWritten, EncodeWideSliceToUtf8(PWideChar(lPtr), lLen, lDst + lWritten));
          {$ENDIF}
        end;
      end else if lRenderMode = 1 then
      begin
        {$IFDEF RICHINI_UTF8}
        if lKeyLen > 0 then
        begin
          Move(PAnsiChar(lKeyPtr)^, (lDst + lWritten)^, lKeyLen);
          Inc(lWritten, lKeyLen);
        end;
        if lDelimLen > 0 then
        begin
          Move(lDelimPtr^, (lDst + lWritten)^, lDelimLen);
          Inc(lWritten, lDelimLen);
        end;
        if lValLen > 0 then
        begin
          Move(PAnsiChar(lValPtr)^, (lDst + lWritten)^, lValLen);
          Inc(lWritten, lValLen);
        end;
        {$ELSE}
        if lKeyLen > 0 then
          Inc(lWritten, EncodeWideSliceToUtf8(PWideChar(lKeyPtr), lKeyLen, lDst + lWritten));
        if lDelimUtf8Len > 0 then
        begin
          Move(lDelimUtf8[0], (lDst + lWritten)^, lDelimUtf8Len);
          Inc(lWritten, lDelimUtf8Len);
        end;
        if lValLen > 0 then
          Inc(lWritten, EncodeWideSliceToUtf8(PWideChar(lValPtr), lValLen, lDst + lWritten));
        {$ENDIF}
        lLine^.Delimiter := fOptions.KeyValueDelimiter;
        lLine^.Flags := (lLine^.Flags or cLineFlagCanonical) and not cLineFlagModified;
      end else begin
        if Length(lRendered) > 0 then
        begin
          {$IFDEF RICHINI_UTF8}
          Move(PAnsiChar(lRendered)^, (lDst + lWritten)^, Length(lRendered));
          Inc(lWritten, Length(lRendered));
          {$ELSE}
          Inc(lWritten, EncodeWideSliceToUtf8(PWideChar(lRendered), Length(lRendered), lDst + lWritten));
          {$ENDIF}
        end;
      end;

      lIdx := lLine^.NextDocIdx;
    end;

    WriteBytesAtomic(aTargetFile, lDst, lWritten);
  finally
    if lHeapBuf <> nil then
      FreeMem(lHeapBuf);
  end;
end;

procedure TRichIniFile.WriteDocumentWithEncoding(const aTargetFile: string; aEncoding: TEncoding; aWriteBom: Boolean;
  const aNewline: TRichIniString);
var
  lBuilder: TRichIniBuilder;
  lIdx, lCapacity, lLen: Integer;
  lPtr: Pointer;
  lFirst: Boolean;
  lContent: TRichIniString;
  lPreamble, lBytes, lCombined: TBytes;
begin
  lCapacity := 0;
  lIdx := fFirstDocLine;
  while lIdx <> 0 do
  begin
    GetLineRawSlice(lIdx, lPtr, lLen);
    Inc(lCapacity, lLen + Length(aNewline));
    lIdx := fLines[lIdx].NextDocIdx;
  end;
  if lCapacity < 0 then
    lCapacity := 0;

  lBuilder := TRichIniBuilder.Create(lCapacity);
  try
    lFirst := True;
    lIdx := fFirstDocLine;
    while lIdx <> 0 do
    begin
      if not lFirst then
        lBuilder.Append(aNewline)
      else
        lFirst := False;
      lBuilder.Append(RenderLineToString(lIdx));
      lIdx := fLines[lIdx].NextDocIdx;
    end;
    lContent := lBuilder.ToString;
  finally
    lBuilder.Free;
  end;

  if aWriteBom then
    lPreamble := aEncoding.GetPreamble
  else
    lPreamble := nil;

  if lContent <> '' then
    lBytes := aEncoding.GetBytes(string(lContent))
  else
    lBytes := nil;

  if Length(lPreamble) = 0 then
  begin
    if Length(lBytes) > 0 then
      WriteBytesAtomic(aTargetFile, @lBytes[0], Length(lBytes))
    else
      WriteBytesAtomic(aTargetFile, nil, 0);
  end else begin
    SetLength(lCombined, Length(lPreamble) + Length(lBytes));
    Move(lPreamble[0], lCombined[0], Length(lPreamble));
    if Length(lBytes) > 0 then
      Move(lBytes[0], lCombined[Length(lPreamble)], Length(lBytes));
    WriteBytesAtomic(aTargetFile, @lCombined[0], Length(lCombined));
  end;
end;

procedure TRichIniFile.SaveToFile(const aFileName: string);
var
  lTargetFile: string;
  lEncoding: TEncoding;
  lWriteBom: Boolean;
  lNewline: TRichIniString;
begin
  if aFileName <> '' then
    lTargetFile := aFileName
  else
    lTargetFile := fFileName;
  if lTargetFile = '' then
    raise EInvalidOperation.Create('No target file specified for SaveToFile');

  ResolveSaveEncoding(lEncoding, lWriteBom);
  lNewline := ResolveNewline;

  if (lEncoding = TEncoding.UTF8) and (fOptions.SaveEncoding <> eoCustom) then
    WriteDocumentUtf8Direct(lTargetFile, lWriteBom, lNewline)
  else
    WriteDocumentWithEncoding(lTargetFile, lEncoding, lWriteBom, lNewline);

  fFileName := lTargetFile;
  fSourceEncoding := lEncoding;
  fSourceBom := lWriteBom;
  fDetectedNewline := lNewline;
  fHasSource := True;
  fDirty := False;
end;

function TRichIniFile.AppendKey(const aSection, aKey, aValue: TRichIniString): Integer;
var
  lBlockIdx, lAfterIdx, lLineIdx, lPrevKey: Integer;
  lLine: PLineRec;
  lBlock: PSectionBlockRec;
begin
  Result := KeyCount(aSection, aKey);
  lBlockIdx := EnsureSectionBlockForWrite(aSection);
  lAfterIdx := FindBlockLastDocLine(lBlockIdx);

  lLineIdx := AllocLineSlot;
  lLine := @fLines[lLineIdx];
  lLine^.Kind := lkKeyValue;
  lLine^.Flags := cLineFlagModified or cLineFlagCanonical or cLineFlagHasKeyStr or cLineFlagHasValStr;
  lLine^.Delimiter := fOptions.KeyValueDelimiter;
  lLine^.BlockIdx := lBlockIdx;
  lLine^.KeyStr := aKey;
  lLine^.ValStr := aValue;

  if lAfterIdx <> 0 then
    LinkDocAfter(lAfterIdx, lLineIdx)
  else if (fBlocks[lBlockIdx].HeaderLineIdx <> 0) and
          ((fLines[fBlocks[lBlockIdx].HeaderLineIdx].Flags and cLineFlagDeleted) = 0) then
    LinkDocAfter(fBlocks[lBlockIdx].HeaderLineIdx, lLineIdx)
  else if fBlocks[lBlockIdx].NoHeader then
    LinkDocAfter(0, lLineIdx)
  else
    LinkDocEnd(lLineIdx);

  lBlock := @fBlocks[lBlockIdx];
  lPrevKey := lBlock^.LastKeyLineIdx;
  lLine^.PrevBlockKeyIdx := lPrevKey;
  if lPrevKey <> 0 then
    fLines[lPrevKey].NextBlockKeyIdx := lLineIdx
  else
    lBlock^.FirstKeyLineIdx := lLineIdx;
  lBlock^.LastKeyLineIdx := lLineIdx;
  lBlock^.LastDocLineIdx := lLineIdx;
  Inc(lBlock^.KeyLineCount);

  if lBlock^.KeyIndexBuilt then
    InsertKeyIntoBlockBuckets(lBlockIdx, lLineIdx, HashStr(aKey));

  fDirty := True;
end;

procedure TRichIniFile.ConsolidateAll;
var
  lSeen: TDictionary<TRichIniString, Boolean>;
  lNames: TList<TRichIniString>;
  lComparer: IEqualityComparer<TRichIniString>;
  lBlockIdx: Integer;
  lName: TRichIniString;
begin
  if fCaseInsensitive then
    lComparer := TFastCaseAwareComparer.{$IFDEF RICHINI_UTF8}OrdinalIgnoreCaseUtf8{$ELSE}OrdinalIgnoreCase{$ENDIF}
  else
    lComparer := TFastCaseAwareComparer.{$IFDEF RICHINI_UTF8}OrdinalUtf8{$ELSE}Ordinal{$ENDIF};
  lSeen := TDictionary<TRichIniString, Boolean>.Create(lComparer);
  lNames := TList<TRichIniString>.Create;
  try
    for lBlockIdx := 1 to fNextBlockSlot - 1 do
    begin
      if fBlocks[lBlockIdx].Deleted then
        Continue;
      lName := GetBlockNameString(lBlockIdx);
      if lSeen.ContainsKey(lName) then
        Continue;
      lSeen.Add(lName, True);
      lNames.Add(lName);
    end;
    for lName in lNames do
      ConsolidateSection(lName);
  finally
    lNames.Free;
    lSeen.Free;
  end;
end;

procedure TRichIniFile.ConsolidateSection(const aSection: TRichIniString);
type
  TConsolidatedItem = record
    Key: TRichIniString;
    Value: TRichIniString;
    Comment: TRichIniString;
  end;
var
  lHeadBlockIdx, lBlockIdx, lNextBlockIdx, lLineIdx, lLaterIdx: Integer;
  lKeyPtr: Pointer;
  lKeyLen, i, lCount: Integer;
  lKeyHash: Cardinal;
  lItems: TArray<TConsolidatedItem>;
  lIsLast: Boolean;
  lBlocksToRemove, lLinesToRemove: TArray<Integer>;
  lRemoveCount, lLineRemoveCount: Integer;
  lKeyStr: TRichIniString;
begin
  lHeadBlockIdx := FindSectionHeadBlock(aSection);
  if lHeadBlockIdx = 0 then
    Exit;

  // Collect keys in last-occurrence order across all blocks of this section.
  lCount := 0;
  lBlockIdx := lHeadBlockIdx;
  while lBlockIdx <> 0 do
  begin
    EnsureBlockKeyIndex(lBlockIdx);
    lLineIdx := fBlocks[lBlockIdx].FirstKeyLineIdx;
    while lLineIdx <> 0 do
    begin
      if fLines[lLineIdx].NextDupKeyIdx = 0 then
      begin
        lIsLast := True;
        lLaterIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
        if lLaterIdx <> 0 then
        begin
          lKeyStr := GetLineKeyString(lLineIdx);
          lKeyHash := HashStr(lKeyStr);
          while lLaterIdx <> 0 do
          begin
            if FindLastKeyInBlock(lLaterIdx, lKeyStr, lKeyHash) <> 0 then
            begin
              lIsLast := False;
              Break;
            end;
            lLaterIdx := fBlocks[lLaterIdx].NextSameNameBlockIdx;
          end;
        end;
        if lIsLast then
        begin
          if lCount >= Length(lItems) then
          begin
            if Length(lItems) = 0 then
              SetLength(lItems, 16)
            else
              SetLength(lItems, Length(lItems) * 2);
          end;
          lItems[lCount].Key := GetLineKeyString(lLineIdx);
          lItems[lCount].Value := GetLineValString(lLineIdx);
          lItems[lCount].Comment := CollectCommentTextIdx(lLineIdx);
          Inc(lCount);
        end;
      end;
      lLineIdx := fLines[lLineIdx].NextBlockKeyIdx;
    end;
    lBlockIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
  end;

  // Collect duplicate blocks to remove after clearing lines.
  lRemoveCount := 0;
  lBlockIdx := fBlocks[lHeadBlockIdx].NextSameNameBlockIdx;
  while lBlockIdx <> 0 do
  begin
    if lRemoveCount >= Length(lBlocksToRemove) then
    begin
      if Length(lBlocksToRemove) = 0 then
        SetLength(lBlocksToRemove, 8)
      else
        SetLength(lBlocksToRemove, Length(lBlocksToRemove) * 2);
    end;
    lBlocksToRemove[lRemoveCount] := lBlockIdx;
    Inc(lRemoveCount);
    lBlockIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
  end;

  // Remove all lines belonging to any block in this section group except the primary header.
  // Collect first so deleting owned comments does not invalidate iteration links.
  lLineRemoveCount := 0;
  lLineIdx := fFirstDocLine;
  while lLineIdx <> 0 do
  begin
    lBlockIdx := fLines[lLineIdx].BlockIdx;
    if lBlockIdx <> 0 then
    begin
      GetBlockNameSlice(lBlockIdx, lKeyPtr, lKeyLen);
      if SliceEqualsStr(lKeyPtr, lKeyLen, aSection) then
      begin
        if not ((fLines[lLineIdx].Kind = lkSectionHeader) and (lBlockIdx = lHeadBlockIdx)) then
        begin
          if lLineRemoveCount >= Length(lLinesToRemove) then
          begin
            if Length(lLinesToRemove) = 0 then
              SetLength(lLinesToRemove, 16)
            else
              SetLength(lLinesToRemove, Length(lLinesToRemove) * 2);
          end;
          lLinesToRemove[lLineRemoveCount] := lLineIdx;
          Inc(lLineRemoveCount);
        end;
      end;
    end;
    lLineIdx := fLines[lLineIdx].NextDocIdx;
  end;

  for i := lLineRemoveCount - 1 downto 0 do
  begin
    lLineIdx := lLinesToRemove[i];
    if (fLines[lLineIdx].Flags and cLineFlagDeleted) <> 0 then
      Continue;
    if fLines[lLineIdx].Kind = lkKeyValue then
      DeleteKeyLineIdx(lLineIdx)
    else
      DeleteNonKeyLineIdx(lLineIdx);
  end;

  for i := 0 to lRemoveCount - 1 do
  begin
    lNextBlockIdx := lBlocksToRemove[i];
    UnregisterBlockFromSectionMap(lNextBlockIdx);
    fBlocks[lNextBlockIdx].Deleted := True;
    fBlocks[lNextBlockIdx].KeyBuckets := nil;
    Dec(fActiveBlockCount);
  end;

  for i := 0 to lCount - 1 do
  begin
    AppendKey(aSection, lItems[i].Key, lItems[i].Value);
    if lItems[i].Comment <> '' then
      WriteComment(aSection, lItems[i].Key, lItems[i].Comment);
  end;
end;

procedure TRichIniFile.DeleteKey(const aSection, aKey: TRichIniString);
var
  lBlockIdx, lLineIdx, lPrevIdx: Integer;
  lKeyHash: Cardinal;
begin
  lBlockIdx := FindSectionHeadBlock(aSection);
  if lBlockIdx = 0 then
    Exit;
  lKeyHash := HashStr(aKey);
  while lBlockIdx <> 0 do
  begin
    lLineIdx := FindLastKeyInBlock(lBlockIdx, aKey, lKeyHash);
    while lLineIdx <> 0 do
    begin
      lPrevIdx := fLines[lLineIdx].PrevDupKeyIdx;
      DeleteKeyLineIdx(lLineIdx);
      lLineIdx := lPrevIdx;
    end;
    lBlockIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
  end;
end;

procedure TRichIniFile.DeleteKey(const aSection, aKey: TRichIniString; aKeyIndex: Integer);
var
  lLineIdx: Integer;
begin
  lLineIdx := FindKeyLineIdxByIndex(aSection, aKey, aKeyIndex);
  if lLineIdx = 0 then
    raise EArgumentOutOfRangeException.CreateFmt('Key "%s" in section "%s" does not have occurrence index %d.',
      [aKey, aSection, aKeyIndex]);
  DeleteKeyLineIdx(lLineIdx);
end;

procedure TRichIniFile.EraseSection(const aSection: TRichIniString);
var
  lBlockIdx, lNextBlockIdx, lLineIdx: Integer;
  lBlocksToRemove, lLinesToRemove: TArray<Integer>;
  lRemoveCount, lLineRemoveCount, i: Integer;
  lBlockMatches: Boolean;
begin
  lBlockIdx := FindSectionHeadBlock(aSection);
  if lBlockIdx = 0 then
    Exit;

  lRemoveCount := 0;
  while lBlockIdx <> 0 do
  begin
    if lRemoveCount >= Length(lBlocksToRemove) then
    begin
      if Length(lBlocksToRemove) = 0 then
        SetLength(lBlocksToRemove, 8)
      else
        SetLength(lBlocksToRemove, Length(lBlocksToRemove) * 2);
    end;
    lBlocksToRemove[lRemoveCount] := lBlockIdx;
    Inc(lRemoveCount);
    lBlockIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
  end;

  lLineRemoveCount := 0;
  lLineIdx := fFirstDocLine;
  while lLineIdx <> 0 do
  begin
    lBlockIdx := fLines[lLineIdx].BlockIdx;
    lBlockMatches := False;
    for i := 0 to lRemoveCount - 1 do
      if lBlocksToRemove[i] = lBlockIdx then
      begin
        lBlockMatches := True;
        Break;
      end;
    if lBlockMatches then
    begin
      if lLineRemoveCount >= Length(lLinesToRemove) then
      begin
        if Length(lLinesToRemove) = 0 then
          SetLength(lLinesToRemove, 16)
        else
          SetLength(lLinesToRemove, Length(lLinesToRemove) * 2);
      end;
      lLinesToRemove[lLineRemoveCount] := lLineIdx;
      Inc(lLineRemoveCount);
    end;
    lLineIdx := fLines[lLineIdx].NextDocIdx;
  end;

  for i := 0 to lLineRemoveCount - 1 do
  begin
    lLineIdx := lLinesToRemove[i];
    if (fLines[lLineIdx].Flags and cLineFlagDeleted) <> 0 then
      Continue;
    if fLines[lLineIdx].Kind = lkKeyValue then
      DeleteKeyLineIdx(lLineIdx)
    else
      DeleteNonKeyLineIdx(lLineIdx);
  end;

  for i := 0 to lRemoveCount - 1 do
  begin
    lNextBlockIdx := lBlocksToRemove[i];
    UnregisterBlockFromSectionMap(lNextBlockIdx);
    fBlocks[lNextBlockIdx].Deleted := True;
    fBlocks[lNextBlockIdx].KeyBuckets := nil;
    Dec(fActiveBlockCount);
    fDirty := True;
  end;

  if (aSection = '') and (FindSectionHeadBlock('') = 0) then
    CreateGlobalSection;
end;

function TRichIniFile.KeyCount(const aSection, aKey: TRichIniString): Integer;
var
  lBlockIdx, lLineIdx: Integer;
  lKeyHash: Cardinal;
begin
  Result := 0;
  lBlockIdx := FindSectionHeadBlock(aSection);
  if lBlockIdx = 0 then
    Exit;
  lKeyHash := HashStr(aKey);
  while lBlockIdx <> 0 do
  begin
    lLineIdx := FindLastKeyInBlock(lBlockIdx, aKey, lKeyHash);
    while lLineIdx <> 0 do
    begin
      Inc(Result);
      lLineIdx := fLines[lLineIdx].PrevDupKeyIdx;
    end;
    lBlockIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
  end;
end;

function TRichIniFile.LastKeyIndex(const aSection, aKey: TRichIniString): Integer;
begin
  Result := KeyCount(aSection, aKey) - 1;
end;

procedure TRichIniFile.PurgeComments;
var
  lLineIdx, lNextIdx: Integer;
  lRemoved: Boolean;
begin
  lRemoved := False;
  lLineIdx := fFirstDocLine;
  while lLineIdx <> 0 do
  begin
    lNextIdx := fLines[lLineIdx].NextDocIdx;
    if fLines[lLineIdx].Kind = lkComment then
    begin
      DetachCommentIdx(lLineIdx);
      UnlinkDocLine(lLineIdx);
      lRemoved := True;
    end else
      ClearOwnedCommentsIdx(lLineIdx);
    lLineIdx := lNextIdx;
  end;
  if lRemoved then
    fDirty := True;
end;

function TRichIniFile.ReadBool(const aSection, aKey: TRichIniString; aDefault: Boolean): Boolean;
var
  lLineIdx, lValLen: Integer;
  lValPtr: Pointer;
begin
  lLineIdx := FindLastKeyLineIdx(aSection, aKey);
  if lLineIdx = 0 then
    Exit(aDefault);
  GetLineValSlice(lLineIdx, lValPtr, lValLen);
  Result := IsTrueBooleanSlice(lValPtr, lValLen);
end;

function TRichIniFile.ReadComment(const aSection, aKey: TRichIniString): TRichIniString;
var
  lLineIdx: Integer;
begin
  lLineIdx := FindLastKeyLineIdx(aSection, aKey);
  if lLineIdx = 0 then
    Exit('');
  Result := CollectCommentTextIdx(lLineIdx);
end;

function TRichIniFile.ReadInteger(const aSection, aKey: TRichIniString; aDefault: Integer): Integer;
var
  lLineIdx, lValLen: Integer;
  lValPtr: Pointer;
begin
  lLineIdx := FindLastKeyLineIdx(aSection, aKey);
  if lLineIdx = 0 then
    Exit(aDefault);
  GetLineValSlice(lLineIdx, lValPtr, lValLen);
  {$IFDEF RICHINI_UTF8}
  Result := ParseIntFromSliceUtf8(PAnsiChar(lValPtr), lValLen, aDefault);
  {$ELSE}
  Result := ParseIntFromSliceWide(PWideChar(lValPtr), lValLen, aDefault);
  {$ENDIF}
end;

procedure TRichIniFile.ReadSection(const aSection: TRichIniString; aStrings: TRichIniStrings);
var
  lBlockIdx, lLineIdx, lLaterIdx: Integer;
  lKeyStr: TRichIniString;
  lKeyHash: Cardinal;
  lIsLast: Boolean;
begin
  if aStrings = nil then
    Exit;
  {$IFNDEF RICHINI_UTF8}
  aStrings.BeginUpdate;
  try
  {$ENDIF}
    aStrings.Clear;
    lBlockIdx := FindSectionHeadBlock(aSection);
    while lBlockIdx <> 0 do
    begin
      EnsureBlockKeyIndex(lBlockIdx);
      lLineIdx := fBlocks[lBlockIdx].FirstKeyLineIdx;
      while lLineIdx <> 0 do
      begin
        if fLines[lLineIdx].NextDupKeyIdx = 0 then
        begin
          lIsLast := True;
          lLaterIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
          if lLaterIdx <> 0 then
          begin
            lKeyStr := GetLineKeyString(lLineIdx);
            lKeyHash := HashStr(lKeyStr);
            while lLaterIdx <> 0 do
            begin
              if FindLastKeyInBlock(lLaterIdx, lKeyStr, lKeyHash) <> 0 then
              begin
                lIsLast := False;
                Break;
              end;
              lLaterIdx := fBlocks[lLaterIdx].NextSameNameBlockIdx;
            end;
          end;
          if lIsLast then
            aStrings.Add(GetLineKeyString(lLineIdx));
        end;
        lLineIdx := fLines[lLineIdx].NextBlockKeyIdx;
      end;
      lBlockIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
    end;
  {$IFNDEF RICHINI_UTF8}
  finally
    aStrings.EndUpdate;
  end;
  {$ENDIF}
end;

procedure TRichIniFile.ReadSections(aStrings: TRichIniStrings);
var
  lBlockIdx: Integer;
  lNamePtr: Pointer;
  lNameLen: Integer;
begin
  if aStrings = nil then
    Exit;
  {$IFNDEF RICHINI_UTF8}
  aStrings.BeginUpdate;
  try
  {$ENDIF}
    aStrings.Clear;
    for lBlockIdx := 1 to fNextBlockSlot - 1 do
    begin
      if fBlocks[lBlockIdx].Deleted then
        Continue;
      // Only emit the first occurrence of each non-empty section name (O(1) dedup via PrevSameNameBlockIdx).
      if fBlocks[lBlockIdx].PrevSameNameBlockIdx <> 0 then
        Continue;
      GetBlockNameSlice(lBlockIdx, lNamePtr, lNameLen);
      if lNameLen = 0 then
        Continue;
      aStrings.Add(GetBlockNameString(lBlockIdx));
    end;
  {$IFNDEF RICHINI_UTF8}
  finally
    aStrings.EndUpdate;
  end;
  {$ENDIF}
end;

procedure TRichIniFile.ReadSectionValues(const aSection: TRichIniString; aStrings: TRichIniStrings);
var
  lBlockIdx, lLineIdx, lLaterIdx: Integer;
  lKeyStr: TRichIniString;
  lKeyHash: Cardinal;
  lIsLast: Boolean;
begin
  if aStrings = nil then
    Exit;
  {$IFNDEF RICHINI_UTF8}
  aStrings.BeginUpdate;
  try
  {$ENDIF}
    aStrings.Clear;
    lBlockIdx := FindSectionHeadBlock(aSection);
    while lBlockIdx <> 0 do
    begin
      EnsureBlockKeyIndex(lBlockIdx);
      lLineIdx := fBlocks[lBlockIdx].FirstKeyLineIdx;
      while lLineIdx <> 0 do
      begin
        if fLines[lLineIdx].NextDupKeyIdx = 0 then
        begin
          lIsLast := True;
          lLaterIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
          if lLaterIdx <> 0 then
          begin
            lKeyStr := GetLineKeyString(lLineIdx);
            lKeyHash := HashStr(lKeyStr);
            while lLaterIdx <> 0 do
            begin
              if FindLastKeyInBlock(lLaterIdx, lKeyStr, lKeyHash) <> 0 then
              begin
                lIsLast := False;
                Break;
              end;
              lLaterIdx := fBlocks[lLaterIdx].NextSameNameBlockIdx;
            end;
          end;
          if lIsLast then
            aStrings.Add(GetLineKeyString(lLineIdx) + '=' + GetLineValString(lLineIdx));
        end;
        lLineIdx := fLines[lLineIdx].NextBlockKeyIdx;
      end;
      lBlockIdx := fBlocks[lBlockIdx].NextSameNameBlockIdx;
    end;
  {$IFNDEF RICHINI_UTF8}
  finally
    aStrings.EndUpdate;
  end;
  {$ENDIF}
end;

function TRichIniFile.ReadString(const aSection, aKey, aDefault: TRichIniString): TRichIniString;
var
  lLineIdx: Integer;
begin
  lLineIdx := FindLastKeyLineIdx(aSection, aKey);
  if lLineIdx = 0 then
    Exit(aDefault);
  if (fLines[lLineIdx].Flags and cLineFlagHasValStr) <> 0 then
    Exit(fLines[lLineIdx].ValStr);
  Result := GetLineValString(lLineIdx);
end;

procedure TRichIniFile.ReadAllKeyValues(const aSection, aKey: TRichIniString; out aValues: TArray<TRichIniString>);
var
  lTotal, lBlockIdx, lLineIdx, lWritePos: Integer;
  lKeyHash: Cardinal;
begin
  lTotal := KeyCount(aSection, aKey);
  SetLength(aValues, lTotal);
  if lTotal = 0 then
    Exit;

  lKeyHash := HashStr(aKey);
  lWritePos := lTotal - 1;
  lBlockIdx := FindSectionTailBlock(aSection);
  while lBlockIdx <> 0 do
  begin
    lLineIdx := FindLastKeyInBlock(lBlockIdx, aKey, lKeyHash);
    while lLineIdx <> 0 do
    begin
      aValues[lWritePos] := GetLineValString(lLineIdx);
      Dec(lWritePos);
      lLineIdx := fLines[lLineIdx].PrevDupKeyIdx;
    end;
    lBlockIdx := fBlocks[lBlockIdx].PrevSameNameBlockIdx;
  end;
end;

function TRichIniFile.ReadMultilineString(const aSection, aKey, aDefault: TRichIniString): TRichIniString;
var
  lLineIdx: Integer;
begin
  lLineIdx := FindLastKeyLineIdx(aSection, aKey);
  if lLineIdx = 0 then
    Exit(aDefault);
  Result := DecodeMultilineValue(GetLineValString(lLineIdx));
end;

procedure TRichIniFile.WriteBool(const aSection, aKey: TRichIniString; aValue: Boolean);
begin
  if aValue then
    WriteString(aSection, aKey, fOptions.BooleanTrueValue)
  else
    WriteString(aSection, aKey, fOptions.BooleanFalseValue);
end;

procedure TRichIniFile.UpdateFile;
begin
  SaveToFile;
end;

function NormalizeComment(const aValue: TRichIniString): TRichIniString;
begin
  Result := {$IFDEF RICHINI_UTF8}IniReplace{$ELSE}StringReplace{$ENDIF}(aValue, sLineBreak, #10, [rfReplaceAll]);
  Result := {$IFDEF RICHINI_UTF8}IniReplace{$ELSE}StringReplace{$ENDIF}(Result, #13, #10, [rfReplaceAll]);
end;

procedure TRichIniFile.WriteComment(const aSection, aKey, aComment: TRichIniString);
var
  lLineIdx, lIdx, lCommentIdx, lAnchorIdx: Integer;
  lPrefix, lLineText, lRaw, lExisting, lExistingNorm, lNewNorm: TRichIniString;
  lLines: TArray<TRichIniString>;
  lCommentRec: PLineRec;
begin
  lLineIdx := FindLastKeyLineIdx(aSection, aKey);
  if lLineIdx = 0 then
    raise EArgumentException.CreateFmt('Key "%s" not found in section "%s".', [aKey, aSection]);

  lExisting := CollectCommentTextIdx(lLineIdx);
  lExistingNorm := NormalizeComment(lExisting);
  lNewNorm := NormalizeComment(aComment);

  if (aComment <> '') and (lExistingNorm = lNewNorm) then
    Exit;

  RemoveOwnedCommentsIdx(lLineIdx);

  if aComment = '' then
    Exit;

  lPrefix := DefaultCommentPrefix;
  lLines := SplitToLines(aComment);
  lAnchorIdx := lLineIdx;

  for lIdx := 0 to Length(lLines) - 1 do
  begin
    lLineText := lLines[lIdx];
    lRaw := lPrefix;
    if lLineText <> '' then
      lRaw := lRaw + ' ' + lLineText;
    lCommentIdx := AllocLineSlot;
    lCommentRec := @fLines[lCommentIdx];
    lCommentRec^.Kind := lkComment;
    lCommentRec^.Flags := cLineFlagModified or cLineFlagHasKeyStr or cLineFlagHasValStr or cLineFlagHasRawStr;
    lCommentRec^.BlockIdx := fLines[lLineIdx].BlockIdx;
    lCommentRec^.KeyStr := lPrefix;
    lCommentRec^.ValStr := lLineText;
    lCommentRec^.RawStr := lRaw;
    AttachCommentIdx(lLineIdx, lCommentIdx);
    if fOptions.CommentOwnership = coAttachToPrev then
    begin
      LinkDocAfter(lAnchorIdx, lCommentIdx);
      if fBlocks[lCommentRec^.BlockIdx].LastDocLineIdx = lAnchorIdx then
        fBlocks[lCommentRec^.BlockIdx].LastDocLineIdx := lCommentIdx;
      lAnchorIdx := lCommentIdx;
    end else
      LinkDocBefore(lLineIdx, lCommentIdx);
  end;
  fDirty := True;
end;

procedure TRichIniFile.WriteInteger(const aSection, aKey: TRichIniString; aValue: Integer);
begin
  WriteString(aSection, aKey, {$IFDEF RICHINI_UTF8}IniIntToStr{$ELSE}IntToStr{$ENDIF}(aValue));
end;

procedure TRichIniFile.WriteMultilineString(const aSection, aKey, aValueWithLineBreaks: TRichIniString);
begin
  WriteString(aSection, aKey, EncodeMultilineValue(aValueWithLineBreaks));
end;

function TRichIniFile.IsKeyLineCanonical(aLineIdx: Integer; const aValue: TRichIniString): Boolean;
var
  lLine: PLineRec;
  lRawPtr, lKeyPtr, lValPtr: Pointer;
  lRawLen, lKeyLen, lValLen, lDelimLen: Integer;
begin
  lLine := @fLines[aLineIdx];
  if (lLine^.Flags and cLineFlagCanonical) <> 0 then
    Exit(True);
  GetLineRawSlice(aLineIdx, lRawPtr, lRawLen);
  GetLineKeySlice(aLineIdx, lKeyPtr, lKeyLen);
  GetLineValSlice(aLineIdx, lValPtr, lValLen);
  lDelimLen := Length(fDelimiterText);
  if lRawLen <> (lKeyLen + lDelimLen + Length(aValue)) then
    Exit(False);
  if (lKeyLen > 0) and not CompareMem(lRawPtr, lKeyPtr, lKeyLen * SizeOf(TRichIniChar)) then
    Exit(False);
  if (lDelimLen > 0) and not CompareMem(PRichIniChar(lRawPtr) + lKeyLen, PRichIniChar(fDelimiterText),
       lDelimLen * SizeOf(TRichIniChar)) then
    Exit(False);
  if (Length(aValue) > 0) and not CompareMem(PRichIniChar(lRawPtr) + lKeyLen + lDelimLen, PRichIniChar(aValue),
       Length(aValue) * SizeOf(TRichIniChar)) then
    Exit(False);
  Result := True;
end;

procedure TRichIniFile.WriteString(const aSection, aKey, aValue: TRichIniString);
var
  lLineIdx, lValLen: Integer;
  lValPtr: Pointer;
  lLine: PLineRec;
  lValSame: Boolean;
begin
  lLineIdx := FindLastKeyLineIdx(aSection, aKey);
  if lLineIdx <> 0 then
  begin
    lLine := @fLines[lLineIdx];
    GetLineValSlice(lLineIdx, lValPtr, lValLen);
    lValSame := (lValLen = Length(aValue)) and
      ((lValLen = 0) or CompareMem(lValPtr, PRichIniChar(aValue), lValLen * SizeOf(TRichIniChar)));
    if lValSame and (lLine^.Delimiter = fOptions.KeyValueDelimiter) and IsKeyLineCanonical(lLineIdx, aValue) then
    begin
      lLine^.Flags := lLine^.Flags or cLineFlagCanonical;
      Exit;
    end;
    lLine^.ValStr := aValue;
    lLine^.Delimiter := fOptions.KeyValueDelimiter;
    lLine^.Flags := lLine^.Flags or cLineFlagModified or cLineFlagCanonical or cLineFlagHasValStr;
    fDirty := True;
    Exit;
  end;

  AppendKey(aSection, aKey, aValue);
end;

procedure TRichIniFile.WriteString(const aSection, aKey, aValue: TRichIniString; aKeyIndex: Integer);
var
  lLineIdx, lValLen: Integer;
  lValPtr: Pointer;
  lLine: PLineRec;
  lValSame: Boolean;
begin
  lLineIdx := FindKeyLineIdxByIndex(aSection, aKey, aKeyIndex);
  if lLineIdx = 0 then
    raise EArgumentOutOfRangeException.CreateFmt('Key "%s" in section "%s" does not have occurrence index %d.',
      [aKey, aSection, aKeyIndex]);
  lLine := @fLines[lLineIdx];
  GetLineValSlice(lLineIdx, lValPtr, lValLen);
  lValSame := (lValLen = Length(aValue)) and
    ((lValLen = 0) or CompareMem(lValPtr, PRichIniChar(aValue), lValLen * SizeOf(TRichIniChar)));
  if lValSame and (lLine^.Delimiter = fOptions.KeyValueDelimiter) and IsKeyLineCanonical(lLineIdx, aValue) then
  begin
    lLine^.Flags := lLine^.Flags or cLineFlagCanonical;
    Exit;
  end;
  lLine^.ValStr := aValue;
  lLine^.Delimiter := fOptions.KeyValueDelimiter;
  lLine^.Flags := lLine^.Flags or cLineFlagModified or cLineFlagCanonical or cLineFlagHasValStr;
  fDirty := True;
end;

end.
