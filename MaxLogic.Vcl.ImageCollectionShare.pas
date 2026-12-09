unit MaxLogic.Vcl.ImageCollectionShare;

{ Share mode of the ImageList converter (tools\ImageListConverter --share): moves forms from their own
  TImageCollection copies onto one shared TImageCollection of a data module, for example SharedImagesDM.icIcons.

  A mapping lists the export hash of every image (see --export and manifest.csv) with a concept, a state and a
  decision. A collection moves only when every source of every item maps to "replace", the sources of one item agree
  on one concept and the shared collection has an item of that name, and when nothing but its field declaration and
  the TVirtualImageList/TVirtualImage controls of its own DFM use it. Moving binds those controls to the shared
  collection by item name (list item names and order stay, so code and buttons keep addressing the same items),
  removes DisabledImageIndex/DisabledImageName from buttons whose disabled item becomes the normal concept (the list
  draws its disabled look itself, DisabledGrayscale), drops the collection from the DFM and its field from the unit
  and adds the shared unit to the implementation uses clause.
  See readme.ImageListConverter.md, section "Share mode". }

interface

uses
  System.Classes, System.Generics.Collections, System.SysUtils;

type
  TImageShareOptions = record
    /// <summary>CSV with at least the columns hash, state, concept and decision.</summary>
    MappingFile: string;
    /// <summary>The text DFM of the module that owns the shared collection; it is never changed or scanned.</summary>
    SharedDfm: string;
    /// <summary>Module.Collection, for example SharedImagesDM.icIcons; becomes the ImageCollection value.</summary>
    SharedCollection: string;
    /// <summary>The unit of the module, added to the implementation uses clause of each changed unit.</summary>
    SharedUnit: string;
    Apply: Boolean;
    Backup: Boolean;
    IncludeMasks: TArray<string>;
    ExcludeMasks: TArray<string>;
    /// <summary>Paths in messages and masks are relative to this folder; default: the current folder.</summary>
    BaseDir: string;
    class function Default: TImageShareOptions; static;
  end;

  TImageShareOutcome = (isoMoved, isoSkipped, isoError);

  TImageShareResult = record
    DfmFile: string;
    CollectionName: string;
    Outcome: TImageShareOutcome;
    /// <summary>Short reason of a skip or an error, for example "keep-only" or "code reference".</summary>
    Reason: string;
    Detail: string;
    ItemCount: Integer;
    ListCount: Integer;
    ImageCount: Integer;
    /// <summary>DisabledImageIndex/DisabledImageName properties removed from buttons.</summary>
    DisabledRefCount: Integer;
  end;

  TImageCollectionSharer = class
  private
    fOptions: TImageShareOptions;
    fInputs: TStringList;
    fMessages: TStringList;
    fResults: TList<TImageShareResult>;
    fChangedFiles: TStringList;
    fErrorCount: Integer;
    fDfmCount: Integer;
    fSharedItemCount: Integer;
    fFatal: Boolean;
    procedure Error(const aMessage: string);
    function CountOutcome(aOutcome: TImageShareOutcome): Integer;
  public
    constructor Create(const aOptions: TImageShareOptions);
    destructor Destroy; override;
    /// <summary>A DFM file or a folder (scanned recursively for *.dfm).</summary>
    procedure AddInput(const aPath: string);
    /// <summary>Checks every collection of the scanned DFMs. With Options.Apply it writes each changed DFM/PAS
    /// pair, all or nothing per pair, after the new DFM converted with ObjectTextToBinary and every item name it
    /// uses was found in the shared collection.</summary>
    procedure Execute;
    function MovedCount: Integer;
    function SkippedCount: Integer;
    /// <summary>One line: DFMs scanned, collections moved, collections skipped by reason.</summary>
    function BuildSummaryText: string;
    function BuildMarkdownReport: string;
    property Options: TImageShareOptions read fOptions;
    property Results: TList<TImageShareResult> read fResults;
    property Messages: TStringList read fMessages;
    /// <summary>DFM and PAS files written, or in a dry run the files that would be written.</summary>
    property ChangedFiles: TStringList read fChangedFiles;
    property ErrorCount: Integer read fErrorCount;
    property DfmCount: Integer read fDfmCount;
    property SharedItemCount: Integer read fSharedItemCount;
    /// <summary>The mapping or the shared collection could not be read; no DFM was checked.</summary>
    property Fatal: Boolean read fFatal;
  end;

implementation

uses
  System.Generics.Defaults, System.IOUtils, System.Masks, System.Math, System.StrUtils,
  Winapi.ActiveX, Winapi.Windows,
  MaxLogic.Vcl.ImageCollectionTransfer;

const
  cMaxUsesLineLength = 120;
  cStateDisabled = 'disabled';
  cDecisionReplace = 'replace';
  cDecisionKeep = 'keep';
  cDecisionDrop = 'drop';

  // skip and error reasons; the summary groups by them
  cReasonInherited = 'inherited/inline';
  cReasonLayout = 'DFM layout';
  cReasonEmpty = 'empty';
  cReasonUnmapped = 'unmapped image';
  cReasonKeepOnly = 'keep-only';
  cReasonDropOnly = 'drop-only';
  cReasonKeepDrop = 'keep/drop';
  cReasonMixed = 'mixed decisions';
  cReasonConflict = 'conflicting concepts';
  cReasonMissing = 'concept missing in shared collection';
  cReasonNoUnit = 'no unit';
  cReasonField = 'field declaration';
  cReasonCode = 'code reference';
  cReasonOtherDfm = 'other DFM reference';
  cReasonUnhandled = 'unhandled reference';
  cReasonAutoFill = 'AutoFill list';
  cReasonUnresolved = 'unresolved item';
  cReasonOverlap = 'overlapping edits';
  cReasonLoad = 'load error';
  cReasonVerify = 'verification';
  cReasonWrite = 'write error';

type
  { ---------------------------------------------------------------------------------------------------------------- }
  { Text DFM model                                                                                                    }
  { ---------------------------------------------------------------------------------------------------------------- }

  TValueKind = (vkOther, vkIdent, vkInteger, vkString, vkCollection);

  TDfmItem = class;

  TDfmProp = class
  public
    Name: string;
    FirstLine: Integer;
    LastLine: Integer;
    /// <summary>The property starts its first line and its value ends its last line, so the lines are exactly
    /// the property.</summary>
    OwnLines: Boolean;
    Kind: TValueKind;
    /// <summary>The identifier (with dots), the integer as text or the string.</summary>
    Value: string;
    Items: TObjectList<TDfmItem>;
    destructor Destroy; override;
  end;

  TDfmItem = class
  public
    FirstLine: Integer;
    LastLine: Integer;
    EndFirst: Boolean;
    Props: TObjectList<TDfmProp>;
    constructor Create;
    destructor Destroy; override;
    function Find(const aName: string): TDfmProp;
  end;

  TDfmObj = class
  public
    Name: string;
    ObjClass: string;
    Keyword: string;
    HeaderLine: Integer;
    EndLine: Integer;
    HeaderFirst: Boolean;
    EndLast: Boolean;
    HasChildren: Boolean;
    Parent: TDfmObj;
    Props: TObjectList<TDfmProp>;
    constructor Create;
    destructor Destroy; override;
    function Find(const aName: string): TDfmProp;
    /// <summary>The object or one of its owners below the root is an inherited or inline block.</summary>
    function InheritedScope: Boolean;
  end;

  TDfmRef = record
    Obj: TDfmObj;
    Prop: TDfmProp;
    InItem: Boolean;
  end;

  { ---------------------------------------------------------------------------------------------------------------- }
  { Text files and Pascal tokens                                                                                      }
  { ---------------------------------------------------------------------------------------------------------------- }

  TFileText = record
    Bytes: TBytes;
    Encoding: TEncoding;
    PreambleSize: Integer;
    LineBreak: string;
    Text: string;
  end;

  TPasTokKind = (ptIdent, ptSymbol, ptString, ptNumber);

  TPasTok = record
    Kind: TPasTokKind;
    Text: string;
    Pos: Integer;
    Len: Integer;
    Line: Integer;
  end;

  TPasUnit = class
  public
    FileName: string;
    Content: TFileText;
    Tokens: TArray<TPasTok>;
    function IsIdent(aIndex: Integer; const aText: string): Boolean;
    function IsSymbol(aIndex: Integer; const aText: string): Boolean;
    function HasIdent(const aText: string): Boolean;
  end;

  TDfmDoc = class
  public
    FileName: string;
    RelName: string;
    Encoding: TEncoding;
    Preamble: TBytes;
    OldBytes: TBytes;
    LineBreak: string;
    Lines: TArray<string>;
    Objects: TObjectList<TDfmObj>;
    Refs: TList<TDfmRef>;
    Scan: Boolean;
    Pas: TPasUnit;
    PasError: string;
    constructor Create;
    destructor Destroy; override;
    function Root: TDfmObj;
    function FindObject(const aName: string): TDfmObj;
  end;

  TMapRow = record
    Line: Integer;
    State: string;
    Concept: string;
    Decision: string;
  end;

  TLineEditKind = (lekReplace, lekDelete, lekInsertBefore);

  TLineEdit = record
    Line: Integer;
    Kind: TLineEditKind;
    Text: string;
  end;

  TTextEdit = record
    Pos: Integer;
    DeleteLen: Integer;
    Text: string;
  end;

  TListPlan = record
    Obj: TDfmObj;
    /// <summary>Per list item: the collection item it shows and its name.</summary>
    Targets: TArray<Integer>;
    Names: TArray<string>;
  end;

  TShareRun = class
  private
    fOwner: TImageCollectionSharer;
    fBaseDir: string;
    fMapping: TDictionary<string, TMapRow>;
    fSharedNames: TDictionary<string, string>;
    fSharedText: string;
    fDocs: TObjectList<TDfmDoc>;
    fAncestors: TDictionary<string, string>;
    fQualifiedRefs: TObjectDictionary<string, TList<TDfmDoc>>;
    function Rel(const aFileName: string): string;
    function IsScanned(const aFileName: string): Boolean;
    function LoadMapping: Boolean;
    function LoadShared: Boolean;
    procedure LoadDocs;
    function InheritsFromClass(const aClass, aAncestor: string): Boolean;
    function IsRelatedDoc(aDoc, aOther: TDfmDoc): Boolean;
    procedure ShareDoc(aDoc: TDfmDoc);
    function PlanCollection(aDoc: TDfmDoc; aColl: TDfmObj; aEdits: TList<TLineEdit>; aPasEdits: TList<TTextEdit>;
      var aResult: TImageShareResult): Boolean;
    function BuildUsesEdit(aUnit: TPasUnit; aEdits: TList<TTextEdit>; out aError: string): Boolean;
    function VerifyDoc(aDoc: TDfmDoc; const aNewLines: TArray<string>; const aNewPas: string;
      aMoved: TStringList; out aError: string): Boolean;
    function WritePair(aDoc: TDfmDoc; const aDfmBytes, aPasBytes: TBytes; out aError: string): Boolean;
  public
    constructor Create(aOwner: TImageCollectionSharer);
    destructor Destroy; override;
    procedure Run;
  end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Helpers                                                                                                           }
{ ------------------------------------------------------------------------------------------------------------------ }

function SameBytes(const aLeft, aRight: TBytes): Boolean;
begin
  Result := (Length(aLeft) = Length(aRight)) and
    ((Length(aLeft) = 0) or CompareMem(@aLeft[0], @aRight[0], Length(aLeft)));
end;

function LoadFileText(const aFileName: string; aDefault: TEncoding; out aContent: TFileText;
  out aError: string): Boolean;
var
  lEncoding: TEncoding;
begin
  aContent := Default(TFileText);
  aError := '';
  aContent.Bytes := TFile.ReadAllBytes(aFileName);
  lEncoding := nil;
  aContent.PreambleSize := TEncoding.GetBufferEncoding(aContent.Bytes, lEncoding, aDefault);
  aContent.Encoding := lEncoding;
  aContent.Text := lEncoding.GetString(aContent.Bytes, aContent.PreambleSize,
    Length(aContent.Bytes) - aContent.PreambleSize);
  // we write the file back with the same encoding, so it must survive the round trip
  if not SameBytes(Copy(aContent.Bytes, 0, aContent.PreambleSize) + lEncoding.GetBytes(aContent.Text),
    aContent.Bytes) then
  begin
    aError := 'the text does not survive a decode/encode round trip with ' + lEncoding.EncodingName;
    Exit(False);
  end;
  if Pos(#13#10, aContent.Text) > 0 then
    aContent.LineBreak := #13#10
  else
    aContent.LineBreak := #10;
  Result := True;
end;

function IsBinaryDfm(const aBytes: TBytes): Boolean;
begin
  Result := (Length(aBytes) > 0) and ((aBytes[0] = $FF) or ((Length(aBytes) >= 4) and (aBytes[0] = Ord('T')) and
    (aBytes[1] = Ord('P')) and (aBytes[2] = Ord('F')) and (aBytes[3] = Ord('0'))));
end;

function LeadingWhitespace(const aLine: string): string;
begin
  Result := Copy(aLine, 1, Length(aLine) - Length(TrimLeft(aLine)));
end;

function IsIdentStart(c: Char): Boolean;
begin
  Result := CharInSet(c, ['A' .. 'Z', 'a' .. 'z', '_']) or (Ord(c) > 127);
end;

function IsIdentChar(c: Char): Boolean;
begin
  Result := IsIdentStart(c) or CharInSet(c, ['0' .. '9']);
end;

// "Module.Collection": two identifiers joined by one dot
function SplitQualifiedName(const aValue: string; out aModule, aName: string): Boolean;
var
  lParts: TArray<string>;
begin
  lParts := aValue.Split(['.']);
  Result := Length(lParts) = 2;
  if not Result then
    Exit;
  for var lPart in lParts do
  begin
    if (lPart = '') or not IsIdentStart(lPart[1]) then
      Exit(False);
    for var c in lPart do
      if not IsIdentChar(c) then
        Exit(False);
  end;
  aModule := lParts[0];
  aName := lParts[1];
end;

// a string value as the IDE writes it: printable ASCII quoted, anything else as #nnn
function DfmStringLiteral(const aValue: string): string;
var
  lInQuote: Boolean;
begin
  Result := '';
  lInQuote := False;
  for var c in aValue do
    if (Ord(c) >= 32) and (Ord(c) < 127) then
    begin
      if not lInQuote then
      begin
        Result := Result + '''';
        lInQuote := True;
      end;
      if c = '''' then
        Result := Result + ''''''
      else
        Result := Result + c;
    end else begin
      if lInQuote then
      begin
        Result := Result + '''';
        lInQuote := False;
      end;
      Result := Result + '#' + IntToStr(Ord(c));
    end;
  if lInQuote then
    Result := Result + '''';
  if Result = '' then
    Result := '''''';
end;

function TextToBinary(const aText: string; out aError: string): Boolean;
var
  lInput: TBytesStream;
  lBinary: TMemoryStream;
begin
  aError := '';
  lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(aText));
  lBinary := TMemoryStream.Create;
  try
    try
      ObjectTextToBinary(lInput, lBinary);
      Result := True;
    except
      on e: Exception do
      begin
        aError := e.Message;
        Result := False;
      end;
    end;
  finally
    lBinary.Free;
    lInput.Free;
  end;
end;

function ApplyLineEdits(const aLines: TArray<string>; aEdits: TList<TLineEdit>): TArray<string>;
var
  lText: TArray<string>;
  lDeleted: TArray<Boolean>;
  lBefore: TArray<TArray<string>>;
  lResult: TList<string>;
begin
  lText := Copy(aLines);
  SetLength(lDeleted, Length(aLines));
  SetLength(lBefore, Length(aLines));
  for var lEdit in aEdits do
    case lEdit.Kind of
      lekReplace:
        lText[lEdit.Line] := lEdit.Text;
      lekDelete:
        lDeleted[lEdit.Line] := True;
      lekInsertBefore:
        lBefore[lEdit.Line] := lBefore[lEdit.Line] + [lEdit.Text];
    end;
  lResult := TList<string>.Create;
  try
    for var i := 0 to High(aLines) do
    begin
      lResult.AddRange(lBefore[i]);
      if not lDeleted[i] then
        lResult.Add(lText[i]);
    end;
    Result := lResult.ToArray;
  finally
    lResult.Free;
  end;
end;

function ApplyTextEdits(const aText: string; aEdits: TList<TTextEdit>): string;
begin
  // from the end, so earlier positions stay valid
  aEdits.Sort(TComparer<TTextEdit>.Construct(
    function(const aLeft, aRight: TTextEdit): Integer
    begin
      Result := aRight.Pos - aLeft.Pos;
    end));
  Result := aText;
  for var lEdit in aEdits do
  begin
    Delete(Result, lEdit.Pos, lEdit.DeleteLen);
    Insert(lEdit.Text, Result, lEdit.Pos);
  end;
end;

procedure AddLineEdit(aEdits: TList<TLineEdit>; aLine: Integer; aKind: TLineEditKind; const aText: string = '');
var
  lEdit: TLineEdit;
begin
  lEdit.Line := aLine;
  lEdit.Kind := aKind;
  lEdit.Text := aText;
  aEdits.Add(lEdit);
end;

// the first line becomes aText, the other lines of the property go
procedure ReplaceProp(aEdits: TList<TLineEdit>; aProp: TDfmProp; const aLines: TArray<string>; const aValue: string);
begin
  AddLineEdit(aEdits, aProp.FirstLine, lekReplace, LeadingWhitespace(aLines[aProp.FirstLine]) + aProp.Name + ' = ' +
    aValue);
  for var i := aProp.FirstLine + 1 to aProp.LastLine do
    AddLineEdit(aEdits, i, lekDelete);
end;

procedure DeleteProp(aEdits: TList<TLineEdit>; aProp: TDfmProp);
begin
  for var i := aProp.FirstLine to aProp.LastLine do
    AddLineEdit(aEdits, i, lekDelete);
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Pascal tokenizer                                                                                                  }
{ ------------------------------------------------------------------------------------------------------------------ }

function TokenizePascal(const aText: string): TArray<TPasTok>;
var
  lTokens: TList<TPasTok>;
  lPos, lLength, lLine, lStart: Integer;
  c: Char;

  procedure Emit(aKind: TPasTokKind; aStart, aEnd: Integer);
  var
    lToken: TPasTok;
  begin
    lToken.Kind := aKind;
    lToken.Pos := aStart;
    lToken.Len := aEnd - aStart;
    if aKind in [ptIdent, ptSymbol] then
      lToken.Text := Copy(aText, aStart, aEnd - aStart)
    else
      lToken.Text := '';
    lToken.Line := lLine;
    lTokens.Add(lToken);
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
  lTokens := TList<TPasTok>.Create;
  try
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
          // multi-line string literal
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
        Emit(ptString, lStart, lPos);
      end else if c = '#' then
      begin
        lStart := lPos;
        Inc(lPos);
        while (lPos <= lLength) and CharInSet(aText[lPos], ['0' .. '9', '$', 'A' .. 'F', 'a' .. 'f']) do
          Inc(lPos);
        Emit(ptString, lStart, lPos);
      end else if IsIdentStart(c) or ((c = '&') and (lPos < lLength) and IsIdentStart(aText[lPos + 1])) then
      begin
        if c = '&' then
          Inc(lPos);
        lStart := lPos;
        while (lPos <= lLength) and IsIdentChar(aText[lPos]) do
          Inc(lPos);
        Emit(ptIdent, lStart, lPos);
      end else if CharInSet(c, ['0' .. '9', '$', '%']) then
      begin
        lStart := lPos;
        Inc(lPos);
        while (lPos <= lLength) and CharInSet(aText[lPos], ['0' .. '9', 'A' .. 'F', 'a' .. 'f', '_', 'x', 'X']) do
          Inc(lPos);
        Emit(ptNumber, lStart, lPos);
      end else begin
        lStart := lPos;
        if (lPos < lLength) and (((c = ':') and (aText[lPos + 1] = '=')) or ((c = '<') and
          CharInSet(aText[lPos + 1], ['=', '>'])) or ((c = '>') and (aText[lPos + 1] = '=')) or
          ((c = '.') and (aText[lPos + 1] = '.'))) then
          Inc(lPos, 2)
        else
          Inc(lPos);
        Emit(ptSymbol, lStart, lPos);
      end;
    end;
    Result := lTokens.ToArray;
  finally
    lTokens.Free;
  end;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Model classes                                                                                                     }
{ ------------------------------------------------------------------------------------------------------------------ }

destructor TDfmProp.Destroy;
begin
  Items.Free;
  inherited;
end;

constructor TDfmItem.Create;
begin
  inherited Create;
  Props := TObjectList<TDfmProp>.Create(True);
end;

destructor TDfmItem.Destroy;
begin
  Props.Free;
  inherited;
end;

function TDfmItem.Find(const aName: string): TDfmProp;
begin
  for var lProp in Props do
    if SameText(lProp.Name, aName) then
      Exit(lProp);
  Result := nil;
end;

constructor TDfmObj.Create;
begin
  inherited Create;
  Props := TObjectList<TDfmProp>.Create(True);
end;

destructor TDfmObj.Destroy;
begin
  Props.Free;
  inherited;
end;

function TDfmObj.Find(const aName: string): TDfmProp;
begin
  for var lProp in Props do
    if SameText(lProp.Name, aName) then
      Exit(lProp);
  Result := nil;
end;

function TDfmObj.InheritedScope: Boolean;
var
  lObj: TDfmObj;
begin
  // the root itself may be inherited: a descendant form owns the components it adds
  lObj := Self;
  while (lObj <> nil) and (lObj.Parent <> nil) do
  begin
    if not SameText(lObj.Keyword, 'object') then
      Exit(True);
    lObj := lObj.Parent;
  end;
  Result := False;
end;

function TPasUnit.IsIdent(aIndex: Integer; const aText: string): Boolean;
begin
  Result := (aIndex >= 0) and (aIndex < Length(Tokens)) and (Tokens[aIndex].Kind = ptIdent) and
    SameText(Tokens[aIndex].Text, aText);
end;

function TPasUnit.IsSymbol(aIndex: Integer; const aText: string): Boolean;
begin
  Result := (aIndex >= 0) and (aIndex < Length(Tokens)) and (Tokens[aIndex].Kind = ptSymbol) and
    (Tokens[aIndex].Text = aText);
end;

function TPasUnit.HasIdent(const aText: string): Boolean;
begin
  for var i := 0 to High(Tokens) do
    if IsIdent(i, aText) then
      Exit(True);
  Result := False;
end;

constructor TDfmDoc.Create;
begin
  inherited Create;
  Objects := TObjectList<TDfmObj>.Create(True);
  Refs := TList<TDfmRef>.Create;
end;

destructor TDfmDoc.Destroy;
begin
  Pas.Free;
  Refs.Free;
  Objects.Free;
  inherited;
end;

function TDfmDoc.Root: TDfmObj;
begin
  if Objects.Count > 0 then
    Result := Objects[0]
  else
    Result := nil;
end;

function TDfmDoc.FindObject(const aName: string): TDfmObj;
begin
  for var lObj in Objects do
    if SameText(lObj.Name, aName) then
      Exit(lObj);
  Result := nil;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ DFM parser                                                                                                        }
{ ------------------------------------------------------------------------------------------------------------------ }

// Walks the tokens of a text DFM with the RTL TParser along the grammar of ObjectTextToBinary and records every
// object, property and collection item with its lines. aLines must be the DFM split at its line breaks.
function ParseDfmLines(const aLines: TArray<string>; aObjects: TObjectList<TDfmObj>; aRefs: TList<TDfmRef>;
  out aError: string): Boolean;
var
  lParser: TParser;
  lInput: TBytesStream;
  lSink: TMemoryStream;
  lFormat: TFormatSettings;
  lPreambleLength: Integer;
  lCurrent: TDfmObj;
  lItemDepth: Integer;

  function TokenLine: Integer;
  begin
    Result := lParser.SourceLine - 1;
  end;

  function TokenIsFirstOnLine: Boolean;
  var
    lPos: Integer;
  begin
    // LinePos counts bytes; the leading blanks are ASCII, so bytes and characters agree. On line 1 it also counts
    // the UTF-8 preamble.
    lPos := lParser.LinePos;
    if lParser.SourceLine = 1 then
      Dec(lPos, lPreambleLength);
    Result := lPos = Length(LeadingWhitespace(aLines[TokenLine]));
  end;

  procedure SkipOrderModifier;
  begin
    if lParser.Token = '[' then
    begin
      lParser.NextToken;
      lParser.CheckToken(toInteger);
      lParser.NextToken;
      lParser.CheckToken(']');
      lParser.NextToken;
    end;
  end;

  procedure ReadProperty(aProps: TObjectList<TDfmProp>); forward;

  // reads a value; afterwards the current token is the one after it; returns the line of the value's last token
  function ReadValue(aProp: TDfmProp): Integer;
  var
    lText: string;
    lItem: TDfmItem;
    lItems, lOwner: TObjectList<TDfmItem>;
  begin
    if CharInSet(lParser.Token, [System.Classes.toString, toWString]) then
    begin
      lText := lParser.TokenWideString;
      Result := TokenLine;
      while lParser.NextToken = '+' do
      begin
        lParser.NextToken;
        if not CharInSet(lParser.Token, [System.Classes.toString, toWString]) then
          lParser.CheckToken(System.Classes.toString);
        lText := lText + lParser.TokenWideString;
        Result := TokenLine;
      end;
      if aProp <> nil then
      begin
        aProp.Kind := vkString;
        aProp.Value := lText;
      end;
      Exit;
    end;
    case lParser.Token of
      toSymbol:
        begin
          // a component reference such as Frame1.Images; TokenComponentIdent reads past the dots
          lText := lParser.TokenComponentIdent;
          if aProp <> nil then
          begin
            aProp.Kind := vkIdent;
            aProp.Value := lText;
          end;
        end;
      toInteger:
        if aProp <> nil then
        begin
          aProp.Kind := vkInteger;
          aProp.Value := IntToStr(lParser.TokenInt);
        end;
      toFloat:
        ;
      '[':
        begin
          lParser.NextToken;
          if lParser.Token <> ']' then
            while True do
            begin
              if not CharInSet(lParser.Token, [toInteger, System.Classes.toString, toWString]) then
                lParser.CheckToken(toSymbol);
              if lParser.NextToken = ']' then
                Break;
              lParser.CheckToken(',');
              lParser.NextToken;
            end;
        end;
      '(':
        begin
          lParser.NextToken;
          while lParser.Token <> ')' do
            ReadValue(nil);
        end;
      '{':
        begin
          lSink.Clear;
          lParser.HexToBinary(lSink);
        end;
      '<':
        begin
          lOwner := nil;
          if aProp <> nil then
          begin
            aProp.Kind := vkCollection;
            aProp.Items := TObjectList<TDfmItem>.Create(True);
            lItems := aProp.Items;
          end else begin
            lOwner := TObjectList<TDfmItem>.Create(True);
            lItems := lOwner;
          end;
          Inc(lItemDepth);
          try
            lParser.NextToken;
            while lParser.Token <> '>' do
            begin
              lParser.CheckTokenSymbol('item');
              lItem := TDfmItem.Create;
              lItems.Add(lItem);
              lItem.FirstLine := TokenLine;
              lParser.NextToken;
              SkipOrderModifier;
              while not lParser.TokenSymbolIs('end') do
                ReadProperty(lItem.Props);
              lItem.LastLine := TokenLine;
              lItem.EndFirst := TokenIsFirstOnLine;
              lParser.NextToken;
            end;
          finally
            Dec(lItemDepth);
            lOwner.Free;
          end;
        end;
    else
      lParser.ErrorStr('invalid property value');
    end;
    Result := TokenLine;
    lParser.NextToken;
  end;

  procedure ReadProperty(aProps: TObjectList<TDfmProp>);
  var
    lProp: TDfmProp;
    lFirst: Boolean;
    lRef: TDfmRef;
  begin
    lParser.CheckToken(toSymbol);
    lProp := TDfmProp.Create;
    aProps.Add(lProp);
    lProp.FirstLine := TokenLine;
    lFirst := TokenIsFirstOnLine;
    lProp.Name := lParser.TokenString;
    lParser.NextToken;
    while lParser.Token = '.' do
    begin
      lParser.NextToken;
      lParser.CheckToken(toSymbol);
      lProp.Name := lProp.Name + '.' + lParser.TokenString;
      lParser.NextToken;
    end;
    lParser.CheckToken('=');
    lParser.NextToken;
    lProp.LastLine := ReadValue(lProp);
    lProp.OwnLines := lFirst and ((lParser.Token = toEOF) or (TokenLine > lProp.LastLine));
    if (lProp.Kind = vkIdent) and (lCurrent <> nil) and (aRefs <> nil) then
    begin
      lRef.Obj := lCurrent;
      lRef.Prop := lProp;
      lRef.InItem := lItemDepth > 0;
      aRefs.Add(lRef);
    end;
  end;

  procedure WalkObject(aParent: TDfmObj);
  var
    lObj, lSaved: TDfmObj;
    lClass: string;
  begin
    lObj := TDfmObj.Create;
    aObjects.Add(lObj);
    lObj.Parent := aParent;
    if aParent <> nil then
      aParent.HasChildren := True;
    if lParser.TokenSymbolIs('INHERITED') then
      lObj.Keyword := 'inherited'
    else if lParser.TokenSymbolIs('INLINE') then
      lObj.Keyword := 'inline'
    else
    begin
      lParser.CheckTokenSymbol('OBJECT');
      lObj.Keyword := 'object';
    end;
    lObj.HeaderLine := TokenLine;
    lObj.HeaderFirst := TokenIsFirstOnLine;
    lParser.NextToken;
    lParser.CheckToken(toSymbol);
    lClass := lParser.TokenString;
    if lParser.NextToken = ':' then
    begin
      lParser.NextToken;
      lParser.CheckToken(toSymbol);
      lObj.Name := lClass;
      lClass := lParser.TokenString;
      lParser.NextToken;
    end;
    lObj.ObjClass := lClass;
    SkipOrderModifier;
    lSaved := lCurrent;
    lCurrent := lObj;
    try
      while not lParser.TokenSymbolIs('END') and not lParser.TokenSymbolIs('OBJECT') and
        not lParser.TokenSymbolIs('INHERITED') and not lParser.TokenSymbolIs('INLINE') do
        ReadProperty(lObj.Props);
      while not lParser.TokenSymbolIs('END') do
        WalkObject(lObj);
    finally
      lCurrent := lSaved;
    end;
    lObj.EndLine := TokenLine;
    lParser.NextToken;
    lObj.EndLast := (lParser.Token = toEOF) or (TokenLine > lObj.EndLine);
  end;

begin
  aError := '';
  // TParser counts lines at LF; a CRLF file with a stray LF would shift the line numbers
  for var i := 0 to High(aLines) do
    if Pos(#10, aLines[i]) > 0 then
    begin
      aError := Format('line %d: mixed line breaks', [i + 1]);
      Exit(False);
    end;
  lFormat := FormatSettings;
  lFormat.DecimalSeparator := '.';
  // the preamble makes TParser read UTF-8; without it, it reads ANSI and splits identifiers with umlauts
  lPreambleLength := Length(TEncoding.UTF8.GetPreamble);
  lCurrent := nil;
  lItemDepth := 0;
  lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(string.Join(#10, aLines)));
  lSink := TMemoryStream.Create;
  lParser := TParser.Create(lInput, lFormat);
  try
    try
      WalkObject(nil);
      Result := True;
    except
      on e: Exception do
      begin
        aError := e.Message;
        Result := False;
      end;
    end;
  finally
    lParser.Free;
    lSink.Free;
    lInput.Free;
  end;
end;

function ItemIndexOfName(const aNames: TArray<string>; const aName: string): Integer;
begin
  for var i := 0 to High(aNames) do
    if SameText(aNames[i], aName) then
      Exit(i);
  Result := -1;
end;

function PropString(aProp: TDfmProp): string;
begin
  if (aProp <> nil) and (aProp.Kind = vkString) then
    Result := aProp.Value
  else
    Result := '';
end;

function PropInt(aProp: TDfmProp; aDefault: Integer): Integer;
begin
  if (aProp = nil) or (aProp.Kind <> vkInteger) or not TryStrToInt(aProp.Value, Result) then
    Result := aDefault;
end;

function PropIsTrue(aProp: TDfmProp): Boolean;
begin
  Result := (aProp <> nil) and (aProp.Kind = vkIdent) and SameText(aProp.Value, 'True');
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TImageShareOptions                                                                                                }
{ ------------------------------------------------------------------------------------------------------------------ }

class function TImageShareOptions.Default: TImageShareOptions;
begin
  Result := System.Default(TImageShareOptions);
  Result.BaseDir := GetCurrentDir;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TShareRun                                                                                                         }
{ ------------------------------------------------------------------------------------------------------------------ }

constructor TShareRun.Create(aOwner: TImageCollectionSharer);
begin
  inherited Create;
  fOwner := aOwner;
  fBaseDir := ExcludeTrailingPathDelimiter(ExpandFileName(aOwner.fOptions.BaseDir));
  fMapping := TDictionary<string, TMapRow>.Create;
  fSharedNames := TDictionary<string, string>.Create;
  fDocs := TObjectList<TDfmDoc>.Create(True);
  fAncestors := TDictionary<string, string>.Create;
  fQualifiedRefs := TObjectDictionary<string, TList<TDfmDoc>>.Create([doOwnsValues]);
end;

destructor TShareRun.Destroy;
begin
  fQualifiedRefs.Free;
  fAncestors.Free;
  fDocs.Free;
  fSharedNames.Free;
  fMapping.Free;
  inherited;
end;

function TShareRun.Rel(const aFileName: string): string;
begin
  Result := aFileName;
  if (fBaseDir <> '') and StartsText(IncludeTrailingPathDelimiter(fBaseDir), aFileName) then
    Result := Copy(aFileName, Length(IncludeTrailingPathDelimiter(fBaseDir)) + 1, MaxInt);
end;

function TShareRun.IsScanned(const aFileName: string): Boolean;

  function Matches(const aMasks: TArray<string>): Boolean;
  begin
    for var lMask in aMasks do
      if MatchesMask(ExtractFileName(aFileName), lMask) or MatchesMask(Rel(aFileName), lMask) then
        Exit(True);
    Result := False;
  end;

begin
  Result := ((Length(fOwner.fOptions.IncludeMasks) = 0) or Matches(fOwner.fOptions.IncludeMasks)) and
    not Matches(fOwner.fOptions.ExcludeMasks);
end;

function TShareRun.LoadMapping: Boolean;
var
  lContent: TFileText;
  lError, lHash: string;
  lLines, lFields: TArray<string>;
  lHashCol, lStateCol, lConceptCol, lDecisionCol: Integer;
  lHeader: Boolean;
  lRow, lOld: TMapRow;

  function Field(aCol: Integer): string;
  begin
    if aCol <= High(lFields) then
      Result := Trim(lFields[aCol])
    else
      Result := '';
  end;

begin
  Result := False;
  if not FileExists(fOwner.fOptions.MappingFile) then
  begin
    fOwner.Error('mapping file not found: ' + fOwner.fOptions.MappingFile);
    Exit;
  end;
  if not LoadFileText(fOwner.fOptions.MappingFile, TEncoding.UTF8, lContent, lError) then
  begin
    fOwner.Error(fOwner.fOptions.MappingFile + ': ' + lError);
    Exit;
  end;
  lLines := lContent.Text.Replace(#13#10, #10).Split([#10]);
  lHeader := False;
  lHashCol := -1;
  lStateCol := -1;
  lConceptCol := -1;
  lDecisionCol := -1;
  for var i := 0 to High(lLines) do
  begin
    if Trim(lLines[i]) = '' then
      Continue;
    lFields := SplitCsvLine(lLines[i]);
    if not lHeader then
    begin
      lHeader := True;
      for var j := 0 to High(lFields) do
        if SameText(lFields[j], 'hash') then
          lHashCol := j
        else if SameText(lFields[j], 'state') then
          lStateCol := j
        else if SameText(lFields[j], 'concept') then
          lConceptCol := j
        else if SameText(lFields[j], 'decision') then
          lDecisionCol := j;
      if (lHashCol < 0) or (lStateCol < 0) or (lConceptCol < 0) or (lDecisionCol < 0) then
      begin
        fOwner.Error(fOwner.fOptions.MappingFile + ': the first line must name the columns hash, state, concept ' +
          'and decision');
        Exit;
      end;
      Continue;
    end;
    lHash := LowerCase(Field(lHashCol));
    lRow.Line := i + 1;
    lRow.State := LowerCase(Field(lStateCol));
    lRow.Concept := Field(lConceptCol);
    lRow.Decision := LowerCase(Field(lDecisionCol));
    if lHash = '' then
    begin
      fOwner.Error(Format('%s line %d: no hash', [fOwner.fOptions.MappingFile, lRow.Line]));
      Continue;
    end;
    if (lRow.Decision = cDecisionReplace) and (lRow.Concept = '') then
    begin
      fOwner.Error(Format('%s line %d: a replace row needs a concept', [fOwner.fOptions.MappingFile, lRow.Line]));
      Continue;
    end;
    if fMapping.TryGetValue(lHash, lOld) then
    begin
      if (lOld.State <> lRow.State) or not SameText(lOld.Concept, lRow.Concept) or
        (lOld.Decision <> lRow.Decision) then
        fOwner.Error(Format('%s lines %d and %d: the hash %s has different rows', [fOwner.fOptions.MappingFile,
          lOld.Line, lRow.Line, lHash]));
      Continue;
    end;
    fMapping.Add(lHash, lRow);
  end;
  if not lHeader then
    fOwner.Error(fOwner.fOptions.MappingFile + ': empty mapping');
  Result := fOwner.fErrorCount = 0;
end;

function TShareRun.LoadShared: Boolean;
var
  lModule, lName, lError: string;
  lContent: TFileText;
  lLines: TArray<string>;
  lObjects: TObjectList<TDfmObj>;
  lColl: TDfmObj;
  lImages: TDfmProp;
  lItemName: string;
begin
  Result := False;
  if not SplitQualifiedName(fOwner.fOptions.SharedCollection, lModule, lName) then
  begin
    fOwner.Error('--shared-collection must be Module.Collection, for example SharedImagesDM.icIcons: ' +
      fOwner.fOptions.SharedCollection);
    Exit;
  end;
  fSharedText := lModule + '.' + lName;
  if not FileExists(fOwner.fOptions.SharedDfm) then
  begin
    fOwner.Error('shared DFM not found: ' + fOwner.fOptions.SharedDfm);
    Exit;
  end;
  if not LoadFileText(fOwner.fOptions.SharedDfm, TEncoding.ANSI, lContent, lError) or
    IsBinaryDfm(lContent.Bytes) then
  begin
    if lError = '' then
      lError := 'binary DFM';
    fOwner.Error(fOwner.fOptions.SharedDfm + ': ' + lError);
    Exit;
  end;
  lLines := lContent.Text.Split([lContent.LineBreak]);
  lObjects := TObjectList<TDfmObj>.Create(True);
  try
    if not ParseDfmLines(lLines, lObjects, nil, lError) then
    begin
      fOwner.Error(Format('%s: the DFM does not parse: %s', [fOwner.fOptions.SharedDfm, lError]));
      Exit;
    end;
    if not SameText(lObjects[0].Name, lModule) then
    begin
      fOwner.Error(Format('%s: the module is %s, not %s', [fOwner.fOptions.SharedDfm, lObjects[0].Name, lModule]));
      Exit;
    end;
    lColl := nil;
    for var lObj in lObjects do
      if SameText(lObj.Name, lName) and SameText(lObj.ObjClass, 'TImageCollection') then
        lColl := lObj;
    if lColl = nil then
    begin
      fOwner.Error(Format('%s: no TImageCollection %s', [fOwner.fOptions.SharedDfm, lName]));
      Exit;
    end;
    lImages := lColl.Find('Images');
    if (lImages <> nil) and (lImages.Kind = vkCollection) then
      for var lItem in lImages.Items do
      begin
        lItemName := PropString(lItem.Find('Name'));
        if (lItemName <> '') and not fSharedNames.ContainsKey(LowerCase(lItemName)) then
          fSharedNames.Add(LowerCase(lItemName), lItemName);
      end;
  finally
    lObjects.Free;
  end;
  fOwner.fSharedItemCount := fSharedNames.Count;
  if fSharedNames.Count = 0 then
  begin
    fOwner.Error(Format('%s: the collection %s has no named items', [fOwner.fOptions.SharedDfm, lName]));
    Exit;
  end;
  Result := True;
end;

procedure TShareRun.LoadDocs;
var
  lFiles: TStringList;
  lDoc: TDfmDoc;
  lContent: TFileText;
  lError, lPasFile, lRootClass, lKey: string;
  lRefDocs: TList<TDfmDoc>;
  lTokens: TArray<TPasTok>;
begin
  lFiles := TStringList.Create;
  try
    for var lInput in fOwner.fInputs do
      if TDirectory.Exists(lInput) then
      begin
        for var lFile in TDirectory.GetFiles(lInput, '*.dfm', TSearchOption.soAllDirectories) do
          if not ContainsText(lFile, '\__history\') and not ContainsText(lFile, '\__recovery\') and
            (lFiles.IndexOf(lFile) < 0) then
            lFiles.Add(lFile);
      end else if lFiles.IndexOf(lInput) < 0 then
        lFiles.Add(lInput);
    lFiles.Sort;
    for var lFile in lFiles do
    begin
      // the shared module is neither changed nor a reference to check
      if SameFileName(lFile, ExpandFileName(fOwner.fOptions.SharedDfm)) then
        Continue;
      lDoc := TDfmDoc.Create;
      fDocs.Add(lDoc);
      lDoc.FileName := lFile;
      lDoc.RelName := Rel(lFile);
      lDoc.Scan := IsScanned(lFile);
      try
        if not LoadFileText(lFile, TEncoding.ANSI, lContent, lError) or IsBinaryDfm(lContent.Bytes) then
        begin
          if IsBinaryDfm(lContent.Bytes) then
            fOwner.fMessages.Add('skipped (binary DFM): ' + lDoc.RelName)
          else if lDoc.Scan then
            fOwner.Error(lDoc.RelName + ': ' + lError);
          lDoc.Scan := False;
          Continue;
        end;
        lDoc.Lines := lContent.Text.Split([lContent.LineBreak]);
        lDoc.LineBreak := lContent.LineBreak;
        lDoc.Encoding := lContent.Encoding;
        lDoc.Preamble := Copy(lContent.Bytes, 0, lContent.PreambleSize);
        if not ParseDfmLines(lDoc.Lines, lDoc.Objects, lDoc.Refs, lError) then
        begin
          if lDoc.Scan then
          begin
            Inc(fOwner.fDfmCount);
            fOwner.Error(Format('%s: the DFM does not parse: %s', [lDoc.RelName, lError]));
          end;
          lDoc.Scan := False;
          lDoc.Objects.Clear;
          lDoc.Refs.Clear;
          lDoc.Lines := nil;
          Continue;
        end;
        if lDoc.Scan then
        begin
          Inc(fOwner.fDfmCount);
          lDoc.OldBytes := lContent.Bytes;
        end else
          lDoc.Lines := nil;
        lPasFile := ChangeFileExt(lFile, '.pas');
        if FileExists(lPasFile) then
        begin
          if LoadFileText(lPasFile, TEncoding.ANSI, lContent, lError) then
          begin
            lDoc.Pas := TPasUnit.Create;
            lDoc.Pas.FileName := lPasFile;
            lDoc.Pas.Tokens := TokenizePascal(lContent.Text);
            if lDoc.Scan then
              lDoc.Pas.Content := lContent;
          end else
            lDoc.PasError := ExtractFileName(lPasFile) + ': ' + lError;
        end else
          lDoc.PasError := ExtractFileName(lPasFile) + ' not found';
        // the ancestor of the form class, for finding descendant forms
        lRootClass := lDoc.Root.ObjClass;
        if lDoc.Pas <> nil then
        begin
          lTokens := lDoc.Pas.Tokens;
          for var i := 0 to High(lTokens) - 4 do
            if lDoc.Pas.IsIdent(i, lRootClass) and lDoc.Pas.IsSymbol(i + 1, '=') and
              lDoc.Pas.IsIdent(i + 2, 'class') and lDoc.Pas.IsSymbol(i + 3, '(') and
              (lTokens[i + 4].Kind = ptIdent) then
            begin
              var lAncestor := lTokens[i + 4].Text;
              var k := i + 4;
              while lDoc.Pas.IsSymbol(k + 1, '.') and (k + 2 <= High(lTokens)) and (lTokens[k + 2].Kind = ptIdent) do
              begin
                Inc(k, 2);
                lAncestor := lTokens[k].Text;
              end;
              fAncestors.AddOrSetValue(LowerCase(lRootClass), LowerCase(lAncestor));
              Break;
            end;
        end;
        for var lRef in lDoc.Refs do
          if Pos('.', lRef.Prop.Value) > 0 then
          begin
            lKey := LowerCase(lRef.Prop.Value);
            if not fQualifiedRefs.TryGetValue(lKey, lRefDocs) then
            begin
              lRefDocs := TList<TDfmDoc>.Create;
              fQualifiedRefs.Add(lKey, lRefDocs);
            end;
            if not lRefDocs.Contains(lDoc) then
              lRefDocs.Add(lDoc);
          end;
      except
        on e: Exception do
        begin
          if lDoc.Scan then
            fOwner.Error(Format('%s: %s: %s', [lDoc.RelName, e.ClassName, e.Message]));
          lDoc.Scan := False;
        end;
      end;
    end;
  finally
    lFiles.Free;
  end;
end;

function TShareRun.InheritsFromClass(const aClass, aAncestor: string): Boolean;
var
  lClass: string;
begin
  lClass := LowerCase(aClass);
  // a bounded walk, so a cycle in broken sources cannot hang us
  for var i := 1 to 32 do
  begin
    if not fAncestors.TryGetValue(lClass, lClass) then
      Exit(False);
    if SameText(lClass, aAncestor) then
      Exit(True);
  end;
  Result := False;
end;

// aOther inherits the form of aDoc or embeds it as a frame, so it may address its components without the form name
function TShareRun.IsRelatedDoc(aDoc, aOther: TDfmDoc): Boolean;
var
  lClass: string;
begin
  lClass := aDoc.Root.ObjClass;
  if InheritsFromClass(aOther.Root.ObjClass, lClass) then
    Exit(True);
  for var lObj in aOther.Objects do
    if SameText(lObj.Keyword, 'inline') and (SameText(lObj.ObjClass, lClass) or
      InheritsFromClass(lObj.ObjClass, lClass)) then
      Exit(True);
  Result := False;
end;

function TShareRun.PlanCollection(aDoc: TDfmDoc; aColl: TDfmObj; aEdits: TList<TLineEdit>;
  aPasEdits: TList<TTextEdit>; var aResult: TImageShareResult): Boolean;
var
  lItems: TArray<TCollectionItemHashes>;
  lConcepts: TArray<string>;
  lDisabled: TArray<Boolean>;
  lItemNames: TArray<string>;
  lError, lQualified, lDetail, lSharedName, lItemNotReplaced: string;
  lRow: TMapRow;
  lHasReplace, lHasKeep, lHasDrop, lAllDisabled: Boolean;
  lNotReplaced, lUnmapped, lConflicts, lMissing, lCodeLines: TStringList;
  lLists: TList<TListPlan>;
  lImageObjs: TList<TDfmObj>;
  lList: TListPlan;
  lTokens: TArray<TPasTok>;
  lFieldIndex, lMatches, lStart, lTypeEnd, lLineStart, lLineEnd: Integer;
  lRefDocs: TList<TDfmDoc>;
  lPasEdit: TTextEdit;
  lText: string;

  function Skip(const aReason, aDetail: string): Boolean;
  begin
    aResult.Outcome := isoSkipped;
    aResult.Reason := aReason;
    aResult.Detail := aDetail;
    Result := False;
  end;

  function NamesText(aList: TStringList): string;
  const
    cMaxNames = 8;
  begin
    Result := '';
    for var i := 0 to Min(aList.Count, cMaxNames) - 1 do
    begin
      if Result <> '' then
        Result := Result + ', ';
      Result := Result + aList[i];
    end;
    if aList.Count > cMaxNames then
      Result := Result + Format(' and %d more', [aList.Count - cMaxNames]);
  end;

  function RefersToColl(const aValue: string): Boolean;
  begin
    Result := SameText(aValue, aColl.Name) or SameText(aValue, lQualified);
  end;

  function RefersToList(const aValue: string; out aPlan: TListPlan): Boolean;
  begin
    for var lCandidate in lLists do
      if SameText(aValue, lCandidate.Obj.Name) or SameText(aValue, aDoc.Root.Name + '.' + lCandidate.Obj.Name) then
      begin
        aPlan := lCandidate;
        Exit(True);
      end;
    Result := False;
  end;

  function PlanList(aObj: TDfmObj; out aPlan: TListPlan): Boolean;
  var
    lImages, lCollProp, lNameProp, lIndexProp, lCollNameProp, lGray: TDfmProp;
    lName: string;
    lIndex, lTarget: Integer;
    lPreserve: Boolean;
    lAnchor: Integer;
  begin
    Result := False;
    aPlan.Obj := aObj;
    aPlan.Targets := nil;
    aPlan.Names := nil;
    if PropIsTrue(aObj.Find('AutoFill')) then
      Exit(Skip(cReasonAutoFill, aObj.Name + ' fills itself with every item of the collection'));
    lCollProp := aObj.Find('ImageCollection');
    lImages := aObj.Find('Images');
    if not lCollProp.OwnLines or ((lImages <> nil) and (lImages.Kind <> vkCollection)) then
      Exit(Skip(cReasonLayout, aObj.Name + ': ImageCollection or Images is not on lines of its own'));
    lPreserve := PropIsTrue(aObj.Find('PreserveItems'));
    if lImages <> nil then
      for var lItem in lImages.Items do
      begin
        lNameProp := lItem.Find('Name');
        lIndexProp := lItem.Find('CollectionIndex');
        lCollNameProp := lItem.Find('CollectionName');
        if not lItem.EndFirst or (lNameProp = nil) or (lNameProp.Kind <> vkString) then
          Exit(Skip(cReasonLayout, Format('%s item %d: no Name or its end shares a line',
            [aObj.Name, Length(aPlan.Targets)])));
        for var lProp in lItem.Props do
          if not lProp.OwnLines then
            Exit(Skip(cReasonLayout, Format('%s item %d: %s is not on lines of its own',
              [aObj.Name, Length(aPlan.Targets), lProp.Name])));
        // as TVirtualImageListItem.CheckCollectionItem resolves it when the list loads
        lName := PropString(lCollNameProp);
        lIndex := PropInt(lIndexProp, -1);
        lTarget := -1;
        if lName <> '' then
        begin
          if (lIndex >= 0) and (lIndex <= High(lItemNames)) and (lItemNames[lIndex] = lName) then
            lTarget := lIndex
          else
          begin
            lTarget := ItemIndexOfName(lItemNames, lName);
            if (lTarget < 0) and not lPreserve and (lIndex >= 0) and (lIndex <= High(lItemNames)) then
              lTarget := lIndex;
          end;
        end else if (lIndex >= 0) and (lIndex <= High(lItemNames)) then
          lTarget := lIndex;
        if lTarget < 0 then
          Exit(Skip(cReasonUnresolved, Format('%s item %s shows no item of the collection',
            [aObj.Name, lNameProp.Value])));
        aPlan.Targets := aPlan.Targets + [lTarget];
        aPlan.Names := aPlan.Names + [lNameProp.Value];
        // CollectionIndex goes (-1, the default, makes the list look the item up by CollectionName); Name stays,
        // as it follows CollectionName in the DFM and overrides the name SetCollectionName sets
        if lIndexProp <> nil then
          DeleteProp(aEdits, lIndexProp);
        lText := 'CollectionName = ' + DfmStringLiteral(lConcepts[lTarget]);
        if lCollNameProp <> nil then
          ReplaceProp(aEdits, lCollNameProp, aDoc.Lines, DfmStringLiteral(lConcepts[lTarget]))
        else
          AddLineEdit(aEdits, lNameProp.FirstLine, lekInsertBefore, LeadingWhitespace(aDoc.Lines[lNameProp.FirstLine]) +
            lText);
      end;
    ReplaceProp(aEdits, lCollProp, aDoc.Lines, fSharedText);
    lGray := aObj.Find('DisabledGrayscale');
    if lGray <> nil then
    begin
      if not lGray.OwnLines then
        Exit(Skip(cReasonLayout, aObj.Name + ': DisabledGrayscale is not on a line of its own'));
      ReplaceProp(aEdits, lGray, aDoc.Lines, 'True');
    end else begin
      // in the order the IDE streams the properties: before DisabledSuffix, Images and ImageCollection
      lAnchor := lCollProp.FirstLine;
      for var lProp in aObj.Props do
        if (SameText(lProp.Name, 'DisabledSuffix') or SameText(lProp.Name, 'Images')) and lProp.OwnLines and
          (lProp.FirstLine < lAnchor) then
          lAnchor := lProp.FirstLine;
      AddLineEdit(aEdits, lAnchor, lekInsertBefore, LeadingWhitespace(aDoc.Lines[lAnchor]) +
        'DisabledGrayscale = True');
    end;
    Result := True;
  end;

  function PlanImage(aObj: TDfmObj): Boolean;
  var
    lCollProp, lIndexProp, lNameProp: TDfmProp;
    lName: string;
    lIndex, lTarget, lAfter: Integer;
  begin
    lCollProp := aObj.Find('ImageCollection');
    lIndexProp := aObj.Find('ImageIndex');
    lNameProp := aObj.Find('ImageName');
    if not lCollProp.OwnLines or ((lIndexProp <> nil) and not lIndexProp.OwnLines) or
      ((lNameProp <> nil) and not lNameProp.OwnLines) then
      Exit(Skip(cReasonLayout, aObj.Name + ': ImageCollection, ImageIndex or ImageName is not on lines of its own'));
    // as TCustomVirtualImage.CheckImageIndex resolves it before painting: ImageName wins when it is set
    lName := PropString(lNameProp);
    lIndex := PropInt(lIndexProp, -1);
    lTarget := -1;
    if lName <> '' then
    begin
      if (lIndex >= 0) and (lIndex <= High(lItemNames)) and (lItemNames[lIndex] = lName) then
        lTarget := lIndex
      else
        lTarget := ItemIndexOfName(lItemNames, lName);
    end else if (lIndex >= 0) and (lIndex <= High(lItemNames)) then
      lTarget := lIndex;
    if (lTarget < 0) and ((lName <> '') or (lIndex >= 0)) then
      Exit(Skip(cReasonUnresolved, aObj.Name + ' shows no item of the collection'));
    ReplaceProp(aEdits, lCollProp, aDoc.Lines, fSharedText);
    if lTarget >= 0 then
    begin
      // the name decides at paint time, whatever the index of the item in the shared collection is
      if lIndexProp <> nil then
        ReplaceProp(aEdits, lIndexProp, aDoc.Lines, '-1');
      if lNameProp <> nil then
        ReplaceProp(aEdits, lNameProp, aDoc.Lines, DfmStringLiteral(lConcepts[lTarget]))
      else
      begin
        if lIndexProp <> nil then
          lAfter := lIndexProp.LastLine + 1
        else
          lAfter := lCollProp.LastLine + 1;
        AddLineEdit(aEdits, lAfter, lekInsertBefore, LeadingWhitespace(aDoc.Lines[lCollProp.FirstLine]) +
          'ImageName = ' + DfmStringLiteral(lConcepts[lTarget]));
      end;
    end;
    Result := True;
  end;

  // buttons whose disabled image is an item of a disabled state: the item now shows the normal concept, so the
  // property goes and the list draws the disabled look of the normal image
  function PlanButtons: Boolean;
  var
    lListProp, lIndexProp, lNameProp: TDfmProp;
    lPlan: TListPlan;
    lListItem: Integer;
  begin
    for var lObj in aDoc.Objects do
    begin
      lIndexProp := lObj.Find('DisabledImageIndex');
      lNameProp := lObj.Find('DisabledImageName');
      if (lIndexProp = nil) and (lNameProp = nil) then
        Continue;
      lListProp := lObj.Find('DisabledImages');
      if lListProp = nil then
        lListProp := lObj.Find('Images');
      if (lListProp = nil) or (lListProp.Kind <> vkIdent) or not RefersToList(lListProp.Value, lPlan) then
        Continue;
      lListItem := -1;
      if PropString(lNameProp) <> '' then
        lListItem := ItemIndexOfName(lPlan.Names, PropString(lNameProp));
      if (lListItem < 0) and (lIndexProp <> nil) then
      begin
        lListItem := PropInt(lIndexProp, -1);
        if lListItem > High(lPlan.Targets) then
          lListItem := -1;
      end;
      if (lListItem < 0) or not lDisabled[lPlan.Targets[lListItem]] then
        Continue;
      if lObj.InheritedScope then
        Exit(Skip(cReasonInherited, lObj.Name + ' (its disabled image) sits in an inherited or inline block'));
      if ((lIndexProp <> nil) and not lIndexProp.OwnLines) or ((lNameProp <> nil) and not lNameProp.OwnLines) then
        Exit(Skip(cReasonLayout, lObj.Name + ': DisabledImageIndex/DisabledImageName is not on a line of its own'));
      if lIndexProp <> nil then
      begin
        DeleteProp(aEdits, lIndexProp);
        Inc(aResult.DisabledRefCount);
      end;
      if lNameProp <> nil then
      begin
        DeleteProp(aEdits, lNameProp);
        Inc(aResult.DisabledRefCount);
      end;
    end;
    Result := True;
  end;

begin
  Result := False;
  lQualified := aDoc.Root.Name + '.' + aColl.Name;

  // 1. where the collection sits
  if aColl.InheritedScope then
    Exit(Skip(cReasonInherited, 'the collection is an inherited or inline block or sits in one'));
  if not aColl.HeaderFirst or not aColl.EndLast or aColl.HasChildren then
    Exit(Skip(cReasonLayout, 'the collection block does not have lines of its own'));

  // 2. its images and their mapping rows
  if not ReadCollectionHashes(string.Join(#13#10, aDoc.Lines, aColl.HeaderLine, aColl.EndLine - aColl.HeaderLine + 1),
    lItems, lError) then
  begin
    aResult.Outcome := isoError;
    aResult.Reason := cReasonLoad;
    aResult.Detail := lError;
    Exit;
  end;
  aResult.ItemCount := Length(lItems);
  if Length(lItems) = 0 then
    Exit(Skip(cReasonEmpty, 'the collection has no items'));
  SetLength(lConcepts, Length(lItems));
  SetLength(lDisabled, Length(lItems));
  SetLength(lItemNames, Length(lItems));
  lHasReplace := False;
  lHasKeep := False;
  lHasDrop := False;
  lNotReplaced := TStringList.Create;
  lUnmapped := TStringList.Create;
  lConflicts := TStringList.Create;
  lMissing := TStringList.Create;
  lCodeLines := TStringList.Create;
  lLists := TList<TListPlan>.Create;
  lImageObjs := TList<TDfmObj>.Create;
  try
    lMissing.CaseSensitive := False;
    lMissing.Duplicates := dupIgnore;
    lMissing.Sorted := True;
    for var i := 0 to High(lItems) do
    begin
      lItemNames[i] := lItems[i].Name;
      lAllDisabled := Length(lItems[i].Hashes) > 0;
      lItemNotReplaced := '';
      if Length(lItems[i].Hashes) = 0 then
        lUnmapped.Add(lItems[i].Name + ' (no image)');
      for var lHash in lItems[i].Hashes do
      begin
        if (lHash = '') or not fMapping.TryGetValue(lHash, lRow) then
        begin
          lUnmapped.Add(lItems[i].Name);
          lAllDisabled := False;
          Continue;
        end;
        if lRow.State <> cStateDisabled then
          lAllDisabled := False;
        if lRow.Decision = cDecisionReplace then
        begin
          lHasReplace := True;
          if lConcepts[i] = '' then
            lConcepts[i] := lRow.Concept
          else if not SameText(lConcepts[i], lRow.Concept) then
            lConflicts.Add(Format('%s (%s/%s)', [lItems[i].Name, lConcepts[i], lRow.Concept]));
        end else begin
          if lRow.Decision = cDecisionKeep then
            lHasKeep := True
          else
            lHasDrop := True;
          lItemNotReplaced := lRow.Decision;
        end;
      end;
      if lItemNotReplaced <> '' then
        lNotReplaced.Add(lItems[i].Name + ' (' + lItemNotReplaced + ')');
      lDisabled[i] := lAllDisabled;
    end;
    if lUnmapped.Count > 0 then
      Exit(Skip(cReasonUnmapped, 'no mapping row for ' + NamesText(lUnmapped)));
    if lNotReplaced.Count > 0 then
    begin
      if lHasReplace then
        Exit(Skip(cReasonMixed, 'not replaced: ' + NamesText(lNotReplaced)))
      else if lHasKeep and lHasDrop then
        Exit(Skip(cReasonKeepDrop, NamesText(lNotReplaced)))
      else if lHasKeep then
        Exit(Skip(cReasonKeepOnly, NamesText(lNotReplaced)))
      else
        Exit(Skip(cReasonDropOnly, NamesText(lNotReplaced)));
    end;
    if lConflicts.Count > 0 then
      Exit(Skip(cReasonConflict, NamesText(lConflicts)));
    for var i := 0 to High(lConcepts) do
      if fSharedNames.TryGetValue(LowerCase(lConcepts[i]), lSharedName) then
        lConcepts[i] := lSharedName
      else
        lMissing.Add(lConcepts[i]);
    if lMissing.Count > 0 then
      Exit(Skip(cReasonMissing, NamesText(lMissing)));

    // 3. the unit: exactly one field declaration on a line of its own and no other use
    if aDoc.Pas = nil then
      Exit(Skip(cReasonNoUnit, aDoc.PasError));
    lTokens := aDoc.Pas.Tokens;
    lStart := -1;
    for var i := 0 to High(lTokens) - 3 do
      if aDoc.Pas.IsIdent(i, aDoc.Root.ObjClass) and aDoc.Pas.IsSymbol(i + 1, '=') and
        aDoc.Pas.IsIdent(i + 2, 'class') and not aDoc.Pas.IsSymbol(i + 3, ';') then
      begin
        lStart := i + 3;
        Break;
      end;
    if lStart < 0 then
      Exit(Skip(cReasonField, Format('class %s not found in the unit', [aDoc.Root.ObjClass])));
    lFieldIndex := -1;
    lMatches := 0;
    lTypeEnd := -1;
    var lIndex := lStart;
    while lIndex <= High(lTokens) do
    begin
      if aDoc.Pas.IsIdent(lIndex, 'private') or aDoc.Pas.IsIdent(lIndex, 'protected') or
        aDoc.Pas.IsIdent(lIndex, 'public') or aDoc.Pas.IsIdent(lIndex, 'published') or
        aDoc.Pas.IsIdent(lIndex, 'strict') or aDoc.Pas.IsIdent(lIndex, 'end') then
        Break;
      if aDoc.Pas.IsIdent(lIndex, aColl.Name) and aDoc.Pas.IsSymbol(lIndex + 1, ':') then
      begin
        var lEnd := lIndex + 2;
        while aDoc.Pas.IsSymbol(lEnd + 1, '.') do
          Inc(lEnd, 2);
        if aDoc.Pas.IsIdent(lEnd, 'TImageCollection') and aDoc.Pas.IsSymbol(lEnd + 1, ';') then
        begin
          if aDoc.Pas.IsSymbol(lIndex - 1, ',') then
            Exit(Skip(cReasonField, Format('line %d: %s is declared together with other fields',
              [lTokens[lIndex].Line, aColl.Name])));
          Inc(lMatches);
          lFieldIndex := lIndex;
          lTypeEnd := lEnd + 1;
        end;
      end;
      Inc(lIndex);
    end;
    if lMatches <> 1 then
      Exit(Skip(cReasonField, Format('expected one "%s: TImageCollection;" in the published fields of %s, found %d',
        [aColl.Name, aDoc.Root.ObjClass, lMatches])));
    if ((lFieldIndex > 0) and (lTokens[lFieldIndex - 1].Line = lTokens[lFieldIndex].Line)) or
      ((lTypeEnd < High(lTokens)) and (lTokens[lTypeEnd + 1].Line = lTokens[lTypeEnd].Line)) then
      Exit(Skip(cReasonField, Format('line %d: the declaration shares its line', [lTokens[lFieldIndex].Line])));
    for var i := 0 to High(lTokens) do
      if (i <> lFieldIndex) and aDoc.Pas.IsIdent(i, aColl.Name) then
        lCodeLines.Add(IntToStr(lTokens[i].Line));
    if lCodeLines.Count > 0 then
      Exit(Skip(cReasonCode, ExtractFileName(aDoc.Pas.FileName) + ' line(s) ' + NamesText(lCodeLines)));

    // 4. other DFMs: Form.Collection anywhere, the bare name in descendant forms and frame instances
    if fQualifiedRefs.TryGetValue(LowerCase(lQualified), lRefDocs) then
      for var lOther in lRefDocs do
        if lOther <> aDoc then
          Exit(Skip(cReasonOtherDfm, lOther.RelName + ' uses ' + lQualified));
    for var lOther in fDocs do
    begin
      if (lOther = aDoc) or (lOther.Root = nil) or not IsRelatedDoc(aDoc, lOther) then
        Continue;
      if lOther.FindObject(aColl.Name) <> nil then
        Exit(Skip(cReasonOtherDfm, lOther.RelName + ' (descendant or frame instance) has a block ' + aColl.Name));
      for var lRef in lOther.Refs do
        if SameText(lRef.Prop.Value, aColl.Name) or EndsText('.' + aColl.Name, lRef.Prop.Value) then
          Exit(Skip(cReasonOtherDfm, Format('%s (descendant or frame instance): %s.%s = %s',
            [lOther.RelName, lRef.Obj.Name, lRef.Prop.Name, lRef.Prop.Value])));
      if (lOther.Pas <> nil) and lOther.Pas.HasIdent(aColl.Name) then
        Exit(Skip(cReasonCode, ExtractFileName(lOther.Pas.FileName) + ' (descendant or frame instance) uses ' +
          aColl.Name));
    end;

    // 5. this DFM: only TVirtualImageList.ImageCollection and TVirtualImage.ImageCollection may refer to it
    for var lRef in aDoc.Refs do
    begin
      if not RefersToColl(lRef.Prop.Value) then
        Continue;
      if lRef.InItem or not SameText(lRef.Prop.Name, 'ImageCollection') or
        not (SameText(lRef.Obj.ObjClass, 'TVirtualImageList') or SameText(lRef.Obj.ObjClass, 'TVirtualImage')) then
        Exit(Skip(cReasonUnhandled, Format('%s: %s.%s', [lRef.Obj.Name, lRef.Obj.ObjClass, lRef.Prop.Name])));
      if lRef.Obj.InheritedScope then
        Exit(Skip(cReasonInherited, lRef.Obj.Name + ' sits in an inherited or inline block'));
      if SameText(lRef.Obj.ObjClass, 'TVirtualImageList') then
      begin
        if not PlanList(lRef.Obj, lList) then
          Exit;
        lLists.Add(lList);
      end else begin
        if not PlanImage(lRef.Obj) then
          Exit;
        lImageObjs.Add(lRef.Obj);
      end;
    end;
    if not PlanButtons then
      Exit;
    aResult.ListCount := lLists.Count;
    aResult.ImageCount := lImageObjs.Count;

    // 6. the collection and its field go
    for var i := aColl.HeaderLine to aColl.EndLine do
      AddLineEdit(aEdits, i, lekDelete);
    lText := aDoc.Pas.Content.Text;
    lLineStart := lTokens[lFieldIndex].Pos;
    while (lLineStart > 1) and not CharInSet(lText[lLineStart - 1], [#10, #13]) do
      Dec(lLineStart);
    lLineEnd := lTokens[lTypeEnd].Pos + lTokens[lTypeEnd].Len;
    while (lLineEnd <= Length(lText)) and not CharInSet(lText[lLineEnd], [#10, #13]) do
      Inc(lLineEnd);
    if (lLineEnd <= Length(lText)) and (lText[lLineEnd] = #13) then
      Inc(lLineEnd);
    if (lLineEnd <= Length(lText)) and (lText[lLineEnd] = #10) then
      Inc(lLineEnd);
    lPasEdit.Pos := lLineStart;
    lPasEdit.DeleteLen := lLineEnd - lLineStart;
    lPasEdit.Text := '';
    aPasEdits.Add(lPasEdit);
    lDetail := Format('%d item(s), %d list(s), %d image(s)', [Length(lItems), lLists.Count, lImageObjs.Count]);
    if aResult.DisabledRefCount > 0 then
      lDetail := lDetail + Format(', %d disabled image reference(s) removed', [aResult.DisabledRefCount]);
    aResult.Outcome := isoMoved;
    aResult.Detail := lDetail;
    Result := True;
  finally
    lImageObjs.Free;
    lLists.Free;
    lCodeLines.Free;
    lMissing.Free;
    lConflicts.Free;
    lUnmapped.Free;
    lNotReplaced.Free;
  end;
end;

// adds the shared unit to the implementation uses clause unless one of the clauses names it already
function TShareRun.BuildUsesEdit(aUnit: TPasUnit; aEdits: TList<TTextEdit>; out aError: string): Boolean;
var
  lTokens: TArray<TPasTok>;
  lText, lUnitName, lLine, lIndent: string;
  lImplIndex, lUsesEnd, lLastUnit, lInsertPos, lLineStart, lLineEnd: Integer;
  lEdit: TTextEdit;

  // scans the uses clause that starts at aUsesIndex; returns the index of its ";"
  function ScanClause(aUsesIndex: Integer; out aHasUnit: Boolean; out aLastUnit: Integer): Integer;
  var
    i, lEnd: Integer;
    lName: string;
  begin
    aHasUnit := False;
    aLastUnit := -1;
    i := aUsesIndex + 1;
    while (i <= High(lTokens)) and not aUnit.IsSymbol(i, ';') do
    begin
      if lTokens[i].Kind = ptIdent then
      begin
        lName := lTokens[i].Text;
        lEnd := i;
        while aUnit.IsSymbol(lEnd + 1, '.') and (lEnd + 2 <= High(lTokens)) and (lTokens[lEnd + 2].Kind = ptIdent) do
        begin
          lName := lName + '.' + lTokens[lEnd + 2].Text;
          Inc(lEnd, 2);
        end;
        if SameText(lName, fOwner.fOptions.SharedUnit) then
          aHasUnit := True;
        aLastUnit := lEnd;
        i := lEnd + 1;
        if aUnit.IsIdent(i, 'in') then
        begin
          aLastUnit := i + 1;
          Inc(i, 2);
        end;
      end else
        Inc(i);
    end;
    if i > High(lTokens) then
      Result := -1
    else
      Result := i;
  end;

var
  lHasUnit: Boolean;
begin
  Result := False;
  aError := '';
  lTokens := aUnit.Tokens;
  lText := aUnit.Content.Text;
  lImplIndex := -1;
  for var i := 0 to High(lTokens) do
  begin
    if aUnit.IsIdent(i, 'uses') and ((i > 0) and (aUnit.IsIdent(i - 1, 'interface') or
      aUnit.IsIdent(i - 1, 'implementation'))) then
    begin
      ScanClause(i, lHasUnit, lLastUnit);
      if lHasUnit then
        Exit(True);
    end;
    if aUnit.IsIdent(i, 'implementation') and (lImplIndex < 0) then
      lImplIndex := i;
  end;
  if lImplIndex < 0 then
  begin
    aError := ExtractFileName(aUnit.FileName) + ': no implementation section';
    Exit;
  end;
  lUnitName := fOwner.fOptions.SharedUnit;
  if aUnit.IsIdent(lImplIndex + 1, 'uses') then
  begin
    lUsesEnd := ScanClause(lImplIndex + 1, lHasUnit, lLastUnit);
    if (lUsesEnd < 0) or (lLastUnit < 0) then
    begin
      aError := ExtractFileName(aUnit.FileName) + ': the implementation uses clause cannot be read';
      Exit;
    end;
    // right after the last unit, unless a directive or comment comes before the ";" (a conditional last unit)
    lInsertPos := lTokens[lLastUnit].Pos + lTokens[lLastUnit].Len;
    if Trim(Copy(lText, lInsertPos, lTokens[lUsesEnd].Pos - lInsertPos)) <> '' then
      lInsertPos := lTokens[lUsesEnd].Pos;
    lLineStart := lInsertPos;
    while (lLineStart > 1) and not CharInSet(lText[lLineStart - 1], [#10, #13]) do
      Dec(lLineStart);
    lLineEnd := lInsertPos;
    while (lLineEnd <= Length(lText)) and not CharInSet(lText[lLineEnd], [#10, #13]) do
      Inc(lLineEnd);
    lLine := Copy(lText, lLineStart, lLineEnd - lLineStart);
    if Length(lLine) + Length(lUnitName) + 2 <= cMaxUsesLineLength then
      lEdit.Text := ', ' + lUnitName
    else
    begin
      lIndent := LeadingWhitespace(lLine);
      if StartsText('uses', TrimLeft(lLine)) then
        lIndent := lIndent + '  ';
      lEdit.Text := ',' + aUnit.Content.LineBreak + lIndent + lUnitName;
    end;
    lEdit.Pos := lInsertPos;
  end else begin
    lEdit.Pos := lTokens[lImplIndex].Pos + lTokens[lImplIndex].Len;
    lEdit.Text := aUnit.Content.LineBreak + aUnit.Content.LineBreak + 'uses' + aUnit.Content.LineBreak + '  ' +
      lUnitName + ';';
  end;
  lEdit.DeleteLen := 0;
  aEdits.Add(lEdit);
  Result := True;
end;

function TShareRun.VerifyDoc(aDoc: TDfmDoc; const aNewLines: TArray<string>; const aNewPas: string;
  aMoved: TStringList; out aError: string): Boolean;
var
  lObjects: TObjectList<TDfmObj>;
  lRefs: TList<TDfmRef>;
  lName: string;
  lTokens: TArray<TPasTok>;
  lHasUnit: Boolean;
begin
  Result := False;
  if not TextToBinary(string.Join(#13#10, aNewLines), aError) then
  begin
    aError := 'the new DFM does not convert: ' + aError;
    Exit;
  end;
  lObjects := TObjectList<TDfmObj>.Create(True);
  lRefs := TList<TDfmRef>.Create;
  try
    if not ParseDfmLines(aNewLines, lObjects, lRefs, aError) then
    begin
      aError := 'the new DFM does not parse: ' + aError;
      Exit;
    end;
    for var lObj in lObjects do
    begin
      if (lObj.Parent = lObjects[0]) and (aMoved.IndexOf(lObj.Name) >= 0) then
      begin
        aError := 'the new DFM still has the component ' + lObj.Name;
        Exit;
      end;
      if (lObj.Find('ImageCollection') = nil) or not SameText(lObj.Find('ImageCollection').Value, fSharedText) then
        Continue;
      if SameText(lObj.ObjClass, 'TVirtualImageList') and (lObj.Find('Images') <> nil) and
        (lObj.Find('Images').Kind = vkCollection) then
        for var lItem in lObj.Find('Images').Items do
        begin
          lName := PropString(lItem.Find('CollectionName'));
          if not fSharedNames.ContainsKey(LowerCase(lName)) then
          begin
            aError := Format('%s: CollectionName "%s" is not an item of %s', [lObj.Name, lName, fSharedText]);
            Exit;
          end;
        end;
      if SameText(lObj.ObjClass, 'TVirtualImage') then
      begin
        lName := PropString(lObj.Find('ImageName'));
        if (lName <> '') and not fSharedNames.ContainsKey(LowerCase(lName)) then
        begin
          aError := Format('%s: ImageName "%s" is not an item of %s', [lObj.Name, lName, fSharedText]);
          Exit;
        end;
      end;
    end;
    for var lRef in lRefs do
      if (aMoved.IndexOf(lRef.Prop.Value) >= 0) or (StartsText(aDoc.Root.Name + '.', lRef.Prop.Value) and
        (aMoved.IndexOf(Copy(lRef.Prop.Value, Length(aDoc.Root.Name) + 2, MaxInt)) >= 0)) then
      begin
        aError := Format('%s.%s still refers to %s', [lRef.Obj.Name, lRef.Prop.Name, lRef.Prop.Value]);
        Exit;
      end;
  finally
    lRefs.Free;
    lObjects.Free;
  end;
  lTokens := TokenizePascal(aNewPas);
  lHasUnit := False;
  for var i := 0 to High(lTokens) do
    if lTokens[i].Kind = ptIdent then
    begin
      if aMoved.IndexOf(lTokens[i].Text) >= 0 then
      begin
        aError := Format('%s line %d still uses %s', [ExtractFileName(aDoc.Pas.FileName), lTokens[i].Line,
          lTokens[i].Text]);
        Exit;
      end;
      if SameText(lTokens[i].Text, fOwner.fOptions.SharedUnit) then
        lHasUnit := True;
    end;
  if not lHasUnit then
  begin
    aError := ExtractFileName(aDoc.Pas.FileName) + ' does not name ' + fOwner.fOptions.SharedUnit;
    Exit;
  end;
  Result := True;
end;

function TShareRun.WritePair(aDoc: TDfmDoc; const aDfmBytes, aPasBytes: TBytes; out aError: string): Boolean;
var
  lDfmTemp, lPasTemp, lId: string;
  lLastError: Cardinal;
begin
  Result := False;
  aError := '';
  lId := TGUID.NewGuid.ToString.Trim(['{', '}']);
  lDfmTemp := Format('%s.%s.icshare.tmp', [aDoc.FileName, lId]);
  lPasTemp := Format('%s.%s.icshare.tmp', [aDoc.Pas.FileName, lId]);
  try
    TFile.WriteAllBytes(lDfmTemp, aDfmBytes);
    TFile.WriteAllBytes(lPasTemp, aPasBytes);
    if fOwner.fOptions.Backup then
    begin
      TFile.Copy(aDoc.FileName, aDoc.FileName + '.icshare.bak', True);
      TFile.Copy(aDoc.Pas.FileName, aDoc.Pas.FileName + '.icshare.bak', True);
    end;
    if not MoveFileEx(PChar(lDfmTemp), PChar(aDoc.FileName), MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
    begin
      lLastError := GetLastError;
      aError := Format('%s: cannot replace the file: %s', [aDoc.RelName, SysErrorMessage(lLastError)]);
      Exit;
    end;
    if not MoveFileEx(PChar(lPasTemp), PChar(aDoc.Pas.FileName), MOVEFILE_REPLACE_EXISTING or
      MOVEFILE_WRITE_THROUGH) then
    begin
      lLastError := GetLastError;
      // the pair stays consistent: the DFM gets its old bytes back
      TFile.WriteAllBytes(aDoc.FileName, aDoc.OldBytes);
      aError := Format('%s: cannot replace the file: %s (the DFM was restored)', [ExtractFileName(aDoc.Pas.FileName),
        SysErrorMessage(lLastError)]);
      Exit;
    end;
    Result := True;
  finally
    if FileExists(lDfmTemp) then
      System.SysUtils.DeleteFile(lDfmTemp);
    if FileExists(lPasTemp) then
      System.SysUtils.DeleteFile(lPasTemp);
  end;
end;

procedure TShareRun.ShareDoc(aDoc: TDfmDoc);
var
  lEdits, lPlanEdits: TList<TLineEdit>;
  lPasEdits, lPlanPasEdits: TList<TTextEdit>;
  lTouched: TDictionary<Integer, Boolean>;
  lMoved: TStringList;
  lResult: TImageShareResult;
  lFirstResult: Integer;
  lConflict: Boolean;
  lNewLines: TArray<string>;
  lNewPas, lError: string;
  lDfmBytes, lPasBytes: TBytes;
begin
  lEdits := TList<TLineEdit>.Create;
  lPlanEdits := TList<TLineEdit>.Create;
  lPasEdits := TList<TTextEdit>.Create;
  lPlanPasEdits := TList<TTextEdit>.Create;
  lTouched := TDictionary<Integer, Boolean>.Create;
  lMoved := TStringList.Create;
  try
    lMoved.CaseSensitive := False;
    lFirstResult := fOwner.fResults.Count;
    for var lObj in aDoc.Objects do
    begin
      if not SameText(lObj.ObjClass, 'TImageCollection') then
        Continue;
      lResult := Default(TImageShareResult);
      lResult.DfmFile := aDoc.RelName;
      lResult.CollectionName := lObj.Name;
      lPlanEdits.Clear;
      lPlanPasEdits.Clear;
      if PlanCollection(aDoc, lObj, lPlanEdits, lPlanPasEdits, lResult) then
      begin
        lConflict := False;
        for var lEdit in lPlanEdits do
          if (lEdit.Kind <> lekInsertBefore) and lTouched.ContainsKey(lEdit.Line) then
            lConflict := True;
        if lConflict then
        begin
          lResult.Outcome := isoSkipped;
          lResult.Reason := cReasonOverlap;
          lResult.Detail := 'another moved collection changes the same lines';
        end else begin
          for var lEdit in lPlanEdits do
          begin
            if lEdit.Kind <> lekInsertBefore then
              lTouched.AddOrSetValue(lEdit.Line, True);
            lEdits.Add(lEdit);
          end;
          lPasEdits.AddRange(lPlanPasEdits);
          lMoved.Add(lObj.Name);
        end;
      end;
      if lResult.Outcome = isoError then
        fOwner.Error(Format('%s %s: %s: %s', [aDoc.RelName, lObj.Name, lResult.Reason, lResult.Detail]));
      fOwner.fResults.Add(lResult);
    end;
    if lMoved.Count = 0 then
      Exit;

    // build, verify and write the pair; any failure leaves both files as they are
    lError := '';
    if BuildUsesEdit(aDoc.Pas, lPasEdits, lError) then
    begin
      lNewLines := ApplyLineEdits(aDoc.Lines, lEdits);
      lNewPas := ApplyTextEdits(aDoc.Pas.Content.Text, lPasEdits);
      if VerifyDoc(aDoc, lNewLines, lNewPas, lMoved, lError) then
      begin
        lDfmBytes := aDoc.Preamble + aDoc.Encoding.GetBytes(string.Join(aDoc.LineBreak, lNewLines));
        lPasBytes := Copy(aDoc.Pas.Content.Bytes, 0, aDoc.Pas.Content.PreambleSize) +
          aDoc.Pas.Content.Encoding.GetBytes(lNewPas);
        if fOwner.fOptions.Apply then
          try
            WritePair(aDoc, lDfmBytes, lPasBytes, lError);
          except
            on e: Exception do
              lError := Format('%s: %s: %s', [aDoc.RelName, e.ClassName, e.Message]);
          end;
        if lError <> '' then
          lError := cReasonWrite + ': ' + lError;
      end else
        lError := cReasonVerify + ': ' + lError;
    end else
      lError := cReasonVerify + ': ' + lError;
    if lError <> '' then
    begin
      fOwner.Error(Format('%s: nothing written: %s', [aDoc.RelName, lError]));
      for var i := lFirstResult to fOwner.fResults.Count - 1 do
        if fOwner.fResults[i].Outcome = isoMoved then
        begin
          lResult := fOwner.fResults[i];
          lResult.Outcome := isoError;
          lResult.Reason := Copy(lError, 1, Pos(':', lError) - 1);
          lResult.Detail := lError;
          fOwner.fResults[i] := lResult;
        end;
      Exit;
    end;
    fOwner.fChangedFiles.Add(aDoc.FileName);
    fOwner.fChangedFiles.Add(aDoc.Pas.FileName);
  finally
    lMoved.Free;
    lTouched.Free;
    lPlanPasEdits.Free;
    lPasEdits.Free;
    lPlanEdits.Free;
    lEdits.Free;
  end;
end;

procedure TShareRun.Run;
var
  lUninit: Boolean;
begin
  if not LoadMapping or not LoadShared then
  begin
    fOwner.fFatal := True;
    Exit;
  end;
  // the collection images are TWICImage, which needs COM
  lUninit := Succeeded(CoInitializeEx(nil, COINIT_APARTMENTTHREADED));
  try
    LoadDocs;
    for var lDoc in fDocs do
      if lDoc.Scan then
        try
          ShareDoc(lDoc);
        except
          on e: Exception do
            fOwner.Error(Format('%s: %s: %s', [lDoc.RelName, e.ClassName, e.Message]));
        end;
  finally
    if lUninit then
      CoUninitialize;
  end;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ TImageCollectionSharer                                                                                            }
{ ------------------------------------------------------------------------------------------------------------------ }

constructor TImageCollectionSharer.Create(const aOptions: TImageShareOptions);
begin
  inherited Create;
  fOptions := aOptions;
  if fOptions.BaseDir = '' then
    fOptions.BaseDir := GetCurrentDir;
  fInputs := TStringList.Create;
  fMessages := TStringList.Create;
  fResults := TList<TImageShareResult>.Create;
  fChangedFiles := TStringList.Create;
end;

destructor TImageCollectionSharer.Destroy;
begin
  fChangedFiles.Free;
  fResults.Free;
  fMessages.Free;
  fInputs.Free;
  inherited;
end;

procedure TImageCollectionSharer.AddInput(const aPath: string);
begin
  fInputs.Add(ExpandFileName(aPath));
end;

procedure TImageCollectionSharer.Error(const aMessage: string);
begin
  Inc(fErrorCount);
  fMessages.Add('ERROR: ' + aMessage);
end;

procedure TImageCollectionSharer.Execute;
var
  lRun: TShareRun;
begin
  lRun := TShareRun.Create(Self);
  try
    lRun.Run;
  finally
    lRun.Free;
  end;
end;

function TImageCollectionSharer.CountOutcome(aOutcome: TImageShareOutcome): Integer;
begin
  Result := 0;
  for var lResult in fResults do
    if lResult.Outcome = aOutcome then
      Inc(Result);
end;

function TImageCollectionSharer.MovedCount: Integer;
begin
  Result := CountOutcome(isoMoved);
end;

function TImageCollectionSharer.SkippedCount: Integer;
begin
  Result := CountOutcome(isoSkipped);
end;

function TImageCollectionSharer.BuildSummaryText: string;
var
  lCounts: TDictionary<string, Integer>;
  lReasons: TArray<string>;
  lByReason: string;
  lCount: Integer;
begin
  lCounts := TDictionary<string, Integer>.Create;
  try
    for var lResult in fResults do
      if lResult.Outcome = isoSkipped then
      begin
        if not lCounts.TryGetValue(lResult.Reason, lCount) then
          lCount := 0;
        lCounts.AddOrSetValue(lResult.Reason, lCount + 1);
      end;
    lReasons := lCounts.Keys.ToArray;
    TArray.Sort<string>(lReasons);
    lByReason := '';
    for var lReason in lReasons do
    begin
      if lByReason <> '' then
        lByReason := lByReason + ', ';
      lByReason := lByReason + Format('%s %d', [lReason, lCounts[lReason]]);
    end;
  finally
    lCounts.Free;
  end;
  if lByReason <> '' then
    lByReason := ' (' + lByReason + ')';
  if fOptions.Apply then
    Result := Format('Share: %d DFMs scanned, %d collections moved, %d skipped%s, %d error(s)',
      [fDfmCount, MovedCount, SkippedCount, lByReason, fErrorCount])
  else
    Result := Format('Share (dry run): %d DFMs scanned, %d collections to move, %d skipped%s, %d error(s)',
      [fDfmCount, MovedCount, SkippedCount, lByReason, fErrorCount]);
end;

function TImageCollectionSharer.BuildMarkdownReport: string;
var
  lSb: TStringBuilder;

  function Cell(const aValue: string): string;
  begin
    Result := aValue.Replace('|', '\|').Replace(#13, ' ').Replace(#10, ' ');
  end;

  procedure AddTable(aOutcome: TImageShareOutcome; const aTitle: string);
  var
    lCount: Integer;
  begin
    lCount := CountOutcome(aOutcome);
    lSb.Append('## ').Append(aTitle).Append(' (').Append(lCount).Append(')').Append(#13#10#13#10);
    if lCount = 0 then
    begin
      lSb.Append('None.').Append(#13#10#13#10);
      Exit;
    end;
    lSb.Append('| DFM | Collection | Reason | Detail |').Append(#13#10);
    lSb.Append('| --- | --- | --- | --- |').Append(#13#10);
    for var lResult in fResults do
      if lResult.Outcome = aOutcome then
        lSb.Append('| ').Append(Cell(lResult.DfmFile)).Append(' | ').Append(Cell(lResult.CollectionName))
          .Append(' | ').Append(Cell(lResult.Reason)).Append(' | ').Append(Cell(lResult.Detail)).Append(' |')
          .Append(#13#10);
    lSb.Append(#13#10);
  end;

begin
  lSb := TStringBuilder.Create;
  try
    lSb.Append('# Share report').Append(#13#10#13#10);
    lSb.Append('- Mapping: ').Append(fOptions.MappingFile).Append(#13#10);
    lSb.Append('- Shared collection: ').Append(fOptions.SharedCollection).Append(' (').Append(fSharedItemCount)
      .Append(' items) in ').Append(fOptions.SharedDfm).Append(#13#10);
    lSb.Append('- Shared unit: ').Append(fOptions.SharedUnit).Append(#13#10);
    if fOptions.Apply then
      lSb.Append('- Mode: apply').Append(#13#10)
    else
      lSb.Append('- Mode: dry run (nothing written)').Append(#13#10);
    lSb.Append('- ').Append(BuildSummaryText).Append(#13#10#13#10);
    if fMessages.Count > 0 then
    begin
      lSb.Append('## Messages').Append(#13#10#13#10);
      for var lMessage in fMessages do
        lSb.Append('- ').Append(lMessage).Append(#13#10);
      lSb.Append(#13#10);
    end;
    AddTable(isoError, 'Errors');
    AddTable(isoSkipped, 'Skipped collections');
    AddTable(isoMoved, 'Moved collections');
    Result := lSb.ToString;
  finally
    lSb.Free;
  end;
end;

end.
