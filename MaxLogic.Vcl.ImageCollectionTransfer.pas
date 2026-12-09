unit MaxLogic.Vcl.ImageCollectionTransfer;

{ Round trip for the images stored in TImageCollection components of text DFMs:

  - Export writes every distinct image as a 32-bit PNG, a manifest that lists every use (DFM, collection, item,
    size, state) and an HTML contact sheet.
  - Import replaces the sources of mapped collection items with images rendered from SVG or PNG masters at
    1x to 3x of the item's design size. Item names stay, so forms and code need no change.

  Images are decoded, rendered and encoded with Skia (System.Skia), so the program needs sk4d.dll next to the exe.
  See readme.ImageListConverter.md, section "Export and import of collection images". }

interface

uses
  System.SysUtils, System.Classes, System.Generics.Collections;

type
  TImageUseState = (iusNormal, iusDisabled, iusPressed, iusSelected, iusHot);

  TImageUse = record
    DfmFile: string;
    CollectionName: string;
    ItemName: string;
    State: TImageUseState;
  end;

  /// <summary>One distinct image (same size and pixels) and every place that stores it.</summary>
  TExportedImage = class
  private
    fHash: string;
    fWidth: Integer;
    fHeight: Integer;
    fFileName: string;
    fPng: TBytes;
    fImageUses: TList<TImageUse>;
  public
    constructor Create;
    destructor Destroy; override;
    function HasNormalUse: Boolean;
    /// <summary>SHA-1 of width, height and the unpremultiplied BGRA pixels, lower-case hex.</summary>
    property Hash: string read fHash;
    property Width: Integer read fWidth;
    property Height: Integer read fHeight;
    /// <summary>Path relative to the output folder, for example images\16x16\save_1a2b3c4d.png.</summary>
    property FileName: string read fFileName;
    /// <summary>The image as a 32-bit RGBA PNG.</summary>
    property Png: TBytes read fPng;
    property ImageUses: TList<TImageUse> read fImageUses;
  end;

  TImageCollectionExporter = class
  private
    fBaseDir: string;
    fInputs: TStringList;
    fImages: TObjectList<TExportedImage>;
    fByHash: TDictionary<string, TExportedImage>;
    fFileNames: TDictionary<string, Boolean>;
    fMessages: TStringList;
    fErrorCount: Integer;
    fDfmCount: Integer;
    fSourceCount: Integer;
    fExcludeMasks: TArray<string>;
    function IsExcluded(const aFileName: string): Boolean;
    procedure ExportDfm(const aFileName: string);
    procedure AddSource(const aDfm, aCollection, aItem: string; const aData: TBytes);
    procedure Error(const aMessage: string);
  public
    /// <summary>aBaseDir: DFM paths in the manifest are relative to it when they lie below it.</summary>
    constructor Create(const aBaseDir: string);
    destructor Destroy; override;
    /// <summary>A DFM file or a folder (scanned recursively for *.dfm).</summary>
    procedure AddInput(const aPath: string);
    procedure Execute;
    /// <summary>Writes the PNGs below aOutDir\images and aOutDir\manifest.csv.</summary>
    procedure WriteFiles(const aOutDir: string);
    function BuildManifestCsv: string;
    /// <summary>HTML page with every image (PNG embedded), grouped by size, with name and use count.</summary>
    function BuildContactSheet(const aTitle: string): string;
    property Images: TObjectList<TExportedImage> read fImages;
    property Messages: TStringList read fMessages;
    property ErrorCount: Integer read fErrorCount;
    property DfmCount: Integer read fDfmCount;
    property SourceCount: Integer read fSourceCount;
    /// <summary>File masks (name or path relative to the base folder) of DFMs to leave out, for example
    /// a module generated from master images.</summary>
    property ExcludeMasks: TArray<string> read fExcludeMasks write fExcludeMasks;
  end;

  TImageImportOptions = record
    /// <summary>CSV with the header "item,master" or "item,master,dfm". item is an item name or
    /// "hash:" plus the hash from the export manifest; master is a file below MastersDir; dfm is an
    /// optional file mask that limits the row to matching DFMs.</summary>
    MappingFile: string;
    MastersDir: string;
    /// <summary>Selects the master set: "dark" reads print.dark.svg for the mapped print.svg.</summary>
    Variant: string;
    Apply: Boolean;
    Backup: Boolean;
    /// <summary>Factors of the design size that get a source; default 1, 1.25, 1.5, 2, 2.5, 3.</summary>
    Scales: TArray<Single>;
    /// <summary>When set, the source widths to render instead of Scales; each height keeps the item's
    /// aspect ratio. For a collection shared by lists of several sizes (16 px and 45 px symbols).</summary>
    Sizes: TArray<Integer>;
    /// <summary>When set, only items of collections with one of these component names are mapped, so a light
    /// and a dark collection with the same item names in one DFM can get different masters.</summary>
    Collections: TArray<string>;
    class function Default: TImageImportOptions; static;
  end;

  TImageCollectionImporter = class
  private
    type
      TMappingRow = record
        Line: Integer;
        Key: string;
        IsHash: Boolean;
        Master: string;
        DfmMask: string;
        Used: Boolean;
      end;
      TPendingWrite = record
        FileName: string;
        Bytes: TBytes;
        ItemCount: Integer;
      end;
  private
    fOptions: TImageImportOptions;
    fInputs: TStringList;
    fRows: TList<TMappingRow>;
    fMessages: TStringList;
    fErrorCount: Integer;
    fChangedFiles: TStringList;
    fUpdatedItemCount: Integer;
    fRenderCache: TDictionary<string, TBytes>;
    fPending: TList<TPendingWrite>;
    function LoadMapping: Boolean;
    procedure ImportDfm(const aFileName: string);
    function WriteDfm(const aWrite: TPendingWrite): Boolean;
    function MasterFileName(const aMaster: string): string;
    function RenderCached(const aMaster: string; aWidth, aHeight: Integer; out aPng: TBytes;
      out aError: string): Boolean;
    procedure Error(const aMessage: string);
  public
    constructor Create(const aOptions: TImageImportOptions);
    destructor Destroy; override;
    procedure AddInput(const aPath: string);
    /// <summary>Checks every DFM and mapping row first; writes only with Options.Apply and only when nothing
    /// failed (an unmatched mapping row is an error too). ChangedFiles and UpdatedItemCount then list what was
    /// written, or in a dry run what would be written.</summary>
    procedure Execute;
    property Messages: TStringList read fMessages;
    property ErrorCount: Integer read fErrorCount;
    property ChangedFiles: TStringList read fChangedFiles;
    property UpdatedItemCount: Integer read fUpdatedItemCount;
  end;

/// <summary>State of an image use from its item name suffix (_Disabled, _Pressed, _Selected, _Hot).</summary>
function ImageUseStateFromName(const aItemName: string): TImageUseState;
function ImageUseStateText(aState: TImageUseState): string;
/// <summary>Size of a master: the SVG's intrinsic size or view box, or the PNG's pixel size.
/// aHasAlpha is False for a raster master without an alpha channel.</summary>
function GetMasterInfo(const aFileName: string; out aWidth, aHeight: Single; out aHasAlpha: Boolean;
  out aError: string): Boolean;
/// <summary>Renders an SVG master (aspect kept, centred) or scales a PNG master to aWidth x aHeight;
/// returns a 32-bit PNG.</summary>
function RenderMasterPng(const aFileName: string; aWidth, aHeight: Integer; out aPng: TBytes;
  out aError: string): Boolean;
/// <summary>Decodes an image (PNG, BMP, ICO, JPEG) to unpremultiplied BGRA pixels.</summary>
function DecodeImagePixels(const aData: TBytes; out aWidth, aHeight: Integer; out aPixels: TBytes): Boolean;
/// <summary>The hash the export and the mapping use for an image.</summary>
function ImagePixelHash(aWidth, aHeight: Integer; const aPixels: TBytes): string;

type
  TCollectionItemHashes = record
    Name: string;
    /// <summary>The hash of each source as the export writes it to manifest.csv; '' for a source that cannot be
    /// decoded.</summary>
    Hashes: TArray<string>;
  end;

/// <summary>Loads the DFM text of one TImageCollection block ("object Name: TImageCollection" .. "end") and
/// returns every item with the export hash of each of its sources.</summary>
function ReadCollectionHashes(const aBlockText: string; out aItems: TArray<TCollectionItemHashes>;
  out aError: string): Boolean;
/// <summary>Splits one CSV line (comma separated, double quotes around fields with commas or quotes).</summary>
function SplitCsvLine(const aLine: string): TArray<string>;

implementation

uses
  Winapi.Windows, Winapi.ActiveX,
  System.IOUtils, System.Hash, System.Masks, System.Math, System.Types, System.UITypes, System.NetEncoding,
  System.StrUtils, System.Generics.Defaults, System.Skia,
  Vcl.Graphics, Vcl.ImageCollection, Vcl.Skia;

const
  cStateSuffixes: array [TImageUseState] of string = ('', '_Disabled', '_Pressed', '_Selected', '_Hot');
  cStateTexts: array [TImageUseState] of string = ('normal', 'disabled', 'pressed', 'selected', 'hot');

function ImageUseStateFromName(const aItemName: string): TImageUseState;
begin
  for var lState := Succ(Low(TImageUseState)) to High(TImageUseState) do
    if EndsText(cStateSuffixes[lState], aItemName) then
      Exit(lState);
  Result := iusNormal;
end;

function ImageUseStateText(aState: TImageUseState): string;
begin
  Result := cStateTexts[aState];
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Pixels, hashes, rendering                                                                                         }
{ ------------------------------------------------------------------------------------------------------------------ }

function DecodeImagePixels(const aData: TBytes; out aWidth, aHeight: Integer; out aPixels: TBytes): Boolean;
var
  lImage: ISkImage;
  lInfo: TSkImageInfo;
begin
  aWidth := 0;
  aHeight := 0;
  aPixels := nil;
  if Length(aData) = 0 then
    Exit(False);
  lImage := TSkImage.MakeFromEncoded(aData);
  if lImage = nil then
    Exit(False);
  aWidth := lImage.Width;
  aHeight := lImage.Height;
  lInfo := TSkImageInfo.Create(aWidth, aHeight, TSkColorType.BGRA8888, TSkAlphaType.Unpremul);
  SetLength(aPixels, aWidth * aHeight * 4);
  Result := lImage.ReadPixels(lInfo, @aPixels[0], NativeUInt(aWidth * 4));
end;

function ImagePixelHash(aWidth, aHeight: Integer; const aPixels: TBytes): string;
var
  lHash: THashSHA1;
begin
  lHash := THashSHA1.Create;
  lHash.Update(aWidth, SizeOf(aWidth));
  lHash.Update(aHeight, SizeOf(aHeight));
  lHash.Update(aPixels);
  Result := LowerCase(lHash.HashAsString);
end;

function EncodePixelsPng(aWidth, aHeight: Integer; const aPixels: TBytes): TBytes;
begin
  Result := TSkImageEncoder.Encode(TSkImageInfo.Create(aWidth, aHeight, TSkColorType.BGRA8888,
    TSkAlphaType.Unpremul), @aPixels[0], NativeUInt(aWidth * 4), TSkEncodedImageFormat.PNG);
end;

// Returns aPng scaled down to fit aMaxSide, or aPng itself when it already fits or cannot be scaled.
function ThumbnailPng(const aPng: TBytes; aMaxSide: Integer; out aWidth, aHeight: Integer): TBytes;
var
  lImage, lSnapshot: ISkImage;
  lSurface: ISkSurface;
  lScale: Double;
  lThumbWidth, lThumbHeight: Integer;
begin
  Result := aPng;
  aWidth := 0;
  aHeight := 0;
  lImage := TSkImage.MakeFromEncoded(aPng);
  if lImage = nil then
    Exit;
  aWidth := lImage.Width;
  aHeight := lImage.Height;
  if Max(aWidth, aHeight) <= aMaxSide then
    Exit;
  lScale := aMaxSide / Max(aWidth, aHeight);
  lThumbWidth := Max(1, Round(aWidth * lScale));
  lThumbHeight := Max(1, Round(aHeight * lScale));
  lSurface := TSkSurface.MakeRaster(lThumbWidth, lThumbHeight);
  if lSurface = nil then
    Exit;
  lSurface.Canvas.Clear(TAlphaColors.Null);
  lSurface.Canvas.DrawImageRect(lImage, RectF(0, 0, lThumbWidth, lThumbHeight), TSkSamplingOptions.High);
  lSnapshot := lSurface.MakeImageSnapshot;
  if lSnapshot = nil then
    Exit;
  Result := lSnapshot.Encode(TSkEncodedImageFormat.PNG);
  aWidth := lSnapshot.Width;
  aHeight := lSnapshot.Height;
end;

function IsSvgFile(const aFileName: string): Boolean;
begin
  Result := SameText(ExtractFileExt(aFileName), '.svg');
end;

function GetMasterInfo(const aFileName: string; out aWidth, aHeight: Single; out aHasAlpha: Boolean;
  out aError: string): Boolean;
var
  lBrush: TSkSvgBrush;
  lImage: ISkImage;
begin
  aWidth := 0;
  aHeight := 0;
  aHasAlpha := False;
  aError := '';
  if not FileExists(aFileName) then
  begin
    aError := 'master not found: ' + aFileName;
    Exit(False);
  end;
  if IsSvgFile(aFileName) then
  begin
    lBrush := TSkSvgBrush.Create;
    try
      lBrush.Source := TFile.ReadAllText(aFileName, TEncoding.UTF8);
      aWidth := lBrush.OriginalSize.Width;
      aHeight := lBrush.OriginalSize.Height;
    finally
      lBrush.Free;
    end;
    aHasAlpha := True;
  end else
  begin
    lImage := TSkImage.MakeFromEncodedFile(aFileName);
    if lImage <> nil then
    begin
      aWidth := lImage.Width;
      aHeight := lImage.Height;
      aHasAlpha := lImage.AlphaType <> TSkAlphaType.Opaque;
    end;
  end;
  Result := (aWidth > 0) and (aHeight > 0);
  if not Result then
    aError := 'cannot read the size of the master ' + aFileName;
end;

function RenderMasterPng(const aFileName: string; aWidth, aHeight: Integer; out aPng: TBytes;
  out aError: string): Boolean;
var
  lSurface: ISkSurface;
  lBrush: TSkSvgBrush;
  lImage, lSnapshot: ISkImage;
begin
  aPng := nil;
  aError := '';
  lSurface := TSkSurface.MakeRaster(aWidth, aHeight);
  if lSurface = nil then
  begin
    aError := Format('cannot create a %dx%d surface', [aWidth, aHeight]);
    Exit(False);
  end;
  lSurface.Canvas.Clear(TAlphaColors.Null);
  if IsSvgFile(aFileName) then
  begin
    lBrush := TSkSvgBrush.Create;
    try
      lBrush.Source := TFile.ReadAllText(aFileName, TEncoding.UTF8);
      if lBrush.DOM = nil then
      begin
        aError := 'cannot parse the SVG master ' + aFileName;
        Exit(False);
      end;
      lBrush.Render(lSurface.Canvas, RectF(0, 0, aWidth, aHeight), 1);
    finally
      lBrush.Free;
    end;
  end else
  begin
    lImage := TSkImage.MakeFromEncodedFile(aFileName);
    if lImage = nil then
    begin
      aError := 'cannot decode the master ' + aFileName;
      Exit(False);
    end;
    lSurface.Canvas.DrawImageRect(lImage, RectF(0, 0, aWidth, aHeight), TSkSamplingOptions.High);
  end;
  lSnapshot := lSurface.MakeImageSnapshot;
  aPng := lSnapshot.Encode(TSkEncodedImageFormat.PNG);
  Result := Length(aPng) > 0;
  if not Result then
    aError := 'cannot encode the rendered master ' + aFileName;
end;

{ ------------------------------------------------------------------------------------------------------------------ }
{ Text DFMs                                                                                                         }
{ ------------------------------------------------------------------------------------------------------------------ }

type
  TDfmText = record
    Bytes: TBytes;
    Encoding: TEncoding;
    PreambleSize: Integer;
    LineBreak: string;
    Lines: TArray<string>;
  end;

  TCollectionBlock = record
    Name: string;
    Keyword: string;
    FirstLine: Integer;
    LastLine: Integer;
    Indent: string;
    /// <summary>" [n]" when the header has a child position, as a descendant form writes it.</summary>
    OrderModifier: string;
    /// <summary>The block sets Images itself (matters for inherited and inline blocks).</summary>
    HasImages: Boolean;
    /// <summary>Why the block cannot be read or replaced line by line; empty when it can.</summary>
    Problem: string;
  end;

function IsBinaryDfm(const aBytes: TBytes): Boolean;
begin
  Result := (Length(aBytes) >= 4) and (aBytes[0] = Ord('T')) and (aBytes[1] = Ord('P')) and
    (aBytes[2] = Ord('F')) and (aBytes[3] = Ord('0'));
end;

function LoadDfmText(const aFileName: string; out aDfm: TDfmText; out aError: string): Boolean;
var
  lEncoding: TEncoding;
  lText: string;
  lCheck: TBytes;
begin
  aDfm := Default(TDfmText);
  aError := '';
  aDfm.Bytes := TFile.ReadAllBytes(aFileName);
  if IsBinaryDfm(aDfm.Bytes) then
  begin
    aError := 'binary DFM';
    Exit(False);
  end;
  lEncoding := nil;
  aDfm.PreambleSize := TEncoding.GetBufferEncoding(aDfm.Bytes, lEncoding, TEncoding.ANSI);
  aDfm.Encoding := lEncoding;
  lText := lEncoding.GetString(aDfm.Bytes, aDfm.PreambleSize, Length(aDfm.Bytes) - aDfm.PreambleSize);
  lCheck := Copy(aDfm.Bytes, 0, aDfm.PreambleSize) + lEncoding.GetBytes(lText);
  if (Length(lCheck) <> Length(aDfm.Bytes)) or not CompareMem(@lCheck[0], @aDfm.Bytes[0], Length(lCheck)) then
  begin
    aError := 'the text does not survive a decode/encode round trip with ' + lEncoding.EncodingName;
    Exit(False);
  end;
  if Pos(#13#10, lText) > 0 then
    aDfm.LineBreak := #13#10
  else
    aDfm.LineBreak := #10;
  aDfm.Lines := lText.Split([aDfm.LineBreak]);
  Result := True;
end;

function JoinLines(const aLines: TArray<string>; const aLineBreak: string): string;
begin
  Result := string.Join(aLineBreak, aLines);
end;

// Finds the TImageCollection components of a text DFM by walking its tokens with the RTL TParser, along the
// grammar of ObjectTextToBinary, so layout (indentation, line breaks, "end >", "item [0]") does not matter.
// A block is usable when its header is the first token on its line, its "end" the last token on its line and it
// holds no components: then lines FirstLine..LastLine are exactly the collection. Otherwise Problem says why,
// and the caller must leave the DFM unchanged. Returns False with aError when the DFM does not parse.
function FindCollectionBlocks(const aLines: TArray<string>; out aBlocks: TArray<TCollectionBlock>;
  out aError: string): Boolean;
var
  lParser: TParser;
  lInput: TBytesStream;
  lSink: TMemoryStream;
  lFormat: TFormatSettings;
  lBlocks: TArray<TCollectionBlock>;
  lPreambleLength: Integer;

  function LeadingBlanks(aLine: Integer): Integer;
  begin
    Result := Length(aLines[aLine]) - Length(TrimLeft(aLines[aLine]));
  end;

  function TokenIsFirstOnLine: Boolean;
  var
    lPos: Integer;
  begin
    // LinePos counts bytes; the leading blanks are ASCII, so bytes and characters agree. On line 1 it also
    // counts the UTF-8 preamble.
    lPos := lParser.LinePos;
    if lParser.SourceLine = 1 then
      Dec(lPos, lPreambleLength);
    Result := lPos = LeadingBlanks(lParser.SourceLine - 1);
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

  function SkipProperty: string; forward;

  procedure SkipValue;
  begin
    if CharInSet(lParser.Token, [System.Classes.toString, toWString]) then
    begin
      while lParser.NextToken = '+' do
      begin
        lParser.NextToken;
        if not CharInSet(lParser.Token, [System.Classes.toString, toWString]) then
          lParser.CheckToken(System.Classes.toString);
      end;
      Exit;
    end;
    case lParser.Token of
      toSymbol:
        // a component reference such as Frame1.Images; TokenComponentIdent reads past the dots
        lParser.TokenComponentIdent;
      toInteger, toFloat:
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
            SkipValue;
        end;
      '{':
        begin
          lSink.Clear;
          lParser.HexToBinary(lSink);
        end;
      '<':
        begin
          lParser.NextToken;
          while lParser.Token <> '>' do
          begin
            lParser.CheckTokenSymbol('item');
            lParser.NextToken;
            SkipOrderModifier;
            while not lParser.TokenSymbolIs('end') do
              SkipProperty;
            lParser.NextToken;
          end;
        end;
    else
      lParser.ErrorStr('invalid property value');
    end;
    lParser.NextToken;
  end;

  // returns the property name
  function SkipProperty: string;
  begin
    lParser.CheckToken(toSymbol);
    Result := lParser.TokenString;
    lParser.NextToken;
    while lParser.Token = '.' do
    begin
      lParser.NextToken;
      lParser.CheckToken(toSymbol);
      Result := Result + '.' + lParser.TokenString;
      lParser.NextToken;
    end;
    lParser.CheckToken('=');
    lParser.NextToken;
    SkipValue;
  end;

  procedure WalkObject;
  var
    lBlock: TCollectionBlock;
    lClass: string;
    lHeaderFirst, lEndLast, lHasChildren: Boolean;
  begin
    lBlock := Default(TCollectionBlock);
    if lParser.TokenSymbolIs('INHERITED') then
      lBlock.Keyword := 'inherited'
    else if lParser.TokenSymbolIs('INLINE') then
      lBlock.Keyword := 'inline'
    else
    begin
      lParser.CheckTokenSymbol('OBJECT');
      lBlock.Keyword := 'object';
    end;
    lBlock.FirstLine := lParser.SourceLine - 1;
    lHeaderFirst := TokenIsFirstOnLine;
    lParser.NextToken;
    lParser.CheckToken(toSymbol);
    lClass := lParser.TokenString;
    if lParser.NextToken = ':' then
    begin
      lParser.NextToken;
      lParser.CheckToken(toSymbol);
      lBlock.Name := lClass;
      lClass := lParser.TokenString;
      lParser.NextToken;
    end;
    if lParser.Token = '[' then
    begin
      lParser.NextToken;
      lParser.CheckToken(toInteger);
      lBlock.OrderModifier := Format(' [%d]', [lParser.TokenInt]);
      lParser.NextToken;
      lParser.CheckToken(']');
      lParser.NextToken;
    end;
    while not lParser.TokenSymbolIs('END') and not lParser.TokenSymbolIs('OBJECT') and
      not lParser.TokenSymbolIs('INHERITED') and not lParser.TokenSymbolIs('INLINE') do
      if SameText(SkipProperty, 'Images') then
        lBlock.HasImages := True;
    lHasChildren := False;
    while not lParser.TokenSymbolIs('END') do
    begin
      lHasChildren := True;
      WalkObject;
    end;
    lBlock.LastLine := lParser.SourceLine - 1;
    lParser.NextToken;
    lEndLast := (lParser.Token = toEOF) or (lParser.SourceLine - 1 > lBlock.LastLine);
    if not SameText(lClass, 'TImageCollection') then
      Exit;
    lBlock.Indent := Copy(aLines[lBlock.FirstLine], 1, LeadingBlanks(lBlock.FirstLine));
    if lHasChildren then
      lBlock.Problem := 'the collection block contains components'
    else if not lHeaderFirst then
      lBlock.Problem := 'the collection header does not start its line'
    else if not lEndLast then
      lBlock.Problem := 'the end of the collection block does not end its line';
    lBlocks := lBlocks + [lBlock];
  end;

begin
  aBlocks := nil;
  aError := '';
  lBlocks := nil;
  // TParser counts lines at LF; a CRLF file with a stray LF would shift the line numbers
  for var i := 0 to High(aLines) do
    if Pos(#10, aLines[i]) > 0 then
    begin
      aError := Format('line %d: mixed line breaks', [i + 1]);
      Exit(False);
    end;
  lFormat := FormatSettings;
  lFormat.DecimalSeparator := '.';
  // the preamble makes TParser read UTF-8; without it, it reads ANSI and splits identifiers such as BtnOeffnen
  // with an umlaut
  lPreambleLength := Length(TEncoding.UTF8.GetPreamble);
  lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(string.Join(#10, aLines)));
  lSink := TMemoryStream.Create;
  lParser := TParser.Create(lInput, lFormat);
  try
    try
      WalkObject;
      aBlocks := lBlocks;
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

function BlockText(const aLines: TArray<string>; const aBlock: TCollectionBlock): string;
begin
  Result := string.Join(#13#10, aLines, aBlock.FirstLine, aBlock.LastLine - aBlock.FirstLine + 1);
end;

function TextToBinary(const aText: string; aBinary: TStream; out aError: string): Boolean;
var
  lInput: TBytesStream;
begin
  aError := '';
  lInput := TBytesStream.Create(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(aText));
  try
    try
      ObjectTextToBinary(lInput, aBinary);
      Result := True;
    except
      on e: Exception do
      begin
        aError := e.Message;
        Result := False;
      end;
    end;
  finally
    lInput.Free;
  end;
end;

function LoadCollection(const aText: string; aCollection: TImageCollection; out aError: string): Boolean;
var
  lBinary: TMemoryStream;
begin
  lBinary := TMemoryStream.Create;
  try
    Result := TextToBinary(aText, lBinary, aError);
    if not Result then
      Exit;
    lBinary.Position := 0;
    try
      lBinary.ReadComponent(aCollection);
    except
      on e: Exception do
      begin
        aError := e.Message;
        Exit(False);
      end;
    end;
  finally
    lBinary.Free;
  end;
end;

// the collection as DFM text lines, indented like the original block
function CollectionToLines(aCollection: TImageCollection; const aIndent: string): TArray<string>;
var
  lBinary, lText: TMemoryStream;
  lLines: TArray<string>;
  s: string;
begin
  lBinary := TMemoryStream.Create;
  lText := TMemoryStream.Create;
  try
    lBinary.WriteComponent(aCollection);
    lBinary.Position := 0;
    ObjectBinaryToText(lBinary, lText);
    s := TEncoding.UTF8.GetString(BytesOf(lText.Memory, lText.Size));
    if (s <> '') and (s[1] = #$FEFF) then
      Delete(s, 1, 1);
  finally
    lText.Free;
    lBinary.Free;
  end;
  lLines := s.Replace(#13#10, #10).TrimRight.Split([#10]);
  SetLength(Result, Length(lLines));
  for var i := 0 to High(lLines) do
    Result[i] := aIndent + lLines[i];
end;

function SourceBytes(aSource: TImageCollectionSourceItem): TBytes;
var
  lStream: TBytesStream;
begin
  Result := nil;
  if aSource.Image.Empty then
    Exit;
  lStream := TBytesStream.Create;
  try
    aSource.Image.SaveToStream(lStream);
    Result := Copy(lStream.Bytes, 0, lStream.Size);
  finally
    lStream.Free;
  end;
end;

function RelativePath(const aBase, aFileName: string): string;
begin
  Result := aFileName;
  if (aBase <> '') and StartsText(IncludeTrailingPathDelimiter(aBase), aFileName) then
    Result := Copy(aFileName, Length(IncludeTrailingPathDelimiter(aBase)) + 1, MaxInt);
end;

procedure CollectDfmFiles(aInputs, aFiles: TStringList);
begin
  for var lInput in aInputs do
    if TDirectory.Exists(lInput) then
    begin
      for var lFile in TDirectory.GetFiles(lInput, '*.dfm', TSearchOption.soAllDirectories) do
        if aFiles.IndexOf(lFile) < 0 then
          aFiles.Add(lFile);
    end else if aFiles.IndexOf(lInput) < 0 then
      aFiles.Add(lInput);
  aFiles.Sort;
end;

function SafeFileName(const aName: string): string;
begin
  Result := '';
  for var c in aName do
    if CharInSet(c, ['a' .. 'z', 'A' .. 'Z', '0' .. '9', '_', '-']) then
      Result := Result + c
    else
      Result := Result + '_';
  if Result = '' then
    Result := 'image';
end;

function CsvField(const aValue: string): string;
begin
  if (Pos(',', aValue) > 0) or (Pos('"', aValue) > 0) or (Pos(#10, aValue) > 0) then
    Result := '"' + aValue.Replace('"', '""') + '"'
  else
    Result := aValue;
end;

function CsvSplit(const aLine: string): TArray<string>;
var
  i: Integer;
  lField: string;
  lQuoted: Boolean;
begin
  Result := nil;
  lField := '';
  lQuoted := False;
  i := 1;
  while i <= Length(aLine) do
  begin
    if lQuoted then
    begin
      if aLine[i] = '"' then
      begin
        if (i < Length(aLine)) and (aLine[i + 1] = '"') then
        begin
          lField := lField + '"';
          Inc(i);
        end else
          lQuoted := False;
      end else
        lField := lField + aLine[i];
    end else if aLine[i] = '"' then
      lQuoted := True
    else if aLine[i] = ',' then
    begin
      Result := Result + [Trim(lField)];
      lField := '';
    end else
      lField := lField + aLine[i];
    Inc(i);
  end;
  Result := Result + [Trim(lField)];
end;

function SplitCsvLine(const aLine: string): TArray<string>;
begin
  Result := CsvSplit(aLine);
end;

function ReadCollectionHashes(const aBlockText: string; out aItems: TArray<TCollectionItemHashes>;
  out aError: string): Boolean;
var
  lCollection: TImageCollection;
  lItem: TImageCollectionItem;
  lWidth, lHeight: Integer;
  lPixels: TBytes;
begin
  aItems := nil;
  lCollection := TImageCollection.Create(nil);
  try
    Result := LoadCollection(aBlockText, lCollection, aError);
    if not Result then
      Exit;
    SetLength(aItems, lCollection.Images.Count);
    for var i := 0 to lCollection.Images.Count - 1 do
    begin
      lItem := lCollection.Images[i];
      aItems[i].Name := lItem.Name;
      SetLength(aItems[i].Hashes, lItem.SourceImages.Count);
      // the same decode and hash as TImageCollectionExporter.AddSource, so the hashes match manifest.csv
      for var j := 0 to lItem.SourceImages.Count - 1 do
        if DecodeImagePixels(SourceBytes(lItem.SourceImages[j]), lWidth, lHeight, lPixels) then
          aItems[i].Hashes[j] := ImagePixelHash(lWidth, lHeight, lPixels)
        else
          aItems[i].Hashes[j] := '';
    end;
  finally
    lCollection.Free;
  end;
end;

function HtmlEscape(const aValue: string): string;
begin
  Result := aValue.Replace('&', '&amp;').Replace('<', '&lt;').Replace('>', '&gt;').Replace('"', '&quot;');
end;

procedure InitCom(out aUninit: Boolean);
begin
  aUninit := Succeeded(CoInitializeEx(nil, COINIT_APARTMENTTHREADED));
end;

{ TExportedImage }

constructor TExportedImage.Create;
begin
  inherited Create;
  fImageUses := TList<TImageUse>.Create;
end;

destructor TExportedImage.Destroy;
begin
  fImageUses.Free;
  inherited;
end;

function TExportedImage.HasNormalUse: Boolean;
begin
  for var lUse in fImageUses do
    if lUse.State = iusNormal then
      Exit(True);
  Result := False;
end;

{ TImageCollectionExporter }

constructor TImageCollectionExporter.Create(const aBaseDir: string);
begin
  inherited Create;
  fBaseDir := ExcludeTrailingPathDelimiter(ExpandFileName(aBaseDir));
  fInputs := TStringList.Create;
  fImages := TObjectList<TExportedImage>.Create(True);
  fByHash := TDictionary<string, TExportedImage>.Create;
  fFileNames := TDictionary<string, Boolean>.Create;
  fMessages := TStringList.Create;
end;

destructor TImageCollectionExporter.Destroy;
begin
  fMessages.Free;
  fFileNames.Free;
  fByHash.Free;
  fImages.Free;
  fInputs.Free;
  inherited;
end;

procedure TImageCollectionExporter.AddInput(const aPath: string);
begin
  fInputs.Add(ExpandFileName(aPath));
end;

procedure TImageCollectionExporter.Error(const aMessage: string);
begin
  Inc(fErrorCount);
  fMessages.Add('ERROR: ' + aMessage);
end;

procedure TImageCollectionExporter.Execute;
var
  lFiles: TStringList;
  lUninit: Boolean;
begin
  InitCom(lUninit);
  lFiles := TStringList.Create;
  try
    CollectDfmFiles(fInputs, lFiles);
    for var lFile in lFiles do
      try
        if not IsExcluded(lFile) then
          ExportDfm(lFile);
      except
        on e: Exception do
          Error(Format('%s: %s: %s', [RelativePath(fBaseDir, lFile), e.ClassName, e.Message]));
      end;
  finally
    lFiles.Free;
    if lUninit then
      CoUninitialize;
  end;
end;

function TImageCollectionExporter.IsExcluded(const aFileName: string): Boolean;
begin
  Result := False;
  for var lMask in fExcludeMasks do
    if MatchesMask(ExtractFileName(aFileName), lMask) or MatchesMask(RelativePath(fBaseDir, aFileName), lMask) then
      Exit(True);
end;

procedure TImageCollectionExporter.ExportDfm(const aFileName: string);
var
  lDfm: TDfmText;
  lBlocks: TArray<TCollectionBlock>;
  lError, lRelative: string;
  lCollection: TImageCollection;
  lItem: TImageCollectionItem;
begin
  lRelative := RelativePath(fBaseDir, aFileName);
  if not LoadDfmText(aFileName, lDfm, lError) then
  begin
    if lError = 'binary DFM' then
      fMessages.Add('skipped (binary DFM): ' + lRelative)
    else
      Error(lRelative + ': ' + lError);
    Exit;
  end;
  Inc(fDfmCount);
  if not FindCollectionBlocks(lDfm.Lines, lBlocks, lError) then
  begin
    Error(Format('%s: the DFM does not parse: %s', [lRelative, lError]));
    Exit;
  end;
  for var lBlock in lBlocks do
  begin
    if lBlock.Problem <> '' then
    begin
      Error(Format('%s %s: %s', [lRelative, lBlock.Name, lBlock.Problem]));
      Continue;
    end;
    if lBlock.Keyword <> 'object' then
    begin
      if lBlock.HasImages then
        Error(Format('%s %s: an %s collection with images of its own is not supported',
          [lRelative, lBlock.Name, lBlock.Keyword]))
      else
        fMessages.Add(Format('skipped (%s, only the ancestor stores the images): %s %s',
          [lBlock.Keyword, lRelative, lBlock.Name]));
      Continue;
    end;
    lCollection := TImageCollection.Create(nil);
    try
      if not LoadCollection(BlockText(lDfm.Lines, lBlock), lCollection, lError) then
      begin
        Error(Format('%s %s: %s', [lRelative, lBlock.Name, lError]));
        Continue;
      end;
      for var i := 0 to lCollection.Images.Count - 1 do
      begin
        lItem := lCollection.Images[i];
        for var j := 0 to lItem.SourceImages.Count - 1 do
          AddSource(lRelative, lBlock.Name, lItem.Name, SourceBytes(lItem.SourceImages[j]));
      end;
    finally
      lCollection.Free;
    end;
  end;
end;

procedure TImageCollectionExporter.AddSource(const aDfm, aCollection, aItem: string; const aData: TBytes);
var
  lWidth, lHeight: Integer;
  lPixels: TBytes;
  lHash: string;
  lImage: TExportedImage;
  lUse: TImageUse;
begin
  if not DecodeImagePixels(aData, lWidth, lHeight, lPixels) then
  begin
    Error(Format('%s %s.%s: a source cannot be decoded', [aDfm, aCollection, aItem]));
    Exit;
  end;
  Inc(fSourceCount);
  lHash := ImagePixelHash(lWidth, lHeight, lPixels);
  if not fByHash.TryGetValue(lHash, lImage) then
  begin
    lImage := TExportedImage.Create;
    lImage.fHash := lHash;
    lImage.fWidth := lWidth;
    lImage.fHeight := lHeight;
    lImage.fPng := EncodePixelsPng(lWidth, lHeight, lPixels);
    lImage.fFileName := Format('images\%dx%d\%s_%s.png', [lWidth, lHeight, SafeFileName(aItem),
      Copy(lHash, 1, 8)]);
    // two images with the same item name and hash prefix: the second one gets the full hash
    if fFileNames.ContainsKey(LowerCase(lImage.fFileName)) then
      lImage.fFileName := Format('images\%dx%d\%s_%s.png', [lWidth, lHeight, SafeFileName(aItem), lHash]);
    fFileNames.Add(LowerCase(lImage.fFileName), True);
    fImages.Add(lImage);
    fByHash.Add(lHash, lImage);
  end;
  lUse.DfmFile := aDfm;
  lUse.CollectionName := aCollection;
  lUse.ItemName := aItem;
  lUse.State := ImageUseStateFromName(aItem);
  lImage.fImageUses.Add(lUse);
end;

function TImageCollectionExporter.BuildManifestCsv: string;
var
  lSb: TStringBuilder;
begin
  lSb := TStringBuilder.Create;
  try
    lSb.Append('hash,file,width,height,state,dfm,collection,item').Append(#13#10);
    for var lImage in fImages do
      for var lUse in lImage.ImageUses do
        lSb.Append(lImage.Hash).Append(',').Append(CsvField(lImage.FileName)).Append(',')
          .Append(lImage.Width).Append(',').Append(lImage.Height).Append(',')
          .Append(ImageUseStateText(lUse.State)).Append(',').Append(CsvField(lUse.DfmFile)).Append(',')
          .Append(CsvField(lUse.CollectionName)).Append(',').Append(CsvField(lUse.ItemName)).Append(#13#10);
    Result := lSb.ToString;
  finally
    lSb.Free;
  end;
end;

procedure TImageCollectionExporter.WriteFiles(const aOutDir: string);
var
  lFile: string;
begin
  for var lImage in fImages do
  begin
    lFile := TPath.Combine(aOutDir, lImage.FileName);
    ForceDirectories(ExtractFilePath(lFile));
    TFile.WriteAllBytes(lFile, lImage.Png);
  end;
  ForceDirectories(aOutDir);
  TFile.WriteAllText(TPath.Combine(aOutDir, 'manifest.csv'), BuildManifestCsv, TEncoding.UTF8);
end;

function TImageCollectionExporter.BuildContactSheet(const aTitle: string): string;
var
  lSb: TStringBuilder;
  lGroups: TDictionary<string, TList<TExportedImage>>;
  lKeys: TList<string>;
  lList: TList<TExportedImage>;
  lKey, lUsesText: string;
  lZoom, lCount: Integer;

  procedure AddTile(aImage: TExportedImage);
  const
    cMaxSheetSide = 240;
  var
    lName: string;
    lUseCount, lWidth, lHeight: Integer;
    lPng: TBytes;
  begin
    lName := aImage.ImageUses[0].ItemName;
    lUsesText := '';
    lUseCount := 0;
    for var lUse in aImage.ImageUses do
    begin
      Inc(lUseCount);
      if lUseCount <= 25 then
        lUsesText := lUsesText + Format('%s: %s.%s'#10, [lUse.DfmFile, lUse.CollectionName, lUse.ItemName]);
    end;
    if lUseCount > 25 then
      lUsesText := lUsesText + Format('... %d more', [lUseCount - 25]);
    lZoom := 1;
    if Max(aImage.Width, aImage.Height) <= 32 then
      lZoom := 3
    else if Max(aImage.Width, aImage.Height) <= 64 then
      lZoom := 2;
    // large pictures (page backgrounds) would make the sheet huge; it shows a thumbnail of them instead
    lPng := ThumbnailPng(aImage.Png, cMaxSheetSide, lWidth, lHeight);
    if lWidth = 0 then
    begin
      lWidth := aImage.Width;
      lHeight := aImage.Height;
    end;
    lSb.Append('<div class="c" title="').Append(HtmlEscape(lUsesText)).Append('"><img width="')
      .Append(lWidth * lZoom).Append('" height="').Append(lHeight * lZoom)
      .Append('" src="data:image/png;base64,').Append(TNetEncoding.Base64String.EncodeBytesToString(lPng)
      .Replace(#13, '').Replace(#10, '')).Append('"><span>').Append(HtmlEscape(lName)).Append('</span><span>')
      .Append(Format('%d&times; &middot; %s', [aImage.ImageUses.Count, Copy(aImage.Hash, 1, 8)]))
      .Append('</span></div>'#13#10);
  end;

  procedure AddSection(aStates: Boolean);
  var
    lGroupKey: string;
    lGroup: TList<TExportedImage>;
  begin
    for lGroupKey in lKeys do
    begin
      lGroup := lGroups[lGroupKey];
      lCount := 0;
      for var lImage in lGroup do
        if lImage.HasNormalUse <> aStates then
          Inc(lCount);
      if lCount = 0 then
        Continue;
      lSb.Append('<h2>').Append(lGroupKey).Append(' px (').Append(lCount).Append(')</h2><div class="g">'#13#10);
      for var lImage in lGroup do
        if lImage.HasNormalUse <> aStates then
          AddTile(lImage);
      lSb.Append('</div>'#13#10);
    end;
  end;

begin
  lGroups := TDictionary<string, TList<TExportedImage>>.Create;
  lKeys := TList<string>.Create;
  lSb := TStringBuilder.Create;
  try
    for var lImage in fImages do
    begin
      lKey := Format('%dx%d', [lImage.Width, lImage.Height]);
      if not lGroups.TryGetValue(lKey, lList) then
      begin
        lList := TList<TExportedImage>.Create;
        lGroups.Add(lKey, lList);
        lKeys.Add(lKey);
      end;
      lList.Add(lImage);
    end;
    // largest groups first
    lKeys.Sort(TComparer<string>.Construct(
      function(const aLeft, aRight: string): Integer
      begin
        Result := lGroups[aRight].Count - lGroups[aLeft].Count;
        if Result = 0 then
          Result := CompareText(aLeft, aRight);
      end));
    lSb.Append('<!doctype html><html lang="de"><head><meta charset="utf-8"><title>').Append(HtmlEscape(aTitle))
      .Append('</title><style>'#13#10)
      .Append('body{margin:12px;font:13px Segoe UI,sans-serif;background:#fff;color:#111}h1{font-size:16px}' +
        'h2{font-size:14px;margin:18px 0 6px}'#13#10)
      .Append('.g{display:flex;flex-wrap:wrap;gap:6px}.c{background:#d4d0c8;border:1px solid #999;' +
        'border-radius:4px;padding:4px;text-align:center;width:min-content}'#13#10)
      .Append('.c img{image-rendering:pixelated;display:block;margin:auto}.c span{display:block;font-size:10px;' +
        'opacity:.75;white-space:nowrap;max-width:120px;overflow:hidden;text-overflow:ellipsis}'#13#10)
      .Append('body.dark{background:#1e1e1e;color:#eee}body.dark .c{background:#2d2d30;border-color:#555}'#13#10)
      .Append('</style></head><body><h1>').Append(HtmlEscape(aTitle)).Append('</h1>'#13#10)
      .Append(Format('<p>%d DFMs, %d image sources, %d distinct images. Tiles up to 32 px are shown 3&times;, ' +
        'up to 64 px 2&times;; the tooltip lists the uses. <label><input type="checkbox" ' +
        'onchange="document.body.classList.toggle(''dark'',this.checked)"> dark background</label></p>'#13#10,
        [fDfmCount, fSourceCount, fImages.Count]));
    AddSection(False);
    lSb.Append('<h1>State images (disabled, pressed, selected, hot only)</h1>'#13#10);
    AddSection(True);
    lSb.Append('</body></html>'#13#10);
    Result := lSb.ToString;
  finally
    lSb.Free;
    for lList in lGroups.Values do
      lList.Free;
    lKeys.Free;
    lGroups.Free;
  end;
end;

{ TImageImportOptions }

class function TImageImportOptions.Default: TImageImportOptions;
begin
  Result := System.Default(TImageImportOptions);
  Result.Scales := [1, 1.25, 1.5, 2, 2.5, 3];
end;

{ TImageCollectionImporter }

constructor TImageCollectionImporter.Create(const aOptions: TImageImportOptions);
begin
  inherited Create;
  fOptions := aOptions;
  if Length(fOptions.Scales) = 0 then
    fOptions.Scales := TImageImportOptions.Default.Scales;
  fInputs := TStringList.Create;
  fRows := TList<TMappingRow>.Create;
  fMessages := TStringList.Create;
  fChangedFiles := TStringList.Create;
  fRenderCache := TDictionary<string, TBytes>.Create;
  fPending := TList<TPendingWrite>.Create;
end;

destructor TImageCollectionImporter.Destroy;
begin
  fPending.Free;
  fRenderCache.Free;
  fChangedFiles.Free;
  fMessages.Free;
  fRows.Free;
  fInputs.Free;
  inherited;
end;

procedure TImageCollectionImporter.AddInput(const aPath: string);
begin
  fInputs.Add(ExpandFileName(aPath));
end;

procedure TImageCollectionImporter.Error(const aMessage: string);
begin
  Inc(fErrorCount);
  fMessages.Add('ERROR: ' + aMessage);
end;

function TImageCollectionImporter.LoadMapping: Boolean;
var
  lLines: TArray<string>;
  lFields, lHeader: TArray<string>;
  lRow: TMappingRow;
  lItemCol, lMasterCol, lDfmCol: Integer;
begin
  if not FileExists(fOptions.MappingFile) then
  begin
    Error('mapping file not found: ' + fOptions.MappingFile);
    Exit(False);
  end;
  lLines := TFile.ReadAllLines(fOptions.MappingFile, TEncoding.UTF8);
  lHeader := nil;
  lItemCol := -1;
  lMasterCol := -1;
  lDfmCol := -1;
  for var i := 0 to High(lLines) do
  begin
    if (Trim(lLines[i]) = '') or StartsStr('#', TrimLeft(lLines[i])) then
      Continue;
    lFields := CsvSplit(lLines[i]);
    if lHeader = nil then
    begin
      lHeader := lFields;
      for var j := 0 to High(lHeader) do
        if SameText(lHeader[j], 'item') then
          lItemCol := j
        else if SameText(lHeader[j], 'master') then
          lMasterCol := j
        else if SameText(lHeader[j], 'dfm') then
          lDfmCol := j;
      if (lItemCol < 0) or (lMasterCol < 0) then
      begin
        Error(fOptions.MappingFile + ': the first line must name the columns item and master (and optionally dfm)');
        Exit(False);
      end;
      Continue;
    end;
    lRow := Default(TMappingRow);
    lRow.Line := i + 1;
    if lItemCol <= High(lFields) then
      lRow.Key := lFields[lItemCol];
    if lMasterCol <= High(lFields) then
      lRow.Master := lFields[lMasterCol];
    if (lDfmCol >= 0) and (lDfmCol <= High(lFields)) then
      lRow.DfmMask := lFields[lDfmCol];
    if (lRow.Key = '') or (lRow.Master = '') then
    begin
      Error(Format('%s line %d: item and master are required', [fOptions.MappingFile, lRow.Line]));
      Continue;
    end;
    lRow.IsHash := StartsText('hash:', lRow.Key);
    if lRow.IsHash then
      lRow.Key := LowerCase(Copy(lRow.Key, 6, MaxInt));
    fRows.Add(lRow);
  end;
  Result := fErrorCount = 0;
end;

function TImageCollectionImporter.MasterFileName(const aMaster: string): string;
begin
  Result := TPath.Combine(fOptions.MastersDir, aMaster);
  if fOptions.Variant <> '' then
    Result := ChangeFileExt(Result, '.' + fOptions.Variant + ExtractFileExt(Result));
end;

function TImageCollectionImporter.RenderCached(const aMaster: string; aWidth, aHeight: Integer;
  out aPng: TBytes; out aError: string): Boolean;
var
  lKey: string;
begin
  aError := '';
  lKey := Format('%s|%d|%d', [LowerCase(aMaster), aWidth, aHeight]);
  if fRenderCache.TryGetValue(lKey, aPng) then
    Exit(True);
  Result := RenderMasterPng(aMaster, aWidth, aHeight, aPng, aError);
  if Result then
    fRenderCache.Add(lKey, aPng);
end;

procedure TImageCollectionImporter.Execute;
var
  lFiles: TStringList;
  lUninit: Boolean;
  lWritten: Boolean;
begin
  if not LoadMapping then
    Exit;
  InitCom(lUninit);
  lFiles := TStringList.Create;
  try
    CollectDfmFiles(fInputs, lFiles);
    for var lFile in lFiles do
      try
        ImportDfm(lFile);
      except
        on e: Exception do
          Error(Format('%s: %s: %s', [lFile, e.ClassName, e.Message]));
      end;
    for var lRow in fRows do
      if not lRow.Used then
        Error(Format('mapping line %d (%s) matched no collection item', [lRow.Line, lRow.Key]));
    // nothing is written while anything is wrong: a misspelled row may belong to a DFM that would be written
    if fErrorCount > 0 then
    begin
      if fPending.Count > 0 then
        fMessages.Add(Format('nothing written: %d error(s)', [fErrorCount]));
      Exit;
    end;
    for var lWrite in fPending do
    begin
      lWritten := not fOptions.Apply;
      if fOptions.Apply then
        try
          lWritten := WriteDfm(lWrite);
        except
          on e: Exception do
            Error(Format('%s: %s: %s', [lWrite.FileName, e.ClassName, e.Message]));
        end;
      if lWritten then
      begin
        fChangedFiles.Add(lWrite.FileName);
        Inc(fUpdatedItemCount, lWrite.ItemCount);
      end;
    end;
  finally
    lFiles.Free;
    if lUninit then
      CoUninitialize;
  end;
end;

function TImageCollectionImporter.WriteDfm(const aWrite: TPendingWrite): Boolean;
var
  lTemp: string;
  lLastError: Cardinal;
begin
  Result := False;
  if fOptions.Backup then
    TFile.Copy(aWrite.FileName, aWrite.FileName + '.icimp.bak', True);
  lTemp := Format('%s.%s.icimp.tmp', [aWrite.FileName, TGUID.NewGuid.ToString.Trim(['{', '}'])]);
  try
    TFile.WriteAllBytes(lTemp, aWrite.Bytes);
    Result := MoveFileEx(PChar(lTemp), PChar(aWrite.FileName), MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH);
    if not Result then
    begin
      lLastError := GetLastError;
      Error(Format('%s: cannot replace the file: %s', [aWrite.FileName, SysErrorMessage(lLastError)]));
    end;
  finally
    if not Result and FileExists(lTemp) then
      System.SysUtils.DeleteFile(lTemp);
  end;
end;

procedure TImageCollectionImporter.ImportDfm(const aFileName: string);
type
  TItemPlan = record
    Item: TImageCollectionItem;
    Master: string;
    Block: Integer;
  end;
var
  lDfm: TDfmText;
  lError, lFileName, lMasterFile, lNewText: string;
  lBlocks: TArray<TCollectionBlock>;
  lCollections: TObjectList<TImageCollection>;
  lCollection: TImageCollection;
  lItem: TImageCollectionItem;
  lPlans: TList<TItemPlan>;
  lPlan: TItemPlan;
  lFailed, lTouched: Boolean;
  lWidth, lHeight, lDesignWidth, lDesignHeight, lW, lH: Integer;
  lPixels, lPng: TBytes;
  lMasterWidth, lMasterHeight: Single;
  lHasAlpha: Boolean;
  lSizes: TList<TPoint>;
  lHashes: TStringList;
  lMatches: TList<Integer>;
  lRowMatched: TArray<Boolean>;
  lNewLines, lBlockLines: TArray<string>;
  lRow: TMappingRow;
  lCheck: TMemoryStream;
  lWrite: TPendingWrite;
begin
  lFileName := ExtractFileName(aFileName);
  if not LoadDfmText(aFileName, lDfm, lError) then
  begin
    if lError = 'binary DFM' then
      fMessages.Add('skipped (binary DFM): ' + aFileName)
    else
      Error(aFileName + ': ' + lError);
    Exit;
  end;
  if not FindCollectionBlocks(lDfm.Lines, lBlocks, lError) then
  begin
    Error(Format('%s: the DFM does not parse: %s', [aFileName, lError]));
    Exit;
  end;
  SetLength(lRowMatched, fRows.Count);
  lFailed := False;
  lCollections := TObjectList<TImageCollection>.Create(True);
  lPlans := TList<TItemPlan>.Create;
  lSizes := TList<TPoint>.Create;
  lHashes := TStringList.Create;
  lMatches := TList<Integer>.Create;
  try
    // 1. load the collections and find the mapped items
    for var b := 0 to High(lBlocks) do
    begin
      lCollection := TImageCollection.Create(nil);
      lCollections.Add(lCollection);
      if (Length(fOptions.Collections) > 0) and not MatchText(lBlocks[b].Name, fOptions.Collections) then
        Continue;
      if lBlocks[b].Problem <> '' then
      begin
        Error(Format('%s %s: %s', [aFileName, lBlocks[b].Name, lBlocks[b].Problem]));
        lFailed := True;
        Continue;
      end;
      if lBlocks[b].Keyword <> 'object' then
      begin
        if lBlocks[b].HasImages then
        begin
          Error(Format('%s %s: an %s collection with images of its own is not supported',
            [aFileName, lBlocks[b].Name, lBlocks[b].Keyword]));
          lFailed := True;
        end;
        Continue;
      end;
      if not LoadCollection(BlockText(lDfm.Lines, lBlocks[b]), lCollection, lError) then
      begin
        Error(Format('%s %s: %s', [aFileName, lBlocks[b].Name, lError]));
        lFailed := True;
        Continue;
      end;
      for var i := 0 to lCollection.Images.Count - 1 do
      begin
        lItem := lCollection.Images[i];
        // the hash of every source, so any image of the export manifest selects its item
        lHashes.Clear;
        for var s := 0 to lItem.SourceImages.Count - 1 do
          if DecodeImagePixels(SourceBytes(lItem.SourceImages[s]), lWidth, lHeight, lPixels) then
            lHashes.Add(ImagePixelHash(lWidth, lHeight, lPixels));
        lMatches.Clear;
        for var r := 0 to fRows.Count - 1 do
        begin
          lRow := fRows[r];
          if (lRow.DfmMask <> '') and not MatchesMask(lFileName, lRow.DfmMask) then
            Continue;
          if (lRow.IsHash and (lHashes.IndexOf(lRow.Key) >= 0)) or
            ((not lRow.IsHash) and SameText(lRow.Key, lItem.Name)) then
            lMatches.Add(r);
        end;
        if lMatches.Count = 0 then
          Continue;
        for var lMatch in lMatches do
        begin
          lRowMatched[lMatch] := True;
          lRow := fRows[lMatch];
          lRow.Used := True;
          fRows[lMatch] := lRow;
          if not SameText(lRow.Master, fRows[lMatches[0]].Master) then
          begin
            Error(Format('%s %s: mapping lines %d and %d name different masters',
              [aFileName, lItem.Name, fRows[lMatches[0]].Line, lRow.Line]));
            lFailed := True;
          end;
        end;
        lPlan.Item := lItem;
        lPlan.Master := fRows[lMatches[0]].Master;
        lPlan.Block := b;
        lPlans.Add(lPlan);
      end;
    end;

    // a name row limited to this DFM must find its item here
    for var r := 0 to fRows.Count - 1 do
    begin
      lRow := fRows[r];
      if lRow.IsHash or (lRow.DfmMask = '') or lRowMatched[r] or not MatchesMask(lFileName, lRow.DfmMask) then
        Continue;
      Error(Format('%s: no collection item "%s" (mapping line %d)', [aFileName, lRow.Key, lRow.Line]));
      lFailed := True;
    end;
    if lPlans.Count = 0 then
      Exit;

    // 2. render the new sources
    for lPlan in lPlans do
    begin
      lItem := lPlan.Item;
      lDesignWidth := MaxInt;
      lDesignHeight := 0;
      for var s := 0 to lItem.SourceImages.Count - 1 do
        if lItem.SourceImages[s].Image.Width < lDesignWidth then
        begin
          lDesignWidth := lItem.SourceImages[s].Image.Width;
          lDesignHeight := lItem.SourceImages[s].Image.Height;
        end;
      if (lDesignWidth = MaxInt) or (lDesignWidth <= 0) or (lDesignHeight <= 0) then
      begin
        Error(Format('%s %s: the item has no source to take the design size from', [aFileName, lItem.Name]));
        lFailed := True;
        Continue;
      end;
      lMasterFile := MasterFileName(lPlan.Master);
      if not GetMasterInfo(lMasterFile, lMasterWidth, lMasterHeight, lHasAlpha, lError) then
      begin
        Error(Format('%s %s: %s', [aFileName, lItem.Name, lError]));
        lFailed := True;
        Continue;
      end;
      if Abs(lMasterWidth / lMasterHeight - lDesignWidth / lDesignHeight) > 0.02 then
      begin
        Error(Format('%s %s: the master %s is %gx%g, the item %dx%d (aspect ratio differs)',
          [aFileName, lItem.Name, lPlan.Master, lMasterWidth, lMasterHeight, lDesignWidth, lDesignHeight]));
        lFailed := True;
        Continue;
      end;
      if not lHasAlpha then
      begin
        Error(Format('%s %s: the master %s has no alpha channel', [aFileName, lItem.Name, lPlan.Master]));
        lFailed := True;
        Continue;
      end;
      lSizes.Clear;
      if Length(fOptions.Sizes) > 0 then
      begin
        for var lSizeWidth in fOptions.Sizes do
        begin
          lW := lSizeWidth;
          lH := Round(lSizeWidth * lDesignHeight / lDesignWidth);
          if (lW > 0) and (lH > 0) and not lSizes.Contains(Point(lW, lH)) then
            lSizes.Add(Point(lW, lH));
        end;
        // ascending, as TImageCollection takes the first source that is large enough
        lSizes.Sort(TComparer<TPoint>.Construct(
          function(const aLeft, aRight: TPoint): Integer
          begin
            Result := aLeft.X - aRight.X;
          end));
      end else
        for var lScale in fOptions.Scales do
        begin
          lW := Round(lDesignWidth * lScale);
          lH := Round(lDesignHeight * lScale);
          if (lW > 0) and (lH > 0) and not lSizes.Contains(Point(lW, lH)) then
            lSizes.Add(Point(lW, lH));
        end;
      lItem.SourceImages.Clear;
      for var lSize in lSizes do
      begin
        if not RenderCached(lMasterFile, lSize.X, lSize.Y, lPng, lError) then
        begin
          Error(Format('%s %s: %s', [aFileName, lItem.Name, lError]));
          lFailed := True;
          Break;
        end;
        var lStream := TBytesStream.Create(lPng);
        try
          lItem.SourceImages.Add.Image.LoadFromStream(lStream);
        finally
          lStream.Free;
        end;
      end;
    end;
    if lFailed then
    begin
      fMessages.Add('unchanged (errors): ' + aFileName);
      Exit;
    end;

    // 3. replace the changed blocks, last first so earlier line numbers stay valid; the header gets back the
    // child position ("[2]") of a descendant form, which a standalone collection does not stream
    lNewLines := Copy(lDfm.Lines);
    for var b := High(lBlocks) downto 0 do
    begin
      lTouched := False;
      for lPlan in lPlans do
        if lPlan.Block = b then
          lTouched := True;
      if not lTouched then
        Continue;
      lBlockLines := CollectionToLines(lCollections[b], lBlocks[b].Indent);
      if not SameText(Trim(lBlockLines[0]), 'object ' + lBlocks[b].Name + ': TImageCollection') then
      begin
        Error(Format('%s %s: the collection streams with the unexpected header "%s"',
          [aFileName, lBlocks[b].Name, Trim(lBlockLines[0])]));
        Exit;
      end;
      lBlockLines[0] := lBlockLines[0] + lBlocks[b].OrderModifier;
      lNewLines := Copy(lNewLines, 0, lBlocks[b].FirstLine) + lBlockLines +
        Copy(lNewLines, lBlocks[b].LastLine + 1, MaxInt);
    end;
    lNewText := JoinLines(lNewLines, lDfm.LineBreak);

    // 4. the new DFM must parse, and the new blocks must load
    lCheck := TMemoryStream.Create;
    try
      if not TextToBinary(lNewText, lCheck, lError) then
      begin
        Error(Format('%s: the new DFM does not parse: %s', [aFileName, lError]));
        Exit;
      end;
    finally
      lCheck.Free;
    end;
    if not FindCollectionBlocks(lNewLines, lBlocks, lError) then
    begin
      Error(Format('%s: the new DFM does not parse: %s', [aFileName, lError]));
      Exit;
    end;
    for var lBlock in lBlocks do
      if lBlock.Keyword = 'object' then
      begin
        if lBlock.Problem <> '' then
        begin
          Error(Format('%s %s: the new block: %s', [aFileName, lBlock.Name, lBlock.Problem]));
          Exit;
        end;
        lCollection := TImageCollection.Create(nil);
        try
          if not LoadCollection(BlockText(lNewLines, lBlock), lCollection, lError) then
          begin
            Error(Format('%s %s: the new block does not load: %s', [aFileName, lBlock.Name, lError]));
            Exit;
          end;
        finally
          lCollection.Free;
        end;
      end;

    lWrite.FileName := aFileName;
    lWrite.Bytes := Copy(lDfm.Bytes, 0, lDfm.PreambleSize) + lDfm.Encoding.GetBytes(lNewText);
    lWrite.ItemCount := lPlans.Count;
    fPending.Add(lWrite);
    fMessages.Add(Format('%s: %d item(s) to update', [aFileName, lPlans.Count]));
  finally
    lMatches.Free;
    lHashes.Free;
    lSizes.Free;
    lPlans.Free;
    lCollections.Free;
  end;
end;

end.
