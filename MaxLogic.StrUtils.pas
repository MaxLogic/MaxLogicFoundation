unit maxLogic.StrUtils;

{$IFDEF MSWINDOWS}
{$WARN SYMBOL_PLATFORM OFF}
{$ENDIF}

interface

uses
  System.Character, System.Classes, System.Generics.Collections, System.Generics.Defaults,
  System.RegularExpressions, System.StrUtils, System.SysUtils, System.Types;

const
  CR = sLineBreak;

// like system.masks.matchesMasks but platform independant and with the option to be case sensitive/insensitive
function StringMatches(const aValue, aPattern: string;
  aCaseSensitive: boolean = True): boolean; overload;
// Native UTF-8 masks use scalar wildcards and ordinal BMP case folding; no temporary strings.
function StringMatches(const aValue, aPattern: UTF8String;
  aCaseSensitive: Boolean = True): Boolean; overload;

function PutBefore(const AString: string; AChar: char; TotalLength: integer): string; overload;
function PutBefore(num: integer; AChar: char; TotalLength: integer): string; overload;
/// <summary>
/// Extracts a substring located between the first occurrence of aStartMarker
/// and the subsequent first occurrence of aEndMarker, starting the search from aStartOffset.
/// Optionally handles case sensitivity and checks for invalid characters within the potential result.
/// </summary>
/// <param name="aText">The text to search within.</param>
/// <param name="aStartMarker">The starting delimiter string.</param>
/// <param name="aEndMarker">The ending delimiter string.</param>
/// <param name="aStartoffset">The 1-based index within aText to begin searching for aStartMarker.</param>
/// <param name="aValue">Output parameter: Receives the extracted substring (between the markers) if found and valid.</param>
/// <param name="aStartMarkerFoundAtIndex">Output parameter: Receives the 1-based index where aStartMarker was found.</param>
/// <param name="aCasesensitive">If True, the search for markers is case-sensitive. If False, markers and text are compared case-insensitively (using ToLower).</param>
/// <param name="aInvalidChars">An optional array of characters. If any of these characters are found *between* a potential start and end marker pair in the original `aText`, that match is considered invalid, and the search continues.</param>
/// <param name="aInvalidCharsAreSorted">Optimization hint. If True, indicates that the aInvalidChars array is sorted, allowing for a faster binary search for invalid characters. If False, a linear search is performed.</param>
/// <returns>True if a valid substring was found and extracted, False otherwise (markers not found, end marker before start marker, or an invalid character was detected between markers).</returns>
/// <remarks>
/// This is the main public overload. It prepares the text and markers for case-sensitive or case-insensitive searching
/// based on `aCasesensitive` and then calls the internal overload to perform the actual extraction logic.
/// The search for invalid characters (`aInvalidChars`) is *always* performed case-sensitively on the original `aText`.
/// </remarks>
function ExtractString(
  const aText, aStartMarker, aEndMarker: string;
  aStartoffset: integer;
  out aValue: string;
  out aStartMarkerFoundAtIndex: integer;
  aCaseSensitive: boolean = True;
  { aInvalidChars: used for the following scenario If we search for #*#, but only on the same line,
  we can pass aInvalidChars  = [#10], in that case if the #10 will come before the end marker, it will
  indicates that this is indeed not a end marker at all
  Note: the search for invalidChars is always case sensitive}
  const aInvalidChars: TArray<char> = [];
  aInvalidCharsAreSorted: boolean = False): boolean; overload;

/// <summary>
/// Internal implementation for ExtractString. Performs the core logic of finding markers and checking for invalid characters.
/// Assumes that text/markers have already been prepared for case sensitivity by the caller.
/// </summary>
/// <param name="aOrgCasedText">The original text with its original casing. Used for the final Copy operation and the invalid character check.</param>
/// <param name="aTextForCaseSensitiveSearch">The text to perform the marker search in. This might be the original text or a lowercase version, depending on the desired case sensitivity.</param>
/// <param name="aStartMarker">The starting delimiter prepared for case-sensitive search.</param>
/// <param name="aEndMarker">The ending delimiter prepared for case-sensitive search.</param>
/// <param name="aStartoffset">The 1-based index within aTextForCaseSensitiveSearch to continue searching for aStartMarker.</param>
/// <param name="aValue">Output parameter: Receives the extracted substring (from aOrgCasedText) if found and valid.</param>
/// <param name="aStartMarkerFoundAtIndex">Output parameter: Receives the 1-based index where aStartMarker was found in aTextForCaseSensitiveSearch (corresponds to the same position in aOrgCasedText).</param>
/// <param name="aInvalidChars">An optional array of characters. If any character from this array is found within the substring *between* the found markers (checked against `aOrgCasedText`), the match is invalid.</param>
/// <param name="aInvalidCharsAreSorted">Optimization hint for the invalid character search.</param>
/// <returns>True if a valid substring was found, False otherwise.</returns>
/// <remarks>
/// This function iterates using a `while true` loop:
/// 1. Finds the next `aStartMarker` using `PosEx` starting from `aStartoffset`. Exits if not found.
/// 2. Calculates the position `i1` immediately after the found `aStartMarker`.
/// 3. Finds the next `aEndMarker` using `PosEx` starting from `i1`. Exits if not found.
/// 4. Uses `CharPosEx` to check if any `aInvalidChars` exist in `aOrgCasedText` between index `i1` and `i2 - 1`.
/// 5. If an invalid character is found:
///    - Updates `aStartoffset` to `aStartMarkerFoundAtIndex + 1` to ensure the next search attempt starts *after* the beginning of the current invalid match.
///    - Executes `Continue` to restart the loop from step 1.
/// 6. If no invalid character is found:
///    - Copies the valid substring from `aOrgCasedText` between `i1` and `i2 - 1` into `aValue`.
///    - Sets Result to True and exits the function.
/// The loop continues until a valid match is found and returned, or until no more potential start/end marker pairs can be found.
/// </remarks>
function ExtractString(
  const aOrgCasedText, aTextForCaseSensitiveSearch,
  aStartMarker, aEndMarker: string;
  aStartoffset: integer;
  out aValue: string;
  out aStartMarkerFoundAtIndex: integer;
  { aInvalidChars: used for the following scenario If we search for #*#, but only on the same line,
  we can pass aInvalidChars  = [#10], in that case if the #10 will come before the end marker, it will
  indicates that this is indeed not a end marker at all
  Note: the search for invalidChars is always case sensitive}
  const aInvalidChars: TArray<char> = [];
  aInvalidCharsAreSorted: boolean = False): boolean; overload;
function CharPosEx(
  const aText: string;
  const aChars: TArray<char>;
  aCharsArrayIsSorted: boolean;
  aStartoffset, aEndOffset: integer;
  out aFoundAtOffset, aIndexOfCharFound: integer): boolean;

type
  TReplacePlaceholderAction = (
    raReplace,
    raReplaceAndResumeAtSamePosition, // good for nested occurences,, but a bit slower as it requires in place  editing of the source text
    raSkip, // does not replace the found placeholder
    raStop, // as raSkip but also stops the search for the next item
    raReplaceAndStop // replaces this last occurence, but stops afterwards
    );
  TReplacePlaceholderOnFoundProc = reference to procedure(
    // the text between startMarker and endMarker
    const aValue: string;
    aStartMarkerFoundAtIndex: integer;
    // the String to replace the placeholder (StartMarker+value+endmarker)
    // default is the whole placeholder that s the value with the start and end markers, so if you do not touch that, it will act as action=raSkip
    var aReplaceValue: string;
    // default raReplace
    var aAction: TReplacePlaceholderAction);

  /// <summary>
  ///   TFastCaseAwareComparer provides zero-allocation ordinal and case-insensitive equality/hashing for both UTF-16
  ///   and UTF-8 strings. On x86/x64 CPUs it selects AVX2/SSE2 + AES-NI + CRC32 singletons at startup via CPUID/XGETBV,
  ///   with a portable SWAR fallback elsewhere. Non-ASCII BMP inputs fold via a lazily built static-BSS BMP lookup table
  ///   without allocating temporary strings.
  ///   Latest DUnitX perf runs (Release/Win32, 200k mixed keys) show ~24× vs TIStringComparer.Ordinal for case-insensitive
  ///   hashes and ~8.6× vs TStringComparer.Ordinal for ordinal mode, so prefer this comparer when we own both key creation
  ///   and dictionary lifetime.
  ///   If a caller can’t tolerate case-folding differences or needs locale-aware comparisons, stick with the RTL comparer.
  ///   Semantics stay strictly ordinal: no locale-driven expansions such as 'ß' → 'SS', ligature breaking, etc.; these inputs remain distinct.
  ///   Consumers that require locale-aware folding must continue using TIStringComparer/CompareText instead of this fast comparer.
  /// </summary>
  TFastCaseAwareComparer = class(TInterfacedObject, IEqualityComparer<string>, IEqualityComparer<UTF8String>)
  private
    FCaseSensitive: Boolean;
    class var FUpperAscii: array[0..255] of Char;
    class var FUpperByteAscii: array[0..255] of Byte;
    class var FUpperPageIdx: array[0..255] of ShortInt;
    class var FUpperPages: array[0..31, 0..255] of Word;
    class var FUpperBmpReady: Integer;
    class var FOrdinalUtf8Comparer: IEqualityComparer<UTF8String>;
    class var FOrdinalIgnoreCaseUtf8Comparer: IEqualityComparer<UTF8String>;
    class var FOrdinalComparer: IEqualityComparer<string>;
    class var FOrdinalIgnoreCaseComparer: IEqualityComparer<string>;
    class constructor Create;
    class destructor Destroy;
    class procedure EnsureUpperBmpTables; static;
    class function FoldBmpWordSlow(w: Word): Word; static;
    class function FoldCharValue(aChar: Char): Word; static; inline;
    class function FoldWidePairSlow(aPair: Cardinal): Cardinal; static;
    {$IFDEF CPUX64}
    class function FoldWideQuadSlow(aQuad: UInt64): UInt64; static;
    {$ENDIF}
    class function HashBytes(const aData: PByte; aLength: NativeInt): Cardinal; static;
    class function HashOrdinal(const aValue: string): Integer; static;
    class function HashCaseInsensitive(const aValue: string): Integer; static;
    class function EqualsOrdinal(const aLeft, aRight: string): Boolean; static;
    class function EqualsCaseInsensitive(const aLeft, aRight: string): Boolean; static;
    class function HashOrdinalUtf8(const aValue: UTF8String): Integer; static;
    class function HashCaseInsensitiveUtf8(const aValue: UTF8String): Integer; static;
    class function EqualsOrdinalUtf8(const aLeft, aRight: UTF8String): Boolean; static;
    class function EqualsCaseInsensitiveUtf8(const aLeft, aRight: UTF8String): Boolean; static;
  public
    constructor Create(aCaseSensitive: Boolean);
    class function Ordinal: IEqualityComparer<string>; static;
    class function OrdinalIgnoreCase: IEqualityComparer<string>; static;
    // UTF-8 ordinal mode compares/hashes bytes. Ignore-case reads scalar values directly,
    // folding BMP characters as the UTF-16 comparer does; no temporary strings are allocated.
    // These factories return shared instances; hash values are specific to the string type.
    class function OrdinalUtf8: IEqualityComparer<UTF8String>; static;
    class function OrdinalIgnoreCaseUtf8: IEqualityComparer<UTF8String>; static;
    function Equals(const aLeft, aRight: string): Boolean; reintroduce; overload;
    function Equals(const aLeft, aRight: UTF8String): Boolean; reintroduce; overload;
    function GetHashCode(const aValue: string): Integer; reintroduce; overload;
    function GetHashCode(const aValue: UTF8String): Integer; reintroduce; overload;
  end;

/// <summary>
/// Replaces occurrences of placeholders (text between aStartMarker and aEndMarker) within a given text.
/// Calls a provided procedure for each found placeholder to determine the replacement value and action.
/// </summary>
/// <param name="aText">The input text containing potential placeholders.</param>
/// <param name="aStartMarker">The starting delimiter of the placeholder.</param>
/// <param name="aEndMarker">The ending delimiter of the placeholder.</param>
/// <param name="aOnFoundProc">A callback procedure invoked for each valid placeholder found. It receives the placeholder's content (`aValue`), its start index (`aStartMarkerFoundAtIndex`), and allows modification of the replacement string (`aReplaceValue`) and the action (`aAction`) to take.</param>
/// <param name="aStartoffset">The 1-based index in aText to begin searching for placeholders.</param>
/// <param name="aCasesensitive">If True, the search for markers is case-sensitive. If False, markers and text are compared case-insensitively.</param>
/// <param name="aInvalidChars">An optional array of characters that invalidate a potential match if found between the start and end markers (checked case-sensitively on the original text).</param>
/// <param name="aInvalidCharsAreSorted">Optimization hint for the invalid character search within ExtractString.</param>
/// <returns>A new string with placeholders replaced according to the logic defined in aOnFoundProc.</returns>
/// <remarks>
/// The function iterates through the text using the `ExtractString` helper function to find valid placeholders (respecting `aInvalidChars`).
/// For each valid placeholder found:
/// 1. The `aOnFoundProc` callback is invoked.
/// 2. The callback determines the `aReplaceValue` (initially defaulted to the full placeholder including markers) and `aAction`.
/// 3. Based on `aAction`:
///    - `raReplace`: The text before the placeholder and the `aReplaceValue` are appended to the result. The search continues after the replaced section.
///    - `raSkip`: The original placeholder text (including markers) is treated as the replacement value. The search continues after the skipped section.
////    - `raStop`: The loop terminates immediately. No additional text is appended within this iteration. After the loop finishes, the function appends the remainder of the original text starting from the current search offset (`aStartoffset`), which includes the placeholder and everything after it.
///    - `raReplaceAndStop`: The text before the placeholder and `aReplaceValue` are appended, then the loop terminates. After the loop finishes, the remainder of the original text starting from the updated search offset (past the replaced placeholder) is appended.
///    - `raReplaceAndResumeAtSamePosition`: This handles nested or overlapping replacements. The text before the placeholder is appended. The original text buffer (`lOrgCasedText`) and its search version (`lTextForCaseSensitiveSearch`) are *modified in-place* by substituting the placeholder with `aReplaceValue`. The search offset (`aStartoffset`) is reset to 1, and the loop continues, effectively rescanning the modified text from the beginning. This can be less performant due to string manipulation but allows for complex replacement scenarios.
/// The function uses `TStringBuilder` internally for efficient construction of the final result string.
/// After the loop finishes (either by reaching the end of the text or via a `raStop`/`raReplaceAndStop` action), any remaining portion of the text after the last processed position (`aStartoffset`) is appended to the result.
/// </remarks>
function ReplacePlaceholder(
  const aText, aStartMarker, aEndMarker: string;
  // will be caled for each occurence
  const aOnFoundProc: TReplacePlaceholderOnFoundProc;
  aStartoffset: integer = 1;
  // will search for the startMarker and Marker case sensitive or not
  aCaseSensitive: boolean = True;
  { aInvalidChars: used for the following scenario If we search for #*#, but only on the same line,
  we can pass aInvalidChars  = [#10], in that case if the #10 will come before the end marker, it will
  indicates that this is indeed not a end marker at all
  Note: the search for invalidChars is always case sensitive}
  const aInvalidChars: TArray<char> = [];
  aInvalidCharsAreSorted: boolean = False
  ): string;

// will replace occurences of a system enviroment variable name withint the text with its value
// like '%appdata%\tmp\%username%'
function ExpandEnvVars(const aText: string; const aStartToken: string = '%'; const aEndToken: string = '%'): string;

function CombineUrl(const aPart1, aPart2: string; aSeparator: string = '/'): string; overload;
function CombineUrl(const aParts: array of string; aSeparator: string = '/'): string; overload;

// uses internally masks.MatchesMask
// checks if the aText mathes any of the givem filter strings
// returns always true if the filter array is empty
function MatchesFilter(const aText: string; const aFilter: TStringDynArray): boolean; overload;
function MatchesFilter(const aText: UTF8String; const aFilter: TArray<UTF8String>): Boolean; overload;

// Windows Explorer uses StrCmpLogicalW to compare file names. The RTL/VCL does not declare this function so you need to do it yourself.
// on non windows platform we are falling back on CompareStr
function StrCmpLogical(const Left, right: string): integer; inline;
{$IFDEF MSWINDOWS}

function StrCmpLogicalW(psz1, psz2: PWideChar): integer; stdcall; External 'shlwapi.dll' delayed;
{$ENDIF}

type
  {
    TFilterEx - A record for advanced text filtering based on custom filter syntax.

    This filtering algorithm is inspired by the Everything search tool's advanced search syntax.
    (https://www.voidtools.com/support/everything/searching/#advanced_search)
    It allows for complex filtering rules, including combinations of required terms, optional terms,
    and wildcard searches.

    Filter Syntax:
    - "a b"         : The text must contain both 'a' and 'b'.
    - "a b|c"       : The text must contain 'a' and either 'b' or 'c'.
    - "a*"          : The text must start with 'a'.
    - "a* *b|*c"    : The text must start with 'a' and end with either 'b' or 'c'.

    Usage Example:
    - Create a filter: var Filter := TFilterEx.Create('a b|c');
    - Check if a text matches: if Filter.Matches('example text') then ...
  }
  TFilterEx = record
  private type
      TKind = (kMask, kContains, kStarts, kEnds);

      TFilterItem = record
        IsNegated: boolean;
        OrElements: TArray<string>;
        OrElementKinds: TArray<TKind>;
        OrgText: string;
      end;

  private
    fFilter: TArray<TFilterItem>;
    fOrgFilterText: string;
    // Prepares the internal filter structure based on the provided filter text.
    procedure Prepare(const aText: string);
    // we need to take care because of the special ~and quotes
    function SplitBySpace(const aText: string): TArray<string>;
    procedure Preprocess(var p: string; out k: TKind); inline;
  public
    // Creates a TFilterEx instance from the given filter text.
    class function Create(const aFilterText: string): TFilterEx; static;
    /// <summary>
    /// Returns true if the given text matches the filter or if the filter is empty
    /// </summary>
    function Matches(const aText: string): boolean;
  end;

  /// UTF-8-owned filter. AND, OR (|), negation (!) and quoted terms follow TFilterEx syntax.
  /// Matching uses ordinal simple BMP uppercase folding without locale collation/normalization.
  /// Masks support '*', '?', '[abc]', '[!abc]' and '[a-z]'; '?' consumes one Unicode scalar.
  /// Malformed UTF-8 bytes remain distinct opaque values. Matches allocates no heap memory.
  TFilterExUtf8 = record
  private type
    TKind = (ukContains, ukStarts, ukEnds, ukMask);
    TTerm = record
      fText: UTF8String;
      fKind: TKind;
    end;
    TGroup = record
      fIsNegated: Boolean;
      fTerms: TArray<TTerm>;
    end;
  private
    fGroups: TArray<TGroup>;
    class function ParseTerm(const aText: UTF8String): TTerm; static;
  public
    class function Create(const aFilterText: UTF8String): TFilterExUtf8; static;
    function Matches(const aText: UTF8String): Boolean;
  end;

procedure Split(const line: string; delimiter: char; STRINGS: TStringList); overload;
procedure Split(const line: string; delimiter: char; out STRINGS: TArray<string>); overload;
function Split(delimiter: char; const line: string): TArray<string>; overload;
Function splitstring(Const aText: String; aDelim: char; aPerformTrimOnParts: Boolean = False): TArray<String>; 
  
function SplitInHalfBy(const aText: string; aDelim: char; out aParts: TArray<string>): boolean; overload;
function SplitInHalfBy(const aText: string; aDelim: char; out alLeft, alRight: string): boolean; overload;

function fStr(const d: double; vs: integer = 2; ns: integer = 2): string;
function GuidToHex(const aGuid: TGuid): string;
function Join(const aSeparator: string; const aValues: TArray<integer>): string; overload;
function Join(const aSeparator: string; aValues: TStringList): string; overload;


// this method ensures the num of bytes does not exceed aMaxByteLength
// it supports unicode surrogate pairs
function Utf8TruncateByCodePoint(const AInput: string; aMaxBytesLength: integer): TBytes;

// StrTo Float With Comma Correction
function StrToFloatWCC(const Text: string): double;
function TryStrToFLoatWCC(const Text: string; out Value: double): boolean;
function StrToFLoatWccDef(const Text: string; const default: double): double;
procedure PrepareTextForStrToFloatWcc(var s: string);

function BytesToRawStr(const b: TBytes): rawByteString;
function RawStrToBytes(const s: rawByteString): TBytes;

type
  TStringComparerHelper = class helper for TStringComparer
    class function OrdinalIgnoreCase: TCustomComparer<string>; static;
  end;

  // Anonymous-method evaluator type
  TMatchEvaluatorProc = reference to function(const match: TMatch): string;

  TRegExHelper = record helper for TRegEx
  private
    type
      // Bridges anonymous method -> 'of object' method pointer
      TProcAdapter = class
      private
        fProc: TMatchEvaluatorProc;
      public
        constructor Create(const aProc: TMatchEvaluatorProc);
        function Invoke(const match: TMatch): string;
      end;
  public
    // INSTANCE overloads accepting anonymous methods (what your call needs)
    function Replace(const input: string; Evaluator: TMatchEvaluatorProc): string; overload;
    function Replace(const input: string; Evaluator: TMatchEvaluatorProc; Count: integer): string; overload;

    // Optional: keep your class overloads too
    class function Replace(const input, pattern: string; Evaluator: TMatchEvaluatorProc): string; overload; static;
    class function Replace(const input, pattern: string; Evaluator: TMatchEvaluatorProc; Options: TRegExOptions): string; overload; static;
  end;

function PrettyElapsed(const aMs: Int64): string;
function i2s(const i: integer): string; inline;

// converts a double (its binary delphi representation) into a hex string
// aMinLength: will add or remove leading '0' to match this len
function floatToHex(const f: double; aMinLength: integer = SizeOf(double) * 2): string;

// pretty print a size in bytes
Function PrettyPrintSize(Const ByteCount: int64): String;
Function MegaBytesToStr(Const MegaByteCount: extended): String;

{ This function will replace tokenized keywords (=words enclosed by the token char, like :myToken: by its parameters.  (*
  like this:
  ParseStatement ('SELECT :id:, :field2:, from :t WHERE :f1 = :v1', ['id, 'my_id_field',
  'field2',  'my_field2_value,
  't ',  'myTableName',
  'f1 ', 'myf1Value',
  'v1', '''myValue2 please note the quotes''']))
  // this should be easier to read then a long statement with many string concatenations and value retriving code...
  The params are case insensitive
}
Function ParseStatement(Const Statement: String; Const params: TArray<String>;
  Const Token: char = ':'): String;

implementation

uses
  System.Masks, System.Math,
  AutoFree;

function OccurrencesOfChar(const s: string; const c: char): integer;
var
  pc: PChar;
  lEndPtr: PChar;
begin
  Result := 0;
  if s <> '' then
  begin
    pc := PChar(s);
    lEndPtr := pc + Length(s);
    while pc < lEndPtr do
    begin
      if pc^ = c then
        Inc(Result);
      Inc(pc);
    end;
  end;
end;

// --- Helper function for guaranteed case-sensitive matching using RegEx ---
// This is needed as a fallback on Windows where MatchesMask is insensitive.
function MatchesMaskCaseSensitive_RegEx(const aText, aPattern: string): boolean;
var
  lRegexPattern: string;
begin
  // 1. Escape special RegEx characters in the original pattern FIRST.
  // This ensures characters like '.', '+', '\', '(', ')' etc., are treated literally.
  // It also escapes our wildcards '*' and '?' into '\*' and '\?'.
  lRegexPattern := TRegEx.Escape(aPattern);

  // 2. Replace the ESCAPED wildcard characters with their RegEx equivalents.
  // IMPORTANT: Replace '\*' first to avoid issues if '\?' was replaced first
  // and the pattern contained something like '\?*'.
  lRegexPattern := lRegexPattern.Replace('\*', '.*'); // Replace escaped '*' with '.*'
  lRegexPattern := lRegexPattern.Replace('\?', '.'); // Replace escaped '?' with '.'

  // 3. Anchor the pattern to match the whole string from start (^) to end ($)
  lRegexPattern := '^' + lRegexPattern + '$';

  // 4. Perform the case-sensitive match (TRegEx default behavior)
  Result := TRegEx.IsMatch(aText, lRegexPattern);
end;
// --------------------------------------------------------------------------

// Performs wildcard matching ('*' for zero or more chars, '?' for one char).
// Handles case sensitivity correctly across platforms.
function StringMatches(const aValue, aPattern: string;
  aCaseSensitive: boolean = True): boolean;
begin
  if not aCaseSensitive then
  begin
    // --- Case-Insensitive Matching ---
    // Goal: Make the comparison ignore case on ALL platforms.
    {$IFDEF MSWINDOWS}
    // On Windows, MatchesMask is already case-insensitive. Use it directly.
    Result := System.Masks.MatchesMask(aValue, aPattern);
    {$ELSE}
    // On other platforms (Linux, macOS, etc.), MatchesMask is case-sensitive.
    // Force case-insensitivity by comparing lower-case (or upper-case) versions.
    Result := System.Masks.MatchesMask(aValue.ToLower, aPattern.ToLower);
    {$ENDIF}
  end else begin
    // --- Case-Sensitive Matching ---
    // System.Masks.MatchesMask is case-insensitive in Delphi RTL on both Windows and Linux,
    // so we use our RegEx helper on all platforms for guaranteed case-sensitivity.
    Result := MatchesMaskCaseSensitive_RegEx(aValue, aPattern);
  end;
end;

function PutBefore(const AString: string; AChar: char; TotalLength: integer): string;
var
  X, aMaxBytesLength: integer;
begin
  aMaxBytesLength := length(AString);
  if aMaxBytesLength > TotalLength then
    Result := AString
  else
  begin
    SetLength(Result, TotalLength);
    for X := 1 to TotalLength - aMaxBytesLength do
      Result[X] := AChar;
    for X := TotalLength - aMaxBytesLength + 1 to TotalLength do
      Result[X] := AString[X - (TotalLength - aMaxBytesLength)];
  end;
end;

function PutBefore(num: integer; AChar: char; TotalLength: integer): string; overload;
begin
  Result := PutBefore(IntToStr(num), AChar, TotalLength);
end;

function ExtractString(
  const aText, aStartMarker, aEndMarker: string;
  aStartoffset: integer;
  out aValue: string; out aStartMarkerFoundAtIndex: integer;
  aCaseSensitive: boolean = True;
  { aInvalidChars: used for the following scenario If we search for #*#, but only on the same line,
  we can pass aInvalidChars  = [#10], in that case if the #10 will come before the end marker, it will
  indicates that this is indeed not a end marker at all
  Note: the search for invalidChars is always case sensitive}
  const aInvalidChars: TArray<char> = [];
  aInvalidCharsAreSorted: boolean = False): boolean;
begin
  if aCaseSensitive then
    Result := ExtractString(
      aText, aText, aStartMarker, aEndMarker,
      aStartoffset, aValue, aStartMarkerFoundAtIndex, aInvalidChars, aInvalidCharsAreSorted)
  else
    Result := ExtractString(
      aText, aText.ToLower, aStartMarker.ToLower, aEndMarker.ToLower,
      aStartoffset, aValue, aStartMarkerFoundAtIndex, aInvalidChars, aInvalidCharsAreSorted);
end;

function ExtractString(
  const aOrgCasedText, aTextForCaseSensitiveSearch,
  aStartMarker, aEndMarker: string;
  aStartoffset: integer;
  out aValue: string;
  out aStartMarkerFoundAtIndex: integer;
  { aInvalidChars: used for the following scenario If we search for #*#, but only on the same line,
  we can pass aInvalidChars  = [#10], in that case if the #10 will come before the end marker, it will
  indicates that this is indeed not a end marker at all
  Note: the search for invalidChars is always case sensitive}
  const aInvalidChars: TArray<char> = [];
  aInvalidCharsAreSorted: boolean = False): boolean;
var
  i1, i2: integer;
  lInvalidCharOffset, lIndexOfInvalidChar: integer;
begin
  Result := False;
  while True do
  begin
    aStartMarkerFoundAtIndex := PosEx(aStartMarker, aTextForCaseSensitiveSearch, aStartoffset);
    if aStartMarkerFoundAtIndex = 0 then
      exit;

    i1 := aStartMarkerFoundAtIndex + length(aStartMarker);

    i2 := PosEx(aEndMarker, aTextForCaseSensitiveSearch, i1);
    if i2 = 0 then
      exit;

    if CharPosEx(aOrgCasedText,
      aInvalidChars,
      aInvalidCharsAreSorted,
      i1, i2 - 1,
      lInvalidCharOffset, lIndexOfInvalidChar) then
    begin
      aStartoffset := i1;
      Continue;
    end;

    aValue := copy(aOrgCasedText, i1, i2 - i1);
    Result := True;
    exit;
  end;
end;

function ReplacePlaceholder(
  const aText, aStartMarker, aEndMarker: string;
  const aOnFoundProc: TReplacePlaceholderOnFoundProc;
  aStartoffset: integer = 1;
  aCaseSensitive: boolean = True;
  { aInvalidChars: used for the following scenario If we search for #*#, but only on the same line,
  we can pass aInvalidChars  = [#10], in that case if the #10 will come before the end marker, it will
  indicates that this is indeed not a end marker at all
  Note: the search for invalidChars is always case sensitive}
  const aInvalidChars: TArray<char> = [];
  aInvalidCharsAreSorted: boolean = False
  ): string;
var
  lValue, lReplacementValue: string;
  lStartMarkerFoundAtIndex: integer;
  lAction: TReplacePlaceholderAction;
  lFound: boolean;
  lOrgCasedText, lTextForCaseSensitiveSearch, lStartMarker, lEndMarker: string;
  lMarkersLen, lPlaceHolderLen: integer;
  sb: TStringBuilder; // well, I know, there was much hate for the TStringBuilder in delphi. But at least since delphi 12 this is faster then ordinary delphi string + string,expecially for large strings
begin
  Result := '';
  gc(sb, TStringBuilder.Create);
  sb.Capacity := length(aText) * 2;

  if aStartoffset < 1 then
    aStartoffset := 1;

  // init our output with the text before the start offset, so we do not loose it
  if aStartoffset > 1 then
    sb.append(copy(aText, 1, aStartoffset - 1));

  lOrgCasedText := aText;
  lMarkersLen := length(aStartMarker) + length(aEndMarker);
  if aCaseSensitive then
  begin
    lTextForCaseSensitiveSearch := aText;
    lStartMarker := aStartMarker;
    lEndMarker := aEndMarker;
  end
  else
  begin
    lTextForCaseSensitiveSearch := aText.ToLower;
    lStartMarker := aStartMarker.ToLower;
    lEndMarker := aEndMarker.ToLower;
  end;

  repeat

    lFound := ExtractString(
      lOrgCasedText, lTextForCaseSensitiveSearch, lStartMarker, lEndMarker,
      aStartoffset,
      lValue,
      lStartMarkerFoundAtIndex,
      aInvalidChars, aInvalidCharsAreSorted);

    if not lFound then
      break;

    lAction := raReplace;
    lPlaceHolderLen := length(lValue) + lMarkersLen;
    lReplacementValue := copy(lOrgCasedText, lStartMarkerFoundAtIndex, lPlaceHolderLen);
    aOnFoundProc(lValue, lStartMarkerFoundAtIndex, lReplacementValue, lAction);

    case lAction of
      raReplace:
        begin
          lAction := raReplace;
        end;
      raReplaceAndStop:
        begin
          lAction := raReplaceAndStop;
        end;
      raStop:
        break;
      raSkip:
        begin
          lReplacementValue := copy(lOrgCasedText, lStartMarkerFoundAtIndex, lPlaceHolderLen);
          lAction := raReplace;
        end;
      raReplaceAndResumeAtSamePosition:
        begin
          // that one is a bit tricky
          // 1. flush the part before the marker start pos to our output
          sb.append(
            copy(lOrgCasedText,
            aStartoffset, (lStartMarkerFoundAtIndex - aStartoffset)));
          // 2. trim both text buffers and prepend with the pepalacement value
          lOrgCasedText := lReplacementValue +
            copy(lOrgCasedText, lStartMarkerFoundAtIndex + lPlaceHolderLen, length(lOrgCasedText));
          if not aCaseSensitive then
            lReplacementValue := lReplacementValue.ToLower;
          lTextForCaseSensitiveSearch := lReplacementValue +
            copy(lTextForCaseSensitiveSearch, lStartMarkerFoundAtIndex + lPlaceHolderLen, length(lTextForCaseSensitiveSearch));
          // 3. Reset the start offset to 1 as we want to search from the start again
          aStartoffset := 1;
          Continue; // we want to skip the code that follows
        end;
    end;

    // copy the part from the start position until the position of the marker, then add the replacement text to the output
    sb.append(
      copy(lOrgCasedText,
      aStartoffset, (lStartMarkerFoundAtIndex - aStartoffset)));
    sb.append(lReplacementValue);

    aStartoffset := lStartMarkerFoundAtIndex + lPlaceHolderLen;
  until (not lFound) or (lAction in [raStop, raReplaceAndStop]);

  // append the rest of the Text
  if aStartoffset <= length(lOrgCasedText) then
    sb.append(copy(lOrgCasedText, aStartoffset, length(lOrgCasedText)));
  Result := sb.ToString;
end;

function CombineUrl(const aPart1, aPart2: string; aSeparator: string = '/'): string;
begin
  Result := CombineUrl([aPart1, aPart2], aSeparator);
end;

function CombineUrl(const aParts: array of string; aSeparator: string = '/'): string;
var
  X: integer;
begin
  case length(aParts) of
    0:
      Result := '';
    1:
      Result := aParts[0];
  else
    begin
      Result := aParts[0];
      for X := 1 to length(aParts) - 1 do
      begin
        if not endsText(aSeparator, Result) then
          Result := Result + aSeparator;
        if StartsText(aSeparator, aParts[X]) then
          Result := Result + copy(aParts[X], length(aSeparator) + 1, length(aParts[X]))
        else
          Result := Result + aParts[X];
      end;
    end;
  end;
end;

function MatchesFilter(const aText: string;
  const aFilter: TStringDynArray): boolean;
var
  lFilter: string;
begin
  if length(aFilter) = 0 then
    exit(True);

  Result := False;
  for lFilter in aFilter do
  begin
    Result := System.Masks.MatchesMask(aText, lFilter);
    if Result then
      break;
  end;

end;

function ExpandEnvVars(const aText: string; const aStartToken: string = '%'; const aEndToken: string = '%'): string;
begin
  Result := ReplacePlaceholder(
    aText, aStartToken, aEndToken,

    procedure(
      // the text between startMarker and endMarker
      const aValue: string;
      aStartMarkerFoundAtIndex: integer;
      // the String to replace the placeholder (StartMarker+value+endmarker)
      // default is the whole placeholder that s the value with the start and end markers, so if you do not touch that, it will act as action=raSkip
      var aReplaceValue: string;
      // default raReplace
      var aAction: TReplacePlaceholderAction)
    var
      v: string;
    begin
      v := System.SysUtils.GetEnvironmentVariable(aValue);
      if v = '' then
        aAction := raSkip
      else
        aReplaceValue := v;
    end,
    1, False);
end;

function StrCmpLogical(const Left, right: string): integer;
begin
  {$IFDEF MSWINDOWS}
  Result := StrCmpLogicalW(PWideChar(Left), PWideChar(right));
  {$ELSE}
  Result := CompareStr(Left, right);
  {$ENDIF}
end;

{ TFilterEx }

class function TFilterEx.Create(const aFilterText: string): TFilterEx;
begin
  Result := default(TFilterEx);
  Result.Prepare(aFilterText);
end;

procedure TFilterEx.Prepare(const aText: string);
var
  ar: TArray<string>;
  fi: TFilterItem;
  l: TStringList;
  p: string;
  k: TKind;
begin
  gc(l, TStringList.Create);
  l.StrictDelimiter := True;
  l.delimiter := '|';
  l.QuoteChar := '"';

  fOrgFilterText := aText;
  ar := SplitBySpace(aText.Trim.ToLower);
  SetLength(fFilter, length(ar));
  for var X := 0 to High(ar) do
  begin
    fi := default(TFilterItem);
    p := Trim(ar[X]);
    if p = '' then
      Continue;
    fi.OrgText := p;
    if StartsText('!', p) then
    begin
      delete(p, 1, 1);
      fi.IsNegated := True;
      if p = '' then
        Continue;
    end;

    l.delimitedText := p;

    SetLength(fi.OrElements, l.Count);
    SetLength(fi.OrElementKinds, l.Count);
    for var y := 0 to l.Count - 1 do
    begin
      p := l[y];
      Preprocess(p, k);
      fi.OrElements[y] := p;
      fi.OrElementKinds[y] := k;
    end;
    fFilter[X] := fi;
  end;
end;

procedure TFilterEx.Preprocess(var p: string; out k: TKind);
var
  i1, i2: integer;
begin
  if pos('?', p) > 0 then
    k := kMask
  else
  begin
    i1 := pos('*', p);
    if i1 < 1 then
      k := kContains
    else if i1 = length(p) then
    begin
      delete(p, length(p), 1);
      k := kStarts;
    end
    else if i1 = 1 then
    begin
      i2 := 2;
      i2 := PosEx('*', p, i2);
      if i2 < 1 then
      begin
        delete(p, 1, 1);
        k := kEnds;
      end
      else if i2 = length(p) then
      begin
        p := copy(p, 2, length(p) - 2);
        k := kContains;
      end
      else
        k := kMask;
    end
    else
      k := kMask;
  end;
end;

function TFilterEx.SplitBySpace(const aText: string): TArray<string>;
var
  s, p: string;
  i1, i2: integer;
  l: TList<string>;
  lIsInQuote: boolean;
  c: char;
begin
  s := aText + ' ';
  gc(l, TList<string>.Create);
  lIsInQuote := False;
  i1 := 1;
  i2 := 1; // why not 2? because the first char may contain a '"' char....

  while i2 <= length(s) do
  begin
    c := s[i2];
    if lIsInQuote then
    begin
      if c = '"' then
        lIsInQuote := False;

    end
    else if c = '"' then
      lIsInQuote := True
    else if c = ' ' then
    begin
      if i1 <> i2 then
      begin
        p := copy(s, i1, (i2 - i1));
        l.Add(p);
      end;
      i1 := i2 + 1;
    end;
    Inc(i2);
  end;

  Result := l.ToArray;
end;

function TFilterEx.Matches(const aText: string): boolean;
var
  lMatchesANy: boolean;
  fi: TFilterItem;
  s: string;
  lText: string;
begin
  Result := True;

  lText := aText.ToLower;
  for fi in fFilter do
  begin
    lMatchesANy := False;
    for var X := 0 to length(fi.OrElements) - 1 do
    begin
      s := fi.OrElements[X];
      case fi.OrElementKinds[X] of
        kMask:
          lMatchesANy := System.Masks.MatchesMask(lText, s);
        kContains:
          lMatchesANy := lText.Contains(s);
        kStarts:
          lMatchesANy := startsStr(s, lText);
        kEnds:
          lMatchesANy := EndsStr(s, lText);
      end;
      if lMatchesANy then
        break;
    end;

    if fi.IsNegated then
    begin
      if lMatchesANy then
        exit(False);
    end
    else if not lMatchesANy then
      exit(False);
  end;
end;

{ other }

function SplitInHalfBy(const aText: string; aDelim: char; out aParts: TArray<string>): boolean;
var
  i: integer;
begin
  Result := False;
  i := pos(aDelim, aText);
  if i < 1 then
    aParts := [aText]
  else
  begin
    Result := True;
    aParts := [
      copy(aText, 1, i - 1),
      copy(aText, i + 1, length(aText))
      ];
  end;
end;

function SplitInHalfBy(const aText: string; aDelim: char; out alLeft, alRight: string): boolean; overload;
var
  i: integer;
begin
  Result := False;
  i := pos(aDelim, aText);
  if i >= 1 then
  begin
    Result := True;
    alLeft := copy(aText, 1, i - 1);
    alRight := copy(aText, i + 1, length(aText));
  end;
end;

function Split(delimiter: char; const line: string): TArray<string>;
begin
  Split(line, delimiter, Result);
end;

procedure Split(const line: string; delimiter: char; out STRINGS: TArray<string>);
var
  l: TStringList;
begin
  gc(l, TStringList.Create);
  l.StrictDelimiter := True;
  l.delimiter := delimiter;
  l.delimitedText := line;
  STRINGS := l.ToStringArray;
end;

Function splitstring(Const aText: String; aDelim: char; aPerformTrimOnParts: Boolean = False): TArray<String>; 
begin
  Result:= Split(aDelim, aText);
  if aPerformTrimOnParts then
    for var x := 0 to length(Result) -1 do
      Result[x]:= Result[x].Trim;
end;

procedure Split(const line: string; delimiter: char; STRINGS: TStringList);
var
  l: TStringList;
begin
  gc(l, TStringList.Create);
  l.StrictDelimiter := True;
  l.delimiter := delimiter;
  l.delimitedText := line;
  STRINGS.Clear;
  STRINGS.AddStrings(l);
end;

function fStr(const d: double; vs: integer = 2; ns: integer = 2): string;
var
  s: string;
begin
  s := '0.' + PutBefore('0', '0', ns);
  Result := FormatFloat(s, d);
end;

function GuidToHex(const aGuid: TGuid): string;
begin
  SetLength(Result, SizeOf(TGuid) * 2);
  BinToHex(@aGuid, PChar(Result), SizeOf(TGuid));
end;

function Join(const aSeparator: string; aValues: TStringList): string; overload;
begin
  Result:= String.Join(aSeparator, aValues.ToStringArray);
end;

function Join(const aSeparator: string; const aValues: TArray<integer>): string;
var
  lValues: TArray<string>;
begin
  SetLength(lValues, length(aValues));
  for var X := 0 to length(aValues) - 1 do
    lValues[X] := aValues[X].ToString;
  Result := string.Join(aSeparator, lValues);
end;

function Utf8SequenceLength(const aLead: Byte): Integer; inline;
begin
  if (aLead and $80) = 0 then
    Exit(1);
  if (aLead and $E0) = $C0 then
    Exit(2);
  if (aLead and $F0) = $E0 then
    Exit(3);
  if (aLead and $F8) = $F0 then
    Exit(4);
  Result := 1;
end;

function IsUtf8ContinuationByte(const aByte: Byte): Boolean; inline;
begin
  Result := (aByte and $C0) = $80;
end;

function Utf8TruncateByCodePoint(const AInput: string; aMaxBytesLength: integer): TBytes;
var
  src: TBytes;
  lIndex: Integer;
  lSeqLen: Integer;
  lTotal: Integer;
  lCheck: Integer;
begin
  if aMaxBytesLength <= 0 then
    exit(nil);

  src := TEncoding.UTF8.GetBytes(AInput);
  if length(src) <= aMaxBytesLength then
    exit(src);

  lIndex := 0;
  lTotal := 0;
  while lIndex < length(src) do
  begin
    lSeqLen := Utf8SequenceLength(src[lIndex]);
    if (lIndex + lSeqLen) > length(src) then
      Break;
    if (lTotal + lSeqLen) > aMaxBytesLength then
      Break;

    if lSeqLen > 1 then
    begin
      for lCheck := 1 to lSeqLen - 1 do
      begin
        if not IsUtf8ContinuationByte(src[lIndex + lCheck]) then
        begin
          lSeqLen := 1;
          Break;
        end;
      end;
      if (lTotal + lSeqLen) > aMaxBytesLength then
        Break;
    end;

    Inc(lTotal, lSeqLen);
    Inc(lIndex, lSeqLen);
  end;

  SetLength(Result, lTotal);
  if lTotal > 0 then
    Move(src[0], Result[0], lTotal);
end;

function CharPosEx(
  const aText: string;
  const aChars: TArray<char>;
  aCharsArrayIsSorted: boolean;
  aStartoffset, aEndOffset: integer;
  out aFoundAtOffset, aIndexOfCharFound: integer): boolean;
var
  c: char;
  i: integer;
begin
  Result := False;
  if length(aChars) = 0 then
    exit(False);
  if aStartoffset < 1 then
    exit(False);
  if aEndOffset > length(aText) then
    aEndOffset := length(aText);
  if aEndOffset < aStartoffset then
    exit(False);
  if aCharsArrayIsSorted then
  begin
    for var X := aStartoffset to aEndOffset do
    begin
      if TArray.BinarySearch<char>(aChars, aText[X], i) then
      begin
        aFoundAtOffset := X;
        aIndexOfCharFound := i;
        exit(True);
      end;
    end;
  end
  else
  begin
    for var X := aStartoffset to aEndOffset do
    begin
      c := aText[X];
      for var y := Low(aChars) to High(aChars) do
        if c = aChars[y] then
        begin
          aIndexOfCharFound := y;
          aFoundAtOffset := X;
          exit(True);
        end;
    end;
  end;
end;

function StrToFloatWCC(

  const Text: string): double;
var
  s: string;
begin
  s := Text;
  PrepareTextForStrToFloatWcc(s);
  Result := StrToFloat(s);
end;

function TryStrToFLoatWCC(

  const Text: string; out Value: double): boolean;
var
  s: string;
begin
  s := Text;
  PrepareTextForStrToFloatWcc(s);

  Result := System.SysUtils.TryStrToFloat(s, Value);
end;

function StrToFLoatWccDef(const Text: string; const default: double): double;
var
  s: string;
begin
  s := Text;
  PrepareTextForStrToFloatWcc(s);

  Result := StrToFloatDef(s, default);
end;

procedure PrepareTextForStrToFloatWcc(var s: string);
var
  X: integer;
  decimalSeparatorIndex, FirstDotIndex, firstCommaIndex, DotCount,
    CommaCount: integer;
  delComma, delDot: boolean;
  LastDotIndex, LastCommaIndex: integer;
begin
  for X := length(s) downto 1 do
    // some idiot introduced 0 indexed strings in system.character... so remember to account for that....
    if char.IsWhiteSpace(s, X - 1) then
      delete(s, X, 1);

  if s = '' then
    exit;

  FirstDotIndex := 0;
  firstCommaIndex := 0;
  DotCount := 0;
  CommaCount := 0;
  LastDotIndex := 0;
  LastCommaIndex := 0;

  for X := 1 to length(s) do
  begin
    if System.SysUtils.CharInSet(s[X], ['a'..'z', 'A'..'Z']) then
      exit;

    if s[X] = '.' then
    begin
      if DotCount = 0 then
        FirstDotIndex := X;
      Inc(DotCount);
      LastDotIndex := X;
    end
    else if s[X] = ',' then
    begin
      if CommaCount = 0 then
        firstCommaIndex := X;
      Inc(CommaCount);
      LastCommaIndex := X;
    end;
  end;

  delComma := True;
  delDot := True;
  decimalSeparatorIndex := -1;

  if (DotCount > 0) and (CommaCount > 0) then
  begin
    // Heuristic:
    // - one dot & multiple commas -> first comma is decimal (e.g. '1.234,567,89' -> 1234.56789)
    // - multiple dots & one comma -> last dot is decimal (e.g. '1,234.567.89' -> 1234567.89)
    // - otherwise -> rightmost of '.' or ',' is decimal
    if (DotCount = 1) and (CommaCount >= 2) then
      decimalSeparatorIndex := firstCommaIndex
    else if (DotCount >= 2) and (CommaCount = 1) then
      decimalSeparatorIndex := LastDotIndex
    else
    begin
      if LastDotIndex > LastCommaIndex then
        decimalSeparatorIndex := LastDotIndex
      else
        decimalSeparatorIndex := LastCommaIndex;
    end;
  end
  else if DotCount = 1 then
  begin
    decimalSeparatorIndex := FirstDotIndex;
    delDot := False;
  end
  else if CommaCount = 1 then
  begin
    decimalSeparatorIndex := firstCommaIndex;
    delComma := False;
  end;

  for X := length(s) downto 1 do
  begin
    if X = decimalSeparatorIndex then
      s[X] := FormatSettings.DecimalSeparator
    else
      case s[X] of
        '.':
          if delDot then
            delete(s, X, 1);
        ',':
          if delComma then
            delete(s, X, 1);
        ' ':
          delete(s, X, 1);
      end;
  end;
end;

function BytesToRawStr(const b: TBytes): rawByteString;
begin
  SetLength(Result, length(b));
  if length(b) > 0 then
    move(b[0], Result[1], length(b));
end;

function RawStrToBytes(const s: rawByteString): TBytes;
begin
  SetLength(Result, length(s));
  if length(s) <> 0 then
    move(s[1], Result[0], length(s));
end;

{ TFastCaseAwareComparer }

const
  cHashPrime32_1 = UInt32($9E3779B1);
  cHashPrime32_2 = UInt32($85EBCA77);
  cHashPrime32_3 = UInt32($C2B2AE3D);
  cHashPrime32_4 = UInt32($27D4EB2F);
  cHashPrime32_5 = UInt32($165667B1);
  {$IFDEF CPUX64}
  cHashPrime64_1 = UInt64($9E3779B185EBCA87);
  cHashPrime64_2 = UInt64($C2B2AE3D27D4EB4F);
  cHashPrime64_3 = UInt64($165667B19E3779F9);
  cHashPrime64_4 = UInt64($85EBCA77C2B2AE63);
  cHashPrime64_5 = UInt64($27D4EB2F165667C5);
  cSwarWideAdd1 = UInt64($001F001F001F001F);
  cSwarWideAdd2 = UInt64($0005000500050005);
  cSwarWideMask = UInt64($0080008000800080);
  cSwarWideHigh = UInt64($FF80FF80FF80FF80);
  cSwarWideBit5 = UInt64($FFDFFFDFFFDFFFDF);
  cSwarByteAdd1 = UInt64($1F1F1F1F1F1F1F1F);
  cSwarByteAdd2 = UInt64($0505050505050505);
  cSwarByteHigh = UInt64($8080808080808080);
  cSwarByteBit5 = UInt64($DFDFDFDFDFDFDFDF);
  {$ENDIF}

{$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
type
  TAesHashState = record
    S0: array[0..1] of UInt64;
    S1: array[0..1] of UInt64;
    S2: array[0..1] of UInt64;
    S3: array[0..1] of UInt64;
  end;

var
  // 32-byte-aligned SIMD constant table in static BSS (zero heap allocations).
  // Layout at gSimdConsts:
  //   +0..+63:    cAesSeed0..3 (4 x 16B)
  //   +64..+95:   16 x Word($7F85)  (UTF-16 'a'..'z' shift to [$7FE6..$7FFF])
  //   +96..+127:  16 x Word($7FE5)  (UTF-16 signed compare threshold)
  //   +128..+159: 16 x Word($0020)  (UTF-16 case bit)
  //   +160..+191: 16 x Word($FF80)  (UTF-16 non-ASCII mask)
  //   +192..+223: 32 x Byte($05)    (UTF-8 'a'..'z' shift to [$66..$7F])
  //   +224..+255: 32 x Byte($65)    (UTF-8 signed compare threshold)
  //   +256..+287: 32 x Byte($20)    (UTF-8 case bit)
  gSimdConstsRaw: array[0..351] of Byte;
  gSimdConsts: PByte;
  gHasAesFast: Boolean;
  gHasAvx2: Boolean;
  // Flat BMP uppercase table in static BSS (128 KB, zero heap allocs, lazily built once on first non-ASCII call).
  gUpperBmp: array[0..65535] of Word;

function HashWideIgnoreCaseSlowAes(aData: PChar; aCharLen: NativeInt): Integer; forward;
function HashUtf8IgnoreCaseSlowAes(aData: PByte; aByteLen: NativeInt): Integer; forward;
function EqualsWideIgnoreCaseSlow(aLeft, aRight: PChar; aCharLen: NativeInt): Boolean; forward;
function EqualsUtf8IgnoreCaseSlowRange(aLeft, aRight: PByte; aLeftLen, aRightLen: NativeInt): Boolean; forward;
function EqualsUtf8IgnoreCaseSlowFull(const aLeft, aRight: UTF8String): Boolean; forward;
function EqualsUtf8IgnoreCaseSlowBackup(aLeftOrig, aRightOrig: PByte; aTotalLen, aOffset: NativeInt): Boolean; forward;

procedure InitSimdConsts;
var
  i: Integer;
  p: PByte;
  lU64: PUInt64;
  lW: PWord;
begin
  p := PByte((NativeUInt(@gSimdConstsRaw[0]) + 31) and not NativeUInt(31));
  gSimdConsts := p;
  lU64 := PUInt64(p);
  lU64^ := UInt64($9E3779B185EBCA87); Inc(lU64);
  lU64^ := UInt64($C2B2AE3D27D4EB4F); Inc(lU64);
  lU64^ := UInt64($165667B19E3779F9); Inc(lU64);
  lU64^ := UInt64($85EBCA77C2B2AE63); Inc(lU64);
  lU64^ := UInt64($27D4EB2F165667C5); Inc(lU64);
  lU64^ := UInt64($9E3779B97F4A7C15); Inc(lU64);
  lU64^ := UInt64($BF58476D1CE4E5B9); Inc(lU64);
  lU64^ := UInt64($94D049BB133111EB);
  lW := PWord(p + 64);
  for i := 0 to 15 do
  begin
    lW^ := $7F85;
    Inc(lW);
  end;
  lW := PWord(p + 96);
  for i := 0 to 15 do
  begin
    lW^ := $7FE5;
    Inc(lW);
  end;
  lW := PWord(p + 128);
  for i := 0 to 15 do
  begin
    lW^ := $0020;
    Inc(lW);
  end;
  lW := PWord(p + 160);
  for i := 0 to 15 do
  begin
    lW^ := $FF80;
    Inc(lW);
  end;
  FillChar((p + 192)^, 32, $05);
  FillChar((p + 224)^, 32, $65);
  FillChar((p + 256)^, 32, $20);
end;

function CpuIdQuery(aLeaf, aSubLeaf: Cardinal; out aEax, aEbx, aEcx, aEdx: Cardinal): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  push rbx
  mov eax, ecx
  mov ecx, edx
  cpuid
  mov [r8], eax
  mov [r9], ebx
  mov rax, [rsp + 48] // 5th param aEcx (8 ret + 32 shadow + 8 push rbx)
  mov [rax], ecx
  mov rax, [rsp + 56] // 6th param aEdx
  mov [rax], edx
  pop rbx
  mov eax, 1
end;
{$ELSE}
asm
  push ebx
  push esi
  mov esi, ecx       // aEax ptr
  mov ecx, edx       // aSubLeaf
  cpuid
  mov [esi], eax
  mov esi, [ebp + 16] // aEbx
  mov [esi], ebx
  mov esi, [ebp + 12] // aEcx
  mov [esi], ecx
  mov esi, [ebp + 8]  // aEdx
  mov [esi], edx
  pop esi
  pop ebx
  mov eax, 1
end;
{$ENDIF}

function ReadXcr0Low: Cardinal;
{$IFDEF CPUX64}
asm
  .NOFRAME
  xor ecx, ecx
  db $0F, $01, $D0 // xgetbv
end;
{$ELSE}
asm
  xor ecx, ecx
  db $0F, $01, $D0 // xgetbv
end;
{$ENDIF}

procedure DetectFastComparerCpu(out aHasAesFast, aHasAvx2: Boolean);
var
  lEax, lEbx, lEcx, lEdx, lMaxLeaf: Cardinal;
  lHasOsXSave: Boolean;
begin
  aHasAesFast := False;
  aHasAvx2 := False;
  CpuIdQuery(0, 0, lMaxLeaf, lEbx, lEcx, lEdx);
  if lMaxLeaf < 1 then
    Exit;
  CpuIdQuery(1, 0, lEax, lEbx, lEcx, lEdx);
  // Require SSE2 (EDX.26), SSE4.1 (ECX.19), SSE4.2 (ECX.20), AES-NI (ECX.25).
  aHasAesFast :=
    ((lEdx and (Cardinal(1) shl 26)) <> 0) and
    ((lEcx and (Cardinal(1) shl 19)) <> 0) and
    ((lEcx and (Cardinal(1) shl 20)) <> 0) and
    ((lEcx and (Cardinal(1) shl 25)) <> 0);
  lHasOsXSave := (lEcx and (Cardinal(1) shl 27)) <> 0;
  if aHasAesFast and lHasOsXSave and (lMaxLeaf >= 7) then
  begin
    if (ReadXcr0Low and $06) = $06 then
    begin
      CpuIdQuery(7, 0, lEax, lEbx, lEcx, lEdx);
      aHasAvx2 := (lEbx and (Cardinal(1) shl 5)) <> 0;
    end;
  end;
end;

function HashBytesAes(aData: PByte; aByteLen: NativeInt): Cardinal;
{$IFDEF CPUX64}
asm
  // RCX = aData, RDX = aByteLen
  .NOFRAME
  test rcx, rcx
  jz @empty
  test rdx, rdx
  jle @empty
  cmp rdx, 16
  jb @lt16
  mov r11, [rip + gSimdConsts]
  movdqa xmm0, dqword ptr [r11]
  cmp rdx, 64
  jbe @le64
  movdqa xmm1, dqword ptr [r11 + 16]
  movdqa xmm2, dqword ptr [r11 + 32]
  movdqa xmm3, dqword ptr [r11 + 48]
  mov r8d, edx
@loop64:
  movdqu xmm4, [rcx]
  movdqu xmm5, [rcx + 16]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  movdqu xmm4, [rcx + 32]
  movdqu xmm5, [rcx + 48]
  aesenc xmm2, xmm4
  aesenc xmm3, xmm5
  add rcx, 64
  sub rdx, 64
  cmp rdx, 64
  ja @loop64
  movdqu xmm4, [rcx + rdx - 64]
  movdqu xmm5, [rcx + rdx - 48]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  movdqu xmm4, [rcx + rdx - 32]
  movdqu xmm5, [rcx + rdx - 16]
  aesenc xmm2, xmm4
  aesenc xmm3, xmm5
  aesenc xmm0, xmm1
  aesenc xmm2, xmm3
  aesenc xmm0, xmm2
  movd xmm4, r8d
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@le64:
  cmp rdx, 32
  jbe @le32
  movdqa xmm1, dqword ptr [r11 + 16]
  movdqu xmm4, [rcx]
  movdqu xmm5, [rcx + 16]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  movdqu xmm4, [rcx + rdx - 32]
  movdqu xmm5, [rcx + rdx - 16]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  aesenc xmm0, xmm1
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@le32:
  movdqu xmm4, [rcx]
  movdqu xmm5, [rcx + rdx - 16]
  aesenc xmm0, xmm4
  aesenc xmm0, xmm5
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@lt16:
  mov eax, $811C9DC5
  cmp rdx, 8
  jb @lt8
  crc32 rax, qword ptr [rcx]
  crc32 rax, qword ptr [rcx + rdx - 8]
  crc32 eax, edx
  ret
@lt8:
  cmp rdx, 4
  jb @lt4
  crc32 eax, dword ptr [rcx]
  crc32 eax, dword ptr [rcx + rdx - 4]
  crc32 eax, edx
  ret
@lt4:
  movzx r8d, byte ptr [rcx]
  mov r9, rdx
  shr r9, 1
  movzx r9d, byte ptr [rcx + r9]
  shl r9d, 8
  or r8d, r9d
  movzx r9d, byte ptr [rcx + rdx - 1]
  shl r9d, 16
  or r8d, r9d
  mov r9d, edx
  shl r9d, 24
  or r8d, r9d
  crc32 eax, r8d
  crc32 eax, edx
  ret
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  // EAX = aData, EDX = aByteLen
  test eax, eax
  jz @empty
  test edx, edx
  jle @empty
  cmp edx, 16
  jb @lt16
  mov ecx, [gSimdConsts]
  movdqa xmm0, dqword ptr [ecx]
  cmp edx, 64
  jbe @le64
  movdqa xmm1, dqword ptr [ecx + 16]
  movdqa xmm2, dqword ptr [ecx + 32]
  movdqa xmm3, dqword ptr [ecx + 48]
  mov ecx, edx
@loop64:
  movdqu xmm4, [eax]
  movdqu xmm5, [eax + 16]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  movdqu xmm4, [eax + 32]
  movdqu xmm5, [eax + 48]
  aesenc xmm2, xmm4
  aesenc xmm3, xmm5
  add eax, 64
  sub edx, 64
  cmp edx, 64
  ja @loop64
  movdqu xmm4, [eax + edx - 64]
  movdqu xmm5, [eax + edx - 48]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  movdqu xmm4, [eax + edx - 32]
  movdqu xmm5, [eax + edx - 16]
  aesenc xmm2, xmm4
  aesenc xmm3, xmm5
  aesenc xmm0, xmm1
  aesenc xmm2, xmm3
  aesenc xmm0, xmm2
  movd xmm4, ecx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@le64:
  cmp edx, 32
  jbe @le32
  movdqa xmm1, dqword ptr [ecx + 16]
  movdqu xmm4, [eax]
  movdqu xmm5, [eax + 16]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  movdqu xmm4, [eax + edx - 32]
  movdqu xmm5, [eax + edx - 16]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  aesenc xmm0, xmm1
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@le32:
  movdqu xmm4, [eax]
  movdqu xmm5, [eax + edx - 16]
  aesenc xmm0, xmm4
  aesenc xmm0, xmm5
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@lt16:
  mov ecx, eax
  mov eax, $811C9DC5
  cmp edx, 8
  jb @lt8
  crc32 eax, dword ptr [ecx]
  crc32 eax, dword ptr [ecx + 4]
  crc32 eax, dword ptr [ecx + edx - 8]
  crc32 eax, dword ptr [ecx + edx - 4]
  crc32 eax, edx
  ret
@lt8:
  cmp edx, 4
  jb @lt4
  crc32 eax, dword ptr [ecx]
  crc32 eax, dword ptr [ecx + edx - 4]
  crc32 eax, edx
  ret
@lt4:
  push ebx
  movzx ebx, byte ptr [ecx]
  push esi
  mov esi, edx
  shr esi, 1
  movzx esi, byte ptr [ecx + esi]
  shl esi, 8
  or ebx, esi
  movzx esi, byte ptr [ecx + edx - 1]
  shl esi, 16
  or ebx, esi
  mov esi, edx
  shl esi, 24
  or ebx, esi
  crc32 eax, ebx
  crc32 eax, edx
  pop esi
  pop ebx
  ret
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

procedure AesInitState(out aState: TAesHashState);
{$IFDEF CPUX64}
asm
  .NOFRAME
  mov r11, [rip + gSimdConsts]
  movdqa xmm0, dqword ptr [r11]
  movdqa xmm1, dqword ptr [r11 + 16]
  movdqa xmm2, dqword ptr [r11 + 32]
  movdqa xmm3, dqword ptr [r11 + 48]
  movdqu [rcx], xmm0
  movdqu [rcx + 16], xmm1
  movdqu [rcx + 32], xmm2
  movdqu [rcx + 48], xmm3
end;
{$ELSE}
asm
  mov edx, [gSimdConsts]
  movdqa xmm0, dqword ptr [edx]
  movdqa xmm1, dqword ptr [edx + 16]
  movdqa xmm2, dqword ptr [edx + 32]
  movdqa xmm3, dqword ptr [edx + 48]
  movdqu [eax], xmm0
  movdqu [eax + 16], xmm1
  movdqu [eax + 32], xmm2
  movdqu [eax + 48], xmm3
end;
{$ENDIF}

procedure AesFeedBlock64(var aState: TAesHashState; aBlock64: PByte);
{$IFDEF CPUX64}
asm
  .NOFRAME
  movdqu xmm0, [rcx]
  movdqu xmm1, [rcx + 16]
  movdqu xmm2, [rcx + 32]
  movdqu xmm3, [rcx + 48]
  movdqu xmm4, [rdx]
  movdqu xmm5, [rdx + 16]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  movdqu xmm4, [rdx + 32]
  movdqu xmm5, [rdx + 48]
  aesenc xmm2, xmm4
  aesenc xmm3, xmm5
  movdqu [rcx], xmm0
  movdqu [rcx + 16], xmm1
  movdqu [rcx + 32], xmm2
  movdqu [rcx + 48], xmm3
end;
{$ELSE}
asm
  movdqu xmm0, [eax]
  movdqu xmm1, [eax + 16]
  movdqu xmm2, [eax + 32]
  movdqu xmm3, [eax + 48]
  movdqu xmm4, [edx]
  movdqu xmm5, [edx + 16]
  aesenc xmm0, xmm4
  aesenc xmm1, xmm5
  movdqu xmm4, [edx + 32]
  movdqu xmm5, [edx + 48]
  aesenc xmm2, xmm4
  aesenc xmm3, xmm5
  movdqu [eax], xmm0
  movdqu [eax + 16], xmm1
  movdqu [eax + 32], xmm2
  movdqu [eax + 48], xmm3
end;
{$ENDIF}

function AesFinalizeState(const aState: TAesHashState; aTotalByteLen: Cardinal): Cardinal;
{$IFDEF CPUX64}
asm
  .NOFRAME
  movdqu xmm0, [rcx]
  movdqu xmm1, [rcx + 16]
  movdqu xmm2, [rcx + 32]
  movdqu xmm3, [rcx + 48]
  aesenc xmm0, xmm1
  aesenc xmm2, xmm3
  aesenc xmm0, xmm2
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
end;
{$ELSE}
asm
  movdqu xmm0, [eax]
  movdqu xmm1, [eax + 16]
  movdqu xmm2, [eax + 32]
  movdqu xmm3, [eax + 48]
  aesenc xmm0, xmm1
  aesenc xmm2, xmm3
  aesenc xmm0, xmm2
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
end;
{$ENDIF}

function HashWideIgnoreCaseAes(aData: PChar; aCharLen: NativeInt): Integer;
{$IFDEF CPUX64}
asm
  // RCX = aData, RDX = aCharLen
  .NOFRAME
  test rcx, rcx
  jz @empty
  test rdx, rdx
  jle @empty
  mov r10, rcx           // save orig aData
  mov r8, rdx            // save orig aCharLen
  shl rdx, 1             // rdx = byteLen
  mov r11, [rip + gSimdConsts]
  cmp rdx, 16
  jb @lt16
  movdqa xmm0, dqword ptr [r11]
  cmp rdx, 64
  jbe @le64
  movdqa xmm1, dqword ptr [r11 + 16]
  movdqa xmm2, dqword ptr [r11 + 32]
  movdqa xmm3, dqword ptr [r11 + 48]
  mov r9d, edx           // save orig byteLen
@loop64:
  movdqu xmm4, [rcx]
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  aesenc xmm0, xmm4

  movdqu xmm4, [rcx + 16]
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  aesenc xmm1, xmm4

  movdqu xmm4, [rcx + 32]
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  aesenc xmm2, xmm4

  movdqu xmm4, [rcx + 48]
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  aesenc xmm3, xmm4

  add rcx, 64
  sub rdx, 64
  cmp rdx, 64
  ja @loop64

  movdqu xmm4, [rcx + rdx - 64]
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  aesenc xmm0, xmm4

  movdqu xmm4, [rcx + rdx - 48]
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  aesenc xmm1, xmm4

  movdqu xmm4, [rcx + rdx - 32]
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  aesenc xmm2, xmm4

  movdqu xmm4, [rcx + rdx - 16]
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  aesenc xmm3, xmm4

  aesenc xmm0, xmm1
  aesenc xmm2, xmm3
  aesenc xmm0, xmm2
  movd xmm4, r9d
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@le64:
  cmp rdx, 32
  jbe @le32
  movdqa xmm1, dqword ptr [r11 + 16]
  movdqu xmm2, [rcx]
  movdqu xmm3, [rcx + 16]
  movdqa xmm4, xmm2
  por xmm4, xmm3
  movdqu xmm5, [rcx + rdx - 32]
  por xmm4, xmm5
  movdqu xmm5, [rcx + rdx - 16]
  por xmm4, xmm5
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow

  movdqa xmm5, xmm2
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqa xmm5, xmm3
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm3, xmm5
  aesenc xmm1, xmm3

  movdqu xmm2, [rcx + rdx - 32]
  movdqa xmm5, xmm2
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqu xmm3, [rcx + rdx - 16]
  movdqa xmm5, xmm3
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm3, xmm5
  aesenc xmm1, xmm3

  aesenc xmm0, xmm1
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@le32:
  movdqu xmm2, [rcx]
  movdqu xmm3, [rcx + rdx - 16]
  movdqa xmm4, xmm2
  por xmm4, xmm3
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow

  movdqa xmm5, xmm2
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqa xmm5, xmm3
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm3, xmm5
  aesenc xmm0, xmm3

  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@lt16:
  cmp rdx, 8
  jb @lt8
  movq xmm4, qword ptr [rcx]
  movq xmm5, qword ptr [rcx + rdx - 8]
  punpcklqdq xmm4, xmm5
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  mov eax, $811C9DC5
  movq rcx, xmm4
  crc32 rax, rcx
  psrldq xmm4, 8
  movq rcx, xmm4
  crc32 rax, rcx
  crc32 eax, edx
  ret
@lt8:
  cmp rdx, 4
  jb @lt4
  movd xmm4, dword ptr [rcx]
  movd xmm5, dword ptr [rcx + rdx - 4]
  punpckldq xmm4, xmm5
  ptest xmm4, dqword ptr [r11 + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [r11 + 64]
  pcmpgtw xmm5, dqword ptr [r11 + 96]
  pand xmm5, dqword ptr [r11 + 128]
  pxor xmm4, xmm5
  mov eax, $811C9DC5
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  crc32 eax, edx
  ret
@lt4:
  // Single UTF-16 char (byteLen = 2)
  movzx ecx, word ptr [rcx]
  test ecx, $FF80
  jnz @slow
  lea r9d, [ecx - 97]
  cmp r9d, 26
  jae @lt4_done
  xor ecx, $20
@lt4_done:
  or ecx, $02000000
  mov eax, $811C9DC5
  crc32 eax, ecx
  crc32 eax, edx
  ret
@slow:
  mov rcx, r10
  mov rdx, r8
  jmp HashWideIgnoreCaseSlowAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  // EAX = aData, EDX = aCharLen
  test eax, eax
  jz @empty
  test edx, edx
  jle @empty
  push ebx
  push esi
  push edi
  mov esi, eax           // save orig aData
  mov edi, edx           // save orig aCharLen
  shl edx, 1             // edx = byteLen
  mov ebx, [gSimdConsts]
  cmp edx, 16
  jb @lt16
  movdqa xmm0, dqword ptr [ebx]
  cmp edx, 64
  jbe @le64
  movdqa xmm1, dqword ptr [ebx + 16]
  movdqa xmm2, dqword ptr [ebx + 32]
  movdqa xmm3, dqword ptr [ebx + 48]
  mov ecx, edx           // save orig byteLen
@loop64:
  movdqu xmm4, [eax]
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  aesenc xmm0, xmm4

  movdqu xmm4, [eax + 16]
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  aesenc xmm1, xmm4

  movdqu xmm4, [eax + 32]
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  aesenc xmm2, xmm4

  movdqu xmm4, [eax + 48]
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  aesenc xmm3, xmm4

  add eax, 64
  sub edx, 64
  cmp edx, 64
  ja @loop64

  movdqu xmm4, [eax + edx - 64]
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  aesenc xmm0, xmm4

  movdqu xmm4, [eax + edx - 48]
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  aesenc xmm1, xmm4

  movdqu xmm4, [eax + edx - 32]
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  aesenc xmm2, xmm4

  movdqu xmm4, [eax + edx - 16]
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  aesenc xmm3, xmm4

  aesenc xmm0, xmm1
  aesenc xmm2, xmm3
  aesenc xmm0, xmm2
  movd xmm4, ecx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  pop edi
  pop esi
  pop ebx
  ret
@le64:
  cmp edx, 32
  jbe @le32
  movdqa xmm1, dqword ptr [ebx + 16]
  movdqu xmm2, [eax]
  movdqu xmm3, [eax + 16]
  movdqa xmm4, xmm2
  por xmm4, xmm3
  movdqu xmm5, [eax + edx - 32]
  por xmm4, xmm5
  movdqu xmm5, [eax + edx - 16]
  por xmm4, xmm5
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow

  movdqa xmm5, xmm2
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqa xmm5, xmm3
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm3, xmm5
  aesenc xmm1, xmm3

  movdqu xmm2, [eax + edx - 32]
  movdqa xmm5, xmm2
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqu xmm3, [eax + edx - 16]
  movdqa xmm5, xmm3
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm3, xmm5
  aesenc xmm1, xmm3

  aesenc xmm0, xmm1
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  pop edi
  pop esi
  pop ebx
  ret
@le32:
  movdqu xmm2, [eax]
  movdqu xmm3, [eax + edx - 16]
  movdqa xmm4, xmm2
  por xmm4, xmm3
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow

  movdqa xmm5, xmm2
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqa xmm5, xmm3
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm3, xmm5
  aesenc xmm0, xmm3

  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  pop edi
  pop esi
  pop ebx
  ret
@lt16:
  cmp edx, 8
  jb @lt8
  movq xmm4, qword ptr [eax]
  movq xmm5, qword ptr [eax + edx - 8]
  punpcklqdq xmm4, xmm5
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  mov eax, $811C9DC5
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  crc32 eax, edx
  pop edi
  pop esi
  pop ebx
  ret
@lt8:
  cmp edx, 4
  jb @lt4
  movd xmm4, dword ptr [eax]
  movd xmm5, dword ptr [eax + edx - 4]
  punpckldq xmm4, xmm5
  ptest xmm4, dqword ptr [ebx + 160]
  jnz @slow
  movdqa xmm5, xmm4
  paddw xmm5, dqword ptr [ebx + 64]
  pcmpgtw xmm5, dqword ptr [ebx + 96]
  pand xmm5, dqword ptr [ebx + 128]
  pxor xmm4, xmm5
  mov eax, $811C9DC5
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  crc32 eax, edx
  pop edi
  pop esi
  pop ebx
  ret
@lt4:
  movzx ecx, word ptr [eax]
  test ecx, $FF80
  jnz @slow
  lea eax, [ecx - 97]
  cmp eax, 26
  jae @lt4_done
  xor ecx, $20
@lt4_done:
  or ecx, $02000000
  mov eax, $811C9DC5
  crc32 eax, ecx
  crc32 eax, edx
  pop edi
  pop esi
  pop ebx
  ret
@slow:
  mov eax, esi
  mov edx, edi
  pop edi
  pop esi
  pop ebx
  jmp HashWideIgnoreCaseSlowAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function HashWideIgnoreCaseAvx2(aData: PChar; aCharLen: NativeInt): Integer;
{$IFDEF CPUX64}
asm
  // RCX = aData, RDX = aCharLen
  .NOFRAME
  cmp rdx, 16
  jbe HashWideIgnoreCaseAes
  test rcx, rcx
  jz @empty
  mov r10, rcx           // save orig aData
  mov r8, rdx            // save orig aCharLen
  shl rdx, 1             // rdx = byteLen (> 32)
  mov r11, [rip + gSimdConsts]
  vmovdqa xmm0, dqword ptr [r11]
  vmovdqa xmm1, dqword ptr [r11 + 16]
  cmp rdx, 64
  jbe @le64
  vmovdqa xmm2, dqword ptr [r11 + 32]
  vmovdqa xmm3, dqword ptr [r11 + 48]
  mov r9d, edx           // save orig byteLen
@loop64:
  vmovdqu ymm4, [rcx]
  vptest ymm4, [r11 + 160]
  jnz @slow
  vpaddw ymm5, ymm4, [r11 + 64]
  vpcmpgtw ymm5, ymm5, [r11 + 96]
  vpand ymm5, ymm5, [r11 + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm0, xmm0, xmm4
  vaesenc xmm1, xmm1, xmm5

  vmovdqu ymm4, [rcx + 32]
  vptest ymm4, [r11 + 160]
  jnz @slow
  vpaddw ymm5, ymm4, [r11 + 64]
  vpcmpgtw ymm5, ymm5, [r11 + 96]
  vpand ymm5, ymm5, [r11 + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm2, xmm2, xmm4
  vaesenc xmm3, xmm3, xmm5

  add rcx, 64
  sub rdx, 64
  cmp rdx, 64
  ja @loop64

  vmovdqu ymm4, [rcx + rdx - 64]
  vptest ymm4, [r11 + 160]
  jnz @slow
  vpaddw ymm5, ymm4, [r11 + 64]
  vpcmpgtw ymm5, ymm5, [r11 + 96]
  vpand ymm5, ymm5, [r11 + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm0, xmm0, xmm4
  vaesenc xmm1, xmm1, xmm5

  vmovdqu ymm4, [rcx + rdx - 32]
  vptest ymm4, [r11 + 160]
  jnz @slow
  vpaddw ymm5, ymm4, [r11 + 64]
  vpcmpgtw ymm5, ymm5, [r11 + 96]
  vpand ymm5, ymm5, [r11 + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm2, xmm2, xmm4
  vaesenc xmm3, xmm3, xmm5

  vaesenc xmm0, xmm0, xmm1
  vaesenc xmm2, xmm2, xmm3
  vaesenc xmm0, xmm0, xmm2
  vmovd xmm4, r9d
  vpxor xmm0, xmm0, xmm4
  vaesenc xmm0, xmm0, xmm0
  vaesenc xmm0, xmm0, xmm0
  vmovd eax, xmm0
  vzeroupper
  ret
@le64:
  vmovdqu ymm4, [rcx]
  vmovdqu ymm2, [rcx + rdx - 32]
  vpor ymm3, ymm4, ymm2
  vptest ymm3, [r11 + 160]
  jnz @slow

  vpaddw ymm5, ymm4, [r11 + 64]
  vpcmpgtw ymm5, ymm5, [r11 + 96]
  vpand ymm5, ymm5, [r11 + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm0, xmm0, xmm4
  vaesenc xmm1, xmm1, xmm5

  vpaddw ymm5, ymm2, [r11 + 64]
  vpcmpgtw ymm5, ymm5, [r11 + 96]
  vpand ymm5, ymm5, [r11 + 128]
  vpxor ymm2, ymm2, ymm5
  vextracti128 xmm5, ymm2, 1
  vaesenc xmm0, xmm0, xmm2
  vaesenc xmm1, xmm1, xmm5

  vaesenc xmm0, xmm0, xmm1
  vmovd xmm4, edx
  vpxor xmm0, xmm0, xmm4
  vaesenc xmm0, xmm0, xmm0
  vaesenc xmm0, xmm0, xmm0
  vmovd eax, xmm0
  vzeroupper
  ret
@slow:
  vzeroupper
  mov rcx, r10
  mov rdx, r8
  jmp HashWideIgnoreCaseSlowAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  // EAX = aData, EDX = aCharLen
  cmp edx, 16
  jbe HashWideIgnoreCaseAes
  test eax, eax
  jz @empty
  push ebx
  push esi
  push edi
  mov esi, eax
  mov edi, edx
  shl edx, 1             // edx = byteLen (> 32)
  mov ebx, [gSimdConsts]
  vmovdqa xmm0, dqword ptr [ebx]
  vmovdqa xmm1, dqword ptr [ebx + 16]
  cmp edx, 64
  jbe @le64
  vmovdqa xmm2, dqword ptr [ebx + 32]
  vmovdqa xmm3, dqword ptr [ebx + 48]
  mov ecx, edx
@loop64:
  vmovdqu ymm4, [eax]
  vptest ymm4, [ebx + 160]
  jnz @slow
  vpaddw ymm5, ymm4, [ebx + 64]
  vpcmpgtw ymm5, ymm5, [ebx + 96]
  vpand ymm5, ymm5, [ebx + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm0, xmm0, xmm4
  vaesenc xmm1, xmm1, xmm5

  vmovdqu ymm4, [eax + 32]
  vptest ymm4, [ebx + 160]
  jnz @slow
  vpaddw ymm5, ymm4, [ebx + 64]
  vpcmpgtw ymm5, ymm5, [ebx + 96]
  vpand ymm5, ymm5, [ebx + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm2, xmm2, xmm4
  vaesenc xmm3, xmm3, xmm5

  add eax, 64
  sub edx, 64
  cmp edx, 64
  ja @loop64

  vmovdqu ymm4, [eax + edx - 64]
  vptest ymm4, [ebx + 160]
  jnz @slow
  vpaddw ymm5, ymm4, [ebx + 64]
  vpcmpgtw ymm5, ymm5, [ebx + 96]
  vpand ymm5, ymm5, [ebx + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm0, xmm0, xmm4
  vaesenc xmm1, xmm1, xmm5

  vmovdqu ymm4, [eax + edx - 32]
  vptest ymm4, [ebx + 160]
  jnz @slow
  vpaddw ymm5, ymm4, [ebx + 64]
  vpcmpgtw ymm5, ymm5, [ebx + 96]
  vpand ymm5, ymm5, [ebx + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm2, xmm2, xmm4
  vaesenc xmm3, xmm3, xmm5

  vaesenc xmm0, xmm0, xmm1
  vaesenc xmm2, xmm2, xmm3
  vaesenc xmm0, xmm0, xmm2
  vmovd xmm4, ecx
  vpxor xmm0, xmm0, xmm4
  vaesenc xmm0, xmm0, xmm0
  vaesenc xmm0, xmm0, xmm0
  vmovd eax, xmm0
  vzeroupper
  pop edi
  pop esi
  pop ebx
  ret
@le64:
  vmovdqu ymm4, [eax]
  vmovdqu ymm2, [eax + edx - 32]
  vpor ymm3, ymm4, ymm2
  vptest ymm3, [ebx + 160]
  jnz @slow

  vpaddw ymm5, ymm4, [ebx + 64]
  vpcmpgtw ymm5, ymm5, [ebx + 96]
  vpand ymm5, ymm5, [ebx + 128]
  vpxor ymm4, ymm4, ymm5
  vextracti128 xmm5, ymm4, 1
  vaesenc xmm0, xmm0, xmm4
  vaesenc xmm1, xmm1, xmm5

  vpaddw ymm5, ymm2, [ebx + 64]
  vpcmpgtw ymm5, ymm5, [ebx + 96]
  vpand ymm5, ymm5, [ebx + 128]
  vpxor ymm2, ymm2, ymm5
  vextracti128 xmm5, ymm2, 1
  vaesenc xmm0, xmm0, xmm2
  vaesenc xmm1, xmm1, xmm5

  vaesenc xmm0, xmm0, xmm1
  vmovd xmm4, edx
  vpxor xmm0, xmm0, xmm4
  vaesenc xmm0, xmm0, xmm0
  vaesenc xmm0, xmm0, xmm0
  vmovd eax, xmm0
  vzeroupper
  pop edi
  pop esi
  pop ebx
  ret
@slow:
  vzeroupper
  mov eax, esi
  mov edx, edi
  pop edi
  pop esi
  pop ebx
  jmp HashWideIgnoreCaseSlowAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function HashUtf8IgnoreCaseAes(aData: PByte; aByteLen: NativeInt): Integer;
{$IFDEF CPUX64}
asm
  // RCX = aData, RDX = aByteLen
  .NOFRAME
  test rcx, rcx
  jz @empty
  test rdx, rdx
  jle @empty
  mov r10, rcx           // save orig aData
  mov r8, rdx            // save orig aByteLen
  mov r11, [rip + gSimdConsts]
  cmp rdx, 16
  jb @lt16
  movdqa xmm0, dqword ptr [r11]
  cmp rdx, 64
  jbe @le64
  movdqa xmm1, dqword ptr [r11 + 16]
  movdqa xmm2, dqword ptr [r11 + 32]
  movdqa xmm3, dqword ptr [r11 + 48]
@loop64:
  movdqu xmm4, [rcx]
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  aesenc xmm0, xmm4

  movdqu xmm4, [rcx + 16]
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  aesenc xmm1, xmm4

  movdqu xmm4, [rcx + 32]
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  aesenc xmm2, xmm4

  movdqu xmm4, [rcx + 48]
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  aesenc xmm3, xmm4

  add rcx, 64
  sub rdx, 64
  cmp rdx, 64
  ja @loop64

  movdqu xmm4, [rcx + rdx - 64]
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  aesenc xmm0, xmm4

  movdqu xmm4, [rcx + rdx - 48]
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  aesenc xmm1, xmm4

  movdqu xmm4, [rcx + rdx - 32]
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  aesenc xmm2, xmm4

  movdqu xmm4, [rcx + rdx - 16]
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  aesenc xmm3, xmm4

  aesenc xmm0, xmm1
  aesenc xmm2, xmm3
  aesenc xmm0, xmm2
  movd xmm4, r8d
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@le64:
  cmp rdx, 32
  jbe @le32
  movdqa xmm1, dqword ptr [r11 + 16]
  movdqu xmm2, [rcx]
  movdqu xmm3, [rcx + 16]
  movdqa xmm4, xmm2
  por xmm4, xmm3
  movdqu xmm5, [rcx + rdx - 32]
  por xmm4, xmm5
  movdqu xmm5, [rcx + rdx - 16]
  por xmm4, xmm5
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow

  movdqa xmm5, xmm2
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqa xmm5, xmm3
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm3, xmm5
  aesenc xmm1, xmm3

  movdqu xmm2, [rcx + rdx - 32]
  movdqa xmm5, xmm2
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqu xmm3, [rcx + rdx - 16]
  movdqa xmm5, xmm3
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm3, xmm5
  aesenc xmm1, xmm3

  aesenc xmm0, xmm1
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@le32:
  movdqu xmm2, [rcx]
  movdqu xmm3, [rcx + rdx - 16]
  movdqa xmm4, xmm2
  por xmm4, xmm3
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow

  movdqa xmm5, xmm2
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqa xmm5, xmm3
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm3, xmm5
  aesenc xmm0, xmm3

  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  ret
@lt16:
  cmp rdx, 8
  jb @lt8
  movq xmm4, qword ptr [rcx]
  movq xmm5, qword ptr [rcx + rdx - 8]
  punpcklqdq xmm4, xmm5
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  mov eax, $811C9DC5
  movq rcx, xmm4
  crc32 rax, rcx
  psrldq xmm4, 8
  movq rcx, xmm4
  crc32 rax, rcx
  crc32 eax, edx
  ret
@lt8:
  cmp rdx, 4
  jb @lt4
  movd xmm4, dword ptr [rcx]
  movd xmm5, dword ptr [rcx + rdx - 4]
  punpckldq xmm4, xmm5
  pmovmskb eax, xmm4
  test eax, eax
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  mov eax, $811C9DC5
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  crc32 eax, edx
  ret
@lt4:
  // 1..3 bytes: pack b0 | (bMid << 8) | (bLast << 16) into xmm4 low dword, check ASCII, fold
  movzx eax, byte ptr [rcx]
  mov r9, rdx
  shr r9, 1
  movzx r9d, byte ptr [rcx + r9]
  shl r9d, 8
  or eax, r9d
  movzx r9d, byte ptr [rcx + rdx - 1]
  shl r9d, 16
  or eax, r9d
  test eax, $00808080
  jnz @slow
  movd xmm4, eax
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [r11 + 192]
  pcmpgtb xmm5, dqword ptr [r11 + 224]
  pand xmm5, dqword ptr [r11 + 256]
  pxor xmm4, xmm5
  movd ecx, xmm4
  mov r9d, edx
  shl r9d, 24
  or ecx, r9d
  mov eax, $811C9DC5
  crc32 eax, ecx
  crc32 eax, edx
  ret
@slow:
  mov rcx, r10
  mov rdx, r8
  jmp HashUtf8IgnoreCaseSlowAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  // EAX = aData, EDX = aByteLen
  test eax, eax
  jz @empty
  test edx, edx
  jle @empty
  push ebx
  push esi
  push edi
  mov esi, eax
  mov edi, edx
  mov ebx, [gSimdConsts]
  cmp edx, 16
  jb @lt16
  movdqa xmm0, dqword ptr [ebx]
  cmp edx, 64
  jbe @le64
  movdqa xmm1, dqword ptr [ebx + 16]
  movdqa xmm2, dqword ptr [ebx + 32]
  movdqa xmm3, dqword ptr [ebx + 48]
@loop64:
  movdqu xmm4, [eax]
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  aesenc xmm0, xmm4

  movdqu xmm4, [eax + 16]
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  aesenc xmm1, xmm4

  movdqu xmm4, [eax + 32]
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  aesenc xmm2, xmm4

  movdqu xmm4, [eax + 48]
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  aesenc xmm3, xmm4

  add eax, 64
  sub edx, 64
  cmp edx, 64
  ja @loop64

  movdqu xmm4, [eax + edx - 64]
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  aesenc xmm0, xmm4

  movdqu xmm4, [eax + edx - 48]
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  aesenc xmm1, xmm4

  movdqu xmm4, [eax + edx - 32]
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  aesenc xmm2, xmm4

  movdqu xmm4, [eax + edx - 16]
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  aesenc xmm3, xmm4

  aesenc xmm0, xmm1
  aesenc xmm2, xmm3
  aesenc xmm0, xmm2
  movd xmm4, edi
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  pop edi
  pop esi
  pop ebx
  ret
@le64:
  cmp edx, 32
  jbe @le32
  movdqa xmm1, dqword ptr [ebx + 16]
  movdqu xmm2, [eax]
  movdqu xmm3, [eax + 16]
  movdqa xmm4, xmm2
  por xmm4, xmm3
  movdqu xmm5, [eax + edx - 32]
  por xmm4, xmm5
  movdqu xmm5, [eax + edx - 16]
  por xmm4, xmm5
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow

  movdqa xmm5, xmm2
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqa xmm5, xmm3
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm3, xmm5
  aesenc xmm1, xmm3

  movdqu xmm2, [eax + edx - 32]
  movdqa xmm5, xmm2
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqu xmm3, [eax + edx - 16]
  movdqa xmm5, xmm3
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm3, xmm5
  aesenc xmm1, xmm3

  aesenc xmm0, xmm1
  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  pop edi
  pop esi
  pop ebx
  ret
@le32:
  movdqu xmm2, [eax]
  movdqu xmm3, [eax + edx - 16]
  movdqa xmm4, xmm2
  por xmm4, xmm3
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow

  movdqa xmm5, xmm2
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm2, xmm5
  aesenc xmm0, xmm2

  movdqa xmm5, xmm3
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm3, xmm5
  aesenc xmm0, xmm3

  movd xmm4, edx
  pxor xmm0, xmm4
  aesenc xmm0, xmm0
  aesenc xmm0, xmm0
  movd eax, xmm0
  pop edi
  pop esi
  pop ebx
  ret
@lt16:
  cmp edx, 8
  jb @lt8
  movq xmm4, qword ptr [eax]
  movq xmm5, qword ptr [eax + edx - 8]
  punpcklqdq xmm4, xmm5
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  mov eax, $811C9DC5
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  crc32 eax, edx
  pop edi
  pop esi
  pop ebx
  ret
@lt8:
  cmp edx, 4
  jb @lt4
  movd xmm4, dword ptr [eax]
  movd xmm5, dword ptr [eax + edx - 4]
  punpckldq xmm4, xmm5
  pmovmskb ecx, xmm4
  test ecx, ecx
  jnz @slow
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  mov eax, $811C9DC5
  movd ecx, xmm4
  crc32 eax, ecx
  psrldq xmm4, 4
  movd ecx, xmm4
  crc32 eax, ecx
  crc32 eax, edx
  pop edi
  pop esi
  pop ebx
  ret
@lt4:
  movzx ecx, byte ptr [eax]
  mov eax, edx
  shr eax, 1
  movzx eax, byte ptr [esi + eax]
  shl eax, 8
  or ecx, eax
  movzx eax, byte ptr [esi + edx - 1]
  shl eax, 16
  or ecx, eax
  test ecx, $00808080
  jnz @slow
  movd xmm4, ecx
  movdqa xmm5, xmm4
  paddb xmm5, dqword ptr [ebx + 192]
  pcmpgtb xmm5, dqword ptr [ebx + 224]
  pand xmm5, dqword ptr [ebx + 256]
  pxor xmm4, xmm5
  movd ecx, xmm4
  mov eax, edx
  shl eax, 24
  or ecx, eax
  mov eax, $811C9DC5
  crc32 eax, ecx
  crc32 eax, edx
  pop edi
  pop esi
  pop ebx
  ret
@slow:
  mov eax, esi
  mov edx, edi
  pop edi
  pop esi
  pop ebx
  jmp HashUtf8IgnoreCaseSlowAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function EqualsBytesSse2(aLeft, aRight: PByte; aByteLen: NativeInt): Boolean;
{$IFDEF CPUX64}
asm
  // RCX = aLeft, RDX = aRight, R8 = aByteLen (> 0)
  .NOFRAME
  cmp r8, 16
  jb @lt16
  cmp r8, 32
  jbe @le32
@loop32:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  pcmpeqb xmm0, xmm1
  movdqu xmm2, [rcx + 16]
  movdqu xmm3, [rdx + 16]
  pcmpeqb xmm2, xmm3
  pand xmm0, xmm2
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  jne @retFalse
  add rcx, 32
  add rdx, 32
  sub r8, 32
  cmp r8, 32
  ja @loop32
  movdqu xmm0, [rcx + r8 - 32]
  movdqu xmm1, [rdx + r8 - 32]
  pcmpeqb xmm0, xmm1
  movdqu xmm2, [rcx + r8 - 16]
  movdqu xmm3, [rdx + r8 - 16]
  pcmpeqb xmm2, xmm3
  pand xmm0, xmm2
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  sete al
  ret
@le32:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  pcmpeqb xmm0, xmm1
  movdqu xmm2, [rcx + r8 - 16]
  movdqu xmm3, [rdx + r8 - 16]
  pcmpeqb xmm2, xmm3
  pand xmm0, xmm2
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  sete al
  ret
@lt16:
  cmp r8, 8
  jb @lt8
  mov rax, [rcx]
  cmp rax, [rdx]
  jne @retFalse
  mov rax, [rcx + r8 - 8]
  cmp rax, [rdx + r8 - 8]
  sete al
  ret
@lt8:
  cmp r8, 4
  jb @lt4
  mov eax, [rcx]
  cmp eax, [rdx]
  jne @retFalse
  mov eax, [rcx + r8 - 4]
  cmp eax, [rdx + r8 - 4]
  sete al
  ret
@lt4:
  movzx eax, byte ptr [rcx]
  cmp al, byte ptr [rdx]
  jne @retFalse
  mov r9, r8
  shr r9, 1
  movzx eax, byte ptr [rcx + r9]
  cmp al, byte ptr [rdx + r9]
  jne @retFalse
  movzx eax, byte ptr [rcx + r8 - 1]
  cmp al, byte ptr [rdx + r8 - 1]
  sete al
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  // EAX = aLeft, EDX = aRight, ECX = aByteLen (> 0)
  cmp ecx, 16
  jb @lt16
  push ebx
  cmp ecx, 32
  jbe @le32
@loop32:
  movdqu xmm0, [eax]
  movdqu xmm1, [edx]
  pcmpeqb xmm0, xmm1
  movdqu xmm2, [eax + 16]
  movdqu xmm3, [edx + 16]
  pcmpeqb xmm2, xmm3
  pand xmm0, xmm2
  pmovmskb ebx, xmm0
  cmp ebx, $FFFF
  jne @retFalsePop
  add eax, 32
  add edx, 32
  sub ecx, 32
  cmp ecx, 32
  ja @loop32
  movdqu xmm0, [eax + ecx - 32]
  movdqu xmm1, [edx + ecx - 32]
  pcmpeqb xmm0, xmm1
  movdqu xmm2, [eax + ecx - 16]
  movdqu xmm3, [edx + ecx - 16]
  pcmpeqb xmm2, xmm3
  pand xmm0, xmm2
  pmovmskb ebx, xmm0
  cmp ebx, $FFFF
  sete al
  pop ebx
  ret
@le32:
  movdqu xmm0, [eax]
  movdqu xmm1, [edx]
  pcmpeqb xmm0, xmm1
  movdqu xmm2, [eax + ecx - 16]
  movdqu xmm3, [edx + ecx - 16]
  pcmpeqb xmm2, xmm3
  pand xmm0, xmm2
  pmovmskb ebx, xmm0
  cmp ebx, $FFFF
  sete al
  pop ebx
  ret
@retFalsePop:
  pop ebx
  xor eax, eax
  ret
@lt16:
  push ebx
  cmp ecx, 4
  jb @lt4
  cmp ecx, 8
  jb @lt8
  mov ebx, [eax]
  cmp ebx, [edx]
  jne @retFalsePop
  mov ebx, [eax + 4]
  cmp ebx, [edx + 4]
  jne @retFalsePop
  mov ebx, [eax + ecx - 8]
  cmp ebx, [edx + ecx - 8]
  jne @retFalsePop
  mov ebx, [eax + ecx - 4]
  cmp ebx, [edx + ecx - 4]
  sete al
  pop ebx
  ret
@lt8:
  mov ebx, [eax]
  cmp ebx, [edx]
  jne @retFalsePop
  mov ebx, [eax + ecx - 4]
  cmp ebx, [edx + ecx - 4]
  sete al
  pop ebx
  ret
@lt4:
  mov bl, byte ptr [eax]
  cmp bl, byte ptr [edx]
  jne @retFalsePop
  mov bl, byte ptr [eax + ecx - 1]
  cmp bl, byte ptr [edx + ecx - 1]
  jne @retFalsePop
  shr ecx, 1
  mov bl, byte ptr [eax + ecx]
  cmp bl, byte ptr [edx + ecx]
  sete al
  pop ebx
end;
{$ENDIF}

function EqualsBytesAvx2(aLeft, aRight: PByte; aByteLen: NativeInt): Boolean;
{$IFDEF CPUX64}
asm
  // RCX = aLeft, RDX = aRight, R8 = aByteLen (> 0)
  .NOFRAME
  cmp r8, 32
  jb EqualsBytesSse2
  cmp r8, 64
  jbe @le64
@loop64:
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpcmpeqb ymm0, ymm0, ymm1
  vmovdqu ymm2, [rcx + 32]
  vmovdqu ymm3, [rdx + 32]
  vpcmpeqb ymm2, ymm2, ymm3
  vpand ymm0, ymm0, ymm2
  vpmovmskb eax, ymm0
  cmp eax, -1
  jne @retFalse
  add rcx, 64
  add rdx, 64
  sub r8, 64
  cmp r8, 64
  ja @loop64
  vmovdqu ymm0, [rcx + r8 - 64]
  vmovdqu ymm1, [rdx + r8 - 64]
  vpcmpeqb ymm0, ymm0, ymm1
  vmovdqu ymm2, [rcx + r8 - 32]
  vmovdqu ymm3, [rdx + r8 - 32]
  vpcmpeqb ymm2, ymm2, ymm3
  vpand ymm0, ymm0, ymm2
  vpmovmskb eax, ymm0
  vzeroupper
  cmp eax, -1
  sete al
  ret
@le64:
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpcmpeqb ymm0, ymm0, ymm1
  vmovdqu ymm2, [rcx + r8 - 32]
  vmovdqu ymm3, [rdx + r8 - 32]
  vpcmpeqb ymm2, ymm2, ymm3
  vpand ymm0, ymm0, ymm2
  vpmovmskb eax, ymm0
  vzeroupper
  cmp eax, -1
  sete al
  ret
@retFalse:
  vzeroupper
  xor eax, eax
end;
{$ELSE}
asm
  // EAX = aLeft, EDX = aRight, ECX = aByteLen (> 0)
  cmp ecx, 32
  jb EqualsBytesSse2
  push ebx
  cmp ecx, 64
  jbe @le64
@loop64:
  vmovdqu ymm0, [eax]
  vmovdqu ymm1, [edx]
  vpcmpeqb ymm0, ymm0, ymm1
  vmovdqu ymm2, [eax + 32]
  vmovdqu ymm3, [edx + 32]
  vpcmpeqb ymm2, ymm2, ymm3
  vpand ymm0, ymm0, ymm2
  vpmovmskb ebx, ymm0
  cmp ebx, -1
  jne @retFalse
  add eax, 64
  add edx, 64
  sub ecx, 64
  cmp ecx, 64
  ja @loop64
  vmovdqu ymm0, [eax + ecx - 64]
  vmovdqu ymm1, [edx + ecx - 64]
  vpcmpeqb ymm0, ymm0, ymm1
  vmovdqu ymm2, [eax + ecx - 32]
  vmovdqu ymm3, [edx + ecx - 32]
  vpcmpeqb ymm2, ymm2, ymm3
  vpand ymm0, ymm0, ymm2
  vpmovmskb ebx, ymm0
  vzeroupper
  cmp ebx, -1
  sete al
  pop ebx
  ret
@le64:
  vmovdqu ymm0, [eax]
  vmovdqu ymm1, [edx]
  vpcmpeqb ymm0, ymm0, ymm1
  vmovdqu ymm2, [eax + ecx - 32]
  vmovdqu ymm3, [edx + ecx - 32]
  vpcmpeqb ymm2, ymm2, ymm3
  vpand ymm0, ymm0, ymm2
  vpmovmskb ebx, ymm0
  vzeroupper
  cmp ebx, -1
  sete al
  pop ebx
  ret
@retFalse:
  vzeroupper
  pop ebx
  xor eax, eax
end;
{$ENDIF}

function EqualsWideIgnoreCaseSse2(aLeft, aRight: PChar; aCharLen: NativeInt): Boolean;
{$IFDEF CPUX64}
asm
  // RCX = aLeft, RDX = aRight, R8 = aCharLen (> 0)
  .NOFRAME
  mov r11, [rip + gSimdConsts]
  movdqa xmm3, dqword ptr [r11 + 64]   // $7F85
  movdqa xmm4, dqword ptr [r11 + 96]   // $7FE5
  movdqa xmm5, dqword ptr [r11 + 128]  // $0020
  cmp r8, 8
  jb @lt8
@loop8:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  movdqa xmm2, xmm0
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqw xmm0, xmm1
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  jne @checkNonAsciiLoop
  add rcx, 16
  add rdx, 16
  sub r8, 8
  cmp r8, 8
  ja @loop8
  // overlapping final 8 chars
  mov r9, r8
  shl r9, 1
  movdqu xmm0, [rcx + r9 - 16]
  movdqu xmm1, [rdx + r9 - 16]
  movdqa xmm2, xmm0
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqw xmm0, xmm1
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  je @retTrue
  movdqu xmm0, [rcx + r9 - 16]
  movdqu xmm1, [rdx + r9 - 16]
  por xmm0, xmm1
  ptest xmm0, dqword ptr [r11 + 160]
  jz @retFalse
  jmp EqualsWideIgnoreCaseSlow
@checkNonAsciiLoop:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  por xmm0, xmm1
  ptest xmm0, dqword ptr [r11 + 160]
  jz @retFalse
  jmp EqualsWideIgnoreCaseSlow
@lt8:
  cmp r8, 4
  jb EqualsWideIgnoreCaseSlow
  mov r9, r8
  shl r9, 1
  movq xmm0, qword ptr [rcx]
  movq xmm2, qword ptr [rcx + r9 - 8]
  punpcklqdq xmm0, xmm2
  movq xmm1, qword ptr [rdx]
  movq xmm2, qword ptr [rdx + r9 - 8]
  punpcklqdq xmm1, xmm2
  movdqa xmm2, xmm0
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqw xmm0, xmm1
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  je @retTrue
  movq xmm0, qword ptr [rcx]
  movq xmm2, qword ptr [rcx + r9 - 8]
  por xmm0, xmm2
  movq xmm1, qword ptr [rdx]
  por xmm0, xmm1
  movq xmm2, qword ptr [rdx + r9 - 8]
  por xmm0, xmm2
  ptest xmm0, dqword ptr [r11 + 160]
  jz @retFalse
  jmp EqualsWideIgnoreCaseSlow
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  // EAX = aLeft, EDX = aRight, ECX = aCharLen (> 0)
  cmp ecx, 4
  jb EqualsWideIgnoreCaseSlow
  push ebx
  push esi
  mov ebx, [gSimdConsts]
  movdqa xmm3, dqword ptr [ebx + 64]
  movdqa xmm4, dqword ptr [ebx + 96]
  movdqa xmm5, dqword ptr [ebx + 128]
  cmp ecx, 8
  jb @lt8
@loop8:
  movdqu xmm0, [eax]
  movdqu xmm1, [edx]
  movdqa xmm2, xmm0
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqw xmm0, xmm1
  pmovmskb esi, xmm0
  cmp esi, $FFFF
  jne @checkNonAsciiLoop
  add eax, 16
  add edx, 16
  sub ecx, 8
  cmp ecx, 8
  ja @loop8
  mov esi, ecx
  shl esi, 1
  movdqu xmm0, [eax + esi - 16]
  movdqu xmm1, [edx + esi - 16]
  movdqa xmm2, xmm0
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqw xmm0, xmm1
  pmovmskb esi, xmm0
  cmp esi, $FFFF
  je @retTrue
  mov esi, ecx
  shl esi, 1
  movdqu xmm0, [eax + esi - 16]
  movdqu xmm1, [edx + esi - 16]
  por xmm0, xmm1
  ptest xmm0, dqword ptr [ebx + 160]
  jz @retFalse
  pop esi
  pop ebx
  jmp EqualsWideIgnoreCaseSlow
@checkNonAsciiLoop:
  movdqu xmm0, [eax]
  movdqu xmm1, [edx]
  por xmm0, xmm1
  ptest xmm0, dqword ptr [ebx + 160]
  jz @retFalse
  pop esi
  pop ebx
  jmp EqualsWideIgnoreCaseSlow
@lt8:
  mov esi, ecx
  shl esi, 1
  movq xmm0, qword ptr [eax]
  movq xmm2, qword ptr [eax + esi - 8]
  punpcklqdq xmm0, xmm2
  movq xmm1, qword ptr [edx]
  movq xmm2, qword ptr [edx + esi - 8]
  punpcklqdq xmm1, xmm2
  movdqa xmm2, xmm0
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddw xmm2, xmm3
  pcmpgtw xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqw xmm0, xmm1
  pmovmskb esi, xmm0
  cmp esi, $FFFF
  je @retTrue
  mov esi, ecx
  shl esi, 1
  movq xmm0, qword ptr [eax]
  movq xmm2, qword ptr [eax + esi - 8]
  por xmm0, xmm2
  movq xmm1, qword ptr [edx]
  por xmm0, xmm1
  movq xmm2, qword ptr [edx + esi - 8]
  por xmm0, xmm2
  ptest xmm0, dqword ptr [ebx + 160]
  jz @retFalse
  pop esi
  pop ebx
  jmp EqualsWideIgnoreCaseSlow
@retTrue:
  pop esi
  pop ebx
  mov eax, 1
  ret
@retFalse:
  pop esi
  pop ebx
  xor eax, eax
end;
{$ENDIF}

function EqualsWideIgnoreCaseAvx2(aLeft, aRight: PChar; aCharLen: NativeInt): Boolean;
{$IFDEF CPUX64}
asm
  // RCX = aLeft, RDX = aRight, R8 = aCharLen (> 0)
  .NOFRAME
  cmp r8, 16
  jb EqualsWideIgnoreCaseSse2
  mov r11, [rip + gSimdConsts]
  vmovdqa ymm3, [r11 + 64]
  vmovdqa ymm4, [r11 + 96]
  vmovdqa ymm5, [r11 + 128]
@loop16:
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpaddw ymm2, ymm0, ymm3
  vpcmpgtw ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm0, ymm0, ymm2
  vpaddw ymm2, ymm1, ymm3
  vpcmpgtw ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm1, ymm1, ymm2
  vpcmpeqw ymm0, ymm0, ymm1
  vpmovmskb eax, ymm0
  cmp eax, -1
  jne @checkNonAsciiLoop
  add rcx, 32
  add rdx, 32
  sub r8, 16
  cmp r8, 16
  ja @loop16
  mov r9, r8
  shl r9, 1
  vmovdqu ymm0, [rcx + r9 - 32]
  vmovdqu ymm1, [rdx + r9 - 32]
  vpaddw ymm2, ymm0, ymm3
  vpcmpgtw ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm0, ymm0, ymm2
  vpaddw ymm2, ymm1, ymm3
  vpcmpgtw ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm1, ymm1, ymm2
  vpcmpeqw ymm0, ymm0, ymm1
  vpmovmskb eax, ymm0
  cmp eax, -1
  je @retTrue
  vmovdqu ymm0, [rcx + r9 - 32]
  vpor ymm0, ymm0, [rdx + r9 - 32]
  vptest ymm0, [r11 + 160]
  jz @retFalse
  vzeroupper
  jmp EqualsWideIgnoreCaseSlow
@checkNonAsciiLoop:
  vmovdqu ymm0, [rcx]
  vpor ymm0, ymm0, [rdx]
  vptest ymm0, [r11 + 160]
  jz @retFalse
  vzeroupper
  jmp EqualsWideIgnoreCaseSlow
@retTrue:
  vzeroupper
  mov eax, 1
  ret
@retFalse:
  vzeroupper
  xor eax, eax
end;
{$ELSE}
asm
  // EAX = aLeft, EDX = aRight, ECX = aCharLen (> 0)
  cmp ecx, 16
  jb EqualsWideIgnoreCaseSse2
  push ebx
  push esi
  mov ebx, [gSimdConsts]
  vmovdqa ymm3, [ebx + 64]
  vmovdqa ymm4, [ebx + 96]
  vmovdqa ymm5, [ebx + 128]
@loop16:
  vmovdqu ymm0, [eax]
  vmovdqu ymm1, [edx]
  vpaddw ymm2, ymm0, ymm3
  vpcmpgtw ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm0, ymm0, ymm2
  vpaddw ymm2, ymm1, ymm3
  vpcmpgtw ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm1, ymm1, ymm2
  vpcmpeqw ymm0, ymm0, ymm1
  vpmovmskb esi, ymm0
  cmp esi, -1
  jne @checkNonAsciiLoop
  add eax, 32
  add edx, 32
  sub ecx, 16
  cmp ecx, 16
  ja @loop16
  mov esi, ecx
  shl esi, 1
  vmovdqu ymm0, [eax + esi - 32]
  vmovdqu ymm1, [edx + esi - 32]
  vpaddw ymm2, ymm0, ymm3
  vpcmpgtw ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm0, ymm0, ymm2
  vpaddw ymm2, ymm1, ymm3
  vpcmpgtw ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm1, ymm1, ymm2
  vpcmpeqw ymm0, ymm0, ymm1
  vpmovmskb esi, ymm0
  cmp esi, -1
  je @retTrue
  mov esi, ecx
  shl esi, 1
  vmovdqu ymm0, [eax + esi - 32]
  vpor ymm0, ymm0, [edx + esi - 32]
  vptest ymm0, [ebx + 160]
  jz @retFalse
  vzeroupper
  pop esi
  pop ebx
  jmp EqualsWideIgnoreCaseSlow
@checkNonAsciiLoop:
  vmovdqu ymm0, [eax]
  vpor ymm0, ymm0, [edx]
  vptest ymm0, [ebx + 160]
  jz @retFalse
  vzeroupper
  pop esi
  pop ebx
  jmp EqualsWideIgnoreCaseSlow
@retTrue:
  vzeroupper
  pop esi
  pop ebx
  mov eax, 1
  ret
@retFalse:
  vzeroupper
  pop esi
  pop ebx
  xor eax, eax
end;
{$ENDIF}

function EqualsUtf8EqualLenSse2(aLeft, aRight: PByte; aByteLen: NativeInt): Boolean;
{$IFDEF CPUX64}
asm
  // RCX = aLeft, RDX = aRight, R8 = aByteLen (> 0)
  .NOFRAME
  mov r11, [rip + gSimdConsts]
  movdqa xmm3, dqword ptr [r11 + 192]  // $05
  movdqa xmm4, dqword ptr [r11 + 224]  // $65
  movdqa xmm5, dqword ptr [r11 + 256]  // $20
  cmp r8, 16
  jb @lt16
  mov r9, rcx   // save orig Left
  mov r10, rdx  // save orig Right
  mov r11, r8   // save orig TotalLen (r11 no longer needed for consts!)
@loop16:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  movdqa xmm2, xmm0
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqb xmm0, xmm1
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  jne @checkNonAsciiLoop
  add rcx, 16
  add rdx, 16
  sub r8, 16
  cmp r8, 16
  ja @loop16
  movdqu xmm0, [rcx + r8 - 16]
  movdqu xmm1, [rdx + r8 - 16]
  movdqa xmm2, xmm0
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqb xmm0, xmm1
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  je @retTrue
  movdqu xmm0, [rcx + r8 - 16]
  movdqu xmm1, [rdx + r8 - 16]
  por xmm0, xmm1
  pmovmskb eax, xmm0
  test eax, eax
  jz @retFalse
  // Tail mismatch at offset (r11 - 16)
  mov rax, r11
  sub rax, 16
  mov rcx, r9
  mov rdx, r10
  mov r8, r11
  mov r9, rax
  jmp EqualsUtf8IgnoreCaseSlowBackup
@checkNonAsciiLoop:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  por xmm0, xmm1
  pmovmskb eax, xmm0
  test eax, eax
  jz @retFalse
  sub rcx, r9   // offset = curLeft - origLeft
  mov rax, rcx
  mov rcx, r9
  mov rdx, r10
  mov r8, r11
  mov r9, rax
  jmp EqualsUtf8IgnoreCaseSlowBackup
@lt16:
  cmp r8, 8
  jb @slowSmall
  movq xmm0, qword ptr [rcx]
  movq xmm2, qword ptr [rcx + r8 - 8]
  punpcklqdq xmm0, xmm2
  movq xmm1, qword ptr [rdx]
  movq xmm2, qword ptr [rdx + r8 - 8]
  punpcklqdq xmm1, xmm2
  movdqa xmm2, xmm0
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqb xmm0, xmm1
  pmovmskb eax, xmm0
  cmp eax, $FFFF
  je @retTrue
  movq xmm0, qword ptr [rcx]
  movq xmm2, qword ptr [rcx + r8 - 8]
  por xmm0, xmm2
  movq xmm1, qword ptr [rdx]
  por xmm0, xmm1
  movq xmm2, qword ptr [rdx + r8 - 8]
  por xmm0, xmm2
  pmovmskb eax, xmm0
  test eax, eax
  jz @retFalse
@slowSmall:
  mov r9, r8
  jmp EqualsUtf8IgnoreCaseSlowRange
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  // EAX = aLeft, EDX = aRight, ECX = aByteLen (> 0)
  push ebx
  push esi
  push edi
  mov ebx, [gSimdConsts]
  movdqa xmm3, dqword ptr [ebx + 192]
  movdqa xmm4, dqword ptr [ebx + 224]
  movdqa xmm5, dqword ptr [ebx + 256]
  cmp ecx, 16
  jb @lt16
  mov esi, eax   // save orig Left
  mov edi, edx   // save orig Right
  push ecx       // save orig TotalLen on stack
@loop16:
  movdqu xmm0, [eax]
  movdqu xmm1, [edx]
  movdqa xmm2, xmm0
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqb xmm0, xmm1
  pmovmskb ebx, xmm0
  cmp ebx, $FFFF
  jne @checkNonAsciiLoop
  add eax, 16
  add edx, 16
  sub ecx, 16
  cmp ecx, 16
  ja @loop16
  movdqu xmm0, [eax + ecx - 16]
  movdqu xmm1, [edx + ecx - 16]
  movdqa xmm2, xmm0
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqb xmm0, xmm1
  pmovmskb ebx, xmm0
  cmp ebx, $FFFF
  je @retTruePopLen
  movdqu xmm0, [eax + ecx - 16]
  movdqu xmm1, [edx + ecx - 16]
  por xmm0, xmm1
  pmovmskb ebx, xmm0
  test ebx, ebx
  jz @retFalsePopLen
  pop ecx        // orig TotalLen
  lea ebx, [ecx - 16] // offset = TotalLen - 16
  mov eax, esi
  mov edx, edi
  push ebx       // 4th arg aOffset (register cc passes 4th on stack)
  call EqualsUtf8IgnoreCaseSlowBackup
  pop edi
  pop esi
  pop ebx
  ret
@checkNonAsciiLoop:
  movdqu xmm0, [eax]
  movdqu xmm1, [edx]
  por xmm0, xmm1
  pmovmskb ebx, xmm0
  test ebx, ebx
  jz @retFalsePopLen
  mov ebx, eax
  sub ebx, esi   // offset
  pop ecx        // orig TotalLen
  mov eax, esi
  mov edx, edi
  push ebx
  call EqualsUtf8IgnoreCaseSlowBackup
  pop edi
  pop esi
  pop ebx
  ret
@lt16:
  cmp ecx, 8
  jb @slowSmall
  movq xmm0, qword ptr [eax]
  movq xmm2, qword ptr [eax + ecx - 8]
  punpcklqdq xmm0, xmm2
  movq xmm1, qword ptr [edx]
  movq xmm2, qword ptr [edx + ecx - 8]
  punpcklqdq xmm1, xmm2
  movdqa xmm2, xmm0
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm0, xmm2
  movdqa xmm2, xmm1
  paddb xmm2, xmm3
  pcmpgtb xmm2, xmm4
  pand xmm2, xmm5
  pxor xmm1, xmm2
  pcmpeqb xmm0, xmm1
  pmovmskb ebx, xmm0
  cmp ebx, $FFFF
  je @retTrue
  movq xmm0, qword ptr [eax]
  movq xmm2, qword ptr [eax + ecx - 8]
  por xmm0, xmm2
  movq xmm1, qword ptr [edx]
  por xmm0, xmm1
  movq xmm2, qword ptr [edx + ecx - 8]
  por xmm0, xmm2
  pmovmskb ebx, xmm0
  test ebx, ebx
  jz @retFalse
@slowSmall:
  push ecx       // 4th arg aRightLen = aLeftLen
  call EqualsUtf8IgnoreCaseSlowRange
  pop edi
  pop esi
  pop ebx
  ret
@retTruePopLen:
  add esp, 4
@retTrue:
  pop edi
  pop esi
  pop ebx
  mov eax, 1
  ret
@retFalsePopLen:
  add esp, 4
@retFalse:
  pop edi
  pop esi
  pop ebx
  xor eax, eax
end;
{$ENDIF}

function EqualsUtf8EqualLenAvx2(aLeft, aRight: PByte; aByteLen: NativeInt): Boolean;
{$IFDEF CPUX64}
asm
  // RCX = aLeft, RDX = aRight, R8 = aByteLen (> 0)
  .NOFRAME
  cmp r8, 32
  jb EqualsUtf8EqualLenSse2
  mov r11, [rip + gSimdConsts]
  vmovdqa ymm3, [r11 + 192]
  vmovdqa ymm4, [r11 + 224]
  vmovdqa ymm5, [r11 + 256]
  mov r9, rcx
  mov r10, rdx
  mov r11, r8
@loop32:
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpaddb ymm2, ymm0, ymm3
  vpcmpgtb ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm0, ymm0, ymm2
  vpaddb ymm2, ymm1, ymm3
  vpcmpgtb ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm1, ymm1, ymm2
  vpcmpeqb ymm0, ymm0, ymm1
  vpmovmskb eax, ymm0
  cmp eax, -1
  jne @checkNonAsciiLoop
  add rcx, 32
  add rdx, 32
  sub r8, 32
  cmp r8, 32
  ja @loop32
  vmovdqu ymm0, [rcx + r8 - 32]
  vmovdqu ymm1, [rdx + r8 - 32]
  vpaddb ymm2, ymm0, ymm3
  vpcmpgtb ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm0, ymm0, ymm2
  vpaddb ymm2, ymm1, ymm3
  vpcmpgtb ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm1, ymm1, ymm2
  vpcmpeqb ymm0, ymm0, ymm1
  vpmovmskb eax, ymm0
  cmp eax, -1
  je @retTrue
  vmovdqu ymm0, [rcx + r8 - 32]
  vpor ymm0, ymm0, [rdx + r8 - 32]
  vpmovmskb eax, ymm0
  vzeroupper
  test eax, eax
  jz @retFalseNoZero
  mov rax, r11
  sub rax, 32
  mov rcx, r9
  mov rdx, r10
  mov r8, r11
  mov r9, rax
  jmp EqualsUtf8IgnoreCaseSlowBackup
@checkNonAsciiLoop:
  vmovdqu ymm0, [rcx]
  vpor ymm0, ymm0, [rdx]
  vpmovmskb eax, ymm0
  vzeroupper
  test eax, eax
  jz @retFalseNoZero
  sub rcx, r9
  mov rax, rcx
  mov rcx, r9
  mov rdx, r10
  mov r8, r11
  mov r9, rax
  jmp EqualsUtf8IgnoreCaseSlowBackup
@retTrue:
  vzeroupper
  mov eax, 1
  ret
@retFalseNoZero:
  xor eax, eax
end;
{$ELSE}
asm
  // EAX = aLeft, EDX = aRight, ECX = aByteLen (> 0)
  cmp ecx, 32
  jb EqualsUtf8EqualLenSse2
  push ebx
  push esi
  push edi
  mov ebx, [gSimdConsts]
  vmovdqa ymm3, [ebx + 192]
  vmovdqa ymm4, [ebx + 224]
  vmovdqa ymm5, [ebx + 256]
  mov esi, eax
  mov edi, edx
  push ecx
@loop32:
  vmovdqu ymm0, [eax]
  vmovdqu ymm1, [edx]
  vpaddb ymm2, ymm0, ymm3
  vpcmpgtb ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm0, ymm0, ymm2
  vpaddb ymm2, ymm1, ymm3
  vpcmpgtb ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm1, ymm1, ymm2
  vpcmpeqb ymm0, ymm0, ymm1
  vpmovmskb ebx, ymm0
  cmp ebx, -1
  jne @checkNonAsciiLoop
  add eax, 32
  add edx, 32
  sub ecx, 32
  cmp ecx, 32
  ja @loop32
  vmovdqu ymm0, [eax + ecx - 32]
  vmovdqu ymm1, [edx + ecx - 32]
  vpaddb ymm2, ymm0, ymm3
  vpcmpgtb ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm0, ymm0, ymm2
  vpaddb ymm2, ymm1, ymm3
  vpcmpgtb ymm2, ymm2, ymm4
  vpand ymm2, ymm2, ymm5
  vpxor ymm1, ymm1, ymm2
  vpcmpeqb ymm0, ymm0, ymm1
  vpmovmskb ebx, ymm0
  cmp ebx, -1
  je @retTrue
  vmovdqu ymm0, [eax + ecx - 32]
  vpor ymm0, ymm0, [edx + ecx - 32]
  vpmovmskb ebx, ymm0
  vzeroupper
  test ebx, ebx
  jz @retFalseNoZero
  pop ecx
  lea ebx, [ecx - 32]
  mov eax, esi
  mov edx, edi
  push ebx
  call EqualsUtf8IgnoreCaseSlowBackup
  pop edi
  pop esi
  pop ebx
  ret
@checkNonAsciiLoop:
  vmovdqu ymm0, [eax]
  vpor ymm0, ymm0, [edx]
  vpmovmskb ebx, ymm0
  vzeroupper
  test ebx, ebx
  jz @retFalseNoZero
  mov ebx, eax
  sub ebx, esi
  pop ecx
  mov eax, esi
  mov edx, edi
  push ebx
  call EqualsUtf8IgnoreCaseSlowBackup
  pop edi
  pop esi
  pop ebx
  ret
@retTrue:
  vzeroupper
  add esp, 4
  pop edi
  pop esi
  pop ebx
  mov eax, 1
  ret
@retFalseNoZero:
  add esp, 4
  pop edi
  pop esi
  pop ebx
  xor eax, eax
end;
{$ENDIF}
{$ENDIF}

type
  // Dedicated zero-branch singletons eliminate per-call FCaseSensitive checks and wrapper frames.
  TFastOrdinalStringComparer = class(TInterfacedObject, IEqualityComparer<string>)
  public
    function Equals(const aLeft, aRight: string): Boolean; reintroduce;
    function GetHashCode(const aValue: string): Integer; reintroduce;
  end;

  TFastOrdinalIgnoreCaseStringComparer = class(TInterfacedObject, IEqualityComparer<string>)
  public
    function Equals(const aLeft, aRight: string): Boolean; reintroduce;
    function GetHashCode(const aValue: string): Integer; reintroduce;
  end;

  TFastOrdinalUtf8Comparer = class(TInterfacedObject, IEqualityComparer<UTF8String>)
  public
    function Equals(const aLeft, aRight: UTF8String): Boolean; reintroduce;
    function GetHashCode(const aValue: UTF8String): Integer; reintroduce;
  end;

  TFastOrdinalIgnoreCaseUtf8Comparer = class(TInterfacedObject, IEqualityComparer<UTF8String>)
  public
    function Equals(const aLeft, aRight: UTF8String): Boolean; reintroduce;
    function GetHashCode(const aValue: UTF8String): Integer; reintroduce;
  end;

  {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
  TFastOrdinalStringComparerAes = class(TInterfacedObject, IEqualityComparer<string>)
  public
    function Equals(const aLeft, aRight: string): Boolean; reintroduce;
    function GetHashCode(const aValue: string): Integer; reintroduce;
  end;

  TFastOrdinalStringComparerAvx2 = class(TInterfacedObject, IEqualityComparer<string>)
  public
    function Equals(const aLeft, aRight: string): Boolean; reintroduce;
    function GetHashCode(const aValue: string): Integer; reintroduce;
  end;

  TFastOrdinalIgnoreCaseStringComparerAes = class(TInterfacedObject, IEqualityComparer<string>)
  public
    function Equals(const aLeft, aRight: string): Boolean; reintroduce;
    function GetHashCode(const aValue: string): Integer; reintroduce;
  end;

  TFastOrdinalIgnoreCaseStringComparerAvx2 = class(TInterfacedObject, IEqualityComparer<string>)
  public
    function Equals(const aLeft, aRight: string): Boolean; reintroduce;
    function GetHashCode(const aValue: string): Integer; reintroduce;
  end;

  TFastOrdinalUtf8ComparerAes = class(TInterfacedObject, IEqualityComparer<UTF8String>)
  public
    function Equals(const aLeft, aRight: UTF8String): Boolean; reintroduce;
    function GetHashCode(const aValue: UTF8String): Integer; reintroduce;
  end;

  TFastOrdinalUtf8ComparerAvx2 = class(TInterfacedObject, IEqualityComparer<UTF8String>)
  public
    function Equals(const aLeft, aRight: UTF8String): Boolean; reintroduce;
    function GetHashCode(const aValue: UTF8String): Integer; reintroduce;
  end;

  TFastOrdinalIgnoreCaseUtf8ComparerAes = class(TInterfacedObject, IEqualityComparer<UTF8String>)
  public
    function Equals(const aLeft, aRight: UTF8String): Boolean; reintroduce;
    function GetHashCode(const aValue: UTF8String): Integer; reintroduce;
  end;

  TFastOrdinalIgnoreCaseUtf8ComparerAvx2 = class(TInterfacedObject, IEqualityComparer<UTF8String>)
  public
    function Equals(const aLeft, aRight: UTF8String): Boolean; reintroduce;
    function GetHashCode(const aValue: UTF8String): Integer; reintroduce;
  end;
  {$ENDIF}

function TFastOrdinalStringComparer.Equals(const aLeft, aRight: string): Boolean;
begin
  Result := TFastCaseAwareComparer.EqualsOrdinal(aLeft, aRight);
end;

function TFastOrdinalStringComparer.GetHashCode(const aValue: string): Integer;
begin
  Result := TFastCaseAwareComparer.HashOrdinal(aValue);
end;

function TFastOrdinalIgnoreCaseStringComparer.Equals(const aLeft, aRight: string): Boolean;
begin
  Result := TFastCaseAwareComparer.EqualsCaseInsensitive(aLeft, aRight);
end;

function TFastOrdinalIgnoreCaseStringComparer.GetHashCode(const aValue: string): Integer;
begin
  Result := TFastCaseAwareComparer.HashCaseInsensitive(aValue);
end;

function TFastOrdinalUtf8Comparer.Equals(const aLeft, aRight: UTF8String): Boolean;
begin
  Result := TFastCaseAwareComparer.EqualsOrdinalUtf8(aLeft, aRight);
end;

function TFastOrdinalUtf8Comparer.GetHashCode(const aValue: UTF8String): Integer;
begin
  Result := TFastCaseAwareComparer.HashOrdinalUtf8(aValue);
end;

function TFastOrdinalIgnoreCaseUtf8Comparer.Equals(const aLeft, aRight: UTF8String): Boolean;
begin
  Result := TFastCaseAwareComparer.EqualsCaseInsensitiveUtf8(aLeft, aRight);
end;

function TFastOrdinalIgnoreCaseUtf8Comparer.GetHashCode(const aValue: UTF8String): Integer;
begin
  Result := TFastCaseAwareComparer.HashCaseInsensitiveUtf8(aValue);
end;

{$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
function TFastOrdinalStringComparerAes.Equals(const aLeft, aRight: string): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  cmp rdx, r8
  je @retTrue
  test rdx, rdx
  jz @retFalse
  test r8, r8
  jz @retFalse
  mov eax, [rdx - 4]
  cmp eax, [r8 - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  shl eax, 1
  mov rcx, rdx
  mov rdx, r8
  mov r8d, eax
  jmp EqualsBytesSse2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  cmp edx, ecx
  je @retTrue
  test edx, edx
  jz @retFalse
  test ecx, ecx
  jz @retFalse
  mov eax, [edx - 4]
  cmp eax, [ecx - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  shl eax, 1
  xchg eax, edx   // eax = aLeft, edx = byteLen
  xchg edx, ecx   // edx = aRight, ecx = byteLen
  jmp EqualsBytesSse2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ENDIF}

function TFastOrdinalStringComparerAes.GetHashCode(const aValue: string): Integer;
{$IFDEF CPUX64}
asm
  .NOFRAME
  test rdx, rdx
  jz @empty
  mov rcx, rdx
  mov edx, [rdx - 4]
  shl edx, 1
  jmp HashBytesAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  test edx, edx
  jz @empty
  mov eax, edx
  mov edx, [edx - 4]
  shl edx, 1
  jmp HashBytesAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function TFastOrdinalStringComparerAvx2.Equals(const aLeft, aRight: string): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  cmp rdx, r8
  je @retTrue
  test rdx, rdx
  jz @retFalse
  test r8, r8
  jz @retFalse
  mov eax, [rdx - 4]
  cmp eax, [r8 - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  shl eax, 1
  mov rcx, rdx
  mov rdx, r8
  mov r8d, eax
  jmp EqualsBytesAvx2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  cmp edx, ecx
  je @retTrue
  test edx, edx
  jz @retFalse
  test ecx, ecx
  jz @retFalse
  mov eax, [edx - 4]
  cmp eax, [ecx - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  shl eax, 1
  xchg eax, edx
  xchg edx, ecx
  jmp EqualsBytesAvx2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ENDIF}

function TFastOrdinalStringComparerAvx2.GetHashCode(const aValue: string): Integer;
{$IFDEF CPUX64}
asm
  .NOFRAME
  test rdx, rdx
  jz @empty
  mov rcx, rdx
  mov edx, [rdx - 4]
  shl edx, 1
  jmp HashBytesAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  test edx, edx
  jz @empty
  mov eax, edx
  mov edx, [edx - 4]
  shl edx, 1
  jmp HashBytesAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function TFastOrdinalIgnoreCaseStringComparerAes.Equals(const aLeft, aRight: string): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  cmp rdx, r8
  je @retTrue
  test rdx, rdx
  jz @retFalse
  test r8, r8
  jz @retFalse
  mov eax, [rdx - 4]
  cmp eax, [r8 - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  mov rcx, rdx
  mov rdx, r8
  mov r8d, eax
  jmp EqualsWideIgnoreCaseSse2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  cmp edx, ecx
  je @retTrue
  test edx, edx
  jz @retFalse
  test ecx, ecx
  jz @retFalse
  mov eax, [edx - 4]
  cmp eax, [ecx - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  xchg eax, edx
  xchg edx, ecx
  jmp EqualsWideIgnoreCaseSse2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ENDIF}

function TFastOrdinalIgnoreCaseStringComparerAes.GetHashCode(const aValue: string): Integer;
{$IFDEF CPUX64}
asm
  .NOFRAME
  test rdx, rdx
  jz @empty
  mov rcx, rdx
  mov edx, [rdx - 4]
  jmp HashWideIgnoreCaseAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  test edx, edx
  jz @empty
  mov eax, edx
  mov edx, [edx - 4]
  jmp HashWideIgnoreCaseAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function TFastOrdinalIgnoreCaseStringComparerAvx2.Equals(const aLeft, aRight: string): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  cmp rdx, r8
  je @retTrue
  test rdx, rdx
  jz @retFalse
  test r8, r8
  jz @retFalse
  mov eax, [rdx - 4]
  cmp eax, [r8 - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  mov rcx, rdx
  mov rdx, r8
  mov r8d, eax
  jmp EqualsWideIgnoreCaseAvx2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  cmp edx, ecx
  je @retTrue
  test edx, edx
  jz @retFalse
  test ecx, ecx
  jz @retFalse
  mov eax, [edx - 4]
  cmp eax, [ecx - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  xchg eax, edx
  xchg edx, ecx
  jmp EqualsWideIgnoreCaseAvx2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ENDIF}

function TFastOrdinalIgnoreCaseStringComparerAvx2.GetHashCode(const aValue: string): Integer;
{$IFDEF CPUX64}
asm
  .NOFRAME
  test rdx, rdx
  jz @empty
  mov rcx, rdx
  mov edx, [rdx - 4]
  jmp HashWideIgnoreCaseAvx2
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  test edx, edx
  jz @empty
  mov eax, edx
  mov edx, [edx - 4]
  jmp HashWideIgnoreCaseAvx2
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function TFastOrdinalUtf8ComparerAes.Equals(const aLeft, aRight: UTF8String): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  cmp rdx, r8
  je @retTrue
  test rdx, rdx
  jz @retFalse
  test r8, r8
  jz @retFalse
  mov eax, [rdx - 4]
  cmp eax, [r8 - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  mov rcx, rdx
  mov rdx, r8
  mov r8d, eax
  jmp EqualsBytesSse2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  cmp edx, ecx
  je @retTrue
  test edx, edx
  jz @retFalse
  test ecx, ecx
  jz @retFalse
  mov eax, [edx - 4]
  cmp eax, [ecx - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  xchg eax, edx
  xchg edx, ecx
  jmp EqualsBytesSse2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ENDIF}

function TFastOrdinalUtf8ComparerAes.GetHashCode(const aValue: UTF8String): Integer;
{$IFDEF CPUX64}
asm
  .NOFRAME
  test rdx, rdx
  jz @empty
  mov rcx, rdx
  mov edx, [rdx - 4]
  jmp HashBytesAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  test edx, edx
  jz @empty
  mov eax, edx
  mov edx, [edx - 4]
  jmp HashBytesAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function TFastOrdinalUtf8ComparerAvx2.Equals(const aLeft, aRight: UTF8String): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  cmp rdx, r8
  je @retTrue
  test rdx, rdx
  jz @retFalse
  test r8, r8
  jz @retFalse
  mov eax, [rdx - 4]
  cmp eax, [r8 - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  mov rcx, rdx
  mov rdx, r8
  mov r8d, eax
  jmp EqualsBytesAvx2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  cmp edx, ecx
  je @retTrue
  test edx, edx
  jz @retFalse
  test ecx, ecx
  jz @retFalse
  mov eax, [edx - 4]
  cmp eax, [ecx - 4]
  jne @retFalse
  test eax, eax
  jz @retTrue
  xchg eax, edx
  xchg edx, ecx
  jmp EqualsBytesAvx2
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ENDIF}

function TFastOrdinalUtf8ComparerAvx2.GetHashCode(const aValue: UTF8String): Integer;
{$IFDEF CPUX64}
asm
  .NOFRAME
  test rdx, rdx
  jz @empty
  mov rcx, rdx
  mov edx, [rdx - 4]
  jmp HashBytesAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  test edx, edx
  jz @empty
  mov eax, edx
  mov edx, [edx - 4]
  jmp HashBytesAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function TFastOrdinalIgnoreCaseUtf8ComparerAes.Equals(const aLeft, aRight: UTF8String): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  cmp rdx, r8
  je @retTrue
  test rdx, rdx
  jz @retFalse
  test r8, r8
  jz @retFalse
  mov eax, [rdx - 4]
  cmp eax, [r8 - 4]
  jne @diffLen
  test eax, eax
  jz @retTrue
  mov rcx, rdx
  mov rdx, r8
  mov r8d, eax
  jmp EqualsUtf8EqualLenSse2
@diffLen:
  mov rcx, rdx
  mov rdx, r8
  jmp EqualsUtf8IgnoreCaseSlowFull
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  cmp edx, ecx
  je @retTrue
  test edx, edx
  jz @retFalse
  test ecx, ecx
  jz @retFalse
  mov eax, [edx - 4]
  cmp eax, [ecx - 4]
  jne @diffLen
  test eax, eax
  jz @retTrue
  xchg eax, edx
  xchg edx, ecx
  jmp EqualsUtf8EqualLenSse2
@diffLen:
  mov eax, edx
  mov edx, ecx
  jmp EqualsUtf8IgnoreCaseSlowFull
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ENDIF}

function TFastOrdinalIgnoreCaseUtf8ComparerAes.GetHashCode(const aValue: UTF8String): Integer;
{$IFDEF CPUX64}
asm
  .NOFRAME
  test rdx, rdx
  jz @empty
  mov rcx, rdx
  mov edx, [rdx - 4]
  jmp HashUtf8IgnoreCaseAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  test edx, edx
  jz @empty
  mov eax, edx
  mov edx, [edx - 4]
  jmp HashUtf8IgnoreCaseAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}

function TFastOrdinalIgnoreCaseUtf8ComparerAvx2.Equals(const aLeft, aRight: UTF8String): Boolean;
{$IFDEF CPUX64}
asm
  .NOFRAME
  cmp rdx, r8
  je @retTrue
  test rdx, rdx
  jz @retFalse
  test r8, r8
  jz @retFalse
  mov eax, [rdx - 4]
  cmp eax, [r8 - 4]
  jne @diffLen
  test eax, eax
  jz @retTrue
  mov rcx, rdx
  mov rdx, r8
  mov r8d, eax
  jmp EqualsUtf8EqualLenAvx2
@diffLen:
  mov rcx, rdx
  mov rdx, r8
  jmp EqualsUtf8IgnoreCaseSlowFull
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  cmp edx, ecx
  je @retTrue
  test edx, edx
  jz @retFalse
  test ecx, ecx
  jz @retFalse
  mov eax, [edx - 4]
  cmp eax, [ecx - 4]
  jne @diffLen
  test eax, eax
  jz @retTrue
  xchg eax, edx
  xchg edx, ecx
  jmp EqualsUtf8EqualLenAvx2
@diffLen:
  mov eax, edx
  mov edx, ecx
  jmp EqualsUtf8IgnoreCaseSlowFull
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ENDIF}

function TFastOrdinalIgnoreCaseUtf8ComparerAvx2.GetHashCode(const aValue: UTF8String): Integer;
{$IFDEF CPUX64}
asm
  .NOFRAME
  test rdx, rdx
  jz @empty
  mov rcx, rdx
  mov edx, [rdx - 4]
  jmp HashUtf8IgnoreCaseAes
@empty:
  mov eax, $165667B1
end;
{$ELSE}
asm
  test edx, edx
  jz @empty
  mov eax, edx
  mov edx, [edx - 4]
  jmp HashUtf8IgnoreCaseAes
@empty:
  mov eax, $165667B1
end;
{$ENDIF}
{$ENDIF}

class constructor TFastCaseAwareComparer.Create;
var
  i: Integer;
  c: Char;
begin
  for i := 0 to 255 do
  begin
    c := Char(i).ToUpper; //PALOFF we only cast 0..255 here
    FUpperAscii[i] := c;
    FUpperPages[0, i] := Ord(c);
    {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
    gUpperBmp[i] := Ord(c);
    {$ENDIF}
    if (i >= Ord('a')) and (i <= Ord('z')) then
      FUpperByteAscii[i] := Byte(i - 32)
    else
      FUpperByteAscii[i] := Byte(i);
    FUpperPageIdx[i] := -1;
  end;
  FUpperPageIdx[0] := 0;
  FUpperBmpReady := 0;
  {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
  InitSimdConsts;
  DetectFastComparerCpu(gHasAesFast, gHasAvx2);
  if gHasAvx2 then
  begin
    FOrdinalComparer := TFastOrdinalStringComparerAvx2.Create;
    FOrdinalIgnoreCaseComparer := TFastOrdinalIgnoreCaseStringComparerAvx2.Create;
    FOrdinalUtf8Comparer := TFastOrdinalUtf8ComparerAvx2.Create;
    FOrdinalIgnoreCaseUtf8Comparer := TFastOrdinalIgnoreCaseUtf8ComparerAvx2.Create;
  end else if gHasAesFast then
  begin
    FOrdinalComparer := TFastOrdinalStringComparerAes.Create;
    FOrdinalIgnoreCaseComparer := TFastOrdinalIgnoreCaseStringComparerAes.Create;
    FOrdinalUtf8Comparer := TFastOrdinalUtf8ComparerAes.Create;
    FOrdinalIgnoreCaseUtf8Comparer := TFastOrdinalIgnoreCaseUtf8ComparerAes.Create;
  end else begin
    FOrdinalComparer := TFastOrdinalStringComparer.Create;
    FOrdinalIgnoreCaseComparer := TFastOrdinalIgnoreCaseStringComparer.Create;
    FOrdinalUtf8Comparer := TFastOrdinalUtf8Comparer.Create;
    FOrdinalIgnoreCaseUtf8Comparer := TFastOrdinalIgnoreCaseUtf8Comparer.Create;
  end;
  {$ELSE}
  FOrdinalComparer := TFastOrdinalStringComparer.Create;
  FOrdinalIgnoreCaseComparer := TFastOrdinalIgnoreCaseStringComparer.Create;
  FOrdinalUtf8Comparer := TFastOrdinalUtf8Comparer.Create;
  FOrdinalIgnoreCaseUtf8Comparer := TFastOrdinalIgnoreCaseUtf8Comparer.Create;
  {$ENDIF}
end;

class destructor TFastCaseAwareComparer.Destroy;
begin
  FOrdinalUtf8Comparer := nil;
  FOrdinalIgnoreCaseUtf8Comparer := nil;
  FOrdinalComparer := nil;
  FOrdinalIgnoreCaseComparer := nil;
end;

class procedure TFastCaseAwareComparer.EnsureUpperBmpTables;
var
  p, c, lNextPage: Integer;
  lChanged: Boolean;
  ch, lUp: Char;
begin
  if AtomicCmpExchange(FUpperBmpReady, 1, 0) = 0 then
  begin
    // Build compact two-level BMP uppercase table in static BSS (zero heap allocations).
    lNextPage := 1;
    for p := 1 to 255 do
    begin
      lChanged := False;
      for c := 0 to 255 do
      begin
        ch := Char((p shl 8) or c);
        if ch.ToUpper <> ch then
        begin
          lChanged := True;
          Break;
        end;
      end;
      if lChanged then
      begin
        if lNextPage <= High(FUpperPages) then
        begin
          for c := 0 to 255 do
          begin
            lUp := Char((p shl 8) or c).ToUpper;
            FUpperPages[lNextPage, c] := Ord(lUp);
            {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
            gUpperBmp[(p shl 8) or c] := Ord(lUp);
            {$ENDIF}
          end;
          FUpperPageIdx[p] := ShortInt(lNextPage);
          Inc(lNextPage);
        end else begin
          FUpperPageIdx[p] := -2;
          {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
          for c := 0 to 255 do
            gUpperBmp[(p shl 8) or c] := Ord(Char((p shl 8) or c).ToUpper);
          {$ENDIF}
        end;
      end else begin
        FUpperPageIdx[p] := -1;
        {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
        for c := 0 to 255 do
          gUpperBmp[(p shl 8) or c] := Word((p shl 8) or c);
        {$ENDIF}
      end;
    end;
    AtomicExchange(FUpperBmpReady, 2);
  end else begin
    while FUpperBmpReady <> 2 do
      TThread.Yield;
  end;
end;

class function TFastCaseAwareComparer.FoldBmpWordSlow(w: Word): Word;
var
  lPage: ShortInt;
begin
  if FUpperBmpReady <> 2 then
    EnsureUpperBmpTables;
  lPage := FUpperPageIdx[w shr 8];
  if lPage >= 0 then
    Exit(FUpperPages[lPage, w and $FF]);
  if lPage = -1 then
    Exit(w);
  Result := Ord(Char(w).ToUpper);
end;

constructor TFastCaseAwareComparer.Create(aCaseSensitive: Boolean);
begin
  inherited Create;
  FCaseSensitive := aCaseSensitive;
end;

class function TFastCaseAwareComparer.FoldCharValue(aChar: Char): Word;
var
  w: Word;
begin
  w := Word(aChar);
  if w <= 255 then
    Exit(FUpperPages[0, w]);
  Result := FoldBmpWordSlow(w);
end;

class function TFastCaseAwareComparer.FoldWidePairSlow(aPair: Cardinal): Cardinal;
var
  w0, w1: Word;
begin
  w0 := Word(aPair);
  if w0 <= 255 then
    w0 := FUpperPages[0, w0]
  else
    w0 := FoldBmpWordSlow(w0);
  w1 := Word(aPair shr 16);
  if w1 <= 255 then
    w1 := FUpperPages[0, w1]
  else
    w1 := FoldBmpWordSlow(w1);
  Result := Cardinal(w0) or (Cardinal(w1) shl 16);
end;

{$IFDEF CPUX64}
class function TFastCaseAwareComparer.FoldWideQuadSlow(aQuad: UInt64): UInt64;
var
  w0, w1, w2, w3: Word;
begin
  w0 := Word(aQuad);
  if w0 <= 255 then
    w0 := FUpperPages[0, w0]
  else
    w0 := FoldBmpWordSlow(w0);
  w1 := Word(aQuad shr 16);
  if w1 <= 255 then
    w1 := FUpperPages[0, w1]
  else
    w1 := FoldBmpWordSlow(w1);
  w2 := Word(aQuad shr 32);
  if w2 <= 255 then
    w2 := FUpperPages[0, w2]
  else
    w2 := FoldBmpWordSlow(w2);
  w3 := Word(aQuad shr 48);
  if w3 <= 255 then
    w3 := FUpperPages[0, w3]
  else
    w3 := FoldBmpWordSlow(w3);
  Result := UInt64(w0) or (UInt64(w1) shl 16) or (UInt64(w2) shl 32) or (UInt64(w3) shl 48);
end;
{$ENDIF}

class function TFastCaseAwareComparer.HashBytes(const aData: PByte; aLength: NativeInt): Cardinal;
var
  p, lEnd, lLimit: PByte;
  {$IFDEF CPUX64}
  a, b, h, v1, v2, v3, v4: UInt64;
  {$ELSE}
  a, b, h, v1, v2, v3, v4: Cardinal;
  {$ENDIF}
begin
{$IFOPT Q+}
  {$DEFINE FASTCASE_HASHBYTES_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE FASTCASE_HASHBYTES_RPLUS}
  {$R-}
{$ENDIF}
  if (aData = nil) or (aLength = 0) then
    Exit(cHashPrime32_5);

  p := aData;
  {$IFDEF CPUX64}
  if aLength <= 16 then
  begin
    if aLength >= 8 then
    begin
      a := PUInt64(p)^;
      b := PUInt64(p + aLength - 8)^;
    end else if aLength >= 4 then
    begin
      a := PCardinal(p)^;
      b := PCardinal(p + aLength - 4)^;
    end else begin
      a := UInt64(p[0]) or (UInt64(p[aLength shr 1]) shl 8) or (UInt64(p[aLength - 1]) shl 16);
      b := 0;
    end;
    h := (a xor cHashPrime64_1) * (b xor cHashPrime64_2 xor UInt64(aLength));
    h := (h xor (h shr 32)) * cHashPrime64_3;
    Exit(Cardinal(h xor (h shr 32)));
  end;

  if aLength <= 32 then
  begin
    v1 := ((PUInt64(p)^ xor cHashPrime64_1) * cHashPrime64_2) xor ((PUInt64(p + 8)^ xor cHashPrime64_3) * cHashPrime64_4);
    v2 := ((PUInt64(p + aLength - 16)^ xor cHashPrime64_2) * cHashPrime64_3) xor ((PUInt64(p + aLength - 8)^ xor cHashPrime64_4) * cHashPrime64_1);
    h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 + UInt64(aLength);
    h := (h xor (h shr 33)) * cHashPrime64_2;
    Exit(Cardinal(h xor (h shr 29)));
  end;

  if aLength <= 64 then
  begin
    v1 := ((PUInt64(p)^ xor cHashPrime64_1) * cHashPrime64_2) xor ((PUInt64(p + 8)^ xor cHashPrime64_3) * cHashPrime64_4);
    v2 := ((PUInt64(p + 16)^ xor cHashPrime64_2) * cHashPrime64_3) xor ((PUInt64(p + 24)^ xor cHashPrime64_4) * cHashPrime64_1);
    v3 := ((PUInt64(p + aLength - 32)^ xor cHashPrime64_3) * cHashPrime64_4) xor ((PUInt64(p + aLength - 24)^ xor cHashPrime64_1) * cHashPrime64_2);
    v4 := ((PUInt64(p + aLength - 16)^ xor cHashPrime64_4) * cHashPrime64_1) xor ((PUInt64(p + aLength - 8)^ xor cHashPrime64_2) * cHashPrime64_3);
    h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 +
         (v3 xor (v3 shr 33)) * cHashPrime64_2 + (v4 xor (v4 shr 27)) * cHashPrime64_3 + UInt64(aLength);
    h := (h xor (h shr 33)) * cHashPrime64_2;
    Exit(Cardinal(h xor (h shr 29)));
  end;

  v1 := cHashPrime64_1;
  v2 := cHashPrime64_2;
  v3 := cHashPrime64_3;
  v4 := cHashPrime64_4;
  lEnd := p + aLength;
  lLimit := lEnd - 32;
  while p <= lLimit do
  begin
    v1 := (v1 xor PUInt64(p)^) * cHashPrime64_2;
    v2 := (v2 xor PUInt64(p + 8)^) * cHashPrime64_3;
    v3 := (v3 xor PUInt64(p + 16)^) * cHashPrime64_4;
    v4 := (v4 xor PUInt64(p + 24)^) * cHashPrime64_1;
    Inc(p, 32);
  end;
  v1 := (v1 xor PUInt64(lEnd - 32)^) * cHashPrime64_2;
  v2 := (v2 xor PUInt64(lEnd - 24)^) * cHashPrime64_3;
  v3 := (v3 xor PUInt64(lEnd - 16)^) * cHashPrime64_4;
  v4 := (v4 xor PUInt64(lEnd - 8)^) * cHashPrime64_1;
  h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 +
       (v3 xor (v3 shr 33)) * cHashPrime64_2 + (v4 xor (v4 shr 27)) * cHashPrime64_3 + UInt64(aLength);
  h := (h xor (h shr 33)) * cHashPrime64_2;
  Result := Cardinal(h xor (h shr 29));
  {$ELSE}
  if aLength <= 8 then
  begin
    if aLength >= 4 then
    begin
      a := PCardinal(p)^;
      b := PCardinal(p + aLength - 4)^;
    end else begin
      a := Cardinal(p[0]) or (Cardinal(p[aLength shr 1]) shl 8) or (Cardinal(p[aLength - 1]) shl 16);
      b := 0;
    end;
    h := ((a xor cHashPrime32_1) * cHashPrime32_2) xor ((b xor cHashPrime32_3 xor Cardinal(aLength)) * cHashPrime32_4);
    h := (h xor (h shr 15)) * cHashPrime32_2;
    Exit(h xor (h shr 13));
  end;

  if aLength <= 16 then
  begin
    v1 := ((PCardinal(p)^ xor cHashPrime32_1) * cHashPrime32_2) xor ((PCardinal(p + 4)^ xor cHashPrime32_3) * cHashPrime32_4);
    v2 := ((PCardinal(p + aLength - 8)^ xor cHashPrime32_2) * cHashPrime32_3) xor ((PCardinal(p + aLength - 4)^ xor cHashPrime32_4) * cHashPrime32_1);
    h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 + Cardinal(aLength);
    h := (h xor (h shr 16)) * cHashPrime32_2;
    Exit(h xor (h shr 13));
  end;

  if aLength <= 32 then
  begin
    v1 := ((PCardinal(p)^ xor cHashPrime32_1) * cHashPrime32_2) xor ((PCardinal(p + 4)^ xor cHashPrime32_3) * cHashPrime32_4);
    v2 := ((PCardinal(p + 8)^ xor cHashPrime32_2) * cHashPrime32_3) xor ((PCardinal(p + 12)^ xor cHashPrime32_4) * cHashPrime32_1);
    v3 := ((PCardinal(p + aLength - 16)^ xor cHashPrime32_3) * cHashPrime32_4) xor ((PCardinal(p + aLength - 12)^ xor cHashPrime32_1) * cHashPrime32_2);
    v4 := ((PCardinal(p + aLength - 8)^ xor cHashPrime32_4) * cHashPrime32_1) xor ((PCardinal(p + aLength - 4)^ xor cHashPrime32_2) * cHashPrime32_3);
    h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 +
         (v3 xor (v3 shr 17)) * cHashPrime32_2 + (v4 xor (v4 shr 11)) * cHashPrime32_3 + Cardinal(aLength);
    h := (h xor (h shr 16)) * cHashPrime32_2;
    Exit(h xor (h shr 13));
  end;

  v1 := cHashPrime32_1;
  v2 := cHashPrime32_2;
  v3 := cHashPrime32_3;
  v4 := cHashPrime32_4;
  lEnd := p + aLength;
  lLimit := lEnd - 16;
  while p <= lLimit do
  begin
    v1 := (v1 xor PCardinal(p)^) * cHashPrime32_2;
    v2 := (v2 xor PCardinal(p + 4)^) * cHashPrime32_3;
    v3 := (v3 xor PCardinal(p + 8)^) * cHashPrime32_4;
    v4 := (v4 xor PCardinal(p + 12)^) * cHashPrime32_1;
    Inc(p, 16);
  end;
  v1 := (v1 xor PCardinal(lEnd - 16)^) * cHashPrime32_2;
  v2 := (v2 xor PCardinal(lEnd - 12)^) * cHashPrime32_3;
  v3 := (v3 xor PCardinal(lEnd - 8)^) * cHashPrime32_4;
  v4 := (v4 xor PCardinal(lEnd - 4)^) * cHashPrime32_1;
  h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 +
       (v3 xor (v3 shr 17)) * cHashPrime32_2 + (v4 xor (v4 shr 11)) * cHashPrime32_3 + Cardinal(aLength);
  h := (h xor (h shr 16)) * cHashPrime32_2;
  Result := h xor (h shr 13);
  {$ENDIF}
{$IFDEF FASTCASE_HASHBYTES_RPLUS}
  {$UNDEF FASTCASE_HASHBYTES_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF FASTCASE_HASHBYTES_QPLUS}
  {$UNDEF FASTCASE_HASHBYTES_QPLUS}
  {$Q+}
{$ENDIF}
end;

class function TFastCaseAwareComparer.HashOrdinal(const aValue: string): Integer;
var
  lByteLen: NativeInt;
begin
  lByteLen := NativeInt(Length(aValue)) * SizeOf(Char);
  if lByteLen = 0 then
    Exit(Integer(cHashPrime32_5));
  Result := Integer(HashBytes(PByte(PChar(aValue)), lByteLen));
end;

class function TFastCaseAwareComparer.HashCaseInsensitive(const aValue: string): Integer;
var
  lLen: NativeInt;
  p, lEnd, lLimit: PChar;
  {$IFDEF CPUX64}
  x0, x1, x2, x3, x4, x5, x6, x7, m, h, v1, v2, v3, v4: UInt64;
  {$ELSE}
  x0, x1, x2, x3, x4, x5, x6, x7, m, h, v1, v2, v3, v4: Cardinal;
  {$ENDIF}
begin
{$IFOPT Q+}
  {$DEFINE FASTCASE_HASHCI_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE FASTCASE_HASHCI_RPLUS}
  {$R-}
{$ENDIF}
  lLen := Length(aValue);
  if lLen = 0 then
    Exit(Integer(cHashPrime32_5));
  p := PChar(aValue);

  {$IFDEF CPUX64}
  if lLen <= 8 then
  begin
    if lLen >= 4 then
    begin
      x0 := PUInt64(p)^;
      x1 := PUInt64(p + lLen - 4)^;
      if ((x0 or x1) and cSwarWideHigh) = 0 then
      begin
        m := ((x0 + cSwarWideAdd1) and not (x0 + cSwarWideAdd2)) and cSwarWideMask;
        x0 := x0 xor (m shr 2);
        m := ((x1 + cSwarWideAdd1) and not (x1 + cSwarWideAdd2)) and cSwarWideMask;
        x1 := x1 xor (m shr 2);
      end else begin
        if (x0 and cSwarWideHigh) = 0 then
        begin
          m := ((x0 + cSwarWideAdd1) and not (x0 + cSwarWideAdd2)) and cSwarWideMask;
          x0 := x0 xor (m shr 2);
        end else
          x0 := FoldWideQuadSlow(x0);
        if (x1 and cSwarWideHigh) = 0 then
        begin
          m := ((x1 + cSwarWideAdd1) and not (x1 + cSwarWideAdd2)) and cSwarWideMask;
          x1 := x1 xor (m shr 2);
        end else
          x1 := FoldWideQuadSlow(x1);
      end;
    end else if lLen >= 2 then
    begin
      x0 := PCardinal(p)^;
      if (x0 and $FF80FF80) = 0 then
        x0 := x0 xor ((((x0 + $001F001F) and not (x0 + $00050005)) and $00800080) shr 2)
      else
        x0 := FoldWidePairSlow(Cardinal(x0));
      x1 := PCardinal(p + lLen - 2)^;
      if (x1 and $FF80FF80) = 0 then
        x1 := x1 xor ((((x1 + $001F001F) and not (x1 + $00050005)) and $00800080) shr 2)
      else
        x1 := FoldWidePairSlow(Cardinal(x1));
    end else begin
      x0 := FoldCharValue(p^);
      x1 := 0;
    end;
    h := (x0 xor cHashPrime64_1) * (x1 xor cHashPrime64_2 xor UInt64(lLen));
    h := (h xor (h shr 32)) * cHashPrime64_3;
    Exit(Integer(h xor (h shr 32)));
  end;

  if lLen <= 16 then
  begin
    x0 := PUInt64(p)^;
    x1 := PUInt64(p + 4)^;
    x2 := PUInt64(p + lLen - 8)^;
    x3 := PUInt64(p + lLen - 4)^;
    if ((x0 or x1 or x2 or x3) and cSwarWideHigh) = 0 then
    begin
      x0 := x0 xor ((((x0 + cSwarWideAdd1) and not (x0 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x1 := x1 xor ((((x1 + cSwarWideAdd1) and not (x1 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x2 := x2 xor ((((x2 + cSwarWideAdd1) and not (x2 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x3 := x3 xor ((((x3 + cSwarWideAdd1) and not (x3 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
    end else begin
      x0 := FoldWideQuadSlow(x0);
      x1 := FoldWideQuadSlow(x1);
      x2 := FoldWideQuadSlow(x2);
      x3 := FoldWideQuadSlow(x3);
    end;
    v1 := ((x0 xor cHashPrime64_1) * cHashPrime64_2) xor ((x1 xor cHashPrime64_3) * cHashPrime64_4);
    v2 := ((x2 xor cHashPrime64_2) * cHashPrime64_3) xor ((x3 xor cHashPrime64_4) * cHashPrime64_1);
    h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 + UInt64(lLen);
    h := (h xor (h shr 33)) * cHashPrime64_2;
    Exit(Integer(h xor (h shr 29)));
  end;

  if lLen <= 32 then
  begin
    x0 := PUInt64(p)^;
    x1 := PUInt64(p + 4)^;
    x2 := PUInt64(p + 8)^;
    x3 := PUInt64(p + 12)^;
    x4 := PUInt64(p + lLen - 16)^;
    x5 := PUInt64(p + lLen - 12)^;
    x6 := PUInt64(p + lLen - 8)^;
    x7 := PUInt64(p + lLen - 4)^;
    if ((x0 or x1 or x2 or x3 or x4 or x5 or x6 or x7) and cSwarWideHigh) = 0 then
    begin
      x0 := x0 xor ((((x0 + cSwarWideAdd1) and not (x0 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x1 := x1 xor ((((x1 + cSwarWideAdd1) and not (x1 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x2 := x2 xor ((((x2 + cSwarWideAdd1) and not (x2 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x3 := x3 xor ((((x3 + cSwarWideAdd1) and not (x3 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x4 := x4 xor ((((x4 + cSwarWideAdd1) and not (x4 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x5 := x5 xor ((((x5 + cSwarWideAdd1) and not (x5 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x6 := x6 xor ((((x6 + cSwarWideAdd1) and not (x6 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x7 := x7 xor ((((x7 + cSwarWideAdd1) and not (x7 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
    end else begin
      x0 := FoldWideQuadSlow(x0);
      x1 := FoldWideQuadSlow(x1);
      x2 := FoldWideQuadSlow(x2);
      x3 := FoldWideQuadSlow(x3);
      x4 := FoldWideQuadSlow(x4);
      x5 := FoldWideQuadSlow(x5);
      x6 := FoldWideQuadSlow(x6);
      x7 := FoldWideQuadSlow(x7);
    end;
    v1 := ((x0 xor cHashPrime64_1) * cHashPrime64_2) xor ((x1 xor cHashPrime64_3) * cHashPrime64_4);
    v2 := ((x2 xor cHashPrime64_2) * cHashPrime64_3) xor ((x3 xor cHashPrime64_4) * cHashPrime64_1);
    v3 := ((x4 xor cHashPrime64_3) * cHashPrime64_4) xor ((x5 xor cHashPrime64_1) * cHashPrime64_2);
    v4 := ((x6 xor cHashPrime64_4) * cHashPrime64_1) xor ((x7 xor cHashPrime64_2) * cHashPrime64_3);
    h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 +
         (v3 xor (v3 shr 33)) * cHashPrime64_2 + (v4 xor (v4 shr 27)) * cHashPrime64_3 + UInt64(lLen);
    h := (h xor (h shr 33)) * cHashPrime64_2;
    Exit(Integer(h xor (h shr 29)));
  end;

  v1 := cHashPrime64_1;
  v2 := cHashPrime64_2;
  v3 := cHashPrime64_3;
  v4 := cHashPrime64_4;
  lEnd := p + lLen;
  lLimit := lEnd - 16;
  while p <= lLimit do
  begin
    x0 := PUInt64(p)^;
    x1 := PUInt64(p + 4)^;
    x2 := PUInt64(p + 8)^;
    x3 := PUInt64(p + 12)^;
    if ((x0 or x1 or x2 or x3) and cSwarWideHigh) = 0 then
    begin
      x0 := x0 xor ((((x0 + cSwarWideAdd1) and not (x0 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x1 := x1 xor ((((x1 + cSwarWideAdd1) and not (x1 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x2 := x2 xor ((((x2 + cSwarWideAdd1) and not (x2 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
      x3 := x3 xor ((((x3 + cSwarWideAdd1) and not (x3 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
    end else begin
      x0 := FoldWideQuadSlow(x0);
      x1 := FoldWideQuadSlow(x1);
      x2 := FoldWideQuadSlow(x2);
      x3 := FoldWideQuadSlow(x3);
    end;
    v1 := (v1 xor x0) * cHashPrime64_2;
    v2 := (v2 xor x1) * cHashPrime64_3;
    v3 := (v3 xor x2) * cHashPrime64_4;
    v4 := (v4 xor x3) * cHashPrime64_1;
    Inc(p, 16);
  end;
  x0 := PUInt64(lEnd - 16)^;
  x1 := PUInt64(lEnd - 12)^;
  x2 := PUInt64(lEnd - 8)^;
  x3 := PUInt64(lEnd - 4)^;
  if ((x0 or x1 or x2 or x3) and cSwarWideHigh) = 0 then
  begin
    x0 := x0 xor ((((x0 + cSwarWideAdd1) and not (x0 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
    x1 := x1 xor ((((x1 + cSwarWideAdd1) and not (x1 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
    x2 := x2 xor ((((x2 + cSwarWideAdd1) and not (x2 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
    x3 := x3 xor ((((x3 + cSwarWideAdd1) and not (x3 + cSwarWideAdd2)) and cSwarWideMask) shr 2);
  end else begin
    x0 := FoldWideQuadSlow(x0);
    x1 := FoldWideQuadSlow(x1);
    x2 := FoldWideQuadSlow(x2);
    x3 := FoldWideQuadSlow(x3);
  end;
  v1 := (v1 xor x0) * cHashPrime64_2;
  v2 := (v2 xor x1) * cHashPrime64_3;
  v3 := (v3 xor x2) * cHashPrime64_4;
  v4 := (v4 xor x3) * cHashPrime64_1;
  h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 +
       (v3 xor (v3 shr 33)) * cHashPrime64_2 + (v4 xor (v4 shr 27)) * cHashPrime64_3 + UInt64(lLen);
  h := (h xor (h shr 33)) * cHashPrime64_2;
  Result := Integer(h xor (h shr 29));
  {$ELSE}
  if lLen <= 4 then
  begin
    if lLen >= 2 then
    begin
      x0 := PCardinal(p)^;
      x1 := PCardinal(p + lLen - 2)^;
      if ((x0 or x1) and $FF80FF80) = 0 then
      begin
        m := ((x0 + $001F001F) and not (x0 + $00050005)) and $00800080;
        x0 := x0 xor (m shr 2);
        m := ((x1 + $001F001F) and not (x1 + $00050005)) and $00800080;
        x1 := x1 xor (m shr 2);
      end else begin
        x0 := FoldWidePairSlow(x0);
        x1 := FoldWidePairSlow(x1);
      end;
    end else begin
      x0 := FoldCharValue(p^);
      x1 := 0;
    end;
    h := ((x0 xor cHashPrime32_1) * cHashPrime32_2) xor ((x1 xor cHashPrime32_3 xor Cardinal(lLen)) * cHashPrime32_4);
    h := (h xor (h shr 15)) * cHashPrime32_2;
    Exit(Integer(h xor (h shr 13)));
  end;

  if lLen <= 8 then
  begin
    x0 := PCardinal(p)^;
    x1 := PCardinal(p + 2)^;
    x2 := PCardinal(p + lLen - 4)^;
    x3 := PCardinal(p + lLen - 2)^;
    if ((x0 or x1 or x2 or x3) and $FF80FF80) = 0 then
    begin
      x0 := x0 xor ((((x0 + $001F001F) and not (x0 + $00050005)) and $00800080) shr 2);
      x1 := x1 xor ((((x1 + $001F001F) and not (x1 + $00050005)) and $00800080) shr 2);
      x2 := x2 xor ((((x2 + $001F001F) and not (x2 + $00050005)) and $00800080) shr 2);
      x3 := x3 xor ((((x3 + $001F001F) and not (x3 + $00050005)) and $00800080) shr 2);
    end else begin
      x0 := FoldWidePairSlow(x0);
      x1 := FoldWidePairSlow(x1);
      x2 := FoldWidePairSlow(x2);
      x3 := FoldWidePairSlow(x3);
    end;
    v1 := ((x0 xor cHashPrime32_1) * cHashPrime32_2) xor ((x1 xor cHashPrime32_3) * cHashPrime32_4);
    v2 := ((x2 xor cHashPrime32_2) * cHashPrime32_3) xor ((x3 xor cHashPrime32_4) * cHashPrime32_1);
    h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 + Cardinal(lLen);
    h := (h xor (h shr 16)) * cHashPrime32_2;
    Exit(Integer(h xor (h shr 13)));
  end;

  if lLen <= 16 then
  begin
    x0 := PCardinal(p)^;
    x1 := PCardinal(p + 2)^;
    x2 := PCardinal(p + 4)^;
    x3 := PCardinal(p + 6)^;
    x4 := PCardinal(p + lLen - 8)^;
    x5 := PCardinal(p + lLen - 6)^;
    x6 := PCardinal(p + lLen - 4)^;
    x7 := PCardinal(p + lLen - 2)^;
    if ((x0 or x1 or x2 or x3 or x4 or x5 or x6 or x7) and $FF80FF80) = 0 then
    begin
      x0 := x0 xor ((((x0 + $001F001F) and not (x0 + $00050005)) and $00800080) shr 2);
      x1 := x1 xor ((((x1 + $001F001F) and not (x1 + $00050005)) and $00800080) shr 2);
      x2 := x2 xor ((((x2 + $001F001F) and not (x2 + $00050005)) and $00800080) shr 2);
      x3 := x3 xor ((((x3 + $001F001F) and not (x3 + $00050005)) and $00800080) shr 2);
      x4 := x4 xor ((((x4 + $001F001F) and not (x4 + $00050005)) and $00800080) shr 2);
      x5 := x5 xor ((((x5 + $001F001F) and not (x5 + $00050005)) and $00800080) shr 2);
      x6 := x6 xor ((((x6 + $001F001F) and not (x6 + $00050005)) and $00800080) shr 2);
      x7 := x7 xor ((((x7 + $001F001F) and not (x7 + $00050005)) and $00800080) shr 2);
    end else begin
      x0 := FoldWidePairSlow(x0);
      x1 := FoldWidePairSlow(x1);
      x2 := FoldWidePairSlow(x2);
      x3 := FoldWidePairSlow(x3);
      x4 := FoldWidePairSlow(x4);
      x5 := FoldWidePairSlow(x5);
      x6 := FoldWidePairSlow(x6);
      x7 := FoldWidePairSlow(x7);
    end;
    v1 := ((x0 xor cHashPrime32_1) * cHashPrime32_2) xor ((x1 xor cHashPrime32_3) * cHashPrime32_4);
    v2 := ((x2 xor cHashPrime32_2) * cHashPrime32_3) xor ((x3 xor cHashPrime32_4) * cHashPrime32_1);
    v3 := ((x4 xor cHashPrime32_3) * cHashPrime32_4) xor ((x5 xor cHashPrime32_1) * cHashPrime32_2);
    v4 := ((x6 xor cHashPrime32_4) * cHashPrime32_1) xor ((x7 xor cHashPrime32_2) * cHashPrime32_3);
    h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 +
         (v3 xor (v3 shr 17)) * cHashPrime32_2 + (v4 xor (v4 shr 11)) * cHashPrime32_3 + Cardinal(lLen);
    h := (h xor (h shr 16)) * cHashPrime32_2;
    Exit(Integer(h xor (h shr 13)));
  end;

  v1 := cHashPrime32_1;
  v2 := cHashPrime32_2;
  v3 := cHashPrime32_3;
  v4 := cHashPrime32_4;
  lEnd := p + lLen;
  lLimit := lEnd - 8;
  while p <= lLimit do
  begin
    x0 := PCardinal(p)^;
    x1 := PCardinal(p + 2)^;
    x2 := PCardinal(p + 4)^;
    x3 := PCardinal(p + 6)^;
    if ((x0 or x1 or x2 or x3) and $FF80FF80) = 0 then
    begin
      x0 := x0 xor ((((x0 + $001F001F) and not (x0 + $00050005)) and $00800080) shr 2);
      x1 := x1 xor ((((x1 + $001F001F) and not (x1 + $00050005)) and $00800080) shr 2);
      x2 := x2 xor ((((x2 + $001F001F) and not (x2 + $00050005)) and $00800080) shr 2);
      x3 := x3 xor ((((x3 + $001F001F) and not (x3 + $00050005)) and $00800080) shr 2);
    end else begin
      x0 := FoldWidePairSlow(x0);
      x1 := FoldWidePairSlow(x1);
      x2 := FoldWidePairSlow(x2);
      x3 := FoldWidePairSlow(x3);
    end;
    v1 := (v1 xor x0) * cHashPrime32_2;
    v2 := (v2 xor x1) * cHashPrime32_3;
    v3 := (v3 xor x2) * cHashPrime32_4;
    v4 := (v4 xor x3) * cHashPrime32_1;
    Inc(p, 8);
  end;
  x0 := PCardinal(lEnd - 8)^;
  x1 := PCardinal(lEnd - 6)^;
  x2 := PCardinal(lEnd - 4)^;
  x3 := PCardinal(lEnd - 2)^;
  if ((x0 or x1 or x2 or x3) and $FF80FF80) = 0 then
  begin
    x0 := x0 xor ((((x0 + $001F001F) and not (x0 + $00050005)) and $00800080) shr 2);
    x1 := x1 xor ((((x1 + $001F001F) and not (x1 + $00050005)) and $00800080) shr 2);
    x2 := x2 xor ((((x2 + $001F001F) and not (x2 + $00050005)) and $00800080) shr 2);
    x3 := x3 xor ((((x3 + $001F001F) and not (x3 + $00050005)) and $00800080) shr 2);
  end else begin
    x0 := FoldWidePairSlow(x0);
    x1 := FoldWidePairSlow(x1);
    x2 := FoldWidePairSlow(x2);
    x3 := FoldWidePairSlow(x3);
  end;
  v1 := (v1 xor x0) * cHashPrime32_2;
  v2 := (v2 xor x1) * cHashPrime32_3;
  v3 := (v3 xor x2) * cHashPrime32_4;
  v4 := (v4 xor x3) * cHashPrime32_1;
  h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 +
       (v3 xor (v3 shr 17)) * cHashPrime32_2 + (v4 xor (v4 shr 11)) * cHashPrime32_3 + Cardinal(lLen);
  h := (h xor (h shr 16)) * cHashPrime32_2;
  Result := Integer(h xor (h shr 13));
  {$ENDIF}
{$IFDEF FASTCASE_HASHCI_RPLUS}
  {$UNDEF FASTCASE_HASHCI_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF FASTCASE_HASHCI_QPLUS}
  {$UNDEF FASTCASE_HASHCI_QPLUS}
  {$Q+}
{$ENDIF}
end;

class function TFastCaseAwareComparer.EqualsOrdinal(const aLeft, aRight: string): Boolean;
var
  lLen: NativeInt;
  lLeftPtr, lRightPtr, lEndPtr: PChar;
begin
  if Pointer(aLeft) = Pointer(aRight) then
    Exit(True);
  lLen := Length(aLeft);
  if lLen <> Length(aRight) then
    Exit(False);
  if lLen = 0 then
    Exit(True);
  lLeftPtr := PChar(aLeft);
  lRightPtr := PChar(aRight);
  {$IFDEF CPUX64}
  if lLen <= 16 then
  begin
    if lLen >= 4 then
    begin
      if PUInt64(lLeftPtr)^ <> PUInt64(lRightPtr)^ then
        Exit(False);
      if lLen > 8 then
      begin
        if PUInt64(lLeftPtr + 4)^ <> PUInt64(lRightPtr + 4)^ then
          Exit(False);
        if (lLen > 12) and (PUInt64(lLeftPtr + 8)^ <> PUInt64(lRightPtr + 8)^) then
          Exit(False);
      end;
      Exit(PUInt64(lLeftPtr + lLen - 4)^ = PUInt64(lRightPtr + lLen - 4)^);
    end;
    if lLen >= 2 then
      Exit((PCardinal(lLeftPtr)^ = PCardinal(lRightPtr)^) and
           (PCardinal(lLeftPtr + lLen - 2)^ = PCardinal(lRightPtr + lLen - 2)^));
    Exit(lLeftPtr^ = lRightPtr^);
  end;
  lEndPtr := lLeftPtr + lLen;
  while NativeInt(lEndPtr - lLeftPtr) >= 4 do
  begin
    if PUInt64(lLeftPtr)^ <> PUInt64(lRightPtr)^ then
      Exit(False);
    Inc(lLeftPtr, 4);
    Inc(lRightPtr, 4);
  end;
  Result := PUInt64(lEndPtr - 4)^ = PUInt64(PChar(aRight) + lLen - 4)^;
  {$ELSE}
  if lLen <= 8 then
  begin
    if lLen >= 2 then
    begin
      if PCardinal(lLeftPtr)^ <> PCardinal(lRightPtr)^ then
        Exit(False);
      if lLen > 4 then
      begin
        if PCardinal(lLeftPtr + 2)^ <> PCardinal(lRightPtr + 2)^ then
          Exit(False);
        if (lLen > 6) and (PCardinal(lLeftPtr + 4)^ <> PCardinal(lRightPtr + 4)^) then
          Exit(False);
      end;
      Exit(PCardinal(lLeftPtr + lLen - 2)^ = PCardinal(lRightPtr + lLen - 2)^);
    end;
    Exit(lLeftPtr^ = lRightPtr^);
  end;
  lEndPtr := lLeftPtr + lLen;
  while NativeInt(lEndPtr - lLeftPtr) >= 2 do
  begin
    if PCardinal(lLeftPtr)^ <> PCardinal(lRightPtr)^ then
      Exit(False);
    Inc(lLeftPtr, 2);
    Inc(lRightPtr, 2);
  end;
  Result := PCardinal(lEndPtr - 2)^ = PCardinal(PChar(aRight) + lLen - 2)^;
  {$ENDIF}
end;

class function TFastCaseAwareComparer.EqualsCaseInsensitive(const aLeft, aRight: string): Boolean;
var
  lLen: NativeInt;
  lLeftPtr, lRightPtr, lEndPtr: PChar;
  {$IFDEF CPUX64}
  a, b, m: UInt64;
  {$ELSE}
  a, b, m: Cardinal;
  {$ENDIF}
begin
  if Pointer(aLeft) = Pointer(aRight) then
    Exit(True);
  lLen := Length(aLeft);
  if lLen <> Length(aRight) then
    Exit(False);
  if lLen = 0 then
    Exit(True);

  lLeftPtr := PChar(aLeft);
  lRightPtr := PChar(aRight);
  lEndPtr := lLeftPtr + lLen;

{$IFOPT Q+}
  {$DEFINE FASTCASE_EQUALS_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE FASTCASE_EQUALS_RPLUS}
  {$R-}
{$ENDIF}
  {$IFDEF CPUX64}
  while NativeInt(lEndPtr - lLeftPtr) >= 4 do
  begin
    a := PUInt64(lLeftPtr)^;
    b := PUInt64(lRightPtr)^;
    if a <> b then
    begin
      if ((a or b) and cSwarWideHigh) = 0 then
      begin
        if ((a xor b) and cSwarWideBit5) <> 0 then
          Exit(False);
        m := ((a + cSwarWideAdd1) and not (a + cSwarWideAdd2)) and cSwarWideMask;
        a := a xor (m shr 2);
        m := ((b + cSwarWideAdd1) and not (b + cSwarWideAdd2)) and cSwarWideMask;
        b := b xor (m shr 2);
        if a <> b then
          Exit(False);
      end else begin
        if FoldWideQuadSlow(a) <> FoldWideQuadSlow(b) then
          Exit(False);
      end;
    end;
    Inc(lLeftPtr, 4);
    Inc(lRightPtr, 4);
  end;
  if lLeftPtr < lEndPtr then
  begin
    if lLen >= 4 then
    begin
      a := PUInt64(lEndPtr - 4)^;
      b := PUInt64(PChar(aRight) + lLen - 4)^;
      if a <> b then
      begin
        if ((a or b) and cSwarWideHigh) = 0 then
        begin
          if ((a xor b) and cSwarWideBit5) <> 0 then
            Exit(False);
          a := a xor ((((a + cSwarWideAdd1) and not (a + cSwarWideAdd2)) and cSwarWideMask) shr 2);
          b := b xor ((((b + cSwarWideAdd1) and not (b + cSwarWideAdd2)) and cSwarWideMask) shr 2);
          Exit(a = b);
        end;
        Exit(FoldWideQuadSlow(a) = FoldWideQuadSlow(b));
      end;
      Exit(True);
    end;
    while lLeftPtr < lEndPtr do
    begin
      if (lLeftPtr^ <> lRightPtr^) and (FoldCharValue(lLeftPtr^) <> FoldCharValue(lRightPtr^)) then
        Exit(False);
      Inc(lLeftPtr);
      Inc(lRightPtr);
    end;
  end;
  {$ELSE}
  while NativeInt(lEndPtr - lLeftPtr) >= 2 do
  begin
    a := PCardinal(lLeftPtr)^;
    b := PCardinal(lRightPtr)^;
    if a <> b then
    begin
      if ((a or b) and $FF80FF80) = 0 then
      begin
        if ((a xor b) and $FFDFFFDF) <> 0 then
          Exit(False);
        m := ((a + $001F001F) and not (a + $00050005)) and $00800080;
        a := a xor (m shr 2);
        m := ((b + $001F001F) and not (b + $00050005)) and $00800080;
        b := b xor (m shr 2);
        if a <> b then
          Exit(False);
      end else begin
        if FoldWidePairSlow(a) <> FoldWidePairSlow(b) then
          Exit(False);
      end;
    end;
    Inc(lLeftPtr, 2);
    Inc(lRightPtr, 2);
  end;
  if lLeftPtr < lEndPtr then
    if (lLeftPtr^ <> lRightPtr^) and (FoldCharValue(lLeftPtr^) <> FoldCharValue(lRightPtr^)) then
      Exit(False);
  {$ENDIF}
{$IFDEF FASTCASE_EQUALS_RPLUS}
  {$UNDEF FASTCASE_EQUALS_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF FASTCASE_EQUALS_QPLUS}
  {$UNDEF FASTCASE_EQUALS_QPLUS}
  {$Q+}
{$ENDIF}
  Result := True;
end;

function TFastCaseAwareComparer.Equals(const aLeft, aRight: string): Boolean;
begin
  if FCaseSensitive then
  begin
    {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
    if gHasAesFast then
      Exit(FOrdinalComparer.Equals(aLeft, aRight));
    {$ENDIF}
    Exit(EqualsOrdinal(aLeft, aRight));
  end;
  {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
  if gHasAesFast then
    Exit(FOrdinalIgnoreCaseComparer.Equals(aLeft, aRight));
  {$ENDIF}
  Result := EqualsCaseInsensitive(aLeft, aRight);
end;

function TFastCaseAwareComparer.GetHashCode(const aValue: string): Integer;
begin
  if FCaseSensitive then
  begin
    {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
    if gHasAesFast then
      Exit(FOrdinalComparer.GetHashCode(aValue));
    {$ENDIF}
    Exit(HashOrdinal(aValue));
  end;
  {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
  if gHasAesFast then
    Exit(FOrdinalIgnoreCaseComparer.GetHashCode(aValue));
  {$ENDIF}
  Result := HashCaseInsensitive(aValue);
end;

class function TFastCaseAwareComparer.Ordinal: IEqualityComparer<string>;
begin
  Result := FOrdinalComparer;
end;

class function TFastCaseAwareComparer.OrdinalIgnoreCase: IEqualityComparer<string>;
begin
  Result := FOrdinalIgnoreCaseComparer;
end;

// Invalid sequences consume one byte and map above the Unicode range. This keeps
// malformed byte strings distinct without allocating replacements or throwing in hot paths.
function ReadUtf8Multibyte(const aText: UTF8String; var aIndex: Integer): Cardinal;
var
  b, c, lMinimum: Cardinal;
  i, n: Integer;
begin
  b := Ord(aText[aIndex]);
  Inc(aIndex);
  if b < $80 then
    Exit(b);
  if (b >= $C2) and (b <= $DF) then
  begin
    n := 1;
    Result := b and $1F;
    lMinimum := $80;
  end else if (b >= $E0) and (b <= $EF) then
  begin
    n := 2;
    Result := b and $0F;
    lMinimum := $800;
  end else if (b >= $F0) and (b <= $F4) then
  begin
    n := 3;
    Result := b and $07;
    lMinimum := $10000;
  end else
    Exit($110000 + b);
  if n > Length(aText) - aIndex + 1 then
    Exit($110000 + b);
  for i := 0 to n - 1 do
  begin
    c := Ord(aText[aIndex + i]);
    if (c and $C0) <> $80 then
      Exit($110000 + b);
    Result := (Result shl 6) or (c and $3F);
  end;
  if (Result < lMinimum) or (Result > $10FFFF) or
    ((Result >= $D800) and (Result <= $DFFF)) then
    Exit($110000 + b);
  Inc(aIndex, n);
end;

function ReadUtf8CodePoint(const aText: UTF8String; var aIndex: Integer): Cardinal; inline;
begin
  Result := Ord(aText[aIndex]);
  if Result < $80 then
    Inc(aIndex)
  else
    Result := ReadUtf8Multibyte(aText, aIndex);
end;

function ReadPreviousUtf8CodePoint(const aText: UTF8String; var aIndex: Integer): Cardinal;
var
  i, j: Integer;
begin
  i := aIndex;
  while (i > 1) and (aIndex - i < 3) and ((Ord(aText[i]) and $C0) = $80) do
    Dec(i);
  j := i;
  Result := ReadUtf8CodePoint(aText, j);
  if j = aIndex + 1 then
    aIndex := i - 1
  else begin
    Result := $110000 + Ord(aText[aIndex]);
    Dec(aIndex);
  end;
end;

function FoldUtf8CodePoint(aValue: Cardinal): Cardinal; inline;
begin
  if aValue <= $FFFF then
    Result := TFastCaseAwareComparer.FoldCharValue(Char(aValue)) //PALOFF the condition bounds aValue to the BMP
  else
    Result := aValue;
end;

function EqualUtf8CodePoints(aLeft, aRight: Cardinal; aCaseSensitive: Boolean): Boolean; inline;
begin
  Result := (aLeft = aRight) or (not aCaseSensitive and
    (FoldUtf8CodePoint(aLeft) = FoldUtf8CodePoint(aRight)));
end;

function Utf8MatchAt(const aText, aPattern: UTF8String; aIndex: Integer; aPatternIndex: Integer = 1): Boolean;
var
  i: Integer;
  lLeft, lRight: Cardinal;
begin
  i := aPatternIndex;
  while i <= Length(aPattern) do
  begin
    if aIndex > Length(aText) then
      Exit(False);
    lLeft := ReadUtf8CodePoint(aText, aIndex);
    lRight := ReadUtf8CodePoint(aPattern, i);
    if not EqualUtf8CodePoints(lLeft, lRight, False) then
      Exit(False);
  end;
  Result := True;
end;

function Utf8Contains(const aText, aPattern: UTF8String): Boolean;
var
  i, j: Integer;
  lFirst: Cardinal;
begin
  if aPattern = '' then
    Exit(False);
  j := 1;
  lFirst := FoldUtf8CodePoint(ReadUtf8CodePoint(aPattern, j));
  i := 1;
  while i <= Length(aText) do
    if FoldUtf8CodePoint(ReadUtf8CodePoint(aText, i)) = lFirst then
      if Utf8MatchAt(aText, aPattern, i, j) then
        Exit(True);
  Result := False;
end;

function Utf8EndsWith(const aText, aPattern: UTF8String): Boolean;
var
  i, j: Integer;
  lLeft, lRight: Cardinal;
begin
  i := Length(aText);
  j := Length(aPattern);
  while j > 0 do
  begin
    if i = 0 then
      Exit(False);
    lLeft := ReadPreviousUtf8CodePoint(aText, i);
    lRight := ReadPreviousUtf8CodePoint(aPattern, j);
    if not EqualUtf8CodePoints(lLeft, lRight, False) then
      Exit(False);
  end;
  Result := True;
end;

function Utf8MaskTokenMatches(const aPattern: UTF8String; var aIndex: Integer;
  aValue: Cardinal; aCaseSensitive: Boolean): Boolean;
var
  lFirst, lLast: Cardinal;
  lNegated, lHasItems: Boolean;
begin
  case aPattern[aIndex] of
    '?':
      begin
        Inc(aIndex);
        Exit(True);
      end;
    '[':
      begin
        Inc(aIndex);
        lNegated := (aIndex <= Length(aPattern)) and (aPattern[aIndex] = '!');
        if lNegated then
          Inc(aIndex);
        Result := False;
        lHasItems := False;
        if not aCaseSensitive then
          aValue := FoldUtf8CodePoint(aValue);
        while (aIndex <= Length(aPattern)) and (aPattern[aIndex] <> ']') do
        begin
          lFirst := ReadUtf8CodePoint(aPattern, aIndex);
          lLast := lFirst;
          if (aIndex < Length(aPattern)) and (aPattern[aIndex] = '-') and
            (aPattern[aIndex + 1] <> ']') then
          begin
            Inc(aIndex);
            lLast := ReadUtf8CodePoint(aPattern, aIndex);
          end;
          if not aCaseSensitive then
          begin
            lFirst := FoldUtf8CodePoint(lFirst);
            lLast := FoldUtf8CodePoint(lLast);
          end;
          if lFirst > lLast then
            raise EMaskException.Create('Descending range in UTF-8 mask');
          Result := Result or ((aValue >= lFirst) and (aValue <= lLast));
          lHasItems := True;
        end;
        if not lHasItems or (aIndex > Length(aPattern)) then
          raise EMaskException.Create('Invalid character set in UTF-8 mask');
        Inc(aIndex);
        Result := Result xor lNegated;
      end;
  else
    lFirst := ReadUtf8CodePoint(aPattern, aIndex);
    Result := EqualUtf8CodePoints(aValue, lFirst, aCaseSensitive);
  end;
end;

procedure ValidateUtf8Mask(const aPattern: UTF8String; aCaseSensitive: Boolean);
var
  i: Integer;
begin
  i := 1;
  while i <= Length(aPattern) do
    Utf8MaskTokenMatches(aPattern, i, $FFFFFFFF, aCaseSensitive); //PALOFF validation intentionally discards the match result
end;

function Utf8MatchesMask(const aText, aPattern: UTF8String; aCaseSensitive: Boolean): Boolean;
var
  i, j, lNextText, lNextPattern, lStarText, lStarPattern: Integer;
  cp: Cardinal;
begin
  i := 1;
  j := 1;
  lStarText := 0;
  lStarPattern := 0;
  while i <= Length(aText) do
  begin
    if (j <= Length(aPattern)) and (aPattern[j] = '*') then
    begin
      Inc(j);
      lStarPattern := j;
      lStarText := i;
      Continue;
    end;
    if j <= Length(aPattern) then
    begin
      lNextText := i;
      lNextPattern := j;
      cp := ReadUtf8CodePoint(aText, lNextText);
      if Utf8MaskTokenMatches(aPattern, lNextPattern, cp, aCaseSensitive) then
      begin
        i := lNextText;
        j := lNextPattern;
        Continue;
      end;
    end;
    if lStarPattern = 0 then
      Exit(False);
    ReadUtf8CodePoint(aText, lStarText); //PALOFF advance the retry position by one scalar
    i := lStarText;
    j := lStarPattern;
  end;
  while (j <= Length(aPattern)) and (aPattern[j] = '*') do
    Inc(j);
  Result := j > Length(aPattern);
end;

function StringMatches(const aValue, aPattern: UTF8String; aCaseSensitive: Boolean): Boolean;
begin
  ValidateUtf8Mask(aPattern, aCaseSensitive);
  Result := Utf8MatchesMask(aValue, aPattern, aCaseSensitive);
end;

function MatchesFilter(const aText: UTF8String; const aFilter: TArray<UTF8String>): Boolean;
var
  lFilter: UTF8String;
begin
  if Length(aFilter) = 0 then
    Exit(True);
  for lFilter in aFilter do
    if StringMatches(aText, lFilter, False) then
      Exit(True);
  Result := False;
end;

{ TFilterExUtf8 }

class function TFilterExUtf8.ParseTerm(const aText: UTF8String): TTerm;
var
  i, n: Integer;
begin
  Result.fText := aText;
  Result.fKind := TKind.ukContains;
  if (Pos(AnsiChar('?'), aText) > 0) or (Pos(AnsiChar('['), aText) > 0) then
    Result.fKind := TKind.ukMask
  else begin
    i := Pos(AnsiChar('*'), aText);
    n := Length(aText);
    if i > 0 then
    begin
      if i = n then
      begin
        Result.fKind := TKind.ukStarts;
        SetLength(Result.fText, n - 1);
      end else if i = 1 then
      begin
        i := Pos(AnsiChar('*'), aText, 2);
        if i = 0 then
        begin
          Result.fKind := TKind.ukEnds;
          Result.fText := Copy(aText, 2, n - 1);
        end else if i = n then
          Result.fText := Copy(aText, 2, n - 2)
        else
          Result.fKind := TKind.ukMask;
      end else
        Result.fKind := TKind.ukMask;
    end;
  end;
  if Result.fKind = TKind.ukMask then
    ValidateUtf8Mask(Result.fText, False);
end;

class function TFilterExUtf8.Create(const aFilterText: UTF8String): TFilterExUtf8;
var
  lGroups: TList<TGroup>;
  lTerms: TList<TTerm>;
  lGroup: TGroup;
  lToken: UTF8String;
  g: TGarbos;
  i, n, lTokenLength: Integer;
  lInQuote: Boolean;
  c: AnsiChar;
begin
  Result := Default(TFilterExUtf8);
  GC(lGroups, TList<TGroup>.Create, g);
  GC(lTerms, TList<TTerm>.Create, g);
  n := Length(aFilterText);
  SetLength(lToken, n);
  i := 1;
  while i <= n do
  begin
    while (i <= n) and (aFilterText[i] in [#1..#32]) do
      Inc(i);
    if i > n then
      Break;
    lGroup := Default(TGroup);
    lGroup.fIsNegated := aFilterText[i] = '!';
    if lGroup.fIsNegated then
      Inc(i);
    lTerms.Clear;
    lInQuote := False;
    lTokenLength := 0;
    while i <= n do
    begin
      c := aFilterText[i];
      if c = '"' then
      begin
        if lInQuote and (i < n) and (aFilterText[i + 1] = '"') then
        begin
          Inc(lTokenLength);
          lToken[lTokenLength] := '"';
          Inc(i);
        end else
          lInQuote := not lInQuote;
      end else if not lInQuote and ((c = '|') or (c in [#1..#32])) then
      begin
        lTerms.Add(ParseTerm(Copy(lToken, 1, lTokenLength)));
        lTokenLength := 0;
        if c <> '|' then
          Break;
      end else begin
        Inc(lTokenLength);
        lToken[lTokenLength] := c;
      end;
      Inc(i);
    end;
    if (i > n) and ((lTokenLength > 0) or (lTerms.Count > 0)) then
      lTerms.Add(ParseTerm(Copy(lToken, 1, lTokenLength)));
    lGroup.fTerms := lTerms.ToArray;
    lGroups.Add(lGroup);
  end;
  Result.fGroups := lGroups.ToArray;
end;

function TFilterExUtf8.Matches(const aText: UTF8String): Boolean;
var
  i, j: Integer;
  lMatches: Boolean;
begin
  for i := 0 to High(fGroups) do
  begin
    lMatches := False;
    for j := 0 to High(fGroups[i].fTerms) do
    begin
      case fGroups[i].fTerms[j].fKind of
        TKind.ukContains: lMatches := Utf8Contains(aText, fGroups[i].fTerms[j].fText);
        TKind.ukStarts: lMatches := Utf8MatchAt(aText, fGroups[i].fTerms[j].fText, 1);
        TKind.ukEnds: lMatches := Utf8EndsWith(aText, fGroups[i].fTerms[j].fText);
        TKind.ukMask: lMatches := Utf8MatchesMask(aText, fGroups[i].fTerms[j].fText, False);
      end;
      if lMatches then
        Break;
    end;
    if lMatches = fGroups[i].fIsNegated then
      Exit(False);
  end;
  Result := True;
end;

function ReadUtf8CodePointPtrFast(var aCur: PByte; aEnd: PByte): Cardinal; inline;
var
  b, c, lMin: Cardinal;
  n, i: Integer;
  p: PByte;
begin
  p := aCur;
  b := p^;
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
    c := p[i];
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

{$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
procedure FoldWideRunToBuf(aSrc: PChar; aDst: PWord; aCount: NativeInt);
{$IFDEF CPUX64}
asm
  // RCX = aSrc, RDX = aDst, R8 = aCount (> 0)
  .NOFRAME
  lea r10, [rip + gUpperBmp]
  cmp r8, 4
  jb @tail
@loop4:
  movzx eax, word ptr [rcx]
  movzx r9d, word ptr [rcx + 2]
  movzx eax, word ptr [r10 + rax * 2]
  movzx r9d, word ptr [r10 + r9 * 2]
  shl r9d, 16
  or eax, r9d
  mov [rdx], eax
  movzx eax, word ptr [rcx + 4]
  movzx r9d, word ptr [rcx + 6]
  movzx eax, word ptr [r10 + rax * 2]
  movzx r9d, word ptr [r10 + r9 * 2]
  shl r9d, 16
  or eax, r9d
  mov [rdx + 4], eax
  add rcx, 8
  add rdx, 8
  sub r8, 4
  cmp r8, 4
  jae @loop4
@tail:
  test r8, r8
  jz @done
@loop1:
  movzx eax, word ptr [rcx]
  movzx eax, word ptr [r10 + rax * 2]
  mov [rdx], ax
  add rcx, 2
  add rdx, 2
  dec r8
  jnz @loop1
@done:
end;
{$ELSE}
asm
  // EAX = aSrc, EDX = aDst, ECX = aCount (> 0)
  push ebx
  push esi
  push edi
  mov esi, eax
  mov edi, edx
  lea ebx, [gUpperBmp]
  cmp ecx, 2
  jb @tail
@loop2:
  movzx eax, word ptr [esi]
  movzx edx, word ptr [esi + 2]
  movzx eax, word ptr [ebx + eax * 2]
  movzx edx, word ptr [ebx + edx * 2]
  shl edx, 16
  or eax, edx
  mov [edi], eax
  add esi, 4
  add edi, 4
  sub ecx, 2
  cmp ecx, 2
  jae @loop2
@tail:
  test ecx, ecx
  jz @done
  movzx eax, word ptr [esi]
  movzx eax, word ptr [ebx + eax * 2]
  mov [edi], ax
@done:
  pop edi
  pop esi
  pop ebx
end;
{$ENDIF}

function EqualsWideIgnoreCaseBmpAsm(aLeft, aRight: PChar; aCharLen: NativeInt): Boolean;
{$IFDEF CPUX64}
asm
  // RCX = aLeft, RDX = aRight, R8 = aCharLen (> 0)
  .NOFRAME
  lea r10, [rip + gUpperBmp]
  cmp r8, 4
  jb @tail
@loop4:
  mov rax, [rcx]
  cmp rax, [rdx]
  je @next4
  movzx eax, word ptr [rcx]
  movzx r9d, word ptr [rdx]
  movzx eax, word ptr [r10 + rax * 2]
  cmp ax, word ptr [r10 + r9 * 2]
  jne @retFalse
  movzx eax, word ptr [rcx + 2]
  movzx r9d, word ptr [rdx + 2]
  movzx eax, word ptr [r10 + rax * 2]
  cmp ax, word ptr [r10 + r9 * 2]
  jne @retFalse
  movzx eax, word ptr [rcx + 4]
  movzx r9d, word ptr [rdx + 4]
  movzx eax, word ptr [r10 + rax * 2]
  cmp ax, word ptr [r10 + r9 * 2]
  jne @retFalse
  movzx eax, word ptr [rcx + 6]
  movzx r9d, word ptr [rdx + 6]
  movzx eax, word ptr [r10 + rax * 2]
  cmp ax, word ptr [r10 + r9 * 2]
  jne @retFalse
@next4:
  add rcx, 8
  add rdx, 8
  sub r8, 4
  cmp r8, 4
  jae @loop4
@tail:
  test r8, r8
  jz @retTrue
@loop1:
  movzx eax, word ptr [rcx]
  movzx r9d, word ptr [rdx]
  cmp eax, r9d
  je @next1
  movzx eax, word ptr [r10 + rax * 2]
  cmp ax, word ptr [r10 + r9 * 2]
  jne @retFalse
@next1:
  add rcx, 2
  add rdx, 2
  dec r8
  jnz @loop1
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
end;
{$ELSE}
asm
  // EAX = aLeft, EDX = aRight, ECX = aCharLen (> 0)
  push ebx
  push esi
  push edi
  mov esi, eax
  mov edi, edx
  lea ebx, [gUpperBmp]
  cmp ecx, 2
  jb @tail
@loop2:
  mov eax, [esi]
  cmp eax, [edi]
  je @next2
  movzx eax, word ptr [esi]
  movzx edx, word ptr [edi]
  movzx eax, word ptr [ebx + eax * 2]
  cmp ax, word ptr [ebx + edx * 2]
  jne @retFalse
  movzx eax, word ptr [esi + 2]
  movzx edx, word ptr [edi + 2]
  movzx eax, word ptr [ebx + eax * 2]
  cmp ax, word ptr [ebx + edx * 2]
  jne @retFalse
@next2:
  add esi, 4
  add edi, 4
  sub ecx, 2
  cmp ecx, 2
  jae @loop2
@tail:
  test ecx, ecx
  jz @retTrue
  movzx eax, word ptr [esi]
  movzx edx, word ptr [edi]
  cmp eax, edx
  je @retTrue
  movzx eax, word ptr [ebx + eax * 2]
  cmp ax, word ptr [ebx + edx * 2]
  jne @retFalse
@retTrue:
  pop edi
  pop esi
  pop ebx
  mov eax, 1
  ret
@retFalse:
  pop edi
  pop esi
  pop ebx
  xor eax, eax
end;
{$ENDIF}

function HashWideIgnoreCaseSlowAes(aData: PChar; aCharLen: NativeInt): Integer;
var
  // 512 bytes on stack: zero heap allocations, well below Windows 4 KB stack probe.
  lBuf: array[0..255] of Word;
  lState: TAesHashState;
  lCur: PChar;
  lRem: NativeInt;
begin
  if (aData = nil) or (aCharLen <= 0) then
    Exit(Integer(cHashPrime32_5));
  if TFastCaseAwareComparer.FUpperBmpReady <> 2 then
    TFastCaseAwareComparer.EnsureUpperBmpTables;

  if aCharLen <= 256 then
  begin
    FoldWideRunToBuf(aData, @lBuf[0], aCharLen);
    Exit(Integer(HashBytesAes(PByte(@lBuf[0]), aCharLen * 2)));
  end;

  AesInitState(lState);
  lCur := aData;
  lRem := aCharLen;
  while lRem > 32 do
  begin
    FoldWideRunToBuf(lCur, @lBuf[0], 32);
    AesFeedBlock64(lState, PByte(@lBuf[0]));
    Inc(lCur, 32);
    Dec(lRem, 32);
  end;
  FoldWideRunToBuf(aData + aCharLen - 32, @lBuf[0], 32);
  AesFeedBlock64(lState, PByte(@lBuf[0]));
  Result := Integer(AesFinalizeState(lState, Cardinal(aCharLen * 2)));
end;

function EqualsWideIgnoreCaseSlow(aLeft, aRight: PChar; aCharLen: NativeInt): Boolean;
begin
  if TFastCaseAwareComparer.FUpperBmpReady <> 2 then
    TFastCaseAwareComparer.EnsureUpperBmpTables;
  Result := EqualsWideIgnoreCaseBmpAsm(aLeft, aRight, aCharLen);
end;

function FoldUtf8ShortBmpAsm(aSrc: PByte; aLen: NativeInt; aDst: PByte): NativeInt;
// Returns folded byte length (>= 0) on fast path, or -1 if caller should use general Pascal fallback.
{$IFDEF CPUX64}
asm
  // RCX = aSrc, RDX = aLen, R8 = aDst
  .NOFRAME
  lea r10, [rip + gUpperBmp]
  lea r11, [rcx + rdx]   // r11 = aSrcEnd
  mov r9, r8             // r9 = aDstStart
@loop:
  cmp rcx, r11
  jae @done
  movzx eax, byte ptr [rcx]
  cmp eax, $80
  jae @nonAscii
  // Branchless ASCII uppercase: cmovb avoids branch mispredictions on mixed hex/text
  lea edx, [eax - 97]
  cmp edx, 26
  lea edx, [eax - 32]
  cmovb eax, edx
  mov [r8], al
  inc rcx
  inc r8
  jmp @loop
@nonAscii:
  // 2-byte UTF-8 ($C2..$DF)
  cmp eax, $C2
  jb @fallback
  cmp eax, $DF
  ja @check3
  lea rdx, [rcx + 1]
  cmp rdx, r11
  jae @fallback
  movzx edx, byte ptr [rcx + 1]
  mov eax, edx
  and eax, $C0
  cmp eax, $80
  jne @fallback
  movzx eax, byte ptr [rcx]
  and eax, $1F
  shl eax, 6
  and edx, $3F
  or eax, edx            // eax = cp ($80..$7FF)
  movzx eax, word ptr [r10 + rax * 2]
  cmp eax, $80
  jb @emit1
  cmp eax, $7FF
  ja @fallback           // rare expansion to 3 bytes (e.g. U+023F -> U+2C7E)
  mov edx, eax
  shr edx, 6
  or edx, $C0
  mov [r8], dl
  and eax, $3F
  or eax, $80
  mov [r8 + 1], al
  add rcx, 2
  add r8, 2
  jmp @loop
@emit1:
  mov [r8], al
  add rcx, 2
  inc r8
  jmp @loop
@check3:
  // 3-byte UTF-8 ($E0..$EF)
  cmp eax, $EF
  ja @fallback
  lea rdx, [rcx + 2]
  cmp rdx, r11
  jae @fallback
  movzx edx, byte ptr [rcx + 1]
  mov eax, edx
  and eax, $C0
  cmp eax, $80
  jne @fallback
  movzx eax, byte ptr [rcx + 2]
  and eax, $C0
  cmp eax, $80
  jne @fallback
  movzx eax, byte ptr [rcx]
  cmp eax, $E0
  jne @notE0
  cmp edx, $A0
  jb @fallback           // overlong
@notE0:
  cmp eax, $ED
  jne @notED
  cmp edx, $A0
  jae @fallback          // surrogate
@notED:
  and eax, $0F
  shl eax, 12
  and edx, $3F
  shl edx, 6
  or eax, edx
  movzx edx, byte ptr [rcx + 2]
  and edx, $3F
  or eax, edx            // eax = cp ($800..$FFFF)
  movzx edx, word ptr [r10 + rax * 2]
  cmp eax, edx
  jne @fallback          // case-changing 3-byte char -> general fallback
  // Identity 3-byte char (CJK, symbols): copy 3 bytes directly
  mov al, [rcx]
  mov [r8], al
  mov al, [rcx + 1]
  mov [r8 + 1], al
  mov al, [rcx + 2]
  mov [r8 + 2], al
  add rcx, 3
  add r8, 3
  jmp @loop
@done:
  mov rax, r8
  sub rax, r9
  ret
@fallback:
  mov rax, -1
end;
{$ELSE}
asm
  // EAX = aSrc, EDX = aLen, ECX = aDst
  push ebx
  push esi
  push edi
  push ebp
  mov esi, eax           // esi = cur
  lea ebp, [eax + edx]   // ebp = end
  mov edi, ecx           // edi = dst
  push ecx               // save dstStart on stack
  lea ebx, [gUpperBmp]
@loop:
  cmp esi, ebp
  jae @done
  movzx eax, byte ptr [esi]
  cmp eax, $80
  jae @nonAscii
  lea edx, [eax - 97]
  cmp edx, 26
  lea edx, [eax - 32]
  cmovb eax, edx
  mov [edi], al
  inc esi
  inc edi
  jmp @loop
@nonAscii:
  cmp eax, $C2
  jb @fallback
  cmp eax, $DF
  ja @check3
  lea edx, [esi + 1]
  cmp edx, ebp
  jae @fallback
  movzx edx, byte ptr [esi + 1]
  mov ecx, edx
  and ecx, $C0
  cmp ecx, $80
  jne @fallback
  and eax, $1F
  shl eax, 6
  and edx, $3F
  or eax, edx
  movzx eax, word ptr [ebx + eax * 2]
  cmp eax, $80
  jb @emit1
  cmp eax, $7FF
  ja @fallback
  mov edx, eax
  shr edx, 6
  or edx, $C0
  mov [edi], dl
  and eax, $3F
  or eax, $80
  mov [edi + 1], al
  add esi, 2
  add edi, 2
  jmp @loop
@emit1:
  mov [edi], al
  add esi, 2
  inc edi
  jmp @loop
@check3:
  cmp eax, $EF
  ja @fallback
  lea edx, [esi + 2]
  cmp edx, ebp
  jae @fallback
  movzx edx, byte ptr [esi + 1]
  mov ecx, edx
  and ecx, $C0
  cmp ecx, $80
  jne @fallback
  movzx ecx, byte ptr [esi + 2]
  and ecx, $C0
  cmp ecx, $80
  jne @fallback
  cmp eax, $E0
  jne @notE0
  cmp edx, $A0
  jb @fallback
@notE0:
  cmp eax, $ED
  jne @notED
  cmp edx, $A0
  jae @fallback
@notED:
  and eax, $0F
  shl eax, 12
  and edx, $3F
  shl edx, 6
  or eax, edx
  movzx edx, byte ptr [esi + 2]
  and edx, $3F
  or eax, edx
  movzx edx, word ptr [ebx + eax * 2]
  cmp eax, edx
  jne @fallback
  mov al, [esi]
  mov [edi], al
  mov al, [esi + 1]
  mov [edi + 1], al
  mov al, [esi + 2]
  mov [edi + 2], al
  add esi, 3
  add edi, 3
  jmp @loop
@done:
  pop ecx
  mov eax, edi
  sub eax, ecx
  pop ebp
  pop edi
  pop esi
  pop ebx
  ret
@fallback:
  pop ecx
  mov eax, -1
  pop ebp
  pop edi
  pop esi
  pop ebx
end;
{$ENDIF}

function EqualsUtf8EqualLenBmpAsm(aLeft, aRight: PByte; aLen: NativeInt): Integer;
// Returns 1 (True), 0 (False), or -1 (needs general UTF-8 fallback).
{$IFDEF CPUX64}
asm
  // RCX = aLeft, RDX = aRight, R8 = aLen
  .NOFRAME
  lea r10, [rip + gUpperBmp]
  lea r11, [rcx + r8]    // r11 = aLeftEnd
@loop:
  cmp rcx, r11
  jae @retTrue
  movzx eax, byte ptr [rcx]
  movzx r9d, byte ptr [rdx]
  mov r8d, eax
  or r8d, r9d
  cmp r8d, $80
  jae @nonAscii
  lea r8d, [eax - 97]
  cmp r8d, 26
  lea r8d, [eax - 32]
  cmovb eax, r8d
  lea r8d, [r9d - 97]
  cmp r8d, 26
  lea r8d, [r9d - 32]
  cmovb r9d, r8d
  cmp eax, r9d
  jne @retFalse
  inc rcx
  inc rdx
  jmp @loop
@nonAscii:
  // 2-byte UTF-8 on both sides ($C2..$DF)
  cmp eax, $C2
  jb @fallback
  cmp eax, $DF
  ja @check3
  cmp r9d, $C2
  jb @fallback
  cmp r9d, $DF
  ja @fallback
  lea r8, [rcx + 1]
  cmp r8, r11
  jae @fallback
  movzx r8d, byte ptr [rcx + 1]
  test r8d, $80
  jz @fallback
  test r8d, $40
  jnz @fallback
  // Quick identical 2-byte skip (e.g. 'ß' = 'ß')
  cmp eax, r9d
  jne @fold2
  cmp r8b, byte ptr [rdx + 1]
  je @next2
@fold2:
  movzx r9d, byte ptr [rdx + 1]
  test r9d, $80
  jz @fallback
  test r9d, $40
  jnz @fallback
  and eax, $1F
  shl eax, 6
  and r8d, $3F
  or eax, r8d            // cp1
  movzx r8d, byte ptr [rdx]
  and r8d, $1F
  shl r8d, 6
  and r9d, $3F
  or r8d, r9d            // cp2
  movzx eax, word ptr [r10 + rax * 2]
  cmp ax, word ptr [r10 + r8 * 2]
  jne @retFalse
@next2:
  add rcx, 2
  add rdx, 2
  jmp @loop
@check3:
  // Identical valid 3-byte UTF-8 fast skip (e.g. CJK '東', '京')
  cmp eax, r9d
  jne @fallback
  cmp eax, $EF
  ja @fallback
  lea r8, [rcx + 2]
  cmp r8, r11
  jae @fallback
  movzx r8d, byte ptr [rcx + 1]
  cmp r8b, byte ptr [rdx + 1]
  jne @fallback
  movzx r9d, byte ptr [rcx + 2]
  cmp r9b, byte ptr [rdx + 2]
  jne @fallback
  test r8d, $80
  jz @fallback
  test r8d, $40
  jnz @fallback
  test r9d, $80
  jz @fallback
  test r9d, $40
  jnz @fallback
  cmp eax, $E0
  jne @c3notE0
  cmp r8d, $A0
  jb @fallback
@c3notE0:
  cmp eax, $ED
  jne @c3notED
  cmp r8d, $A0
  jae @fallback
@c3notED:
  add rcx, 3
  add rdx, 3
  jmp @loop
@retTrue:
  mov eax, 1
  ret
@retFalse:
  xor eax, eax
  ret
@fallback:
  mov eax, -1
end;
{$ELSE}
asm
  // EAX = aLeft, EDX = aRight, ECX = aLen
  push ebx
  push esi
  push edi
  push ebp
  mov esi, eax           // esi = aLeft
  mov edi, edx           // edi = aRight
  lea ebp, [eax + ecx]   // ebp = aLeftEnd
  lea ebx, [gUpperBmp]
@loop:
  cmp esi, ebp
  jae @retTrue
  movzx eax, byte ptr [esi]
  movzx edx, byte ptr [edi]
  mov ecx, eax
  or ecx, edx
  cmp ecx, $80
  jae @nonAscii
  lea ecx, [eax - 97]
  cmp ecx, 26
  lea ecx, [eax - 32]
  cmovb eax, ecx
  lea ecx, [edx - 97]
  cmp ecx, 26
  lea ecx, [edx - 32]
  cmovb edx, ecx
  cmp eax, edx
  jne @retFalse
  inc esi
  inc edi
  jmp @loop
@nonAscii:
  cmp eax, $C2
  jb @fallback
  cmp eax, $DF
  ja @check3
  cmp edx, $C2
  jb @fallback
  cmp edx, $DF
  ja @fallback
  lea ecx, [esi + 1]
  cmp ecx, ebp
  jae @fallback
  movzx ecx, byte ptr [esi + 1]
  test ecx, $80
  jz @fallback
  test ecx, $40
  jnz @fallback
  cmp eax, edx
  jne @fold2
  cmp cl, byte ptr [edi + 1]
  je @next2
@fold2:
  and eax, $1F
  shl eax, 6
  and ecx, $3F
  or eax, ecx            // cp1
  movzx ecx, byte ptr [edi + 1]
  test ecx, $80
  jz @fallback
  test ecx, $40
  jnz @fallback
  and edx, $1F
  shl edx, 6
  and ecx, $3F
  or edx, ecx            // cp2
  movzx eax, word ptr [ebx + eax * 2]
  cmp ax, word ptr [ebx + edx * 2]
  jne @retFalse
@next2:
  add esi, 2
  add edi, 2
  jmp @loop
@check3:
  cmp eax, edx
  jne @fallback
  cmp eax, $EF
  ja @fallback
  lea ecx, [esi + 2]
  cmp ecx, ebp
  jae @fallback
  movzx ecx, byte ptr [esi + 1]
  cmp cl, byte ptr [edi + 1]
  jne @fallback
  movzx edx, byte ptr [esi + 2]
  cmp dl, byte ptr [edi + 2]
  jne @fallback
  test ecx, $80
  jz @fallback
  test ecx, $40
  jnz @fallback
  test edx, $80
  jz @fallback
  test edx, $40
  jnz @fallback
  cmp eax, $E0
  jne @c3notE0
  cmp ecx, $A0
  jb @fallback
@c3notE0:
  cmp eax, $ED
  jne @c3notED
  cmp ecx, $A0
  jae @fallback
@c3notED:
  add esi, 3
  add edi, 3
  jmp @loop
@retTrue:
  mov eax, 1
  pop ebp
  pop edi
  pop esi
  pop ebx
  ret
@retFalse:
  xor eax, eax
  pop ebp
  pop edi
  pop esi
  pop ebx
  ret
@fallback:
  mov eax, -1
  pop ebp
  pop edi
  pop esi
  pop ebx
end;
{$ENDIF}

function HashUtf8IgnoreCaseSlowAes(aData: PByte; aByteLen: NativeInt): Integer;
var
  // Direct 384B stack buffer for strings <= 192B (zero ring overhead, zero _chkstk);
  // streaming 128B ring for longer strings (zero heap allocations for any length).
  lBuf: array[0..383] of Byte;
  lTmp: array[0..3] of Byte;
  lState: TAesHashState;
  lCur, lEnd, lDst: PByte;
  lPos, lTotal, lEmitLen, i, lFastLen: NativeInt;
  lHasFlushed: Boolean;
  b0, b1, b2: Byte;
  cp: Cardinal;
  {$IFDEF CPUX64}
  x, m: UInt64;
  {$ELSE}
  x, m: Cardinal;
  {$ENDIF}
begin
  if (aData = nil) or (aByteLen <= 0) then
    Exit(Integer(cHashPrime32_5));
  if TFastCaseAwareComparer.FUpperBmpReady <> 2 then
    TFastCaseAwareComparer.EnsureUpperBmpTables;

  if aByteLen <= 192 then
  begin
    lFastLen := FoldUtf8ShortBmpAsm(aData, aByteLen, @lBuf[0]);
    if lFastLen >= 0 then
      Exit(Integer(HashBytesAes(@lBuf[0], lFastLen)));
  end;

{$IFOPT Q+}
  {$DEFINE FASTCASE_UTF8SLOWAES_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE FASTCASE_UTF8SLOWAES_RPLUS}
  {$R-}
{$ENDIF}
  lCur := aData;
  lEnd := aData + aByteLen;

  if aByteLen <= 192 then
  begin
    lDst := @lBuf[0];
    while lCur < lEnd do
    begin
      {$IFDEF CPUX64}
      while NativeInt(lEnd - lCur) >= 8 do
      begin
        x := PUInt64(lCur)^;
        if (x and cSwarByteHigh) <> 0 then
          Break;
        m := ((x + cSwarByteAdd1) and not (x + cSwarByteAdd2)) and cSwarByteHigh;
        PUInt64(lDst)^ := x xor (m shr 2);
        Inc(lCur, 8);
        Inc(lDst, 8);
      end;
      {$ELSE}
      while NativeInt(lEnd - lCur) >= 4 do
      begin
        x := PCardinal(lCur)^;
        if (x and $80808080) <> 0 then
          Break;
        m := ((x + $1F1F1F1F) and not (x + $05050505)) and $80808080;
        PCardinal(lDst)^ := x xor (m shr 2);
        Inc(lCur, 4);
        Inc(lDst, 4);
      end;
      {$ENDIF}
      while (lCur < lEnd) and (lCur^ < $80) do
      begin
        lDst^ := TFastCaseAwareComparer.FUpperByteAscii[lCur^];
        Inc(lCur);
        Inc(lDst);
      end;
      if lCur >= lEnd then
        Break;
      b0 := lCur^;
      // Inline 2-byte UTF-8 fast path ($C2..$DF: Latin-1, European, Cyrillic, Greek, etc.)
      if (b0 >= $C2) and (b0 <= $DF) and (lCur + 1 < lEnd) then
      begin
        b1 := lCur[1];
        if (b1 and $C0) = $80 then
        begin
          cp := ((Cardinal(b0 and $1F) shl 6) or (b1 and $3F));
          Inc(lCur, 2);
          cp := gUpperBmp[Word(cp)];
          if cp <= $7FF then
          begin
            if cp >= $80 then
            begin
              lDst[0] := Byte($C0 or (cp shr 6));
              lDst[1] := Byte($80 or (cp and $3F));
              Inc(lDst, 2);
            end else begin
              lDst^ := Byte(cp);
              Inc(lDst);
            end;
          end else begin
            lDst[0] := Byte($E0 or (cp shr 12));
            lDst[1] := Byte($80 or ((cp shr 6) and $3F));
            lDst[2] := Byte($80 or (cp and $3F));
            Inc(lDst, 3);
          end;
          Continue;
        end;
      end;
      // Inline 3-byte UTF-8 fast path ($E0..$EF: CJK, symbols) with direct identity copy
      if (b0 >= $E0) and (b0 <= $EF) and (lCur + 2 < lEnd) then
      begin
        b1 := lCur[1];
        b2 := lCur[2];
        if ((b1 and $C0) = $80) and ((b2 and $C0) = $80) and
          ((b0 > $E0) or (b1 >= $A0)) and ((b0 <> $ED) or (b1 < $A0)) then
        begin
          cp := (Cardinal(b0 and $0F) shl 12) or (Cardinal(b1 and $3F) shl 6) or (b2 and $3F);
          if gUpperBmp[Word(cp)] = Word(cp) then
          begin
            lDst[0] := b0;
            lDst[1] := b1;
            lDst[2] := b2;
            Inc(lCur, 3);
            Inc(lDst, 3);
            Continue;
          end;
        end;
      end;
      cp := ReadUtf8CodePointPtrFast(lCur, lEnd);
      if cp <= $FFFF then
        cp := gUpperBmp[Word(cp)];
      if cp < $80 then
      begin
        lDst^ := Byte(cp);
        Inc(lDst);
      end else if cp <= $7FF then
      begin
        lDst[0] := Byte($C0 or (cp shr 6));
        lDst[1] := Byte($80 or (cp and $3F));
        Inc(lDst, 2);
      end else if cp <= $FFFF then
      begin
        lDst[0] := Byte($E0 or (cp shr 12));
        lDst[1] := Byte($80 or ((cp shr 6) and $3F));
        lDst[2] := Byte($80 or (cp and $3F));
        Inc(lDst, 3);
      end else if cp <= $10FFFF then
      begin
        lDst[0] := Byte($F0 or (cp shr 18));
        lDst[1] := Byte($80 or ((cp shr 12) and $3F));
        lDst[2] := Byte($80 or ((cp shr 6) and $3F));
        lDst[3] := Byte($80 or (cp and $3F));
        Inc(lDst, 4);
      end else begin
        lDst[0] := $FF;
        lDst[1] := Byte(cp and $FF);
        Inc(lDst, 2);
      end;
    end;
    Exit(Integer(HashBytesAes(@lBuf[0], NativeInt(lDst - PByte(@lBuf[0])))));
  end;

  // Streaming path for > 192B inputs: reuse lBuf[0..127] as sliding ring (0..63 prev, 64..127 active).
  lPos := 0;
  lTotal := 0;
  lHasFlushed := False;
  while lCur < lEnd do
  begin
    if lCur^ < $80 then
    begin
      if lPos = 64 then
      begin
        if not lHasFlushed then
        begin
          AesInitState(lState);
          lHasFlushed := True;
        end;
        AesFeedBlock64(lState, @lBuf[64]);
        Move(lBuf[64], lBuf[0], 64);
        lPos := 0;
      end;
      {$IFDEF CPUX64}
      while (NativeInt(lEnd - lCur) >= 8) and (64 - lPos >= 8) do
      begin
        x := PUInt64(lCur)^;
        if (x and cSwarByteHigh) <> 0 then
          Break;
        m := ((x + cSwarByteAdd1) and not (x + cSwarByteAdd2)) and cSwarByteHigh;
        PUInt64(@lBuf[64 + lPos])^ := x xor (m shr 2);
        Inc(lCur, 8);
        Inc(lPos, 8);
        Inc(lTotal, 8);
      end;
      {$ELSE}
      while (NativeInt(lEnd - lCur) >= 4) and (64 - lPos >= 4) do
      begin
        x := PCardinal(lCur)^;
        if (x and $80808080) <> 0 then
          Break;
        m := ((x + $1F1F1F1F) and not (x + $05050505)) and $80808080;
        PCardinal(@lBuf[64 + lPos])^ := x xor (m shr 2);
        Inc(lCur, 4);
        Inc(lPos, 4);
        Inc(lTotal, 4);
      end;
      {$ENDIF}
      while (lCur < lEnd) and (lPos < 64) and (lCur^ < $80) do
      begin
        lBuf[64 + lPos] := TFastCaseAwareComparer.FUpperByteAscii[lCur^];
        Inc(lCur);
        Inc(lPos);
        Inc(lTotal);
      end;
    end else begin
      cp := ReadUtf8CodePointPtrFast(lCur, lEnd);
      if cp <= $FFFF then
        cp := gUpperBmp[Word(cp)];
      if cp < $80 then
      begin
        lTmp[0] := Byte(cp);
        lEmitLen := 1;
      end else if cp <= $7FF then
      begin
        lTmp[0] := Byte($C0 or (cp shr 6));
        lTmp[1] := Byte($80 or (cp and $3F));
        lEmitLen := 2;
      end else if cp <= $FFFF then
      begin
        lTmp[0] := Byte($E0 or (cp shr 12));
        lTmp[1] := Byte($80 or ((cp shr 6) and $3F));
        lTmp[2] := Byte($80 or (cp and $3F));
        lEmitLen := 3;
      end else if cp <= $10FFFF then
      begin
        lTmp[0] := Byte($F0 or (cp shr 18));
        lTmp[1] := Byte($80 or ((cp shr 12) and $3F));
        lTmp[2] := Byte($80 or ((cp shr 6) and $3F));
        lTmp[3] := Byte($80 or (cp and $3F));
        lEmitLen := 4;
      end else begin
        lTmp[0] := $FF;
        lTmp[1] := Byte(cp and $FF);
        lEmitLen := 2;
      end;

      if lPos + lEmitLen <= 64 then
      begin
        for i := 0 to lEmitLen - 1 do
          lBuf[64 + lPos + i] := lTmp[i];
        Inc(lPos, lEmitLen);
        Inc(lTotal, lEmitLen);
      end else begin
        for i := 0 to lEmitLen - 1 do
        begin
          if lPos = 64 then
          begin
            if not lHasFlushed then
            begin
              AesInitState(lState);
              lHasFlushed := True;
            end;
            AesFeedBlock64(lState, @lBuf[64]);
            Move(lBuf[64], lBuf[0], 64);
            lPos := 0;
          end;
          lBuf[64 + lPos] := lTmp[i];
          Inc(lPos);
          Inc(lTotal);
        end;
      end;
    end;
  end;
{$IFDEF FASTCASE_UTF8SLOWAES_RPLUS}
  {$UNDEF FASTCASE_UTF8SLOWAES_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF FASTCASE_UTF8SLOWAES_QPLUS}
  {$UNDEF FASTCASE_UTF8SLOWAES_QPLUS}
  {$Q+}
{$ENDIF}

  if not lHasFlushed then
    Exit(Integer(HashBytesAes(@lBuf[64], lTotal)));
  AesFeedBlock64(lState, @lBuf[lPos]);
  Result := Integer(AesFinalizeState(lState, Cardinal(lTotal)));
end;

function EqualsUtf8IgnoreCaseSlowRange(aLeft, aRight: PByte; aLeftLen, aRightLen: NativeInt): Boolean;
var
  lLeftEnd, lRightEnd: PByte;
  b1, b2, c1, c2: Byte;
  cp1, cp2: Cardinal;
  lFastRes: Integer;
  {$IFDEF CPUX64}
  a, b, m: UInt64;
  {$ELSE}
  a, b, m: Cardinal;
  {$ENDIF}
begin
  if TFastCaseAwareComparer.FUpperBmpReady <> 2 then
    TFastCaseAwareComparer.EnsureUpperBmpTables;
  if aLeftLen = aRightLen then
  begin
    lFastRes := EqualsUtf8EqualLenBmpAsm(aLeft, aRight, aLeftLen);
    if lFastRes >= 0 then
      Exit(lFastRes <> 0);
  end;
{$IFOPT Q+}
  {$DEFINE FASTCASE_EQUTF8SLOW_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE FASTCASE_EQUTF8SLOW_RPLUS}
  {$R-}
{$ENDIF}
  lLeftEnd := aLeft + aLeftLen;
  lRightEnd := aRight + aRightLen;
  while (aLeft < lLeftEnd) and (aRight < lRightEnd) do
  begin
    {$IFDEF CPUX64}
    while (NativeInt(lLeftEnd - aLeft) >= 8) and (NativeInt(lRightEnd - aRight) >= 8) do
    begin
      a := PUInt64(aLeft)^;
      b := PUInt64(aRight)^;
      if ((a or b) and cSwarByteHigh) <> 0 then
        Break;
      if a <> b then
      begin
        if ((a xor b) and cSwarByteBit5) <> 0 then
          Exit(False);
        m := ((a + cSwarByteAdd1) and not (a + cSwarByteAdd2)) and cSwarByteHigh;
        a := a xor (m shr 2);
        m := ((b + cSwarByteAdd1) and not (b + cSwarByteAdd2)) and cSwarByteHigh;
        b := b xor (m shr 2);
        if a <> b then
          Exit(False);
      end;
      Inc(aLeft, 8);
      Inc(aRight, 8);
    end;
    {$ELSE}
    while (NativeInt(lLeftEnd - aLeft) >= 4) and (NativeInt(lRightEnd - aRight) >= 4) do
    begin
      a := PCardinal(aLeft)^;
      b := PCardinal(aRight)^;
      if ((a or b) and $80808080) <> 0 then
        Break;
      if a <> b then
      begin
        if ((a xor b) and $DFDFDFDF) <> 0 then
          Exit(False);
        m := ((a + $1F1F1F1F) and not (a + $05050505)) and $80808080;
        a := a xor (m shr 2);
        m := ((b + $1F1F1F1F) and not (b + $05050505)) and $80808080;
        b := b xor (m shr 2);
        if a <> b then
          Exit(False);
      end;
      Inc(aLeft, 4);
      Inc(aRight, 4);
    end;
    {$ENDIF}
    if (aLeft >= lLeftEnd) or (aRight >= lRightEnd) then
      Break;
    while (aLeft < lLeftEnd) and (aRight < lRightEnd) do
    begin
      b1 := aLeft^;
      b2 := aRight^;
      if (b1 or b2) >= $80 then
        Break;
      if (b1 <> b2) and (TFastCaseAwareComparer.FUpperByteAscii[b1] <> TFastCaseAwareComparer.FUpperByteAscii[b2]) then
        Exit(False);
      Inc(aLeft);
      Inc(aRight);
    end;
    if (aLeft >= lLeftEnd) or (aRight >= lRightEnd) then
      Break;
    b1 := aLeft^;
    b2 := aRight^;
    // Inline 2-byte UTF-8 fast path ($C2..$DF on both sides)
    if (b1 >= $C2) and (b1 <= $DF) and (b2 >= $C2) and (b2 <= $DF) and
      (aLeft + 1 < lLeftEnd) and (aRight + 1 < lRightEnd) then
    begin
      c1 := aLeft[1];
      c2 := aRight[1];
      if ((c1 and $C0) = $80) and ((c2 and $C0) = $80) then
      begin
        Inc(aLeft, 2);
        Inc(aRight, 2);
        if (b1 <> b2) or (c1 <> c2) then
        begin
          cp1 := ((Cardinal(b1 and $1F) shl 6) or (c1 and $3F));
          cp2 := ((Cardinal(b2 and $1F) shl 6) or (c2 and $3F));
          if gUpperBmp[Word(cp1)] <> gUpperBmp[Word(cp2)] then
            Exit(False);
        end;
        Continue;
      end;
    end;
    // Inline identical 3-byte UTF-8 fast skip (e.g. CJK characters)
    if (b1 = b2) and (b1 >= $E0) and (b1 <= $EF) and
      (aLeft + 2 < lLeftEnd) and (aRight + 2 < lRightEnd) then
    begin
      c1 := aLeft[1];
      c2 := aLeft[2];
      if (c1 = aRight[1]) and (c2 = aRight[2]) and
        ((c1 and $C0) = $80) and ((c2 and $C0) = $80) and
        ((b1 > $E0) or (c1 >= $A0)) and ((b1 <> $ED) or (c1 < $A0)) then
      begin
        Inc(aLeft, 3);
        Inc(aRight, 3);
        Continue;
      end;
    end;
    cp1 := ReadUtf8CodePointPtrFast(aLeft, lLeftEnd);
    cp2 := ReadUtf8CodePointPtrFast(aRight, lRightEnd);
    if cp1 <> cp2 then
    begin
      if cp1 <= $FFFF then
        cp1 := gUpperBmp[Word(cp1)];
      if cp2 <= $FFFF then
        cp2 := gUpperBmp[Word(cp2)];
      if cp1 <> cp2 then
        Exit(False);
    end;
  end;
{$IFDEF FASTCASE_EQUTF8SLOW_RPLUS}
  {$UNDEF FASTCASE_EQUTF8SLOW_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF FASTCASE_EQUTF8SLOW_QPLUS}
  {$UNDEF FASTCASE_EQUTF8SLOW_QPLUS}
  {$Q+}
{$ENDIF}
  Result := (aLeft = lLeftEnd) and (aRight = lRightEnd);
end;

function EqualsUtf8IgnoreCaseSlowFull(const aLeft, aRight: UTF8String): Boolean;
begin
  Result := EqualsUtf8IgnoreCaseSlowRange(PByte(Pointer(aLeft)), PByte(Pointer(aRight)), Length(aLeft), Length(aRight));
end;

function EqualsUtf8IgnoreCaseSlowBackup(aLeftOrig, aRightOrig: PByte; aTotalLen, aOffset: NativeInt): Boolean;
var
  lOff, lBack: NativeInt;
begin
  lOff := aOffset;
  lBack := 0;
  // Step back at most 3 continuation bytes so both pointers land on the shared UTF-8 lead byte.
  while (lOff > 0) and (lBack < 3) and
    (((aLeftOrig[lOff] and $C0) = $80) or ((aRightOrig[lOff] and $C0) = $80)) do
  begin
    Dec(lOff);
    Inc(lBack);
  end;
  Result := EqualsUtf8IgnoreCaseSlowRange(aLeftOrig + lOff, aRightOrig + lOff, aTotalLen - lOff, aTotalLen - lOff);
end;
{$ENDIF}

function HashUtf8IgnoreCaseSlow(aData: PByte; aLen: NativeInt): Integer;
const
  cStackCap = 4096;
var
  lStackBuf: array[0..cStackCap - 1] of Byte;
  lHeapBuf, lBuf, lDst, lCur, lEnd: PByte;
  lMaxOut: NativeInt;
  cp: Cardinal;
  {$IFDEF CPUX64}
  x, m: UInt64;
  {$ELSE}
  x, m: Cardinal;
  {$ENDIF}
begin
  // Worst case: a 1-byte malformed byte expands to 2 bytes, a 2-byte BMP char can uppercase to 3 bytes (<= 2x).
  lMaxOut := aLen * 2 + 16;
  lHeapBuf := nil;
  if lMaxOut <= cStackCap then
    lBuf := @lStackBuf[0]
  else begin
    GetMem(lHeapBuf, lMaxOut);
    lBuf := lHeapBuf;
  end;
  try
    lCur := aData;
    lEnd := aData + aLen;
    lDst := lBuf;
    while lCur < lEnd do
    begin
      {$IFDEF CPUX64}
      while NativeInt(lEnd - lCur) >= 8 do
      begin
        x := PUInt64(lCur)^;
        if (x and cSwarByteHigh) <> 0 then
          Break;
        m := ((x + cSwarByteAdd1) and not (x + cSwarByteAdd2)) and cSwarByteHigh;
        PUInt64(lDst)^ := x xor (m shr 2);
        Inc(lCur, 8);
        Inc(lDst, 8);
      end;
      {$ELSE}
      while NativeInt(lEnd - lCur) >= 4 do
      begin
        x := PCardinal(lCur)^;
        if (x and $80808080) <> 0 then
          Break;
        m := ((x + $1F1F1F1F) and not (x + $05050505)) and $80808080;
        PCardinal(lDst)^ := x xor (m shr 2);
        Inc(lCur, 4);
        Inc(lDst, 4);
      end;
      {$ENDIF}
      if lCur >= lEnd then
        Break;
      if lCur^ < $80 then
      begin
        lDst^ := TFastCaseAwareComparer.FUpperByteAscii[lCur^];
        Inc(lCur);
        Inc(lDst);
      end else begin
        cp := ReadUtf8CodePointPtrFast(lCur, lEnd);
        if cp <= $FFFF then
          cp := TFastCaseAwareComparer.FoldCharValue(Char(cp)); //PALOFF cp is bounded to BMP
        if cp < $80 then
        begin
          lDst^ := Byte(cp);
          Inc(lDst);
        end else if cp <= $7FF then
        begin
          lDst[0] := Byte($C0 or (cp shr 6));
          lDst[1] := Byte($80 or (cp and $3F));
          Inc(lDst, 2);
        end else if cp <= $FFFF then
        begin
          lDst[0] := Byte($E0 or (cp shr 12));
          lDst[1] := Byte($80 or ((cp shr 6) and $3F));
          lDst[2] := Byte($80 or (cp and $3F));
          Inc(lDst, 3);
        end else if cp <= $10FFFF then
        begin
          lDst[0] := Byte($F0 or (cp shr 18));
          lDst[1] := Byte($80 or ((cp shr 12) and $3F));
          lDst[2] := Byte($80 or ((cp shr 6) and $3F));
          lDst[3] := Byte($80 or (cp and $3F));
          Inc(lDst, 4);
        end else begin
          // Malformed byte ($110000 + rawByte): $FF never occurs in valid UTF-8, preserving distinctness.
          lDst[0] := $FF;
          lDst[1] := Byte(cp and $FF);
          Inc(lDst, 2);
        end;
      end;
    end;
    Result := Integer(TFastCaseAwareComparer.HashBytes(lBuf, NativeInt(lDst - lBuf)));
  finally
    if lHeapBuf <> nil then
      FreeMem(lHeapBuf);
  end;
end;

class function TFastCaseAwareComparer.OrdinalUtf8: IEqualityComparer<UTF8String>;
begin
  Result := FOrdinalUtf8Comparer;
end;

class function TFastCaseAwareComparer.OrdinalIgnoreCaseUtf8: IEqualityComparer<UTF8String>;
begin
  Result := FOrdinalIgnoreCaseUtf8Comparer;
end;

class function TFastCaseAwareComparer.EqualsOrdinalUtf8(const aLeft, aRight: UTF8String): Boolean;
var
  lLen: NativeInt;
  lLeftPtr, lRightPtr, lEndPtr: PByte;
begin
  if Pointer(aLeft) = Pointer(aRight) then
    Exit(True);
  lLen := Length(aLeft);
  if lLen <> Length(aRight) then
    Exit(False);
  if lLen = 0 then
    Exit(True);
  lLeftPtr := PByte(PAnsiChar(aLeft));
  lRightPtr := PByte(PAnsiChar(aRight));
  {$IFDEF CPUX64}
  if lLen <= 32 then
  begin
    if lLen >= 8 then
    begin
      if PUInt64(lLeftPtr)^ <> PUInt64(lRightPtr)^ then
        Exit(False);
      if lLen > 16 then
      begin
        if PUInt64(lLeftPtr + 8)^ <> PUInt64(lRightPtr + 8)^ then
          Exit(False);
        if (lLen > 24) and (PUInt64(lLeftPtr + 16)^ <> PUInt64(lRightPtr + 16)^) then
          Exit(False);
      end;
      Exit(PUInt64(lLeftPtr + lLen - 8)^ = PUInt64(lRightPtr + lLen - 8)^);
    end;
    if lLen >= 4 then
      Exit((PCardinal(lLeftPtr)^ = PCardinal(lRightPtr)^) and
           (PCardinal(lLeftPtr + lLen - 4)^ = PCardinal(lRightPtr + lLen - 4)^));
    Exit((lLeftPtr[0] = lRightPtr[0]) and (lLeftPtr[lLen shr 1] = lRightPtr[lLen shr 1]) and
         (lLeftPtr[lLen - 1] = lRightPtr[lLen - 1]));
  end;
  lEndPtr := lLeftPtr + lLen;
  while NativeInt(lEndPtr - lLeftPtr) >= 8 do
  begin
    if PUInt64(lLeftPtr)^ <> PUInt64(lRightPtr)^ then
      Exit(False);
    Inc(lLeftPtr, 8);
    Inc(lRightPtr, 8);
  end;
  Result := PUInt64(lEndPtr - 8)^ = PUInt64(PByte(PAnsiChar(aRight)) + lLen - 8)^;
  {$ELSE}
  if lLen <= 16 then
  begin
    if lLen >= 4 then
    begin
      if PCardinal(lLeftPtr)^ <> PCardinal(lRightPtr)^ then
        Exit(False);
      if lLen > 8 then
      begin
        if PCardinal(lLeftPtr + 4)^ <> PCardinal(lRightPtr + 4)^ then
          Exit(False);
        if (lLen > 12) and (PCardinal(lLeftPtr + 8)^ <> PCardinal(lRightPtr + 8)^) then
          Exit(False);
      end;
      Exit(PCardinal(lLeftPtr + lLen - 4)^ = PCardinal(lRightPtr + lLen - 4)^);
    end;
    Exit((lLeftPtr[0] = lRightPtr[0]) and (lLeftPtr[lLen shr 1] = lRightPtr[lLen shr 1]) and
         (lLeftPtr[lLen - 1] = lRightPtr[lLen - 1]));
  end;
  lEndPtr := lLeftPtr + lLen;
  while NativeInt(lEndPtr - lLeftPtr) >= 4 do
  begin
    if PCardinal(lLeftPtr)^ <> PCardinal(lRightPtr)^ then
      Exit(False);
    Inc(lLeftPtr, 4);
    Inc(lRightPtr, 4);
  end;
  Result := PCardinal(lEndPtr - 4)^ = PCardinal(PByte(PAnsiChar(aRight)) + lLen - 4)^;
  {$ENDIF}
end;

class function TFastCaseAwareComparer.EqualsCaseInsensitiveUtf8(const aLeft, aRight: UTF8String): Boolean;
var
  lLeftPtr, lLeftEnd, lRightPtr, lRightEnd: PByte;
  b1, b2: Byte;
  cp1, cp2: Cardinal;
  {$IFDEF CPUX64}
  a, b, m: UInt64;
  {$ELSE}
  a, b, m: Cardinal;
  {$ENDIF}
begin
  if Pointer(aLeft) = Pointer(aRight) then
    Exit(True);
  lLeftPtr := PByte(PAnsiChar(aLeft));
  lLeftEnd := lLeftPtr + Length(aLeft);
  lRightPtr := PByte(PAnsiChar(aRight));
  lRightEnd := lRightPtr + Length(aRight);

{$IFOPT Q+}
  {$DEFINE FASTCASE_UTF8EQ_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE FASTCASE_UTF8EQ_RPLUS}
  {$R-}
{$ENDIF}
  // SWAR ASCII fast path: processes 8 bytes/iter (Win64) or 4 bytes/iter (Win32) while both sides stay ASCII.
  {$IFDEF CPUX64}
  while (NativeInt(lLeftEnd - lLeftPtr) >= 8) and (NativeInt(lRightEnd - lRightPtr) >= 8) do
  begin
    a := PUInt64(lLeftPtr)^;
    b := PUInt64(lRightPtr)^;
    if ((a or b) and cSwarByteHigh) <> 0 then
      Break;
    if a <> b then
    begin
      if ((a xor b) and cSwarByteBit5) <> 0 then
        Exit(False);
      m := ((a + cSwarByteAdd1) and not (a + cSwarByteAdd2)) and cSwarByteHigh;
      a := a xor (m shr 2);
      m := ((b + cSwarByteAdd1) and not (b + cSwarByteAdd2)) and cSwarByteHigh;
      b := b xor (m shr 2);
      if a <> b then
        Exit(False);
    end;
    Inc(lLeftPtr, 8);
    Inc(lRightPtr, 8);
  end;
  {$ELSE}
  while (NativeInt(lLeftEnd - lLeftPtr) >= 4) and (NativeInt(lRightEnd - lRightPtr) >= 4) do
  begin
    a := PCardinal(lLeftPtr)^;
    b := PCardinal(lRightPtr)^;
    if ((a or b) and $80808080) <> 0 then
      Break;
    if a <> b then
    begin
      if ((a xor b) and $DFDFDFDF) <> 0 then
        Exit(False);
      m := ((a + $1F1F1F1F) and not (a + $05050505)) and $80808080;
      a := a xor (m shr 2);
      m := ((b + $1F1F1F1F) and not (b + $05050505)) and $80808080;
      b := b xor (m shr 2);
      if a <> b then
        Exit(False);
    end;
    Inc(lLeftPtr, 4);
    Inc(lRightPtr, 4);
  end;
  {$ENDIF}

  while (lLeftPtr < lLeftEnd) and (lRightPtr < lRightEnd) do
  begin
    b1 := lLeftPtr^;
    b2 := lRightPtr^;
    if (b1 < $80) and (b2 < $80) then
    begin
      if FUpperByteAscii[b1] <> FUpperByteAscii[b2] then
        Exit(False);
      Inc(lLeftPtr);
      Inc(lRightPtr);
    end else begin
      cp1 := ReadUtf8CodePointPtrFast(lLeftPtr, lLeftEnd);
      cp2 := ReadUtf8CodePointPtrFast(lRightPtr, lRightEnd);
      if cp1 <> cp2 then
      begin
        if cp1 <= $FFFF then
          cp1 := FoldCharValue(Char(cp1));
        if cp2 <= $FFFF then
          cp2 := FoldCharValue(Char(cp2));
        if cp1 <> cp2 then
          Exit(False);
      end;
    end;
  end;
{$IFDEF FASTCASE_UTF8EQ_RPLUS}
  {$UNDEF FASTCASE_UTF8EQ_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF FASTCASE_UTF8EQ_QPLUS}
  {$UNDEF FASTCASE_UTF8EQ_QPLUS}
  {$Q+}
{$ENDIF}
  Result := (lLeftPtr = lLeftEnd) and (lRightPtr = lRightEnd);
end;

class function TFastCaseAwareComparer.HashOrdinalUtf8(const aValue: UTF8String): Integer;
var
  lLen: NativeInt;
begin
  lLen := Length(aValue);
  if lLen = 0 then
    Exit(Integer(cHashPrime32_5));
  Result := Integer(HashBytes(PByte(PAnsiChar(aValue)), lLen));
end;

class function TFastCaseAwareComparer.HashCaseInsensitiveUtf8(const aValue: UTF8String): Integer;
var
  lLen: NativeInt;
  p, lEnd, lLimit: PByte;
  {$IFDEF CPUX64}
  x0, x1, x2, x3, x4, x5, x6, x7, m, h, v1, v2, v3, v4: UInt64;
  {$ELSE}
  x0, x1, x2, x3, x4, x5, x6, x7, m, h, v1, v2, v3, v4: Cardinal;
  {$ENDIF}
  b0, b1, b2: Byte;
begin
{$IFOPT Q+}
  {$DEFINE FASTCASE_UTF8HASH_QPLUS}
  {$Q-}
{$ENDIF}
{$IFOPT R+}
  {$DEFINE FASTCASE_UTF8HASH_RPLUS}
  {$R-}
{$ENDIF}
  lLen := Length(aValue);
  if lLen = 0 then
    Exit(Integer(cHashPrime32_5));
  p := PByte(PAnsiChar(aValue));

  // Pure-ASCII SWAR fast path matches HashBytes(FoldedCanonicalBytes) bit-for-bit;
  // any byte >= $80 branches to HashUtf8IgnoreCaseSlow which produces the identical canonical hash.
  {$IFDEF CPUX64}
  if lLen <= 16 then
  begin
    if lLen >= 8 then
    begin
      x0 := PUInt64(p)^;
      x1 := PUInt64(p + lLen - 8)^;
      if ((x0 or x1) and cSwarByteHigh) <> 0 then
        Exit(HashUtf8IgnoreCaseSlow(p, lLen));
      m := ((x0 + cSwarByteAdd1) and not (x0 + cSwarByteAdd2)) and cSwarByteHigh;
      x0 := x0 xor (m shr 2);
      m := ((x1 + cSwarByteAdd1) and not (x1 + cSwarByteAdd2)) and cSwarByteHigh;
      x1 := x1 xor (m shr 2);
    end else if lLen >= 4 then
    begin
      x0 := PCardinal(p)^;
      x1 := PCardinal(p + lLen - 4)^;
      if ((x0 or x1) and $80808080) <> 0 then
        Exit(HashUtf8IgnoreCaseSlow(p, lLen));
      x0 := x0 xor ((((x0 + $1F1F1F1F) and not (x0 + $05050505)) and $80808080) shr 2);
      x1 := x1 xor ((((x1 + $1F1F1F1F) and not (x1 + $05050505)) and $80808080) shr 2);
    end else begin
      b0 := p[0];
      b1 := p[lLen shr 1];
      b2 := p[lLen - 1];
      if ((b0 or b1 or b2) and $80) <> 0 then
        Exit(HashUtf8IgnoreCaseSlow(p, lLen));
      x0 := UInt64(FUpperByteAscii[b0]) or (UInt64(FUpperByteAscii[b1]) shl 8) or (UInt64(FUpperByteAscii[b2]) shl 16);
      x1 := 0;
    end;
    h := (x0 xor cHashPrime64_1) * (x1 xor cHashPrime64_2 xor UInt64(lLen));
    h := (h xor (h shr 32)) * cHashPrime64_3;
    Exit(Integer(h xor (h shr 32)));
  end;

  if lLen <= 32 then
  begin
    x0 := PUInt64(p)^;
    x1 := PUInt64(p + 8)^;
    x2 := PUInt64(p + lLen - 16)^;
    x3 := PUInt64(p + lLen - 8)^;
    if ((x0 or x1 or x2 or x3) and cSwarByteHigh) <> 0 then
      Exit(HashUtf8IgnoreCaseSlow(p, lLen));
    x0 := x0 xor ((((x0 + cSwarByteAdd1) and not (x0 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x1 := x1 xor ((((x1 + cSwarByteAdd1) and not (x1 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x2 := x2 xor ((((x2 + cSwarByteAdd1) and not (x2 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x3 := x3 xor ((((x3 + cSwarByteAdd1) and not (x3 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    v1 := ((x0 xor cHashPrime64_1) * cHashPrime64_2) xor ((x1 xor cHashPrime64_3) * cHashPrime64_4);
    v2 := ((x2 xor cHashPrime64_2) * cHashPrime64_3) xor ((x3 xor cHashPrime64_4) * cHashPrime64_1);
    h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 + UInt64(lLen);
    h := (h xor (h shr 33)) * cHashPrime64_2;
    Exit(Integer(h xor (h shr 29)));
  end;

  if lLen <= 64 then
  begin
    x0 := PUInt64(p)^;
    x1 := PUInt64(p + 8)^;
    x2 := PUInt64(p + 16)^;
    x3 := PUInt64(p + 24)^;
    x4 := PUInt64(p + lLen - 32)^;
    x5 := PUInt64(p + lLen - 24)^;
    x6 := PUInt64(p + lLen - 16)^;
    x7 := PUInt64(p + lLen - 8)^;
    if ((x0 or x1 or x2 or x3 or x4 or x5 or x6 or x7) and cSwarByteHigh) <> 0 then
      Exit(HashUtf8IgnoreCaseSlow(p, lLen));
    x0 := x0 xor ((((x0 + cSwarByteAdd1) and not (x0 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x1 := x1 xor ((((x1 + cSwarByteAdd1) and not (x1 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x2 := x2 xor ((((x2 + cSwarByteAdd1) and not (x2 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x3 := x3 xor ((((x3 + cSwarByteAdd1) and not (x3 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x4 := x4 xor ((((x4 + cSwarByteAdd1) and not (x4 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x5 := x5 xor ((((x5 + cSwarByteAdd1) and not (x5 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x6 := x6 xor ((((x6 + cSwarByteAdd1) and not (x6 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x7 := x7 xor ((((x7 + cSwarByteAdd1) and not (x7 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    v1 := ((x0 xor cHashPrime64_1) * cHashPrime64_2) xor ((x1 xor cHashPrime64_3) * cHashPrime64_4);
    v2 := ((x2 xor cHashPrime64_2) * cHashPrime64_3) xor ((x3 xor cHashPrime64_4) * cHashPrime64_1);
    v3 := ((x4 xor cHashPrime64_3) * cHashPrime64_4) xor ((x5 xor cHashPrime64_1) * cHashPrime64_2);
    v4 := ((x6 xor cHashPrime64_4) * cHashPrime64_1) xor ((x7 xor cHashPrime64_2) * cHashPrime64_3);
    h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 +
         (v3 xor (v3 shr 33)) * cHashPrime64_2 + (v4 xor (v4 shr 27)) * cHashPrime64_3 + UInt64(lLen);
    h := (h xor (h shr 33)) * cHashPrime64_2;
    Exit(Integer(h xor (h shr 29)));
  end;

  v1 := cHashPrime64_1;
  v2 := cHashPrime64_2;
  v3 := cHashPrime64_3;
  v4 := cHashPrime64_4;
  lEnd := p + lLen;
  lLimit := lEnd - 32;
  while p <= lLimit do
  begin
    x0 := PUInt64(p)^;
    x1 := PUInt64(p + 8)^;
    x2 := PUInt64(p + 16)^;
    x3 := PUInt64(p + 24)^;
    if ((x0 or x1 or x2 or x3) and cSwarByteHigh) <> 0 then
      Exit(HashUtf8IgnoreCaseSlow(PByte(PAnsiChar(aValue)), lLen));
    x0 := x0 xor ((((x0 + cSwarByteAdd1) and not (x0 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x1 := x1 xor ((((x1 + cSwarByteAdd1) and not (x1 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x2 := x2 xor ((((x2 + cSwarByteAdd1) and not (x2 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    x3 := x3 xor ((((x3 + cSwarByteAdd1) and not (x3 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
    v1 := (v1 xor x0) * cHashPrime64_2;
    v2 := (v2 xor x1) * cHashPrime64_3;
    v3 := (v3 xor x2) * cHashPrime64_4;
    v4 := (v4 xor x3) * cHashPrime64_1;
    Inc(p, 32);
  end;
  x0 := PUInt64(lEnd - 32)^;
  x1 := PUInt64(lEnd - 24)^;
  x2 := PUInt64(lEnd - 16)^;
  x3 := PUInt64(lEnd - 8)^;
  if ((x0 or x1 or x2 or x3) and cSwarByteHigh) <> 0 then
    Exit(HashUtf8IgnoreCaseSlow(PByte(PAnsiChar(aValue)), lLen));
  x0 := x0 xor ((((x0 + cSwarByteAdd1) and not (x0 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
  x1 := x1 xor ((((x1 + cSwarByteAdd1) and not (x1 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
  x2 := x2 xor ((((x2 + cSwarByteAdd1) and not (x2 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
  x3 := x3 xor ((((x3 + cSwarByteAdd1) and not (x3 + cSwarByteAdd2)) and cSwarByteHigh) shr 2);
  v1 := (v1 xor x0) * cHashPrime64_2;
  v2 := (v2 xor x1) * cHashPrime64_3;
  v3 := (v3 xor x2) * cHashPrime64_4;
  v4 := (v4 xor x3) * cHashPrime64_1;
  h := (v1 xor (v1 shr 31)) + (v2 xor (v2 shr 29)) * cHashPrime64_1 +
       (v3 xor (v3 shr 33)) * cHashPrime64_2 + (v4 xor (v4 shr 27)) * cHashPrime64_3 + UInt64(lLen);
  h := (h xor (h shr 33)) * cHashPrime64_2;
  Result := Integer(h xor (h shr 29));
  {$ELSE}
  if lLen <= 8 then
  begin
    if lLen >= 4 then
    begin
      x0 := PCardinal(p)^;
      x1 := PCardinal(p + lLen - 4)^;
      if ((x0 or x1) and $80808080) <> 0 then
        Exit(HashUtf8IgnoreCaseSlow(p, lLen));
      m := ((x0 + $1F1F1F1F) and not (x0 + $05050505)) and $80808080;
      x0 := x0 xor (m shr 2);
      m := ((x1 + $1F1F1F1F) and not (x1 + $05050505)) and $80808080;
      x1 := x1 xor (m shr 2);
    end else begin
      b0 := p[0];
      b1 := p[lLen shr 1];
      b2 := p[lLen - 1];
      if ((b0 or b1 or b2) and $80) <> 0 then
        Exit(HashUtf8IgnoreCaseSlow(p, lLen));
      x0 := Cardinal(FUpperByteAscii[b0]) or (Cardinal(FUpperByteAscii[b1]) shl 8) or (Cardinal(FUpperByteAscii[b2]) shl 16);
      x1 := 0;
    end;
    h := ((x0 xor cHashPrime32_1) * cHashPrime32_2) xor ((x1 xor cHashPrime32_3 xor Cardinal(lLen)) * cHashPrime32_4);
    h := (h xor (h shr 15)) * cHashPrime32_2;
    Exit(Integer(h xor (h shr 13)));
  end;

  if lLen <= 16 then
  begin
    x0 := PCardinal(p)^;
    x1 := PCardinal(p + 4)^;
    x2 := PCardinal(p + lLen - 8)^;
    x3 := PCardinal(p + lLen - 4)^;
    if ((x0 or x1 or x2 or x3) and $80808080) <> 0 then
      Exit(HashUtf8IgnoreCaseSlow(p, lLen));
    x0 := x0 xor ((((x0 + $1F1F1F1F) and not (x0 + $05050505)) and $80808080) shr 2);
    x1 := x1 xor ((((x1 + $1F1F1F1F) and not (x1 + $05050505)) and $80808080) shr 2);
    x2 := x2 xor ((((x2 + $1F1F1F1F) and not (x2 + $05050505)) and $80808080) shr 2);
    x3 := x3 xor ((((x3 + $1F1F1F1F) and not (x3 + $05050505)) and $80808080) shr 2);
    v1 := ((x0 xor cHashPrime32_1) * cHashPrime32_2) xor ((x1 xor cHashPrime32_3) * cHashPrime32_4);
    v2 := ((x2 xor cHashPrime32_2) * cHashPrime32_3) xor ((x3 xor cHashPrime32_4) * cHashPrime32_1);
    h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 + Cardinal(lLen);
    h := (h xor (h shr 16)) * cHashPrime32_2;
    Exit(Integer(h xor (h shr 13)));
  end;

  if lLen <= 32 then
  begin
    x0 := PCardinal(p)^;
    x1 := PCardinal(p + 4)^;
    x2 := PCardinal(p + 8)^;
    x3 := PCardinal(p + 12)^;
    x4 := PCardinal(p + lLen - 16)^;
    x5 := PCardinal(p + lLen - 12)^;
    x6 := PCardinal(p + lLen - 8)^;
    x7 := PCardinal(p + lLen - 4)^;
    if ((x0 or x1 or x2 or x3 or x4 or x5 or x6 or x7) and $80808080) <> 0 then
      Exit(HashUtf8IgnoreCaseSlow(p, lLen));
    x0 := x0 xor ((((x0 + $1F1F1F1F) and not (x0 + $05050505)) and $80808080) shr 2);
    x1 := x1 xor ((((x1 + $1F1F1F1F) and not (x1 + $05050505)) and $80808080) shr 2);
    x2 := x2 xor ((((x2 + $1F1F1F1F) and not (x2 + $05050505)) and $80808080) shr 2);
    x3 := x3 xor ((((x3 + $1F1F1F1F) and not (x3 + $05050505)) and $80808080) shr 2);
    x4 := x4 xor ((((x4 + $1F1F1F1F) and not (x4 + $05050505)) and $80808080) shr 2);
    x5 := x5 xor ((((x5 + $1F1F1F1F) and not (x5 + $05050505)) and $80808080) shr 2);
    x6 := x6 xor ((((x6 + $1F1F1F1F) and not (x6 + $05050505)) and $80808080) shr 2);
    x7 := x7 xor ((((x7 + $1F1F1F1F) and not (x7 + $05050505)) and $80808080) shr 2);
    v1 := ((x0 xor cHashPrime32_1) * cHashPrime32_2) xor ((x1 xor cHashPrime32_3) * cHashPrime32_4);
    v2 := ((x2 xor cHashPrime32_2) * cHashPrime32_3) xor ((x3 xor cHashPrime32_4) * cHashPrime32_1);
    v3 := ((x4 xor cHashPrime32_3) * cHashPrime32_4) xor ((x5 xor cHashPrime32_1) * cHashPrime32_2);
    v4 := ((x6 xor cHashPrime32_4) * cHashPrime32_1) xor ((x7 xor cHashPrime32_2) * cHashPrime32_3);
    h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 +
         (v3 xor (v3 shr 17)) * cHashPrime32_2 + (v4 xor (v4 shr 11)) * cHashPrime32_3 + Cardinal(lLen);
    h := (h xor (h shr 16)) * cHashPrime32_2;
    Exit(Integer(h xor (h shr 13)));
  end;

  v1 := cHashPrime32_1;
  v2 := cHashPrime32_2;
  v3 := cHashPrime32_3;
  v4 := cHashPrime32_4;
  lEnd := p + lLen;
  lLimit := lEnd - 16;
  while p <= lLimit do
  begin
    x0 := PCardinal(p)^;
    x1 := PCardinal(p + 4)^;
    x2 := PCardinal(p + 8)^;
    x3 := PCardinal(p + 12)^;
    if ((x0 or x1 or x2 or x3) and $80808080) <> 0 then
      Exit(HashUtf8IgnoreCaseSlow(PByte(PAnsiChar(aValue)), lLen));
    x0 := x0 xor ((((x0 + $1F1F1F1F) and not (x0 + $05050505)) and $80808080) shr 2);
    x1 := x1 xor ((((x1 + $1F1F1F1F) and not (x1 + $05050505)) and $80808080) shr 2);
    x2 := x2 xor ((((x2 + $1F1F1F1F) and not (x2 + $05050505)) and $80808080) shr 2);
    x3 := x3 xor ((((x3 + $1F1F1F1F) and not (x3 + $05050505)) and $80808080) shr 2);
    v1 := (v1 xor x0) * cHashPrime32_2;
    v2 := (v2 xor x1) * cHashPrime32_3;
    v3 := (v3 xor x2) * cHashPrime32_4;
    v4 := (v4 xor x3) * cHashPrime32_1;
    Inc(p, 16);
  end;
  x0 := PCardinal(lEnd - 16)^;
  x1 := PCardinal(lEnd - 12)^;
  x2 := PCardinal(lEnd - 8)^;
  x3 := PCardinal(lEnd - 4)^;
  if ((x0 or x1 or x2 or x3) and $80808080) <> 0 then
    Exit(HashUtf8IgnoreCaseSlow(PByte(PAnsiChar(aValue)), lLen));
  x0 := x0 xor ((((x0 + $1F1F1F1F) and not (x0 + $05050505)) and $80808080) shr 2);
  x1 := x1 xor ((((x1 + $1F1F1F1F) and not (x1 + $05050505)) and $80808080) shr 2);
  x2 := x2 xor ((((x2 + $1F1F1F1F) and not (x2 + $05050505)) and $80808080) shr 2);
  x3 := x3 xor ((((x3 + $1F1F1F1F) and not (x3 + $05050505)) and $80808080) shr 2);
  v1 := (v1 xor x0) * cHashPrime32_2;
  v2 := (v2 xor x1) * cHashPrime32_3;
  v3 := (v3 xor x2) * cHashPrime32_4;
  v4 := (v4 xor x3) * cHashPrime32_1;
  h := (v1 xor (v1 shr 15)) + (v2 xor (v2 shr 13)) * cHashPrime32_1 +
       (v3 xor (v3 shr 17)) * cHashPrime32_2 + (v4 xor (v4 shr 11)) * cHashPrime32_3 + Cardinal(lLen);
  h := (h xor (h shr 16)) * cHashPrime32_2;
  Result := Integer(h xor (h shr 13));
  {$ENDIF}
{$IFDEF FASTCASE_UTF8HASH_RPLUS}
  {$UNDEF FASTCASE_UTF8HASH_RPLUS}
  {$R+}
{$ENDIF}
{$IFDEF FASTCASE_UTF8HASH_QPLUS}
  {$UNDEF FASTCASE_UTF8HASH_QPLUS}
  {$Q+}
{$ENDIF}
end;

function TFastCaseAwareComparer.Equals(const aLeft, aRight: UTF8String): Boolean;
begin
  if FCaseSensitive then
  begin
    {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
    if gHasAesFast then
      Exit(FOrdinalUtf8Comparer.Equals(aLeft, aRight));
    {$ENDIF}
    Exit(EqualsOrdinalUtf8(aLeft, aRight));
  end;
  {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
  if gHasAesFast then
    Exit(FOrdinalIgnoreCaseUtf8Comparer.Equals(aLeft, aRight));
  {$ENDIF}
  Result := EqualsCaseInsensitiveUtf8(aLeft, aRight);
end;

function TFastCaseAwareComparer.GetHashCode(const aValue: UTF8String): Integer;
begin
  if FCaseSensitive then
  begin
    {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
    if gHasAesFast then
      Exit(FOrdinalUtf8Comparer.GetHashCode(aValue));
    {$ENDIF}
    Exit(HashOrdinalUtf8(aValue));
  end;
  {$IF defined(MSWINDOWS) and (defined(CPUX64) or defined(CPUX86))}
  if gHasAesFast then
    Exit(FOrdinalIgnoreCaseUtf8Comparer.GetHashCode(aValue));
  {$ENDIF}
  Result := HashCaseInsensitiveUtf8(aValue);
end;

{ TStringComparerHelper }
class function TStringComparerHelper.OrdinalIgnoreCase: TCustomComparer<string>;
begin
  Result := TIStringComparer.Ordinal;
end;

{ TRegExHelper.TProcAdapter. }

constructor TRegExHelper.TProcAdapter.Create(const aProc: TMatchEvaluatorProc);
begin
  inherited Create;
  fProc := aProc;
end;

function TRegExHelper.TProcAdapter.Invoke(const match: TMatch): string;
begin
  Result := fProc(match);
end;

{ TRegExHelper }

function TRegExHelper.Replace(const input: string; Evaluator: TMatchEvaluatorProc): string;
var
  lAdapter: TProcAdapter;
begin
  gc(lAdapter, TProcAdapter.Create(Evaluator));
  // Call the built-in instance overload that expects 'of object'
  Result := self.Replace(input, lAdapter.Invoke);
end;

function TRegExHelper.Replace(const input: string; Evaluator: TMatchEvaluatorProc; Count: integer): string;
var
  lAdapter: TProcAdapter;
begin
  gc(lAdapter, TProcAdapter.Create(Evaluator));
  Result := self.Replace(input, lAdapter.Invoke, Count);
end;

class function TRegExHelper.Replace(const input, pattern: string; Evaluator: TMatchEvaluatorProc): string;
var
  lAdapter: TProcAdapter;
  lRe: TRegEx;
begin
  gc(lAdapter, TProcAdapter.Create(Evaluator));
  lRe := TRegEx.Create(pattern);
  Result := lRe.Replace(input, lAdapter.Invoke);
end;

class function TRegExHelper.Replace(const input, pattern: string; Evaluator: TMatchEvaluatorProc; Options: TRegExOptions): string;
var
  lAdapter: TProcAdapter;
  lRe: TRegEx;
begin
  gc(lAdapter, TProcAdapter.Create(Evaluator));
  lRe := TRegEx.Create(pattern, Options);
  Result := lRe.Replace(input, lAdapter.Invoke);
end;

function PrettyElapsed(const aMs: Int64): string;
var
  ms, s, m, h: Int64;
begin
  ms := aMs;
  s := ms div 1000;
  ms := ms mod 1000;
  m := s div 60;
  s := s mod 60;
  h := m div 60;
  m := m mod 60;
  if h > 0 then exit(Format('%dh %dm %ds %dms', [h, m, s, ms]));
  if m > 0 then exit(Format('%dm %ds %dms', [m, s, ms]));
  if s > 0 then exit(Format('%ds %dms', [s, ms]));
  Result := Format('%dms', [ms]);
end;

function i2s(const i: integer): string;
begin
  Result := i.ToString;
end;

function floatToHex(const f: double; aMinLength: integer = SizeOf(double) * 2): string;
var
  s: string;
  lToDel, lDiff: integer;
begin
  SetLength(s, SizeOf(f) * 2);
  BinToHex(@f, PChar(s), SizeOf(f));

  lDiff := aMinLength - length(s);
  if lDiff > 0 then
    s := stringOfChar('0', lDiff) + s
  else if lDiff < 0 then
  begin
    lToDel := 0;
    for var X := 1 to length(s) do
    begin
      if (s[X] = '0') then
        Inc(lToDel)
      else
        break;
      Inc(lDiff);
      if lDiff = 0 then
        break;
    end;
    if lToDel <> 0 then
      delete(s, 1, lToDel);
    if s = '' then
      s := '0';
  end;
  Result := s;
end;

Function PrettyPrintSize(Const ByteCount: int64): String;
Const
  n = 1 / (1024 * 1024);
Begin
  Result := MegaBytesToStr(ByteCount * n);
End;

Function MegaBytesToStr(Const MegaByteCount: extended): String;
Const
  nKb = 1024;
  nbytes = 1024 * 1024;
  nGb = 1 / 1024;
  ntb = 1 / (1024 * 1024);
  nPB = 1 / (1024 * 1024 * 1024);
Var
  f: extended;
Begin

  f := MegaByteCount * nPB;
  If f >= 1 Then
    Exit(fstr(f, 2, 2) + ' Petabyte');

  f := MegaByteCount * ntb;
  If f >= 1 Then
    Exit(fstr(f, 2, 2) + ' TB');

  f := MegaByteCount * nGb;
  If f >= 1 Then
    Exit(fstr(f, 2, 2) + ' GB');

  If MegaByteCount >= 1 Then
    Exit(fstr(MegaByteCount, 2, 2) + ' MB');

  f := MegaByteCount * nKb;
  If f >= 1 Then
    Exit(fstr(f, 2, 2) + ' KB');

  Result := IntToStr(round(MegaByteCount * nbytes)) + ' B';
End;

Function ParseStatement(Const Statement: String; Const params: TArray<String>; Const Token: char = ':'): String;
Var
  ParamCount: Integer;
  x: Integer;
  s, n, v: String;
Begin
  s := Statement;
  ParamCount := Length(params) Div 2;
  For x := 0 To ParamCount - 1 Do
  Begin
    n := params[x * 2];
    v := params[x * 2 + 1];

    s := StringReplace(s, Token + n + Token, v, [rfReplaceAll, rfIgnoreCase]);
  End;

  Result := s;
End;

end.
