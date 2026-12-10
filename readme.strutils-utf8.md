# Native UTF-8 filtering and comparison

Use `TFilterExUtf8` when our input is already `UTF8String`. It parses once and retains UTF-8 terms. `Matches`, the UTF8String mask overloads, and the UTF-8 equality/hash methods allocate no temporary strings or heap blocks on successful calls. They decode individual scalar values directly from bytes; they never convert whole inputs to `UnicodeString`.

```pascal
var
  lFilter: TFilterExUtf8;
  lText: UTF8String;
  lComparer: IEqualityComparer<UTF8String>;
begin
  lFilter := TFilterExUtf8.Create('invoice !draft *.pdf');
  lText := 'invoice-2026.pdf';
  Assert(lFilter.Matches(lText));
  lComparer := TFastCaseAwareComparer.OrdinalIgnoreCaseUtf8;
  Assert(lComparer.Equals(lText, UTF8String('INVOICE-2026.PDF')));
end;
```

When constructing test/input text from a single non-ASCII character, use `UTF8String(string(c))` or `UTF8Encode`, not `UTF8String(c)`: Delphi can treat the latter as a one-byte character cast rather than UTF-8 encoding.

Pass `TFastCaseAwareComparer.OrdinalUtf8` or `.OrdinalIgnoreCaseUtf8` to `TDictionary<UTF8String, TValue>.Create`. The factories return shared, immutable comparer instances. The original `TFilterEx` and Unicode comparer APIs retain their existing behavior.

## Filter syntax

- Plain terms are case-insensitive substrings; separate terms with ASCII whitespace for AND.
- `a|b` requires either alternative. `!term` negates a term or OR group.
- Quotes retain whitespace or `|` within a term; doubled quotes inside quotes represent a literal quote.
- `prefix*`, `*suffix` and `*substring*` use dedicated matching paths.
- Masks support `*`, `?`, `[abc]`, `[!abc]` and `[a-z]`. Masks match the whole input.
- An empty/default filter accepts every input. As in `TFilterEx`, `**` becomes an empty contains term and does not match.

`StringMatches(UTF8String, UTF8String, aCaseSensitive)` uses the native mask engine. `MatchesFilter(UTF8String, TArray<UTF8String>)` checks case-insensitive masks; an empty array accepts every input. Invalid or descending character-set ranges raise `EMaskException`. Prepared filters validate masks during creation.

## Text semantics

- Case-insensitive matching uses the same simple BMP uppercase mapping as `TFastCaseAwareComparer`, through the installed Delphi RTL. There are no expansions such as sharp-s to `SS`, normalization, or locale-sensitive collation. Supplementary characters remain case-sensitive, matching the existing comparer contract.
- `?` consumes one Unicode scalar, so one `?` matches an emoji. Embedded NULs and line breaks are ordinary characters.
- Malformed UTF-8 consumes one offending byte at a time. Such bytes remain distinct opaque values, rather than becoming replacement characters. Ordinal comparison always compares the original bytes.
- Native suffix comparisons and character-set masks therefore have an explicit ordinal contract. They do not reproduce incidental locale or UTF-16-code-unit behavior of `System.Masks`, `StartsStr`, or `EndsStr`.
- Comparer hash values are internal and must not be persisted as a stable format.

## Verification and measurement

`tests/unit/MaxLogic.StrUtils.Tests.pas` includes real-allocator instrumentation asserting zero allocations for warmed native filtering, masks, equality and hashing. It also covers all non-surrogate BMP case mappings, UTF-8 boundary sequences, malformed bytes, wildcard backtracking, quotes, negation, OR groups and copied filter records.

Build with `tests\build-delphi.bat MaxLogic.Tests.dproj -config Release`, then run `tests\MaxLogic.Tests.exe --run:MaxLogic.StrUtils.Tests.TMaxLogicStrUtilsTests --exitbehavior:Continue --consolemode:Quiet`. `Utf8_Performance` reports nine warmed batches (median, p95, minimum and maximum), each containing 12,000 filter-and-hash operations across short, long and rejected UTF-8 text. Setup is outside timing; timings are reported without a flaky speed threshold.

Measured on this Windows machine with Delphi 12 / Win32 Release (2026-09-05):

| Filter + hash batch | Median | p95 | Minimum |
| --- | ---: | ---: | ---: |
| Conversion-based baseline | 8.042 ms | 8.451 ms | 7.812 ms |
| Native UTF-8 | 6.894 ms | 8.543 ms | 6.862 ms |

Median elapsed time fell by 14.3% vs the original conversion baseline (and down to ~5.04 ms median in Delphi 37.0 / Win32 Release after the SIMD comparer optimization below). This is a bounded mixed-input microbenchmark, not a speed guarantee for every filter shape. The allocation regression changed from 17 allocations to zero for the warmed native operation.

## Fast case-aware string comparers (`TFastCaseAwareComparer`)

`TFastCaseAwareComparer` provides shared zero-branch `IEqualityComparer<string>` and `IEqualityComparer<UTF8String>` singletons via `.Ordinal`, `.OrdinalIgnoreCase`, `.OrdinalUtf8`, and `.OrdinalIgnoreCaseUtf8` (as well as `TFastCaseAwareComparer.Create(aCaseSensitive)` with matching hash parity).

Implementation highlights:

- **Runtime CPU dispatch:** On Windows x86/x64, `CPUID`/`XGETBV` detection runs once in the class constructor and selects specialized AVX2 + AES-NI + SSE4.2 (`CRC32`) implementations, SSE4.2 + AES-NI implementations, or a portable pure-Pascal SWAR fallback on older CPUs. On Linux64 (Delphi's LLVM compiler) and non-x86 targets, the unit automatically uses our portable 64-bit SWAR and compact BMP uppercase table path with identical semantics and zero heap allocations.
- **Hardware-accelerated hashing & equality:** Uses 4-lane `AESENC` (`> 64 B`), 2-lane (`33..64 B`), 1-lane (`16..32 B`), and hardware `CRC32` (`1..15 B`), paired with branchless AVX2/SSE2 ASCII case-folding and equality (`vpaddw`/`vpcmpgtw` for UTF-16, `vpaddb`/`vpcmpgtb` for UTF-8).
- **Zero-allocation Unicode fallback:** Non-ASCII inputs fall back to a lazily initialized static-BSS BMP uppercase table (`gUpperBmp`) and a 128-byte sliding ring buffer for arbitrarily long UTF-8 inputs, keeping heap allocations at zero.

Measured on Windows with Delphi 37.0 Release (`FullBench`, median of 7 runs, 204.8k hot calls on 1,024 keys / 20k × 248-char long keys):

| Workload | Win64 speedup vs previous | Win32 speedup vs previous |
| --- | ---: | ---: |
| UTF-16 Ordinal Hash (med 25ch) | **5.6×** (804 µs) | **4.6×** (738 µs) |
| UTF-16 IgnoreCase Hash (med 25ch) | **6.8×** (1,179 µs) | **7.8×** (1,070 µs) |
| UTF-16 IgnoreCase Equals (med 25ch / Unicode) | **6.7× / 6.1×** | **7.0× / 8.5×** |
| UTF-8 IgnoreCase Hash (med 25B / long 248B) | **9.6× / 12.1×** | **14.4× / 27.1×** |
| UTF-8 IgnoreCase Equals (med 25B / long 248B) | **12.1× / 22.0×** | **18.7× / 99.0×** |

In the built-in DUnitX `FastComparer_Performance*` benchmarks (200k keys):
- **Win32 Release:** `TFastCaseAwareComparer.OrdinalIgnoreCase` runs **~23×–24× faster** than `TIStringComparer.Ordinal` and `TFastCaseAwareComparer.Ordinal` runs **~8.6× faster** than `TStringComparer.Ordinal`.
- **Linux64 Release (WSL):** `TFastCaseAwareComparer.OrdinalIgnoreCase` runs **~16.8× faster** than `TIStringComparer.Ordinal` and `TFastCaseAwareComparer.Ordinal` runs **~4.0× faster** than `TStringComparer.Ordinal`.

To build and run the Linux64 tests in WSL (`tests/MaxLogic.Linux.Tests.dproj`, covering `MaxLogic.StrUtils.Tests`, `MaxLogic.RichIniFiles.Tests`, `MaxLogic.RichIniFile.Utf8.Tests`, and `MaxLogic.DotEnv.Tests`):

```bash
CONFIG=Debug ./tests/build-and-run-linux-tests.sh --consolemode:Quiet --exitbehavior:Continue
CONFIG=Release ./tests/build-and-run-linux-tests.sh --consolemode:Quiet --exitbehavior:Continue
```
