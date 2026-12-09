# Changelog

All notable changes to MaxLogicFoundation are documented here.

## [Unreleased]

### Security

- `TDotEnvOptions.Full` no longer enables `$(...)` command execution. Callers that need it must pass `TDotEnvOption.AllowCommandSubst` explicitly.

### Added

- `MaxLogic.Vcl.ThemeMode`: light or dark for a VCL style (dark when the form background is darker than its text) and for the Windows app mode. `TUiThemeWatcher` reports a switch of the Windows app mode (`WM_SETTINGCHANGE` "ImmersiveColorSet", accent-colour changes are ignored) and, after the program changed its style, notifies listeners once when the active style switched between light and dark, for example to swap an icon set.
- `MaxLogic.Vcl.UiScale.TUiScaleManager`: application-wide UI zoom for PerMonitorV2 VCL applications (user zoom × optional Windows text size). Every top-level form is scaled to monitor PPI × zoom before `OnShow`; forms embedded at runtime take their host's PPI, monitor changes keep the zoom, explicit fonts keep a 96-DPI baseline across zoom changes, and existing `OnAfterMonitorDpiChanged` handlers run for zoom changes too. Changes of the Windows text size are applied live.
- `MaxLogic.Vcl.ImageListConverter` and the console tool `tools\ImageListConverter`: offline conversion of design-time `TImageList` components in text DFM/PAS pairs into `TImageCollection` + `TVirtualImageList` (same component name). Dry run by default; lists that code mutates, passes as `TImageList`, or that strict, unknown, shared or inherited references depend on are skipped with a reason. Every conversion is verified by rendering before anything is written, and `--apply` writes each DFM/PAS pair all-or-nothing. See `readme.ImageListConverter.md`.
- `ImageListConverter --share`: moves forms from their own `TImageCollection` copies onto one shared collection of a data module, driven by a mapping of the export hashes to concepts. Lists and `TVirtualImage` controls are bound by item name, the collection and its field are removed and the shared unit is added to the uses clause; collections with kept images, code references or other unsupported uses are reported and left alone. Dry run by default; `--apply` writes each verified DFM/PAS pair all-or-nothing.
- Added native UTF8 RichIni storage, parsing, lookup and I/O through `TRichIniFileUtf8`, sharing document logic with the existing Unicode version.
- `MaxLogic.StrUtils`: native `TFilterExUtf8`, UTF8String `StringMatches`/`MatchesFilter`, and `TFastCaseAwareComparer.OrdinalUtf8`/`OrdinalIgnoreCaseUtf8`. Prepared filtering, wildcard matching, equality and hashing operate without UTF-16 string conversions or per-call heap allocations, including non-ASCII text. Native masks support Unicode scalars and character sets; see `readme.strutils-utf8.md` for case-folding and malformed-input semantics.
- `maxLogic.IndyHttpHelper.CreateNetHttp`: a shared configured `THTTPClient` factory for platform-native HTTP/TLS callers that still use the existing helper's timeout and redirect options.
- `MaxLogic.Windows.Identity`: bounded, cached Windows boot identity and process-start UTC millisecond APIs for cross-process lifecycle correlation.
- `MaxLogic.MadExcept.AiRunner`: DEBUG/agent-friendly madExcept setup that suppresses modal UI, deletes stale reports on startup, writes a trimmed last `bugreport.txt`, and exits with a deterministic code for automated runs.
- `SetUpWebUpload` now accepts an optional upload token for token-protected madExcept HTTP uploads while remaining backwards compatible with existing callers.
- `MaxLogic.Cache`: multi-namespace, single-flight cache with TTL/idle expiration, tag invalidation, lazy dependency validation, sweeper eviction, metrics, and fail-fast shutdown.
- `readme.cache.md`: usage and behavior notes for `MaxLogic.Cache`.
- `TRichIniFile.LoadFromText`: load already-decoded INI content while preserving source encoding/BOM metadata for later saves.
- `TRichIniFile` now descends from `TCustomIniFile`, so existing INI-oriented APIs can consume it directly.

### Fixed

- `TRichIniFile` (Unicode and UTF8) no longer writes into freed memory when it is freed or reloaded (`Free`, `LoadFromText`, `LoadFromFile`) or after `EraseSection` while comments are attached to lines. In multithreaded programs that late write could corrupt another thread's object and crash it.

- `maxLogic.Windows.Desktop.RetrieveCommandLine` reads the command line from the process (`NtQueryInformationProcess`, limited query right) instead of a WMI `Win32_Process` query. It no longer initializes COM or calls `CoInitializeSecurity`, and no longer keeps a WMI provider host busy. `CopyIconFromWindowHandle` uses `SendMessageTimeout` (500 ms, abort if hung), so a frozen window can no longer block the calling thread.

- `maxConsoleRunner.TmaxConsoleRunner` (and the output-capturing `MaxLogic.ioUtils.ExecuteFile` overload) no longer loses the end of stdout/stderr: readers now drain the pipes until the child closes them, with a 5 s grace for pipes held by grandchild processes. The child gets an empty (`NUL`) stdin and inherits only its own std handles, so parallel runners no longer keep each other's pipes open.
- `TmaxConsoleRunner.DecodeCommand` keeps a quoted exe path with spaces (e.g. `"C:\Program Files\...\tool.exe" args`) intact instead of cutting it at the first space.
- `TmaxConsoleRunner.Execute` no longer leaks pipe handles when the process cannot be started.
- `MaxLogic.vcl.highDpi` now scales fixed-size `TImage` graphics through the VCL image collection instead of an ABI-unsafe `TImage.DestRect` detour, preserving image layout semantics across monitor-DPI changes and source replacement.
- `TCancelToken` now publishes cancellation atomically across threads while preserving its existing interface.
- `TRichIniFile.ReadBool`/`WriteBool` now use regular INI-compatible defaults (`1`/`0`) with configurable true-token parsing and configurable output tokens.
- `maxAsync.TmaxAsyncGlobal` now serializes waiting-thread pool teardown against worker return/pop paths and the async regression tests now cover cached-worker reset cleanup, preventing shutdown-time access violations and cleanup leaks in the shutdown-sensitive reuse paths.

- Cache invalidation and eviction now mark entries obsolete before bucket removal to avoid tag pollution under concurrent loads.
- `TMaxCache.ScopedTag` now rejects tags containing `|` unless they are `global:`.
- Load-time histogram bounds are unified between recording and P95 estimation.
- Tag registration and unregistration now run under the entry monitor to avoid ghost tags during concurrent invalidation.
- Waiting timeouts now mark entries failed and set a retry window to prevent stuck `Loading` entries.
- Win32 builds use atomic reads/writes for entry Int64 timestamps and size estimates to avoid torn reads.
- `maxAsync.TAsyncTimer` is now deprecated and internally delegates to `MaxLogic.PortableTimer.TPortableTimer`; new timer usage should use `MaxLogic.PortableTimer` directly.
- `maxAsync.TAsyncLoop` and `TAsyncCollectionProcessor<T>` now guarantee completion signaling even when worker callbacks raise exceptions, preventing `WaitFor` stalls.
- `maxAsync.TAsyncCollectionProcessor<T>` now keeps ready-state transitions consistent when `OnFinished` enqueues new work, so `WaitFor` no longer reports completion prematurely.
- `maxAsync.TSafeValue<T>` now uses thread-safe first-touch initialization under concurrency.
- `maxAsync.TLockFreeLock` now yields under contention (periodic `Sleep(0)`) instead of pure tight busy-spinning.
- `maxAsync.TAsyncCollectionProcessor<T>.Add(...)` now fails fast when `Proc` is not assigned to prevent silent item loss.
- `maxAsync.TAsyncCollectionProcessor<T>.WaitFor` is now safe when called from `OnFinished` on the same processor (no self-deadlock).
- `maxAsync.TAsyncLoop.Cancel` is now idempotent and overflow-safe for large ranges.
- `maxAsync.TWaiter.WaitFor(iAsync[])` now validates internal async compatibility explicitly and raises a clear error instead of relying on hard casts.
- `maxAsync.TAtomic` alignment guard is now an explicit compile-time error when the required A8/A+ alignment mode is not active.
- `maxAsync.TAsyncCollectionProcessor<T>.Add(...)` now starts workers inside the same critical-section pass used for enqueue, reducing lock churn in hot paths.
- `maxAsync.TAsyncCollectionProcessor<T>.AsyncProcessItem` now invokes a captured procedure reference per dequeued item, avoiding repeated branch checks in the worker loop.
- `maxAsync.TAsyncCollectionProcessor<T>` now dequeues work in small batches and avoids redundant ready-event resets, improving processing throughput under high enqueue rates.
- `maxAsync.TAsyncCollectionProcessor<T>` now publishes enqueue batches with one pending-counter update and one semaphore release, reducing atomic and signal overhead in `Add/AddRange/TryAddRange`.
- `maxAsync.TAsyncCollectionProcessor<T>.Add(const Item)` and `.TryAdd(const Item)` now use direct single-item enqueue paths instead of allocating one-element temporary arrays.
- Async benchmark artifacts now include pure RTL baselines (`TTask.Run`, `TParallel.For`, `TTask + TThreadedQueue`) and persist those metrics in JSON/CSV outputs.
- `maxAsync.TmaxAsync.WaitFor`/`msgwaitfor` now tolerate missed ready-signal transitions by polling completion state with short timeouts, preventing rare wait stalls when `Finished` flips without a corresponding signal.
- Async benchmark loop scenarios now run with larger iteration counts plus explicit pre-warm passes, and the console output warns when variance is too high for reliable perf comparisons.
