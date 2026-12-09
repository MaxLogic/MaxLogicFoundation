# ImageListConverter

Console tool that makes the images of legacy Delphi VCL forms scale with the DPI. It rewrites text
DFM/PAS pairs at design time:

- `TImageList` becomes a `TImageCollection` plus a `TVirtualImageList` with the same component name.
- With `--glyphs`, the `Glyph` bitmaps of `TBitBtn` and `TSpeedButton` move into one
  `TImageCollection` + `TVirtualImageList` per form and symbol size; the button gets `Images` and
  `ImageIndex` (plus the disabled, pressed and selected indexes).
- With `--images`, `TImage` controls with a design-time picture become `TVirtualImage` controls over one
  `TImageCollection` per form.

Every conversion is rendered and compared pixel by pixel with the original before anything is written.
Without `--apply` the tool only reports what it would do.

Instead of a conversion, `--export` writes the images of every `TImageCollection` as PNGs with a manifest and an
HTML contact sheet, and `--import` replaces mapped collection items with sources rendered from SVG or PNG masters
(see [Export and import of collection images](../../readme.ImageListConverter.md#export-and-import-of-collection-images)).
`--share` moves forms from their own `TImageCollection` copies onto one shared collection of a data module
(see [Shared collection](../../readme.ImageListConverter.md#shared-collection)).

The conversion logic lives in the library unit `MaxLogic.Vcl.ImageListConverter.pas`. The full reference
(skip rules, verification, limitations) is [readme.ImageListConverter.md](../../readme.ImageListConverter.md).
This file covers building and running the tool.

## Files

| Path | Content |
| --- | --- |
| `tools\ImageListConverter\ImageListConverter.dpr` / `.dproj` | Console project (Win32, Common Controls 6 manifest). |
| `tools\ImageListConverter\Win32\Release\ImageListConverter.exe` | Build output (ignored by Git). |
| `MaxLogic.Vcl.ImageListConverter.pas` | Scanner, converter, verifier and report writer. |
| `MaxLogic.Vcl.ImageCollectionTransfer.pas` | Export and import of collection images (`--export`, `--import`). |
| `tests\unit\MaxLogic.Vcl.ImageListConverter.Tests.pas` | DUnitX tests, part of `tests\MaxLogic.Vcl.Tests.dproj`. |
| `MaxLogic.Vcl.ImageCollectionShare.pas` | Moving forms onto a shared collection (`--share`). |
| `tests\unit\MaxLogic.Vcl.ImageCollectionTransfer.Tests.pas` | DUnitX tests for export and import, same project. |
| `tests\unit\MaxLogic.Vcl.ImageCollectionShare.Tests.pas` | DUnitX tests for the share mode, same project. |

## Build

Build `ImageListConverter.dproj` for Win32 Release with the Delphi version that compiles the application
(the reference check reads that version's VCL types), in the IDE or with DelphiAIKit:

```
DelphiAIKit.exe build --project "<MaxLogicFoundation>\tools\ImageListConverter\ImageListConverter.dproj" --delphi 37.0 --platform Win32 --config Release --ai
```

The exe must keep the Common Controls 6 manifest from the project; without it the tool refuses to run,
because comctl32 v5 cannot hold 32-bit alpha images. It also needs `sk4d.dll` (Skia) next to it: the
post-build step copies it from `$(BDS)\bin`, and the exe does not start without it.

## Typical run

Start from a clean working copy so the diff shows only the conversion.

1. Dry run with a report, over the whole application source (the code analysis needs every unit that
   could touch a form):

   ```
   ImageListConverter --glyphs --report conv-report.md <app-source-folder>
   ```

2. Read the report: converted lists and buttons, skips with their reason key, notes about code uses.
3. Review the code uses behind skips that look over-cautious. Convert a reviewed button with
   `--force-glyph <Form>.<Button>` and a reviewed image with `--force-image <Form>.<Image>` (both
   repeatable); other reasons stay binding.
4. Apply, keeping backups of the originals:

   ```
   ImageListConverter --glyphs --apply --backup --report conv-apply.md <app-source-folder>
   ```

5. If the report shows `list-conversion-pending` or `image-conversion-pending`, run step 4 again: glyphs
   of a form are converted only after its image lists, `TImage` pictures only after both.
6. Review the diff, build the application with DFM validation, and look at the converted forms at
   150 % and 200 % Windows scaling. Delete the `*.ilconv.bak` files when done.

Limit a run with `--include <mask>` / `--exclude <mask>` (DFM file names, `;` separates masks), or skip
image lists with `--no-imagelists` (only together with `--glyphs` or `--images`).

## Options

| Option | Meaning |
| --- | --- |
| *(none)* | Dry run: scan, convert and verify in memory, write nothing. |
| `--apply` | Write the converted DFM/PAS pairs (each pair all or nothing). |
| `--backup` | With `--apply`: keep `<file>.ilconv.bak` copies. |
| `--report <file>` | Write a report; `.json` gives JSON, any other extension Markdown. |
| `--include <mask>` / `--exclude <mask>` | Only / never convert DFMs whose name matches. |
| `--allow-unknown-refs` | Also convert lists referenced from unknown or third-party properties. |
| `--glyphs` | Also convert `TBitBtn`/`TSpeedButton` glyphs. |
| `--images` | Also convert `TImage` pictures into `TVirtualImage` controls. |
| `--no-imagelists` | Leave `TImageList` alone; only with `--glyphs` or `--images`. |
| `--force-glyph <Form.Button>` | Convert a reviewed button despite code uses (`glyph-changed-in-code`, `passed-in-code`). |
| `--force-image <Form.Image>` | Convert a reviewed image despite code uses (`image-used-in-code`). |
| `--export <dir>` | Write every distinct collection image as PNG plus `manifest.csv` to `<dir>`. |
| `--sheet <file>` | With `--export`: also write the HTML contact sheet. |
| `--base <dir>` | With `--export`: DFM paths in the manifest relative to `<dir>` (default: current folder). |
| `--import <mapping.csv>` | Replace mapped collection items with sources rendered from masters (dry run without `--apply`; `--backup` keeps `*.icimp.bak`). |
| `--masters <dir>` | With `--import`: folder of the SVG/PNG masters. |
| `--variant <name>` | With `--import`: read `<master>.<name>.<ext>`, for example the `dark` set. |

Exit codes: `0` no errors, `1` conversion or verification errors, `2` usage or fatal error.

## Code that needs a button's picture

Code must not read `Glyph` from a converted button; it is empty afterwards. When code needs the picture
as a bitmap (for example `TAdvStringGrid.AddBitButton`, which only takes a `TBitmap`), call
`RenderButtonImage(Button, Bitmap, BackgroundColor)` from `MaxLogic.Vcl.ButtonImage`. It renders the
current image (a converted button at its current scale, a legacy glyph unscaled), before and after a
conversion, and the converter does not count that call as a blocking code use. Render again after a DPI change (`ScaleForPPI`,
`DoAfterMonitorDpiChanged`).

## Not handled (yet)

- Buttons linked to an `Action` whose action list has no `TVirtualImageList` over a `TImageCollection` on
  the same form (action lists without `Images`, actions of another form or data module), action-linked
  speed buttons whose `GroupIndex` differs from the action's, buttons whose action gets an image in code,
  buttons that already have `Images` or a `Kind`, and classes other than `TBitBtn`/`TSpeedButton`.
- `TImage` pictures with `Stretch = True`, animated GIFs, and images whose picture code changes at runtime.
- Binary DFMs and lists inherited through visual form inheritance.

These stay legacy bitmaps; the runtime `THighDpiAdjuster` in `MaxLogic.vcl.highDpi.pas` can still scale
them while they exist.
