# ImageList converter

`MaxLogic.Vcl.ImageListConverter` and the console tool `tools\ImageListConverter` convert design-time
`TImageList` components in text DFM/PAS pairs into a `TImageCollection` plus a `TVirtualImageList`. The
virtual list keeps the original component name, so existing code and DFM references keep working, and
the images scale with the monitor DPI.

The tool is offline and conservative: it converts a list only when nothing in the scanned code depends on
`TImageList`-specific behaviour, and it verifies every conversion pixel by pixel before anything is written.

## Usage

```
ImageListConverter [options] <folder-or-file> [<folder-or-file> ...]
```

| Option | Meaning |
| --- | --- |
| *(none)* | Dry run: scan, convert and verify in memory, write nothing. |
| `--apply` | Write the converted DFM/PAS pairs. |
| `--backup` | With `--apply`: keep `<file>.ilconv.bak` copies of the originals. |
| `--report <file>` | Write a report; `.json` gives JSON, any other extension Markdown. |
| `--include <mask>` | Only convert DFMs whose name matches (repeatable, `;` separates masks). |
| `--exclude <mask>` | Never convert DFMs whose name matches (repeatable, `;` separates masks). |
| `--allow-unknown-refs` | Also convert lists referenced from unknown/third-party properties (still reported). |

Folders are scanned recursively for `*.dfm`; every `*.pas` below the inputs is read for code analysis.
Binary DFMs are reported as skipped. Exit codes: `0` no errors, `1` conversion or verification errors,
`2` usage or fatal error.

Recommended flow: run a dry run with `--report`, review the skipped lists and notes, then run `--apply
--backup` on a clean working copy and review the diff.

Build `tools\ImageListConverter\ImageListConverter.dproj` (Win32). The project links the Common Controls 6
manifest; the converter refuses to run without it, because comctl32 v5 cannot hold 32-bit alpha images.

## What a conversion changes

DFM, in place inside the list's block (everything outside the block stays byte-identical):

- `object Name: TImageList` becomes `object Name: TVirtualImageList` with the same `Width`/`Height`,
  `ImageCollection = NameCollection` and explicit `Images` items (`CollectionIndex`, `CollectionName`,
  `Name`) in the original index order. `Left`/`Top` are kept.
- A new `object NameCollection: TImageCollection` (unique name) follows it, holding one 32-bit PNG per
  image. 32-bit images keep their alpha channel; masked images turn the mask into alpha.
- The new text is produced by streaming real VCL components, not by string templates.

PAS:

- The field type changes to `TVirtualImageList`, and the collection field is added after it.
- `Vcl.BaseImageCollection`, `Vcl.ImageCollection` and `Vcl.VirtualImageList` are added to the interface
  `uses` clause when missing.

Encoding, BOM and line breaks of both files are preserved. With `--apply`, each DFM/PAS pair is written
all-or-nothing through temporary files; a failure anywhere in a pair leaves both files untouched.

## Candidates and skip rules

Only components of class exactly `TImageList` are candidates. Other image-list classes (for example
`TPngImageList`, `TcxImageList`, an existing `TVirtualImageList`) are listed as "not converted".

A candidate is skipped, with the reason in the report, when:

| Reason key | Rule |
| --- | --- |
| `mutated-or-drawn-in-code` | Code changes or draws from the list: `Add*`, `Insert*`, `Replace*`, `Delete`, `Clear`, `Move`, `Draw*`, `GetBitmap`, `GetIcon`, `GetImageBitmap`, `Assign`, `SetSize`, writes to `Width`/`Height`, `ColorDepth`, `Masked`, `BkColor` and similar members. |
| `passed-as-TImageList` | The list is assigned or passed to a variable or parameter typed `TImageList`. |
| `with-statement` | The list is used inside a `with` block, where member access cannot be attributed reliably. |
| `strict-TImageList-property` | A DFM property typed strictly `TImageList` references it (for example `TBalloonHint.Images`). |
| `unknown-reference-needs-review` | A property of an unknown or third-party class references it; needs manual review. Converted with `--allow-unknown-refs`. |
| `datamodule-shared` | The list lives in a `TDataModule` and other units use it. |
| `visual-inheritance` | The list is declared in an ancestor and inherited/overridden in a descendant form or inline frame (both sides are skipped); convert such lists by hand together with their descendants. |
| `event-handler` | The DFM assigns an event handler (`OnChange` and the like) to the list. |
| `no-unit` | The DFM has no matching `.pas`. |
| `field-declaration` | The field is missing or not a single-name declaration in the form class. |

References are checked through RTTI: a property is compatible when `TVirtualImageList` inherits from its
declared class (`TCustomImageList`, `TDragImageList`). The tool carries a verified list of standard VCL
classes and image properties; classes outside it are resolved through the class ancestry found in the
scanned units, otherwise they count as unknown.

## Verification

Every convertible list is verified, in dry runs and before writing:

1. The new DFM block is parsed back with `ObjectTextToBinary` and read into real components.
2. The image count and order must match the original.
3. Each image is rendered with `ImageList_DrawEx` from the original `TImageList` and from the reloaded
   `TVirtualImageList` onto black and onto white, at the original size. The largest channel difference is
   reported; anything above 1 fails the list, and then nothing is written for that file.

The report shows the maximum difference per list and, for a non-zero difference, where it occurred.

## Limitations

- **Rounding of ±1.** The VCL path from PNG to the virtual list (WIC decode, `TBitmap` with
  `AlphaFormat := afIgnored`, `ImageList_Add` premultiplying) cannot reproduce some partially transparent
  values exactly. The tool compensates through a measured inverse table, but a few values stay one step
  off. The PNG colour values in the collection are therefore compensated values, not the raw originals.
- When visual styles are inactive (for example in a console process), `TImageCollection.GetBitmap` draws
  onto `clBtnFace`. The tool emulates the themed path for verification only; the converted application
  must run with runtime themes enabled, which is the default for VCL applications.
- `BkColor`, `DrawingStyle` and `BlendColor` are not carried over; the report notes non-default values.
- The code analysis is heuristic and token based: it does not resolve types semantically, so code in units
  outside the scanned inputs, access through `Components[]`/RTTI, or aliasing through untyped variables is
  not seen. Scan the whole application source tree.
- References from collection items (for example columns inside `<...>` collections) to a list are treated
  as unknown references.
- Lists inherited through visual form inheritance are never converted automatically.
- Only text DFMs are processed. Convert binary DFMs to text in the IDE first.
