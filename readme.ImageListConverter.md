# ImageList converter

`MaxLogic.Vcl.ImageListConverter` and the console tool `tools\ImageListConverter` convert design-time
`TImageList` components in text DFM/PAS pairs into a `TImageCollection` plus a `TVirtualImageList`. The
virtual list keeps the original component name, so existing code and DFM references keep working, and
the images scale with the monitor DPI.

The tool is offline and conservative: it converts a list only when nothing in the scanned code depends on
`TImageList`-specific behaviour, and it verifies every conversion pixel by pixel before anything is written.

With `--glyphs` it also moves the `Glyph` bitmaps of `TBitBtn` and `TSpeedButton` into one
`TVirtualImageList` per form and glyph size, so button symbols scale too (see [Button glyphs](#button-glyphs)).
With `--images` it turns `TImage` controls with a design-time picture into `TVirtualImage` controls over one
`TImageCollection` per form (see [TImage pictures](#timage-pictures)).
With `--share` it moves forms from their own `TImageCollection` copies onto one shared collection in a data
module (see [Shared collection](#shared-collection)).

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
| `--exclude <mask>` | Never convert DFMs whose name matches (repeatable, `;` separates masks). With `--export`, leave matching DFMs (name or path relative to `--base`) out of the export, for example a module generated from master images. |
| `--allow-unknown-refs` | Also convert lists referenced from unknown/third-party properties (still reported). |
| `--glyphs` | Also convert `TBitBtn`/`TSpeedButton` glyphs (off by default). |
| `--images` | Also convert `TImage` pictures into `TVirtualImage` controls (off by default). |
| `--no-imagelists` | Leave `TImageList` components alone; only valid together with `--glyphs` or `--images`. |
| `--force-glyph <Form.Button>` | Convert a reviewed button despite `glyph-changed-in-code` or `passed-in-code` (repeatable, `;` separates; DFM root and component name, case-insensitive). The code uses are reported as notes; other skip reasons still apply. |
| `--force-image <Form.Image>` | Convert a reviewed image despite `image-used-in-code` (repeatable, `;` separates; DFM root and component name, case-insensitive). The code uses are reported as notes; other skip reasons still apply. |

Folders are scanned recursively for `*.dfm`; every `*.pas` below the inputs is read for code analysis.
Binary DFMs are reported as skipped. Exit codes: `0` no errors, `1` conversion or verification errors,
`2` usage or fatal error.

Recommended flow: run a dry run with `--report`, review the skipped lists and notes, then run `--apply
--backup` on a clean working copy and review the diff.

Build `tools\ImageListConverter\ImageListConverter.dproj` (Win32); build command and a step-by-step run are in
[tools/ImageListConverter/README.md](tools/ImageListConverter/README.md). The project links the Common Controls 6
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
  `uses` clause when missing. Units inside compiler conditionals (`{$IFDEF}`..`{$ENDIF}`) do not count and
  never serve as the insertion point; when a required unit appears only inside a conditional, the file is
  reported as an error and left unchanged.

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
| `strict-TImageList-property` | A DFM property typed strictly `TImageList` references it (for example `TBalloonHint.Images` in Delphi 12). |
| `unknown-reference-needs-review` | A property of an unknown or third-party class references it; needs manual review. Converted with `--allow-unknown-refs`. |
| `datamodule-shared` | The list lives in a `TDataModule` and other units use it. |
| `visual-inheritance` | The list is declared in an ancestor and inherited/overridden in a descendant form or inline frame (both sides are skipped); convert such lists by hand together with their descendants. The ancestry is resolved in the scope of the descendant's unit, as the compiler does: a class declared in that unit, or in a unit it uses (a later unit wins), so an interposer `TForm` counts, while a redeclaration in a unit nobody uses does not. An ancestry that leaves the scanned units before reaching `TForm`, `TFrame` or `TDataModule` counts as inherited. |
| `event-handler` | The DFM assigns an event handler (`OnChange` and the like) to the list. |
| `no-unit` | The DFM has no matching `.pas`. |
| `field-declaration` | The field is missing or not a single-name declaration in the form class. |

References are checked through RTTI: a property is compatible when `TVirtualImageList` inherits from its
declared class (`TCustomImageList`, `TDragImageList`). The tool carries a verified list of standard VCL
classes and image properties; classes outside it are resolved through the class ancestry found in the
scanned units, otherwise they count as unknown.

The check reads the RTTI of the VCL the tool was compiled with, so build the tool with the Delphi version
that compiles the application. The types differ between versions: Delphi 13 declares `TBalloonHint.Images`
as `TCustomImageList`, Delphi 12 as `TImageList`.

## Verification

Every convertible list is verified, in dry runs and before writing:

1. The new DFM block is parsed back with `ObjectTextToBinary` and read into real components.
2. The image count and order must match the original.
3. Each image is rendered with `ImageList_DrawEx` from the original `TImageList` and from the reloaded
   `TVirtualImageList` onto black and onto white, at the original size. The largest channel difference is
   reported; anything above 1 fails the list, and then nothing is written for that file.

The report shows the maximum difference per list and, for a non-zero difference, where it occurred.

## Button glyphs

With `--glyphs`, every `TBitBtn` and `TSpeedButton` with a stored `Glyph.Data` is a candidate. Other
classes with a glyph (for example `TJvSpeedButton`) are listed as "not converted". Buttons without a stored
glyph, such as `TBitBtn` with a `Kind`, already draw a scaled symbol and are not touched.

What a conversion changes:

- The glyph bitmap is split into its sub-glyphs (`NumGlyphs`). Each sub-glyph becomes an image as the VCL
  builds it for drawing: the bottom-left pixel is the transparent colour, and a missing state falls back to
  the up image. Images go into one `TImageCollection` + `TVirtualImageList` pair per form and sub-glyph
  size, named `<Form>Glyphs<W>` (square) or `<Form>Glyphs<W>x<H>`, plus `Collection`; names are made unique.
  Identical images are stored once; each image is named after the first button that uses it, with
  `_Disabled`, `_Pressed` or `_Selected` for the other states.
- In the button, `Glyph.Data` and `NumGlyphs` are replaced by `Images = <list>` and `ImageIndex`, plus
  `DisabledImageIndex`, `PressedImageIndex` and `SelectedImageIndex` for the states the strip contains.
- The new components are appended at the end of the form, their fields are inserted at the start of the
  form class, and the `uses` clause is extended as for image lists.

Buttons linked to an `Action` share the image list of the action instead:

- The action must sit in a `TActionList` of the same form whose `Images` is a `TVirtualImageList` of that
  form (not `AutoFill`, not `ImageNameAvailable = False`) over a `TImageCollection` of that form. Otherwise
  the button is skipped as `action-linked`; a list that is still a `TImageList` needs a conversion run first.
- Also skipped as `action-linked`: a `TSpeedButton` whose `GroupIndex` differs from the action's (with
  `Images` set, the VCL gives it the action's `GroupIndex` when it loads), and a button whose action gets an
  `ImageIndex` or `ImageName` in code (`actSave.ImageIndex := -1`, in any unit): an index outside the list
  removed the legacy glyph, while the converted button keeps its image. Assignments the tool cannot tie to
  the action's name (`with`, casts, loops over the actions) are not detected.
- The button's images are appended to that collection and list, so existing indexes stay. They are named
  after the action (`actSave`, `actSave_Disabled`); buttons of one action with the same glyph (same size and
  sub-glyphs) share them, other glyphs get their own (`actSave2`), also glyphs of other sizes: an item with
  sources of different sizes shows its larger source when scaled, and nothing proves that both are the same
  picture. An image whose PNG data equals an enabled image the list already holds, or one added before,
  reuses that item; this covers identical states of a strip and glyphs that an earlier run exported.
- Action lists whose lists share one collection share its new items; the collection gets them once.
- A button whose glyph size differs from the list uses a `TVirtualImageList` of its size over the same
  collection with the same items, named after the list plus the size (`ActionImages24`), so an image name or
  index means the same picture in both lists. A later run reuses such a list and appends the new items to it,
  too, when it holds the same entries as exactly one action list taking part in that run, scales like it and
  resolves names.
- The button gets `Images`, `ImageIndex` and `ImageName` of its own glyph; a stored copy of the action's
  `ImageIndex`/`ImageName` is replaced. The action, and menu items or other controls linked to it, stay
  unchanged.

This keeps what the button showed. A `TBitBtn` or `TSpeedButton` with its own glyph never shows the action's
image: the VCL keeps the glyph when it loads the action, and a later change of `Action.ImageIndex` or
`Action.ImageName` reaches the glyph only when the glyph is empty or equal to the action's image. With `Images`
set, the VCL keeps the button's stored `ImageIndex` when it loads the action, and `TBitBtnActionLink` and
`TSpeedButtonActionLink` never set the button's `ImageIndex` later. One case differs: a legacy glyph equal to
the action's image follows later changes of the action's image, the converted button does not. To change the picture in code, set the
button's `ImageName` (or `ImageIndex`); with the shared list, every image of the action list is available by
name.

A button is skipped, with the reason in the report, when:

| Reason key | Rule |
| --- | --- |
| `glyph-changed-in-code` | Code uses a glyph or image member of the button (`Glyph`, `NumGlyphs`, `CopyImage`, `Images`, `ImageIndex`, `Kind`, `Action`, `Assign` and the like), or changes `Glyph`/`NumGlyphs` on an expression the tool cannot attribute, for example `TSpeedButton(Sender).Glyph`; the latter blocks every button of the form. |
| `passed-in-code` | The button, also as `Form.Button`, is assigned to a variable or passed to a routine other than `Assigned`/`FreeAndNil`, `RenderButtonImage` (`MaxLogic.Vcl.ButtonImage`, or the older `THighDpiAdjuster.RenderButtonImage`) or an event handler of the form (`btnOkClick(btnOk)`, an `On*` value in the DFM of the form or a descendant). Assigning it to `ActiveControl` or `FocusControl` is allowed. |
| `action-linked` | The button has an `Action` whose action list has no shareable `TVirtualImageList` on the same form (see above). |
| `has-images` | The button already stores `Images`, an image index or name, or a `Kind`. |
| `glyph-geometry` | The bitmap cannot be read, or its width is not a multiple of `NumGlyphs`. |
| `list-conversion-pending` | The same file also has image lists to convert in this run; run the tool again after applying them. |
| `visual-inheritance`, `with-statement`, `no-unit` | As for image lists; a descendant form or inline frame that overrides a glyph property skips the button. |

Code counts as using a button when it names it in the form's unit or in the unit of a descendant class, or
qualifies it with an expression that may be the form: a form variable, a variable, parameter or field declared
as the form class or a descendant, a name without a declaration in that unit, or a call or index
(`Forms[i].btnOk`). A qualifier declared as another class is ignored. A class header written twice in a compiler
conditional (`{$IFDEF X} TForm1 = class(TBaseForm) {$ELSE} TForm1 = class(TForm) {$ENDIF}`) is supported.

Code that needs the picture a button shows, for example to hand it to a grid cell button, should call
`RenderButtonImage` from `MaxLogic.Vcl.ButtonImage` instead of reading `Glyph`: it works before and after a
conversion, renders a converted button at its current scale and returns an independent bitmap. It does not
need the runtime adjuster; `THighDpiAdjuster.RenderButtonImage` converts a legacy glyph first and then calls it. A button passed to it stays
convertible. After reviewing other code uses, convert a button with `--force-glyph`.

Each new list goes through the verification above, against an image list built from the legacy glyph the
same way the VCL builds it.

Limitations:

- `NumGlyphs` counts only when stored in the DFM. At runtime the VCL streams `Glyph.Data` into the existing
  bitmap and does not guess the count, so a wide strip without `NumGlyphs` stays one wide image.
- A disabled glyph with `NumGlyphs > 1`: the VCL recolours white, grey and the transparent colour to the
  current button colours; the converted image keeps the original colours.
- A single glyph without a disabled image: the VCL draws it embossed, the virtual list greys it out.

## TImage pictures

With `--images`, every `TImage` with a stored `Picture.Data` is a candidate. A `TImage` with `Stretch = True`
already follows the size of the control and is listed as "not converted", as are other classes with a picture
(for example `TJvImage`). Images without a stored picture are not touched.

Supported picture classes: `TBitmap`, `TJPEGImage`, `TPngImage`, the VCL `TGIFImage` and `TJvGIFImage` (JVCL).
The tool does not link JVCL: it reads the `TJvGIFImage` data (an Int32 size and a GIF file) with
`Vcl.Imaging.GIFImg.TGIFImage`. The picture becomes a 32-bit PNG with the transparency the `TImage` shows:

- `TBitmap` with `Transparent = True`: the colour key (the bottom-left pixel) becomes alpha 0; without
  `Transparent` the bitmap stays opaque.
- `TJPEGImage`: opaque, also with `Transparent = True`.
- `TPngImage`: the original PNG is stored unchanged and keeps its alpha. A PNG with a `gAMA` chunk is stored
  with the colours `TPngImage` shows, because `TPngImage` applies the gamma and WIC, which the collection uses,
  does not.
- GIF: with `Transparent = True` the transparent palette index becomes alpha 0.

What a conversion changes:

- `object imgLogo: TImage` becomes `object imgLogo: TVirtualImage`. `Picture.Data`, `Stretch`, `AutoSize`,
  `Transparent`, `Proportional` and `IncrementalDisplay` are replaced by `ImageCollection`, `ImageWidth` and
  `ImageHeight` (the picture size), `ImageIndex`, `ImageName` and `Proportional = False`. The image is drawn
  at its picture size, also when `ImageWidth`/`ImageHeight` scale with the DPI; `Center` and the other
  properties stay.
- `AutoSize = True` is dropped: `Width`/`Height` become the picture size in the dimensions `Align` leaves free,
  as `TImage` sets them when it loads; the report notes every stored value that changes.
- One `TImageCollection` per form, `<Form>Images` (made unique), holds the pictures; each item is named after
  the first `TImage` that shows it, and identical pictures are stored once. It is appended at the end of the
  form, its field is inserted at the start of the form class, the field type in the PAS file becomes
  `TVirtualImage`, and `Vcl.BaseImageCollection`, `Vcl.ImageCollection` and `Vcl.VirtualImage` are added to
  the `uses` clause as for image lists.

An image is skipped, with the reason in the report, when:

| Reason key | Rule |
| --- | --- |
| `image-used-in-code` | Code uses a member of the image other than position, size, visibility, hint, cursor, tag, parent, `Align`/`Anchors`, `BringToFront`/`SendToBack`, `Show`/`Hide`, `Refresh`/`Repaint`/`Invalidate`/`Update` and `ClientToScreen`/`ScreenToClient` (for example `Picture`, `Canvas`, `Stretch`, `Transparent`), reassigns it, or passes it to a routine other than `Assigned`/`FreeAndNil` or an event handler of the form. Convert a reviewed image with `--force-image`. |
| `event-sender-cast` | The image has an event handler, or the code passes it to an event handler of the form (`SharedClick(imgLogo)`), and the unit (or a descendant's unit) casts to `TImage` (`TImage(Sender)`, `Sender as TImage`). |
| `unsupported-property` | The image stores a property `TVirtualImage` does not publish (`OnProgress`, `OnFindGraphicClass`), or `AutoSize` with an `Align` other than `alNone`, `alTop`, `alBottom`, `alLeft`, `alRight`, `alClient`. |
| `unsupported-picture-format` | The picture class is not one of the classes above, or its data cannot be read. |
| `animated-picture` | A GIF with more than one frame. |
| `picture-shrunk` | `Proportional = True` with a picture larger than the control: `TImage` shrinks it, `TVirtualImage` with `Proportional = False` does not. |
| `proportional-resizable` | `Proportional = True`, and the control may become smaller than its picture: an `Align` other than `alNone`, both `akLeft` and `akRight` or both `akTop` and `akBottom` in `Anchors`, a `Constraints.MaxWidth`/`MaxHeight` below the picture, or code that uses `Width`, `Height`, `SetBounds`, `BoundsRect`, `Align` or `Anchors` of the image. `TImage` would then shrink the picture, the converted control would crop it. |
| `image-conversion-pending` | The same file also has image lists or glyphs to convert in this run; run the tool again after applying them. |
| `visual-inheritance`, `with-statement`, `no-unit`, `field-declaration`, `unknown-reference-needs-review` | As for image lists. A descendant form or inline frame that inherits the image skips it. |

`CustomHint` is published by `TControl` in Delphi 13 and is kept.

Each converted image is verified: the original `TImage` (a `TJvGIFImage` read as `TGIFImage`) and the new
`TVirtualImage` with its collection are loaded through the streaming system onto a host form and painted on
black and on white. The control sits at the origin of a host of its size after loading and is painted visible,
so its stored position and `Visible` cannot hide the picture. A channel difference above 1 fails the file, and
so does an original that paints nothing although its picture has visible pixels.

Limitations:

- `Proportional = False` is written on purpose: the proportional path of `TVirtualImage` rounds the target
  rectangle through floating point, while `TImage` shows a picture that fits at its own size.
- The code analysis is the same token-based heuristic as for buttons; code that reaches an image through
  `Components[]`, RTTI or an untyped variable is not seen.
- Pictures loaded at runtime (`Picture.LoadFromFile`) are not affected; such images are skipped through
  their code use.
- A `TJvGIFImage` is verified as the VCL `TGIFImage` it is read with, not with the JVCL class the
  application draws it with. The JVCL class draws a single-frame GIF with the same transparent index, but the
  comparison does not prove it; check converted GIF images in the running application.
- `proportional-resizable` follows the image's own properties and code. A size set from outside (a parent
  that changes `Align` of its children in code, `Components[]` loops) is not seen.

## Export and import of collection images

`MaxLogic.Vcl.ImageCollectionTransfer` takes the images out of every `TImageCollection` in text DFMs and puts
new ones back. Use it to replace an application's symbols with a redrawn set without touching forms or code: the
item names stay, so every `TVirtualImageList` and `ImageName` reference keeps working.

```
ImageListConverter --export <dir> [--sheet <file.html>] [--base <dir>] [--exclude <mask>] <folder-or-file> ...
ImageListConverter --import <mapping.csv> --masters <dir> [--variant <name>] [--sizes <w,w,...>]
                   [--collection <name>] [--apply [--backup]] <folder-or-file> ...
```

**Export** writes every distinct image once, as a 32-bit PNG below `<dir>\images\<width>x<height>\`, named
after the first item that uses it plus the first 8 characters of its hash. Images are compared by size and
pixels, not by file bytes, so the same symbol stored by five forms is one PNG. `<dir>\manifest.csv` has one row
per use: `hash,file,width,height,state,dfm,collection,item`. `state` comes from the item name suffix
(`_Disabled`, `_Pressed`, `_Selected`, `_Hot`, otherwise `normal`). `--sheet` also writes an HTML contact sheet:
all images grouped by size, the largest groups first, small symbols zoomed (3× up to 32 px, 2× up to 64 px),
pictures larger than 240 px as thumbnails, the uses in the tooltip, and a dark-background switch. State-only
images are listed in a separate section. DFM paths in the manifest are relative to `--base` (default: the
current folder). Inherited and inline collection blocks are skipped, because only the ancestor stores images;
one that stores images of its own is reported as an error. The collection blocks are found by reading the DFM
tokens along the grammar of `ObjectTextToBinary`, so indentation and spacing (`end >`, `item [0]`) do not matter;
a DFM that does not parse is reported as an error. A collection block must start and end on its own lines and
hold no components; otherwise it is reported as an error and its DFM is left alone. Two
images with the same item name and the same 8-character hash prefix get the full hash in their file name.

**Import** reads a mapping CSV. The first line names the columns `item` and `master`, optionally `dfm`;
empty lines and lines starting with `#` are ignored:

```
item,master,dfm
btnPrint,print.svg,
hash:3f1c0b2e9a...,save.svg,
btnOk,ok.png,OrderForm.dfm
```

- `item` is an item name (case-insensitive) or `hash:` plus a hash from the manifest. A hash row matches every
  item that has a source with these pixels, in every DFM, so the hash of any size of an image works. Rows that
  match the same item must name the same master.
- `master` is an SVG or PNG file below `--masters`. With `--variant dark` the tool reads `print.dark.svg`
  instead of `print.svg`, so one mapping serves a light and a dark set.
- `dfm` is an optional file mask. A name row with a mask must find its item in every matching DFM, otherwise
  that DFM is reported as an error and left unchanged.

For each matched item the design size is the size of its smallest source. The tool renders the master at 1×,
1.25×, 1.5×, 2×, 2.5× and 3× of it (16 px: 16, 20, 24, 32, 40, 48) and replaces the item's sources with these
PNGs. `--sizes 16,20,24,32,40,48,64,96` renders these widths instead (each height keeps the item's aspect
ratio, the sources stay in ascending order); use it for a collection that lists of several sizes share, so a
16 px list and a 45 px dialog image both find a sharp source. `--collection <name>` (repeatable, `;` separates
names) maps only items of collections with that component name, so a light and a dark collection with the same
item names in one DFM can be filled from the light and the dark masters in two runs. An SVG is drawn with its aspect ratio kept and centred. A master is rejected when its aspect ratio differs
from the item's (more than 0.02) or, for a PNG, when it has no alpha channel. Only the image data of the
collection block changes: its header line (including a child position such as `[2]`), the rest of the DFM, its
encoding, BOM and line breaks stay as they were. Every new DFM must parse and every new collection block must
load.

The import checks all DFMs and the whole mapping before it writes anything, and writes nothing when anything
failed: a master that does not fit, a named item missing in a DFM its `dfm` mask selects, rows that name
different masters for one item, an unreadable collection, or a mapping row that matched no item at all (a
misspelled name could belong to a DFM that would otherwise be written). Without `--apply` the import is a dry
run that lists what would change; `--backup` keeps `<file>.icimp.bak` copies. Each DFM is replaced through a
temporary file; if replacing one fails (for example a read-only file), that DFM is reported and not counted,
and the DFMs written before it stay written.

A collection that cannot be loaded on its own, for example one with an `OnDraw` or `OnGetBitmap` handler
(the handler lives in the form), is reported as an error by both commands and never rewritten.

Both commands decode, render and encode with Skia (`System.Skia`), so the program needs `sk4d.dll` next to the
exe; the project's post-build step copies it from `$(BDS)\bin`. `--export` and `--import` exclude each other,
and either one replaces the conversion: the conversion options (`--glyphs`, `--include`, `--report` ...) have no
effect on them. Exit codes are the same as for a conversion.

## Shared collection

`MaxLogic.Vcl.ImageCollectionShare` moves forms onto one shared `TImageCollection` in a data module, for example
`SharedImagesDM.icIcons` in unit `SharedImages`, whose items are named after icon concepts (`Print`, `Save`,
`Delete`). A form then keeps its `TVirtualImageList` and `TVirtualImage` controls but no copy of the images.

```
ImageListConverter --share <mapping.csv> --shared-dfm <module.dfm> --shared-collection <Module.Collection>
                   --shared-unit <unit> [--apply [--backup]] [--report <file.md>]
                   [--include <mask>] [--exclude <mask>] <folder-or-file> ...
```

The mapping is a UTF-8 CSV (a BOM is fine) with the header
`hash,width,height,state,concept,decision,uses,first_use,note`; the tool reads `hash`, `state`, `concept` and
`decision`. `hash` is the hash that `--export`
writes to `manifest.csv` for each source image (computed by the same code), `state` is `normal`, `disabled` or
`pressed`, and `decision` is `replace`, `keep` or `drop`. Two rows for one hash must agree, and a `replace` row
needs a concept. The item names of the shared collection are read from `--shared-dfm`; that DFM is never
changed or scanned.

A collection moves only when all of this holds; otherwise it is reported with the reason and left alone:

- every source of every item has a mapping row with the decision `replace` (reasons `unmapped image`,
  `keep-only`, `drop-only`, `keep/drop`, `mixed decisions`; a collection without items is `empty`);
- the sources of one item give one concept (`conflicting concepts`), and every concept is an item of the shared
  collection (`concept missing in shared collection`);
- the unit declares it in exactly one `Name: TImageCollection;` line of the form class and uses the identifier
  nowhere else (`field declaration`, `code reference`; a missing unit is `no unit`);
- no other input DFM refers to `Form.Collection`, and no descendant form or frame instance of the form uses the
  name in its DFM or unit (`other DFM reference`, `code reference`);
- in its own DFM only `TVirtualImageList.ImageCollection` and `TVirtualImage.ImageCollection` refer to it
  (`unhandled reference`); a list with `AutoFill = True` is not moved (`AutoFill list`), and every list item and
  image must show an item of the collection (`unresolved item`);
- neither the collection nor a control the move changes sits in an `inherited` or `inline` block
  (`inherited/inline`), and every property it changes has lines of its own (`DFM layout`).

All input DFMs count as references, also those that `--include`/`--exclude` leave unchanged. A move changes,
in the same DFM:

- each `TVirtualImageList` bound to the collection: `ImageCollection = <Module.Collection>`; each item loses
  `CollectionIndex` (the default -1 makes the list look the item up by `CollectionName`) and gets
  `CollectionName = '<concept>'`; its `Name` stays, as does the item order, so code and buttons that address items
  by index or name keep working (`Name` follows `CollectionName` in the DFM and overrides the name the
  `CollectionName` setter assigns). The list gets `DisabledGrayscale = True`.
- buttons whose `DisabledImageIndex` or `DisabledImageName` (through `DisabledImages`, otherwise `Images`) points to
  a list item whose sources all have the state `disabled`: the property goes, because that item now shows the
  normal concept; a disabled button then draws the list's own disabled image (grayscale, `DisabledOpacity`).
  `PressedImageIndex` and the other state indexes stay: a pressed item maps to the same concept.
- each `TVirtualImage` bound to the collection: `ImageCollection = <Module.Collection>`, `ImageIndex = -1` and
  `ImageName = '<concept>'`. `TCustomVirtualImage.CheckImageIndex` looks the index up by `ImageName` before each
  paint, so the image does not depend on the item order of the shared collection.
- the collection block goes from the DFM and its field line from the unit; the shared unit is appended to the
  implementation uses clause (or a new clause is added after `implementation`) unless either clause names it.

Before anything is written, the new DFM must convert with `ObjectTextToBinary`, every `CollectionName` and
`ImageName` bound to the shared collection must be one of its items, and neither file may still use a moved
collection; otherwise the pair is reported as an error and nothing is written for it. Without `--apply` the run
is a dry run that reports what would change; with `--apply` each DFM/PAS pair is replaced through temporary files,
all or nothing (`--backup` keeps `<file>.icshare.bak` copies). Encodings, BOMs and line breaks stay as they were.
The run prints one summary line (DFMs scanned, collections moved, collections skipped by reason); `--report`
writes the full list as Markdown. Exit codes: `0` no errors, `1` errors, `2` usage error or an unreadable mapping or
shared module. Moving needs `sk4d.dll` next to the exe, like `--export`.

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
