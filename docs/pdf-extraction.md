# PDF extraction: content, geometry and evidence

## Three distinct representations

1. **PDFBox evidence:** positioned text, paths, rectangles, fonts and annotations.
2. **Inferred content:** tables, columns, header/body rows and cells.
3. **Persistence:** typed entities with references, produced by a recursive protocol.

PDFBox does not give us table entities. Our detector infers them; where attributes
live in Datalevin is our modeling decision, not a constraint of PDFBox.

```
pdf/Outline->data / ->data
  document -> outline -> items -> children
  page -> {:page-index :text :layout}
    layout/Layout->data / ->layout
      positioned text, drawing evidence, inferred tables

graph/Layout->tx / ->tx
  Page -> Layout (media/crop boxes)
       -> Glyph -> Font / Layout
       -> Graphic -> Layout, when positioned
       -> Table -> Layout / Detection
                -> Column -> Layout
                -> Row -> Cell -> Layout / source glyph refs
```

Protocol traversal returns plain transaction maps. The loader commits these in
dependency order; it does not implement a second extraction pipeline.

## Schema audit: what changed in version 3

- `:layout/key` previously identified *every kind* of node, and `:layout/kind`
  was a general type discriminator. Those concerns no longer live in `layout`.
- Geometry was flattened onto tables, cells, columns, glyphs and graphics, while
  page media/crop boxes were embedded vectors. All now refer to homogeneous
  **Layout entities** where geometry is present.
- Detection metadata mixed a raw path-list index with a graph ref. A separate
  **Detection entity** now refers to the source path. No duplicate raw path index
  is persisted beside it.
- Page build/version flags describe *extraction*, not one geometric layout:
  `:page/extraction-version` and `:page/extraction-complete`.

The matrix, paint-description and drawing-command values remain atomic payloads.
Not every numerical vector needs an entity. Font size remains a glyph property:
the same font can be used at many sizes, so size does not belong on shared fonts.

## Entity vocabulary

| Entity | Identity | Main refs and attributes |
|---|---|---|
| Page | `:page/number` | text, chapter/document, extraction status, media/crop layouts |
| Table | `:table/key` | page, order, layout, detection |
| Column | `:column/key` | table, order, source index, layout |
| Row | `:row/key` | table, role (`:header`/`:body`), order |
| Cell | `:cell/key` | row, column, text/raw text, order, layout, glyph refs |
| Glyph | `:glyph/key` | page, order, text, font, layout, size/baseline, matrix/colors |
| Graphic | `:graphic/key` | page, kind/order, layout when present, paint/commands or image/annotation data |
| Font | `:font/name` | shared font name |
| Layout | `:layout/key` | x, y, width, height, coordinate system |
| Detection | `:detection/key` | method, header/trailing-row status, source path ref, shaded bands/columns |

For example, `"9/table/0"` is now a **`:table/key`**. Its layout is a different
entity identified by `"9/table/0/layout"` under **`:layout/key`**. Keys are structural
extraction addresses, not permanent gameplay identifiers. Existing outline
`:section/key` strings are unchanged.

Headers are ordinary rows marked `:header`, not a vector inside a table value.
Header order is 0, body rows start at 1; table/column/cell orders start at 0.
Datalog result sets are unordered: include order attributes when needed.

There is no page-sized `:page/layout` blob and no canonical Tabula table fields.
The entire content structure is entities and refs, not idoc content to unpack.
Small atomic payloads and source metadata still use idoc attributes.

## Discovery and queries

Use entities plus `clojure.datafy/datafy` to discover incoming refs as well as
outgoing attributes. Datalevin registers Datafiable when its core is loaded.
A pulled map is not the same as a live entity for this purpose.

```clojure
(require '[clojure.datafy :refer [datafy]])
(def table (d/entity db [:table/key "9/table/0"]))
(datafy table)            ; discovers :row/_table and :column/_table
(:table/layout table)    ; a Layout entity, not table attributes
(:table/detection table) ; a Detection entity
```

Printed page 6 is **PDF index 9**. APIs use PDF indices, not printed labels.

```clojure
(d/q '[:find ?table-order ?column-order ?text
       :where
       [?page :page/number 9]
       [?page :page/extraction-complete true]
       [?table :table/page ?page]
       [?table :table/order ?table-order]
       [?row :row/table ?table]
       [?row :row/role :header]
       [?cell :cell/row ?row]
       [?cell :cell/column ?column]
       [?column :column/order ?column-order]
       [?cell :cell/text ?text]]
     db)
;; sorted for display:
;; [[0 0 "Attribute"] [0 1 "Affects...."]
;;  [1 0 "Attribute Score"] [1 1 "Modifier"]]
```

`chapters.clj` is updated only through the attribute functions (original line 292):

- `page` returns a page entity; `page-layout` returns its crop-box Layout entity.
- `page-tables` returns table entities in order, not reconstructed blob maps.
- The obsolete basic/spreadsheet-table helpers are removed.
- Attribute queries use `:table/key`; their namespaced output maps are unchanged.
- The chapter-title registry and attribute keys use the same `normalize-label`
  function instead of maintaining two slightly different label normalizers.
- Everything after the attribute functions is intentionally unchanged, including
  the unfinished chapter parsers. The old `transform.clj` is also an obsolete WIP.

## Extraction findings

On the Attributes page, whole-page Tabula basic extraction merged prose and two
separate tables. Spreadsheet extraction found only the gray rows—Strength,
Constitution, Wisdom; and scores 3, 8–13, 18—missing the intervening white rows
and headers. Cropping helped but automatic region detection still missed the
structure. Tabula has been removed from the canonical parser/dependencies.

Our detector uses repeated compound shaded-cell paths to recover column
boundaries and alternating row bands, including white rows. Headers are inferred
from the nearest preceding line and explicitly marked as such. Text crossing
column boundaries is evidence against a trailing body row (a weapon-table
footnote must not become a 26th weapon). Empty spacer columns are omitted from
content but retained in detection evidence. `Affects....` is preserved as printed.

A book-wide evidence audit extracted all 261 pages without errors: 1,116,300 text
units, 2,237 painted paths, 285 image placements. It found 84 table candidates on
49 pages. That is **not** complete semantic table recognition. The Attributes
page and all four one-roll generator pages have regression coverage.

Not handled automatically: tables without this shading pattern (including the
background-detail layout), all irregular/spanning/multiline headers and footer
styles, raster-only text/OCR, or exact clipping/transparency visibility. Rotated
pages retain evidence but table inference is disabled until frames are reconciled.

## Coordinates and source fidelity

Layout entities explicitly label their coordinate system:

- `:crop-top-left-points` for table/cell/graphic bounds.
- `:direction-adjusted-crop-top-left-points` for PDFBox text-position bounds.
- `:pdf-user-space-bottom-left-points` for page media/crop boxes.

Glyph bounds are text-advance/height estimates, not painted outlines. Matrices
are `[a b c d e f]`; graphics commands retain resolved page-user-space coordinates.
Image dimensions/placements are retained, not embedded image streams.

Keep the source PDF. The document ref records its original byte SHA-256 and
metadata. This evidence supports overlays and new PDF generation but is not a
lossless serialization of fonts, images, resources, actions or all graphics state.
Separate layouts do not automatically provide placement history or multiple
simultaneous renderings; layout refs are currently cardinality-one.

## Full rebuild and cache lifecycle

The current cache path is versioned: **`data/swn-v3`**. The earlier `data/swn` is
left intact so an existing REPL connection is not pointed at replaced LMDB files.
The rebuild tool also takes a consistent backup of that older cache.

```sh
clj -J-Xmx8g -M dev/rebuild_db.clj
# Interrupted build, same source and extraction version:
clj -J-Xmx8g -M dev/rebuild_db.clj --resume
```

This calls the production **`db/load-book!`** entry point: the entire outline,
text and graph are loaded, not a one-page migration. Progress comes from database
transaction notifications. The durable report is `data/rebuild-v3.edn`.

The book is `:building`, then `:complete` only after every page and provenance
link succeeds; failures are marked `:failed`. `load-book!` accepts an optional
`{:resume? true}` fourth argument: it verifies the recorded source SHA-256 and
schema version, then skips already-complete pages. The rebuild tool's `--resume`
option uses this path rather than duplicating extraction. A whole-book graph
contains over a million glyph/layout pairs; use adequate JVM heap (8 GB for the
full rebuild), not the 2 GB sufficient for the read-only extraction audit. `ensure-loaded!` checks readiness
and schema version, rather than accepting any database containing a chapter.
It loads a genuinely empty cache, opens a ready cache, and refuses a partial or
failed build with an explicit error. It never silently returns a half-built book.

Page writes commit shared fonts/layouts before glyphs/graphics, then detection,
tables, columns/rows and cells. A page stays incomplete until its whole graph is
written and obsolete owned nodes/refs are removed. Shared fonts are retained.
Retries use stable typed keys. Batches are bounded, not one giant page transaction.

After this schema change, restart/reload the relevant CIDER namespaces and open
the connection again so `ensure-loaded!` selects the current cache. Old connections
continue reading the old schema/cache until explicitly replaced.

For current-schema layout-only refreshes (not a replacement for a whole rebuild):

```clojure
(with-open [doc (pdf/load-pdf)]
  (db/load-layout! conn doc [9]))
```

## Audit and tests

```sh
clj -J-Xmx2g -M dev/audit_pdf.clj
clj -J-Xmx8g -M dev/verify_db.clj
clj -M:test
```

The PDF audit is read-only and writes diagnostic evidence under gitignored
`data/`. The database verifier checks all geometry identities/refs using index
streams, verifies the whole-book counts/readiness and the public attribute
queries, and writes `data/schema-v3-verification.edn`. It explicitly disables PDF
loading so a verification cannot accidentally trigger a rebuild.

Tests cover recursive extraction/conversion, homogeneous attribute namespaces,
geometry refs/frames, header joins, entity navigation, glyph/font refs, ordering,
idempotency, stale-node/ref removal, failure/retry, book readiness, query helpers,
source provenance, label normalization, and the two namespaced attribute tables.
