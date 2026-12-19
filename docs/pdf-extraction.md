# PDF extraction and the persisted layout graph

## The boundary

The extraction result is a recursive tree in memory, **not a page-sized value
stored in Datalevin**. Persistence walks it into entities with real refs:

```
PDF object
  pdf/Outline->data / ->data
    document -> outline -> outline items -> children
    page -> {:page-index :text :layout}
      layout/Layout->data / ->layout
        pages -> glyphs/fonts/matrices, graphics, annotations, inferred tables

  graph/Layout->tx / ->tx
    Page -> Glyph -> Font
         -> Graphic
         -> Table -> Column
                  -> Row -> Cell -> source glyph refs

  db loader
    transacts the returned entity maps in dependency order
```

`src/com/shc/stars_without_numbers/pdf/graph.clj` defines both the graph schema
and the recursive transaction protocol. The records are traversal nodes; `->tx`
returns plain entity maps. It has no connection or side effects. `db/schema`
merges this schema with the book outline and source-document schema.

There is no canonical `:page/layout`, `:page/basic-tables`, or
`:page/spreadsheet-tables` attribute anymore. Old blob fields are retracted
when a page's relational layout has been successfully persisted.

## Schema: query content as content

| Entity | Important attributes |
|---|---|
| Page | `:page/number`, `:page/text`, `:page/document`, `:page/layout-version`, `:page/layout-complete` |
| Table | `:table/page` ref, `:table/order`, `:table/method`, `:table/header-status`, `:table/path` ref |
| Column | `:column/table` ref, `:column/order`, `:column/source-index` |
| Row | `:row/table` ref, `:row/role` (`:header` or `:body`), `:row/order` |
| Cell | `:cell/row` ref, `:cell/column` ref, `:cell/order`, `:cell/text`, `:cell/raw-text`, `:cell/glyphs` ref-many |
| Glyph | `:glyph/page` ref, `:glyph/order`, `:glyph/text`, `:glyph/font` ref, size, baseline, direction, matrix, colors |
| Font | `:font/name` (shared within the book) |
| Graphic | `:graphic/page` ref, `:graphic/kind`, `:graphic/order`, paint, commands, rectangles, colors or image/annotation metadata |

Headers are ordinary rows marked `:header`, not a string vector hidden in a
table value. Their cells share the same column entities as the body cells.
Header rows have order 0; body rows start at 1. Table, column and cell orders
start at 0. Datalog results are unordered; return the ordering attributes when
presentation order matters.

Positioned entities use scalar `:layout/x`, `:layout/y`, `:layout/width` and
`:layout/height`. Small atomic payloads such as text matrices, vector path
commands, paint descriptions, and detection evidence still use idoc values.
The *content structure*—tables, rows, columns, cells and source glyph links—is
not embedded in those payloads.

Graph nodes have unique `:layout/key` structural addresses such as
`"9/table/0/row/0/cell/0"`. These are page-local extraction identities, not
permanent gameplay identities. The existing single-book `:page/number` identity
and outline `:section/key` convention are unchanged.

## Example: the Attributes headers, entirely in Datalog

Printed page 6 is **PDF index 9**. All loader and query indices are zero-based
PDF indices, not printed page labels.

```clojure
(d/q '[:find ?table-order ?column-order ?text
       :where
       [?page :page/number 9]
       [?page :page/layout-complete true]
       [?table :table/page ?page]
       [?table :table/order ?table-order]
       [?row :row/table ?table]
       [?row :row/role :header]
       [?cell :cell/row ?row]
       [?cell :cell/column ?column]
       [?column :column/order ?column-order]
       [?cell :cell/text ?text]]
     db)
;; after sorting for display:
;; [[0 0 "Attribute"] [0 1 "Affects...."]
;;  [1 0 "Attribute Score"] [1 1 "Modifier"]]
```

For body content, use `:row/role :body` and include `:row/order` in the result.
For source typography, join `:cell/glyphs -> :glyph/font -> :font/name`.
Entity navigation also works from a cell to its row, table, and page.

## Why the extraction changed

The Attributes page has prose on the left, two distinct tables on the right,
and an example panel below. Whole-page Tabula basic extraction merged prose
and both tables. Spreadsheet extraction found only gray rows:

- Strength, Constitution, Wisdom—but not the other three attributes.
- Modifier rows 3, 8–13, 18—but not 4–7 or 14–17.

That exactly matches the alternating shading. Cropping helped, but even
Tabula's region detector did not identify both tables correctly. There was also
a PDFBox 3 binary incompatibility in Tabula's detector. Tabula has now been
removed from the application dependency graph and canonical extraction, not
kept around as a permanent compatibility format. We currently use PDFBox 2.0.37.

References: [Tabula](https://github.com/tabulapdf/tabula-java),
[PDFBox downloads](https://pdfbox.apache.org/download.html).

The replacement detector uses the PDF's actual compound shaded-cell drawing
paths: repeated rectangles provide column boundaries and alternate row bands.
It reconstructs intervening white rows, infers headers from the nearest
preceding text line, and assigns positioned glyphs to cells. Entirely empty
spacer columns are omitted from content but retained in detection evidence.
A trailing unshaded row is rejected if text flows across column boundaries
(e.g. the weapons footnote is not a 26th weapon).

This recovers the two Attributes tables with headers, six attribute rows and
five modifier rows. It also recovers six separate headed tables on each of the
four one-roll generator pages, with 4/6/8/10/12/20 rows respectively.

The header is marked `:inferred-preceding-line`, never claimed to be explicit
PDF semantics. `Affects....` is preserved as printed, not treated as invented
leader-line metadata.

## Source fidelity and limitations

A full-book evidence audit read all **261 pages without extraction errors**:
1,116,300 positioned text units, 2,237 painted vector paths, and 285 image
placements. The current detector identified 84 table candidates on 49 pages.
That is **not a claim to recognize every table in the book**.

Still limited:

- Tables without the repeated compound shaded-cell pattern, including the
  background-detail layout. More detectors can use the retained evidence.
- Irregular/multiline/spanning headers, arbitrary footer layouts, irregular
  shading and row heights. Inference is labeled with its method and evidence.
- Raster-only text (no OCR), unusual font encodings, and exact visibility under
  clipping/transparency. Rotated pages retain evidence but table inference is
  disabled until the coordinate frames are reconciled.

Bounds are crop-relative, top-left PDF points; glyph bounds use PDFBox's
text-advance/height estimates, not exact painted outlines. Graphic commands
retain resolved page-user-space coordinates. Matrices are `[a b c d e f]`.
Text unit IDs become glyph order/identity; source relationships remain refs.

`:page/document` links to the original byte SHA-256, source location, byte/page
counts, PDF version, and info metadata. **Retain the original PDF.** The graph
supports inspection, overlays and new layout generation, but it is not a
lossless serialization of fonts, images, resources, actions or all graphics
state. Image placements/dimensions are retained, not complete image streams.

## Loading, migration, and retries

After changing dependencies or parser code, use a fresh CIDER JVM when needed;
old Java classes cannot be replaced by a namespace reload.

Read the complete extraction without persisting:

```clojure
(with-open [doc (pdf/load-pdf)]
  (pdf/->data (.getPage doc 9) doc))
```

Migrate selected cached pages to the relational graph:

```clojure
(with-open [doc (pdf/load-pdf)]
  (db/load-layout! conn doc [9]))

;; Explicit one-time migration for the whole cached book:
(with-open [doc (pdf/load-pdf)]
  (db/load-layout! conn doc (range (.getNumberOfPages doc))))
```

The loader:

1. Validates requested pages exist, and records source provenance.
2. Recursively converts the evidence into flat entity maps.
3. Marks the page incomplete, then commits fonts, glyphs/graphics, tables,
   columns/rows, and cells in bounded dependency-ordered batches.
4. Removes obsolete nodes and attributes, and replaces ref-many sets rather
   than accumulating old source links.
5. Retracts the legacy blob fields and marks the page complete only on success.

A mid-write failure leaves `:page/layout-complete false`. Queries that require
complete pages should include the true flag. Retry the same call; structural
identities prevent duplication. Shared fonts are not deleted with page nodes.
This is a completion protocol, not one giant atomic page transaction.

Existing text, chapter/section entities and refs survive layout migration.
`ensure-loaded!` does not automatically migrate or reparse on every REPL.
Fresh full loads use the graph. Reopen/refresh the connection and db value as
appropriate after a migration or schema change.

**`chapters.clj` is deliberately not updated in this pass.** Its old table
parsers and blob-reading helpers need replacement, not compatibility shims.
The old `transform.clj` is also an obsolete WIP based on Tabula fields; it is
not used by the new pipeline.

## Auditing and tests

```sh
clj -J-Xmx2g -M dev/audit_pdf.clj
clj -M:test
```

The audit is read-only and writes a diagnostic report under gitignored `data/`.
It is not a second database representation. Tests generate a PDF and temporary
old-format cache, then verify recursive extraction and transaction protocols,
Datalog header joins, entity navigation, source glyph/font refs, ordering,
idempotency, stale-node/ref removal, completion markers, retry after failure,
and source provenance. Additional rulebook regressions run when the gitignored
PDF is present.
