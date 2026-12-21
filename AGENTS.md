# Stars Without Number

## Authoring queries

- Keep one public function per book subsection in `chapters.clj`. Each discoverable query takes `[db]`. Tag its var with `:query/book`, `:query/chapter`, `:query/kind` and inclusive printed `:query/pages` where available. Navigation helpers take zero-based PDF indexes.
- Keep the connection and db setup in a top-level `comment` and a runnable invocation immediately below each query. Use `query-vars` to discover queries.
- Write the joins, filtering, grouping and extraction in visible Datalevin Datalog. Different books can require different queries for equivalent entities. Keep their namespaced fields compatible. Derive names and labels from the source when possible.
- Prefer small pure functions with minimal inputs and outputs. Inline single-use helpers unless isolating them makes important behavior testable. Keep imports and connection management in `db.clj`.

## Resource discovery

- Every var returned by `query-vars` must return one self-describing EDN map. Use `resource` with the query var to carry metadata and provenance into the result. Preserve the printed heading or chapter title in `:resource/name`. Share introduction patterns with chapter prose and keep the page of each extracted `:resource/description`.
- Use `:collection/items` for related records, `:sections/items` for prose and named vectors such as `:sequence/steps` for sequences. Structured rule fields live on the resource. Keep individual entries lean.

- Preserve `:query/kind` and add `:resource/kind` for structure. Use `:table`, `:collection`, `:sections`, `:sequence` or `:rule`. Include `:resource/entity` when the subject is clear. Avoid extra wrappers for individual records and raw navigation results.
- Give each table its own parent with `:resource/kind :table`, `:table/name`, ordered `:table/columns` and `:table/rows`. Match the parent's `:table/kind` to the var metadata. Use `:dice` for roll outcomes, `:lookup` for resolving an input and `:reference` for catalogs.
- Preserve source labels, units, footnotes in `:table/notes` and separate printed headings. Keep normalized identifiers separate from display names. Test header boundaries and actual cell values alongside counts. When an entity query contains tables, declare `:query/embedded-tables` with their kind and preserve the parent context in `query-tables`.

## Dice tables

- A single table returns a map with `:table/die` (a string such as `"2d6"`) and `:table/rows` (a set of maps). Every row keeps the same `:table/die`, an integer `:table/roll` and the relevant result fields.
- A query covering multiple independent tables returns a parent containing a set of these maps in `:table/tables`. Carry the distinguishing source fields on each parent. Use the same shape for nested tables. Preserve distinct outcomes that share a roll.
- Respect the book's numbering, including zero-based rolls, ranges and d66 digits where applicable. Use ordered vectors for procedures and timelines where order matters.

```clojure
(sort-by :table/roll (:table/rows (background-table db)))
```

## Verification

Run `clojure -M:test` from the project root. To test separately from an open REPL, set `SWN_RULEBOOK_DIR` to a separate populated directory containing `db/`. Test the parent shape, die agreement, printed roll coverage and source-specific exceptions. Keep generated databases and extracted assets local.
