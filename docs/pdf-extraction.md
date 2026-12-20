# Query the rulebook

Start a REPL from the project root. The first call reads
`resources/shared/StarsWithoutNumberRevised-FreeEdition-122917.pdf`,
exports PNGs into `data/rulebook/images`, and bulk loads `data/rulebook/db`.
Later calls reopen the database and preserve any transactions.

```clojure
(require '[com.shc.stars-without-numbers.db :as db]
         '[datalevin.core :as d])

(def conn (db/connect))

(d/q '[:find (count ?page) .
       :where [?doc :PDDocument/getPages ?page]]
     (d/db conn))
;; => 261

(d/q '[:find ?index ?name
       :in $ ?page-index
       :where
       [?doc :PDDocument/getPages ?page]
       [?page :schema/index ?page-index]
       [?page :PDFStreamParser/parse ?token]
       [?token :schema/index ?index]
       [?token :Operator/getName ?name]]
     (d/db conn) 0)

(d/close conn)
```

Keep the connection open while working. Use `(d/db conn)` for the current
database value. Page and token indexes start at zero. Token indexes include
operands, so operator positions can have gaps. Datalog results are unordered.

The loader uses `pdf/extract` and `schema/prepare`. Lists in the PDF tree
identify shared nodes, so the loader passes `list?` as the reference predicate.
The app supplies `d/datom` and opens the result with `d/conn-from-datoms`.
The database contains the original namespaced attributes, including
`:PDImageXObject/getImage` for exported image paths.

For a new import, pass an unused directory such as
`(db/connect "data/rulebook-2")`. Changing the PDF does not refresh an existing
database.

## Discover chapter queries

Every var returned by `query-vars` takes one database value. A var is callable,
so the same code can list functions or run them against a single snapshot.

```clojure
(require '[com.shc.stars-without-numbers.chapters :as ch])

(map (comp :name meta) (ch/query-vars {}))
(map (comp :name meta) (ch/query-vars {:query/kind :table}))

(let [conn (db/connect)]
  (try
    (let [snapshot (d/db conn)]
      (into {} (for [v (ch/query-vars {:query/chapter :psionics})]
                 [(:name (meta v)) (v snapshot)])))
    (finally (d/close conn))))
```

Filters match exact metadata values. The book key is
`:query/book :stars-without-number`. Each var has a `:query/chapter`,
inclusive printed page bounds in `:query/pages`, and a `:query/kind` of
`:rules`, `:table`, or `:entities`. Queries for the older section schema
are untagged and excluded from discovery.

- Sort rules by `(juxt :section/page :section/index)`. Each section has a
  `:section/title` and an ordered vector of `:section/paragraphs`. Later
  chapters keep page continuations on their printed page. Some sections
  include text from nearby tables. Use the dedicated table queries for rows.
- `skills` and `psychic-skills` return `:character-creation/skill-list` and
  `:character-creation/psychic-skills` respectively. Each contains a set of
  maps with `:skill/name` and `:skill/description`.
- Dice outcomes carry `:table/die` and integer `:table/roll`. Group by table
  and parent before selecting a roll. The spike drill mishap ranges on
  printed page 111 both include 16, so a filter can return two results.
  Reference tables such as equipment prices have no roll.
- The extraction targets the bundled Free Edition. PDF text order, page
  headings, and column arrangements are edition-specific. Rule text uses
  PDFTextStripper, with stream tokens for tables that lose column boundaries.

The integration test uses `db/connect`. Set `SWN_RULEBOOK_DIR` to a separate
rulebook directory containing `db/` to run against an existing copy.
