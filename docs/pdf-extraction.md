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
database. The queries in `chapters.clj` still use the previous attribute names.
