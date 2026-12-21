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
`:rules`, `:table`, or `:entities`. Use `:resource/kind` for the structure
(`:table`, `:collection`, `:sections`, `:sequence` or `:rule`) and
`:resource/entity` for the subject when a query has one.

## Find tables

`query-vars` inspects metadata without running the queries. A query can
produce several table parents. Background details is a collection that
also contains Growth and Learning dice tables.

```clojure
(mapv (comp :name meta) (ch/query-vars {:table/kind :dice}))
(mapv (comp :name meta) (ch/query-vars {:query/embedded-tables :dice}))
(mapv (comp :name meta) (ch/query-vars {:resource/entity :skill}))

;; Use an open connection.
(let [snapshot (d/db conn)]
  (ch/tables snapshot {:table/kind :dice})
  (ch/tables snapshot {:table/kind #{:lookup :reference}})
  (ch/tables snapshot {:query/chapter :systems :table/kind :lookup})
  (frequencies (map :table/kind (ch/tables snapshot))))
;; => {:dice 187, :lookup 16, :reference 25}
```

`tables` selects producers before executing them and includes nested tables.
Use `query-tables` to enumerate a result you already have without running
the query again. Both functions retain the query symbol in `:table/query`.
A linked child carries `:table/parent` with the originating table and roll.
Growth and Learning tables carry `:background/name` in the listing.
`page-tables` takes a zero-based PDF index and selects whole query ranges.
An individual row can therefore come from a neighboring page.

## Reading results

Every discoverable query returns one EDN map. Read its `:resource/name`,
`:resource/kind`, `:resource/query` and, where defined, `:resource/entity`
without looking up the var. The printed range in `:source/pages` describes
the main records. The book and chapter are in `:source/book` and
`:source/chapter`. A heading can describe several queries, so use the
query symbol to distinguish them.

| Resource | Access the contents |
|---|---|
| Single table | `:table/rows` |
| Group of tables | `:table/tables` |
| Collection | `:collection/items` |
| Character creation | `:sequence/steps` |
| Timeline | `:sequence/events` |
| Rule sections | `:sections/items` |
| Attribute growth | `:growth/attributes`, `:growth/maximum`, `:growth/split-bonus` |

```clojure
(let [summary (ch/character-creation-steps snapshot)]
  [(:resource/name summary)
   (:resource/description summary)
   (first (:sequence/steps summary))])

(map :skill/name (:collection/items (ch/skills snapshot)))
(map :table/name (:table/tables (ch/general-equipment snapshot)))
```

The eight resources with a separate introduction use the same PDF
patterns as the chapter prose. Their `:resource/description` retains
paragraph breaks. Check `:source/description-page` when the introduction
precedes the data, as with class descriptions on pages 17–18 and their
introduction on page 16. Other names come from printed labels, section
headings or chapter titles in this edition.

- Read a single table through `:table/rows`. For example,
  `(:table/rows (ch/armor-items snapshot))` gives the armor records.
  Every parent has `:resource/kind :table`, a `:table/kind` of `:lookup`,
  `:reference` or `:dice`, a display name in `:table/name` and ordered
  header labels in `:table/columns`. Some labels include units. The stat
  queries also expose `:table/fields` for the extracted fields. An unlabeled
  field can exist in the data, as with the cyberware effect.
- `:table/notes` holds extracted footnotes and selected explanations
  of units or symbols. Some labels come from edition-specific match
  patterns. An absent note does not guarantee the book has no related rules.
- `general-equipment`, `hacking-modifiers` and `npcs` return groups
  under `:table/tables`. `name-generators` separates personal names and places per
  language. Read the base difficulty of a spike drill from
  `:spike-drill/base-difficulty` and the eight adjustments from `:table/rows`.
- Each `:sequence/steps` entry has `:step/number` and `:step/description`.
  Both sequences are vectors. The timeline preserves source order within a year.
- Sort `:sections/items` by `(juxt :section/page :section/index)`. Each section has a
  `:section/title` and an ordered vector of `:section/paragraphs`. Later
  chapters keep page continuations on their printed page. Some sections
  include text from nearby tables. Use the dedicated table queries for rows.
- For `skills` and `psychic-skills`, the former heading keys
  `:character-creation/skill-list` and `:character-creation/psychic-skills`
  are now values of `:resource/key`. Both store their skill maps in
  `:collection/items` with `:db/ident`, `:skill/name` and `:skill/description`.
- A dice table has a `:table/die` string and a `:table/rows` set. For example,
  `(:table/rows (ch/background-table snapshot))` returns the twenty backgrounds.
  Read `:table/die` from the parent only. Each row carries an integer
  `:table/roll` and its result fields. Keep both outcomes
  for roll 16 in the spike drill mishap table on printed page 111.
- Queries covering several tables put a set under `:table/tables`, distinguished
  by fields such as `:table/name`, `:class/style` or `:name/language`.
  `page-tables` adds `:table/query` to each table. Reference tables have no die.
- Background Growth and Learning each contain one table. For linked rolls,
  each d8 row contains two independent d10 tables in `:table/tables`.
- The extraction targets the bundled Free Edition. PDF text order, page
  headings, and column arrangements are edition-specific. Rule text uses
  PDFTextStripper, with stream tokens for tables that lose column boundaries.

The integration test uses `db/connect`. Set `SWN_RULEBOOK_DIR` to a separate
rulebook directory containing `db/` to run against an existing copy.

## Querying rule actions

Discover action collections with `(ch/query-vars {:resource/entity :action})`.
Each `:table/action` is a keyword matching one definition's `:db/ident`.
The original result or skill name stays readable. The definitions are EDN
returned by the queries. You can join them directly without writing to the
PDF database.

- `training-actions` covers Growth, Learning, free and quick skills,
  Psychic Skill and Bonus Skill. Use `:action/type` to distinguish fixed
  starting skills, repeatable gains, upgrades and attribute increases.
  `:training/rule` gives the receipt levels and replacement option.
  `:training/pick-from` and `:training/excluded-picks` govern manual picks.
- `torching-actions` describes the four outcomes on the six faces.
  Losses target a specific attribute or the Any Stat group, with the
  consequences below 3 in `:torching/rule`.

This example follows a Growth result to its eligible attributes and cap.

```clojure
(require '[com.shc.stars-without-numbers.chapters :as ch]
         '[datalevin.core :as d])
(def training (ch/training-actions snapshot))
(def growth (ch/attribute-growth-rules snapshot))
(def rolls (for [bg (:collection/items (ch/background-details snapshot))
                 table [(:background/growth bg) (:background/learning bg)]
                 row (:table/rows table)]
             row))

(d/q '[:find ?points ?attribute ?maximum
       :in [?row ...] [?action ...] [?group ...] ?rule
       :where
       [(get ?row :table/result) ?text]
       [(= ?text "+2 Mental")]
       [(get ?row :table/action) ?id]
       [(get ?action :db/ident) ?id]
       [(get ?action :action/points) ?points]
       [(get ?action :action/rule) ?rule-id]
       [(get ?rule :db/ident) ?rule-id]
       [(get ?rule :growth/maximum) ?maximum]
       [(get ?action :action/attribute-group) ?group-id]
       [(get ?group :db/ident) ?group-id]
       [(get ?group :attribute-group/attributes) [?attribute ...]]]
     rolls (:collection/items training) (:growth/groups growth) growth)
;; => #{[2 :attribute/intelligence 18] [2 :attribute/wisdom 18] [2 :attribute/charisma 18]}
```

## Focus skill bonuses

`focus-skill-bonuses` returns 21 records from the 25 foci. Each links a focus
to the skill or skills named in its bonus sentence. For instance, Shocking
Assault offers one pick from Punch and Stab. These are candidate skills
before checking character eligibility. Additional restrictions such as a
Partial Psychic's initial discipline remain in the focus description.

```clojure
{:focus-bonus/focus :focus/shocking-assault
 :focus-bonus/level 1
 :focus-bonus/text "Gain Punch or Stab as a bonus skill."
 :focus-bonus/skills #{:skill/punch :skill/stab}}
```

At creation, follow `:focus-bonus/creation-rule` to `:training/rule` in
`training-actions`. The page 19 example picks Sniper and Gunslinger.
They each grant Shoot, so the second receipt gives Shoot-1.

During advancement, follow `:focus-bonus/advancement-rule` to the page 57
facts. This example asks whether the Sniper bonus exactly covers the next
skill level for a character with Shoot-1. It reads the three-point cost
from the separate skill cost table. No character state is changed.

```clojure
(def catalog (ch/focus-skill-bonuses snapshot))
(def advancement (ch/focus-advancement-rules snapshot))
(def costs (:table/rows (ch/skill-point-costs snapshot)))

(d/q '[:find ?skill ?next ?points
       :in ?catalog ?focus ?rule [?cost ...] ?current
       :where
       [(get ?catalog :collection/items) [?bonus ...]]
       [(get ?bonus :focus-bonus/focus) ?ref]
       [(= ?ref ?focus)]
       [(get ?bonus :focus-bonus/skills) [?skill ...]]
       [(get ?catalog :focus-bonus/advancement-rule) ?id]
       [(get ?rule :db/ident) ?id]
       [(get ?rule :focus-advancement/skill-points) ?points]
       [(inc ?current) ?next]
       [(get ?cost :skill/level) ?next]
       [(get ?cost :skill/point-cost) ?points]]
     catalog :focus/sniper advancement costs 1)
;; => #{[:skill/shoot 2 3]}
```
