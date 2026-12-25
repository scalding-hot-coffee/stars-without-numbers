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

## Work with the source and rules together

From the project root, open the existing rulebook and explicitly refresh
derived entities when the queries change.

```clojure
(require '[com.shc.stars-without-numbers.db :as db]
         '[datalevin.core :as d])

(def conn (db/connect))
(db/transact-resources! conn)
(def game (d/db conn))

(d/q '[:find ?name
       :where
       [?bonus :ability/eligible-skills ?s]
       [?s :db/ident :skill/shoot]
       [?bonus :ability/focus ?f]
       [?f :focus/name ?name]] game)

;; Optional cleanup of derived facts, leaving the PDF and schema intact.
;; (db/retract-resources! conn)
(d/close conn)
```

Use one writer. Replacement assigns new numeric entity IDs. Keep permanent
links out of this disposable database. The two-argument form accepts a PDF
database value and a clean target connection. Use the standalone publisher
below to produce a versioned edition instead.

For an explicitly materialized, single-vector import, evaluate these forms with
the rulebook connection open. Each write is independent. A combined refresh
retracts the previous derived facts, upgrades eligible owned fields and
installs their replacements inside one transaction. A conflicting source
field stops the refresh. Re-evaluate the db value after a write.

```clojure
(require '[com.shc.stars-without-numbers.resources :as resources])
(def records (resources/extract (d/db conn)))
(db/replace-resources! conn records)
(db/publish-resources! "data/resources" records)
```

## Fill a character sheet

The unnumbered two-page sheet follows printed page 247. The template uses
zero-based PDF indices 251 and 252 in the Revised Free Edition. Keep it local.

```clojure
(require '[com.shc.stars-without-numbers.sheet :as sheet]
         '[clojure.edn :as edn])

(sheet/write-sheet! "data/blank.pdf" {})
(sheet/write-sheet! "data/example.pdf" (edn/read-string (slurp "examples/sheet.edn")))
(map first (concat sheet/front sheet/back))
```

The sample contains layout test data. Map generated values to these flat
field keys at the print boundary. Missing fields stay editable. The built-in
Helvetica font covers Western text. Check long notes in print preview.
Print landscape at actual size with short-edge duplex.

## Build and query standalone game resources

The source PDF database and the game database have independent connections.
The game database is a derived snapshot. Keep campaign state elsewhere.

```clojure
(require '[com.shc.stars-without-numbers.db :as db]
         '[datalevin.core :as d])

;; Rebuild explicitly from one source database value.
(let [source (db/connect)]
  (try
    (db/build-resources! (d/db source))
    (finally (d/close source))))

;; After a restart, start here.
(def conn (db/connect-resources))
(def game (d/db conn))

(d/q '[:find ?name (count ?option)
       :where
       [?bonus :ability/eligible-skills ?shoot]
       [?shoot :db/ident :skill/shoot]
       [?bonus :ability/eligible-skills ?option]
       [?bonus :ability/focus ?focus]
       [?focus :focus/name ?name]] game)
;; Sniper and Gunslinger each have one option. Close Combatant has three.

(d/q '[:find ?points ?name ?maximum
       :where
       [?row :table/result "+2 Mental"]
       [?row :table/action ?action]
       [?action :action/points ?points]
       [?action :action/attribute-group ?group]
       [?group :attribute-group/attributes ?attribute]
       [?attribute :db/ident ?name]
       [?action :action/rule ?rule]
       [?rule :growth/maximum ?maximum]] game)
;; Two points. Intelligence, Wisdom or Charisma. Maximum score 18.

(d/close conn)
```

The default directory is `data/resources`. Both functions accept a custom
directory as their last argument. Opening reads only the current edition.
Use one writer per directory. Existing readers retain their edition until
reopened. Back up player state separately.

### Chapters across books

`db/build-resources!` and `db/transact-resources!` group query Vars by
book and chapter. Each chapter runs twice against the same source. The
first pass writes identities and accumulates schema information. The second
uses lookup refs to populate those entities, including circular links.
Only one batch of extraction results is needed at a time. The combined
development database keeps the replacement inside one write transaction.
Prefer the standalone publisher for large collections.

For multiple source databases, keep each connection open and unchanged
for both passes. Create a single vector of functions before publishing.
Here `sources` maps each book keyword to its own PDF database value.

```clojure
(require '[com.shc.stars-without-numbers.resources :as resources])

(def loaders
  (into [] (mapcat (fn [[book source]]
                     (resources/chapter-loaders source {:query/book book})))
        (sort-by key sources)))
(db/publish-chapters! "data/library" loaders)
```

Each definition has one owner. References may cross books in any order.
Duplicate query symbols, repeated identities and missing targets stop
publication. The standalone publisher verifies each chapter against its
EDN and compares prior results one chapter at a time. Identical chapters
in the same order reuse the current edition. Changed editions replace
`current.edn` atomically. Format 2 stores one root per chapter. Format 1
remains readable and upgrades on the next build. Keep old editions while
readers still use them.

### Resource contracts

The chapter functions still return EDN. In the game database the fields in
`resources/reference-attributes` are direct relationships. A keyword becomes
one reference and a set becomes many. Unit tags, categories and ordered
vectors retain their ordinary representations. The identity of a weapon
lives on its effect record. Faction asset identities include category.
Both directions of the Eugenics Cult tag and asset link are supported.

The page 27 quick-focus tables preserve 84 positions across 48 rows.
Each ordered `:row/focus-choices` slot has a `:slot/focus-choice` to one of
30 printed choices. Follow `:focus-choice/focus` and, where present,
`:focus-choice/skill`. The parent table carries the class ref and style. Two editorial
aliases map Close Combat to Close Combatant and Entertain to Perform. The
example holdings retain Forces as printed while matching Force. Review these
mappings when changing editions. The two outcomes for roll 16 on the drill
table both remain available.

The level table now uses `:skill/level` and `:skill/description`. The
printed column name stays on the parent. Read the title, group and language
from the table. Each row carries just its roll and the outcome fields. Faction
asset damage uses `:damage/dice` and attack checks use `:attack/dice`.
Ship action timing uses `:ship-action/timing`. Both Slowtime Window and Alert
use `:initiative/surprise-immunity?`. The former requires activation.

## Discover chapter queries

`com.shc.stars-without-numbers.chapters` is the book index. Each chapter has
its own namespace under `chapters`, including its own database setup comment.
The original short calls such as `(ch/background-table snapshot)` still work.
For new calls, require the chapter directly or discover its Vars by metadata.
Use the defining namespace for REPL redefinitions.

```clojure
(require '[com.shc.stars-without-numbers.chapters :as ch]
         '[com.shc.stars-without-numbers.chapters.starships :as ships])

;; All published queries. Discovery does not open the database.
(ch/query-symbols {})

;; Source projections used to build the grants, excluded from publication.
(ch/query-symbols {:query/intermediate? true})

;; Print the symbols alongside selected metadata.
(for [s (ch/query-symbols {:query/chapter :starships})]
  [s (select-keys (meta s) [:query/pages :resource/kind :resource/entity])])

;; Look up a single subsection and call it with an open database value.
(let [[s] (ch/query-symbols {:resource/entity :ship-action})]
  ((resolve s) snapshot))

(ships/ship-combat-actions snapshot)
```

A symbol's metadata is available with `meta` in the REPL. Ordinary EDN printing
omits it. To save a directory, put selected fields into the records explicitly.
Each resource stores its defining Var's fully qualified symbol in
`:resource/query`. Use `(requiring-resolve (:resource/query result))` to recover
the callable Var. Refresh previously transacted resources to update old symbols.

```clojure
(mapv (fn [s]
        (assoc (select-keys (meta s) [:query/book :query/chapter :query/pages
                                     :query/kind :resource/kind :resource/entity
                                     :resource/name :table/kind :query/embedded-tables])
               :symbol s))
      (ch/query-symbols {}))
```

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
  `(:table/rows (ch/armor-items snapshot))` gives rows with `:row/armor` references to the records in `armor-effects`.
  Every parent has `:resource/kind :table`, a `:table/kind` of `:lookup`,
  `:reference` or `:dice`, a display name in `:table/name` and ordered
  header labels in `:table/columns`. Some labels include units. The stat
  queries also expose `:table/fields` for the printed fields on the linked definition. An unlabeled
  field can exist in the data, as with the cyberware effect.
- `:table/notes` holds extracted footnotes and selected explanations
  of units or symbols. Some labels come from edition-specific match
  patterns. An absent note does not guarantee the book has no related rules.
- `general-equipment`, `hacking-modifiers` and `npcs` return groups
  under `:table/tables`. `name-generators` separates personal names and places per
  language. Read the base difficulty of a spike drill from
  `:check/base-difficulty` on `spike-drill-rules`. The eight adjustments
  live in `:table/rows` on `spike-drill-modifiers`. Both outcomes on roll
  16 use `:row/mishap` to reach the definitions in `spike-drill-outcomes`.
- Each `:sequence/steps` entry has `:step/number` and `:step/description`.
  Both sequences are vectors. The timeline preserves source order within a year.
- Sort `:sections/items` by `(juxt :section/page :section/index)`.
  Prose sections include `:section/title` and ordered `:section/paragraphs`.
  A placement can point to a rule, table, catalog, sequence or individual
  definition. Follow the link before reading its content. For example,
  `:section/world-tag` leads to a single tag. Pages 126 and 127 both
  reference the timeline. Filter its events by `:section/page` for display.
- For `skills` and `psychic-skills`, the former heading keys
  `:character-creation/skill-list` and `:character-creation/psychic-skills`
  are now values of `:resource/key`. Both store their skill maps in
  `:collection/items` with `:db/ident`, `:skill/name`, `:skill/summary` and `:skill/description`.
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

## Following catalog links

Reference tables such as `ranged-weapons` retain the printed headings and
notes. The weapon owns its stats. A Soldier package and a ranged weapon
row both lead to the same Combat Rifle.

```clojure
(d/q '[:find ?name ?damage ?capacity
       :where
       [?row :row/weapon ?weapon]
       [?weapon :weapon/name ?name]
       [?weapon :damage/dice ?damage]
       [?weapon :magazine/rounds ?capacity]] game)
```

For a percentile tag or ship crisis, join `:row/world-tag` or `:row/crisis`
to its definition and read `:table/roll` from the originating row.
Vehicle mounts use `:mount/vehicle`. Special attacks use `:attack/asset`.
Follow `:holding/faction` to the owner's name and tag.

Use `:row/background` from either background table to reach the full profile.
Each d20 row contains only its roll and reference. The `backgrounds` profile holds the page 9 blurb in `:background/summary` and the full text in `:background/description`. Quick skills include the free skill once.
Four profiles list skills in a different order from the quick table, so each
keeps its own positions. In the published database, this query returns
Worker's Connect, Exert and Work in printed order.

```clojure
(sort-by first
  (d/q '[:find ?i ?name ?level
         :where
         [?bg :db/ident :background/worker]
         [?bg :background/quick-actions ?slot]
         [?slot :schema/index ?i]
         [?slot :slot/training ?grant]
         [?slot :skill/level ?level]
         [?grant :action/skills ?skill]
         [?skill :skill/name ?name]] game))
```

Read the rank from the grant. A fixed starting skill uses an action such
as `:training/start-telepathy`. The psychic table row or quick slot holds
`:skill/level`. Background profiles store the free rank in
`:background/free-level`. The free and quick labels retain their printed
numbers. A repeatable gain such as `:training/work` still uses the receipt
rules. An upgrade stores the required and resulting levels on the action.

The regular skill ceiling is `:advancement/skill-maximum` on the advancement
rule. Conversion examples are separate. Join the starting and converted
ranks by skill identity in a published database.

```clojure
(d/q '[:find ?id ?start ?old ?converted
       :where
       [?row :row/skill ?skill]
       [?row :skill/level ?start]
       [?skill :db/ident ?id]
       [?example :conversion/skill ?skill]
       [?example :conversion/old-rating ?old]
       [?example :skill/level ?converted]] game)
;; => #{[:skill/telepathy 0 9 5] [:skill/metapsionics 0 7 3]
;;      [:skill/biopsionics 0 2 1]}
```

Named bonus and psychic rows link directly to a skill via `:row/skill`.
Follow `:table/action` for the effect. Bonus roll 20 leaves the target open.
The Psychic table references its class grant through `:psychic/selection`.

`equipment-packages` returns ten profiles with numeric credits and ordered
items. Use `:item/order` and `:equipment-package/credits-order` to reconstruct
the original list. Follow `:item/definition` to a weapon, armor, general equipment or
pharmaceutical definition. The Soldier carries 80 rounds. The Combat Rifle
holds 30. For tech choices, match `:item/tl` to `:variant/tl` in
`:equipment/variants`. The rope's tech level is unspecified.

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
(def rolls (for [bg (:collection/items (ch/backgrounds snapshot))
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

`focus-benefits` includes 21 records of type `:ability/bonus-skill`. Each links a focus
to the skill or skills named in its bonus sentence. For instance, Shocking
Assault offers one pick from Punch and Stab. These are candidate skills
before checking character eligibility. Additional restrictions such as a
Partial Psychic's initial discipline remain in the focus description.

```clojure
{:db/ident :ability/shocking-assault-1-bonus-skill
 :ability/type :ability/bonus-skill
 :ability/focus :focus/shocking-assault
 :ability/order 1
 :ability/skill-picks 1
 :ability/creation-rule :swn.rule/skill-training
 :ability/advancement-rule :swn.rule/focus-advancement
 :ability/level 1
 :ability/description "Gain Punch or Stab as a bonus skill."
 :ability/eligible-skills #{:skill/punch :skill/stab}}
```

At creation, follow `:ability/creation-rule` to `:training/rule` in
`training-actions`. The page 19 example picks Sniper and Gunslinger.
They each grant Shoot, so the second receipt gives Shoot-1.

During advancement, follow `:ability/advancement-rule` to the page 57
facts. This example asks whether the Sniper bonus exactly covers the next
skill level for a character with Shoot-1. It reads the three-point cost
from the separate skill cost table. No character state is changed.

```clojure
(def catalog (ch/focus-benefits snapshot))
(def advancement (ch/focus-advancement-rules snapshot))
(def costs (:table/rows (ch/skill-point-costs snapshot)))

(d/q '[:find ?skill ?next ?points
       :in ?catalog ?focus ?rule [?cost ...] ?current
       :where
       [(get ?catalog :collection/items) [?bonus ...]]
       [(get ?bonus :ability/focus) ?ref]
       [(= ?ref ?focus)]
       [(get ?bonus :ability/eligible-skills) [?skill ...]]
       [(get ?bonus :ability/advancement-rule) ?id]
       [(get ?rule :db/ident) ?id]
       [(get ?rule :focus-advancement/skill-points) ?points]
       [(inc ?current) ?next]
       [(get ?cost :skill/level) ?next]
       [(get ?cost :skill/point-cost) ?points]]
     catalog :focus/sniper advancement costs 1)
;; => #{[:skill/shoot 2 3]}
```

## Classes and foci

Use these queries on the same snapshot. All page references below are printed.

| Query | Facts |
|---|---|
| `classes` | Four starting profiles on pages 17–18. Each class has a `:db/ident`. Adventurer grants one choice ability. |
| `partial-classes` | Three profiles available to Adventurer through `:ability/partial-classes`. Select two distinct options. |
| `class-abilities` | 17 grants from seven profiles. Follow `:class/abilities` and sort by `:ability/order`. |
| `class-advancement-rules` | Common HP, saves, skill points and psychic advancement on pages 56–57. |
| `focus-selection-rules` | General starting allowance, stacking and upgrades on page 19. |
| `foci` | Printed descriptions and levels, including eligibility restrictions and unlevelled Unique Gift. |
| `focus-benefits` | 99 abilities across 48 levels on pages 20–23. Join `:ability/focus` to the focus, then select `:ability/level`. |

The earlier `focus-skill-bonuses` query is retired. Use `focus-benefits` and
select `:ability/type :ability/bonus-skill`. All 25 foci retain their original
`:focus/levels` text. Unique Gift has no numbered grants. For the other 24,
follow `:focus/abilities` and sort by level and order. Filter the common
query metadata with `(ch/query-symbols {:resource/entity :ability})` to find
both class and focus definitions.

Each class and partial profile has a set of `:class/abilities` references.
Each definition keeps its class, order, description and mechanical fields.
The class name scopes its ID so differently worded partial abilities retain
their own printed text. Common mechanics use the same attribute names.
The previous `:warrior/action` and `:warrior/uses-per-scene` fields are now
`:ability/action` and `:ability/uses-per-scene`. The Expert reroll also uses
`:ability/uses-per-scene` and has type `:ability/skill-reroll`.

```clojure
;; game is the combined db value or the standalone resource db value.
(sort-by first
  (d/q '[:find ?order ?description
         :where
         [?class :db/ident :class/warrior]
         [?class :class/abilities ?ability]
         [?ability :ability/order ?order]
         [?ability :ability/description ?description]] game))

(d/q '[:find ?skill
       :where
       [?focus :db/ident :focus/shocking-assault]
       [?focus :focus/abilities ?grant]
       [?grant :ability/type :ability/bonus-skill]
       [?grant :ability/eligible-skills ?option]
       [?option :db/ident ?skill]] game)
;; Choose one of Punch and Stab.
```

For an Adventurer, keep the base profile and join the abilities of the two
selected partial classes. A Partial Warrior adds cumulative attack increments
at levels 1 and 5. A Warrior's `:class/printed-hp-roll` includes the first +2.
Use `:class/starting-hp-roll` (1d6) with the Warrior's HP grant to count it once. The advancement fields
describe a fresh roll of all hit dice, with a Constitution modifier and
minimum on each die. The bonus for Die Hard is separate.

A focus with multiple candidate skills grants a single pick. Apply class
restrictions to the candidates. For example, the following join limits a
Partial Psychic to its initial discipline while leaving the full Psychic's
choices open.

```clojure
(d/q '[:find ?class ?skill
       :in [?focus ...] [?bonus ...] [?ability ...] ?initial
       :where
       [(get ?focus :db/ident) ?id]
       [(= ?id :focus/psychic-training)]
       [(get ?bonus :ability/focus) ?id]
       [(get ?bonus :ability/eligible-skills) [?skill ...]]
       [(get ?focus :focus/required-classes) [?class ...]]
       [(get ?ability :ability/class) ?class]
       [(get ?ability :psychic/restricted?) ?restricted]
       [(get ?focus :focus/partial-psychic-initial-only?) ?limited]
       (or-join [?restricted ?limited ?skill]
         [(false? ?restricted)]
         (and [(true? ?restricted)] [(true? ?limited)] [(= ?skill ?initial)]))]
     (:collection/items (ch/foci snapshot)) (:collection/items (ch/focus-benefits snapshot))
     (:collection/items (ch/class-abilities snapshot)) :skill/telepathy)
```

Each benefit retains its printed text. Specific numeric values, restrictions
and timing are queryable facts. Situational judgments such as whether a
request is unreasonable or whether a background fits a focus still depend
on the text and GM. The weapon restriction for Armsman and Gunslinger
applies only to using their benefits together on thrown weapons.

## Structured rules across the book

The PDF remains the source for descriptions and printed cells. A rule query
adds facts that can answer a specific question. Coverage here means that the
listed facts are available. Other conditions can still require reading the text.

| Chapter | Queryable examples | Limits and follow-up |
| --- | --- | --- |
| Character Creation | Background outcomes, class choices, focus benefits and skill restrictions | Check situational benefits and interactions individually. |
| Psionics | Six disciplines, 30 core levels, 63 technique effects, Effort and System Strain | Distinguish base cost, surcharges and waivers. Destination safety remains situational. |
| Systems | Three saves, four action types, fifteen common actions, checks, injuries and hazards | Keep conflicting rulings. Page 50 calls dropping an item Instant. The summary on page 59 says On Turn. |
| Equipment and Vehicles | Vehicle combat, seven mount capacities, eight drone ranges, 16 fittings, 24 implants, special ammunition and Shock | The text leaves cycle mount capacity unspecified. Implant records retain the description for situational restrictions. |
| Starships | 45 fittings, 18 mods, 18 combat actions, spike travel, maintenance and field repairs | Keep unprinted component costs absent. Check each fitting description for prerequisites and exceptions. |
| The History of Space | Ordered events and years | Narrative context stays in the text. |
| Sector Creation | Star placement, primary-world table order, tags and world data | The GM can reconcile conflicting tags or reroll. Route decisions remain contextual. |
| Adventure Creation | Base awards, personal and group goals, loot thresholds, spending exclusions and rewards | The GM decides which missions merit a bonus. |
| Xenobestiary | Combat statistics, NPC Effort, swarms, poison treatment and nine intervals shared by 12 timing cells | Poison effect, onset and duration use separate rolls. Pairing all three fields by row would give incorrect outcomes. |
| Factions | Income, upkeep, 11 goals, nine actions and five special attacks linked to the 75-asset catalog | Asset descriptions can contain other non-attack abilities. |
| Game Master Resources | Trade, salvage guidelines, conversion rules, names and one-roll tables | Salvage rates are estimates. Skill equivalence and campaign pacing require judgment. |

### Follow a rule to its effects

Three disciplines have a separate heading before the core technique.
Follow `:discipline/rule` directly to the rule's `:rule/name`,
`:rule/description`, printed page and any mechanical fields. For example,
Precognition links to Bending the Future on page 36 and has Oracle as its
core technique. Biopsionics and Psychic Succor both refer to
`:swn.rule/system-strain`.

When rendering `psionics-rules` in page and index order, an entry with
`:section/rule` points to the same rule. Read its title and text there.
The remaining entries carry their own title and paragraphs.

```clojure
(d/q '[:find ?discipline ?title ?page ?core
       :where
       [?d :discipline/name ?discipline]
       [?d :discipline/rule ?rule]
       [?rule :rule/name ?title]
       [?rule :section/page ?page]
       [?d :discipline/core ?technique]
       [?technique :technique/name ?core]] game)

(d/q '[:find ?id
       :where
       [?rule :db/ident :swn.rule/system-strain]
       [?source :strain/rule ?rule]
       [?source :db/ident ?id]] game)
```

The second query lists direct uses, including exceptions. Psychic Succor
owns its target costs. Trace an upgrade via `:technique/augments` to find
inherited costs. Synthetic Adaptation redirects payment. Cyberware profiles
carry permanent strain, while individual grants can incur extra costs.
`artifact-armor`, `artifact-weaponry` and `artifact-equipment` preserve both increases and recovery effects from
pages 88–89. A rule link alone does not tell you how much strain to add.

`psionic-abilities` publishes 118 grants from the 93 printed technique
levels and effects. `core-technique-levels` and `technique-effects` are
intermediate queries. Call them directly for inspection. Join on `:ability/technique` and filter by `:ability/level`. Level
matters when an ability increases an earlier bonus. Keep `:ability/options`
and `:ability/requires-ability` attached to their parent effect. Read
`:ability/description` for a distinct clause when present. Otherwise use
the owning technique description or the corresponding core level text.

`cyberware-abilities` and `equipment-mod-abilities` separate per-use costs
and item-specific bonuses from the owner. For example, look up the reroll
cost on the Twitchlock grant. The profile retains the complete text.
`combat-action-abilities` separates durations under one activation.

```clojure
(d/q '[:find ?type ?until
       :where
       [?action :db/ident :combat-action/total-defense]
       [?action :combat-action/abilities ?grant]
       [?grant :ability/type ?type]
       [?grant :ability/duration ?until]] game)

(d/q '[:find ?ship ?part ?count
       :where
       [?s :ship/name ?ship]
       [?s :ship/loadout ?loadout]
       [?loadout :schema/items ?installation]
       [?installation :installation/component ?component]
       [?component :db/ident ?part]
       [?installation :installation/count ?count]
       [(> ?count 1)]] game)
```

The second query counts installed units. Cargo capacity uses `:cargo/tons`
and ammunition uses `:ammunition/rounds`. The base drive rating stays on the
ship. Use `:holding/faction` and `:holding/asset` to follow the corresponding
relationships on example factions.

Follow `:ship/hull` for the catalog specification. A particular ship may
have a different crew complement. Order installations within each
`:installation/category`. Use `:bay/ship` for named carried ships. The
carrier's generic fighters keep their label without an inferred model.

### Query the published edition

Refresh the combined graph or open the current standalone edition first.
The previous generic psionic IDs ending in `-power` have changed. Discover
grants by owner, level and effect type. Only the new grants are published.
Look up activation with `:ability/action`, duration with `:ability/duration`,
base AC with `:armor/base-ac` and bonuses with `:armor/ac-bonus`.

```clojure
;; At level 3 both +1 Effort grants count. Keep the grant in the basis.
(d/q '[:find (sum ?bonus) .
       :with ?grant
       :where
       [?owner :db/ident :technique/psychic-refinement]
       [?grant :ability/technique ?owner]
       [?grant :ability/level ?level]
       [(<= ?level 3)]
       [?grant :ability/cumulative? true]
       [?grant :psychic/effort-bonus ?bonus]] game)

;; Purchase and sale have independent checks. Each has its own price dice.
(d/q '[:find ?side ?price ?when ?die
       :where
       [?rule :db/ident :swn.rule/quick-trade]
       [?rule :trade/deals ?deals]
       [?deals :schema/items ?deal]
       [?deal :trade/type ?side]
       [?deal :trade/price-dice ?price]
       [?deal :trade/risk ?risk]
       [?risk :trade/trigger ?when]
       [?risk :trade/risk-die ?die]] game)
```

A standard TL4 Dermal Armor implant grants AC 16 and protection from
primitive melee Shock. Follow the optional grant only for an upgraded
implant. A clinic's TL determines availability. Buying the TL5 version
costs five times the base price, or 100,000 credits.

### Join two chapters

The technique description says which save applies. The saving throw section
supplies the attribute choices. Keep these separate so the pair only has to
be defined once. Run this with a populated SWN database value named
`snapshot` and the namespace aliases below.

```clojure
(require '[com.shc.stars-without-numbers.chapters :as ch]
         '[com.shc.stars-without-numbers.chapters.psionics :as psionics]
         '[datalevin.core :as d])

(d/q '[:find ?pair
       :in [?effect ...] [?save ...]
       :where
       [(get ?effect :ability/technique) ?technique]
       [(= ?technique :technique/telepathic-assault)]
       [(get ?effect :technique/save) ?id]
       [(get ?save :db/ident) ?id]
       [(get ?save :save/best-modifier-from) ?pair]]
     (:collection/items (psionics/psionic-abilities snapshot))
     (:collection/items (ch/saving-throws snapshot)))
;; => #{[#{:attribute/wisdom :attribute/charisma}]}
```

### Interpret a table footnote

On page 67 the Musket magazine reads `1@`. The table retains that exact
cell and the note. The effect query adds the round count and reload cost.
These projections show the same weapon at both stages.

```clojure
(d/q '[:find ?name ?raw
       :in [?row ...]
       :where
       [(get ?row :weapon/name) ?name]
       [(= ?name "Musket")]
       [(get ?row :weapon/magazine) ?raw]]
     (:table/rows (ch/ranged-weapons snapshot)))
;; => #{["Musket" "1@"]}

(d/q '[:find ?name ?raw ?rounds
       :in [?row ...]
       :where
       [(get ?row :reload/main-actions) ?cost]
       [(= ?cost 2)]
       [(get ?row :weapon/name) ?name]
       [(get ?row :weapon/magazine) ?raw]
       [(get ?row :magazine/rounds) ?rounds]]
     (:collection/items (ch/ranged-weapon-effects snapshot)))
;; => #{["Crude Pistol" "1@" 1] ["Musket" "1@" 1]}
```

For tables, compare every enriched row projected onto its original keys
with the original set and count. For abilities, check references across
queries. For exceptions, test both sides. For instance, Effortless
Apportation waives the base cost and leaves Burdened Apportation's extra
point committed for the day. No dice are rolled by these queries.

### Systems reading order and rule ownership

Order the entries of `systems-rules` by printed page and index. Read ordinary
paragraphs directly. For an indexed entry, follow its `:section/rule`,
`:section/table`, `:section/action` or `:section/combat-action` reference.
A chapter can reuse a table at several positions. For example, pages 47 and
59 share one set of skill check difficulties. `:check/difficulty` is numeric
and the highest row has `:check/open-ended? true`. For the XP table use
row-level `:table/fields` when present, falling back to the table fields.
The last row describes an increment instead of an absolute XP total.

```clojure
(d/q '[:find ?name ?timing
       :where
       [?position :section/page 51]
       [?position :section/combat-action ?action]
       [?action :combat-action/name ?name]
       [?action :combat-action/timing ?type]
       [?type :action/name ?timing]] game)
```

An action's timing, additional cost and later trigger can differ. Hold An
Action uses Move to reserve actions, then Instant to release them. Drop an
Item has different timings in the main text and summary. For Shock, follow
the attack's rule to the Equipment definition. For an assisted stabilization
check, follow the option to its equipment. Page 53 describes expenditure
on failure while page 74 describes a single patch with retries. Preserve
both source statements and leave inventory adjudication to the caller.


### Relationship names

The field describes what the owner points to. In extracted EDN, the value
is an ident. In Datalevin, join through that same field to the entity.

| Attribute | Target |
| --- | --- |
| `:technique/discipline` | The discipline teaching the technique |
| `:armor/category` | The armor category and its rules |
| `:ability/eligible-skills` | Skill options for a bonus grant, including VI origins |
| `:slot/training` | One ordered quick training action |
| `:slot/focus-choice` | One ordered focus selection |
| `:table/class` | The character class using this table |
| `:mount/vehicle` | The vehicle with these mount slots |
| `:item/definition` | A weapon, armor, pharmaceutical or equipment definition |
| `:attack/asset` | The faction asset with this special attack |
| `:faction-tag/goal` | The goal affected by the faction tag |

Previously published databases retain their old data until you refresh
the resources. The refresh can upgrade the old text fields for discipline
and armor category only when all existing values are derived.

### Follow the order of world generation

Once the resources are published, join the entries on the primary-world
rule to the tables. Retain the order of the vector when presenting them.

```clojure
(sort-by first
  (d/q '[:find ?position ?title ?die
         :where
         [?rule :db/ident :swn.rule/primary-world]
         [?rule :world/table-order ?entry]
         [?entry :schema/index ?position]
         [?entry :world/table ?table]
         [?table :table/name ?title]
         [?table :table/die ?die]] game))
```

The five rolls cover atmosphere, temperature, biosphere, population and
technology. For the technology result, follow `:row/world-type` to the
world type, then `:world-type/technology` to its equipment chapter definition
when a level applies. The specialized TL4 result still points to TL4.
