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
       [?bonus :focus-bonus/skills ?s]
       [?s :db/ident :skill/shoot]
       [?bonus :focus-bonus/focus ?f]
       [?f :focus/name ?name]] game)

;; Optional cleanup of derived facts, leaving the PDF and schema intact.
;; (db/retract-resources! conn)
(d/close conn)
```

Use one writer. Replacement assigns new numeric entity IDs. Keep permanent
links out of this disposable database. The two-argument form accepts a PDF
database value and a clean target connection. Use the standalone publisher
below to produce a versioned edition instead.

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
       [?bonus :focus-bonus/skills ?shoot]
       [?shoot :db/ident :skill/shoot]
       [?bonus :focus-bonus/skills ?option]
       [?bonus :focus-bonus/focus ?focus]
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
directory as their last argument. Building reruns the queries. Opening only
reads the current edition. The publisher checks the complete EDN against
the previous snapshot. Identical records reuse it. A change builds a new
directory, validates the round trip, closes the writer and atomically replaces
`current.edn`. Use one writer per directory. Existing readers retain the old
edition until reopened. Older and interrupted editions remain on disk. Keep
the current one and any directory with active readers. No PDF, campaign or
previous edition is deleted.

### Resource contracts

The chapter functions still return EDN. In the game database the fields in
`resources/reference-attributes` are direct relationships. A keyword becomes
one reference and a set becomes many. Unit tags, categories and ordered
vectors retain their ordinary representations. The identity of a weapon
lives on its effect record. Faction asset identities include category.
Both directions of the Eugenics Cult tag and asset link are supported.

The page 27 quick-focus choices keep every label and position. Two editorial
aliases map Close Combat to Close Combatant and Entertain to Perform. The
example holdings retain Forces as printed while matching Force. Review these
mappings when changing editions. The two outcomes for roll 16 on the drill
table both remain available.

The level table now uses `:skill/level` and `:skill/description`. The
printed column name stays on the parent. Column roll rows carry the printed
title in `:table/name` and their discriminator in `:table/key`. Faction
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

;; All qualified symbols. Discovery does not open the database.
(ch/query-symbols {})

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
The resource's `:resource/query` remains the short symbol for compatibility.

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

## Classes and foci

Use these queries on the same snapshot. All page references below are printed.

| Query | Facts |
|---|---|
| `classes` | Four starting profiles on pages 17–18. Each class has a `:db/ident`. Adventurer also names three partial class entities and the number to choose. |
| `class-abilities` | Six records keyed by `:ability/class`. A full class and its partial version have distinct IDs. |
| `class-advancement-rules` | Common HP, saves, skill points and psychic advancement on pages 56–57. |
| `focus-selection-rules` | General starting allowance, stacking and upgrades on page 19. |
| `foci` | Printed descriptions and levels, including eligibility restrictions and unlevelled Unique Gift. |
| `focus-benefits` | 48 level records from pages 20–23. Join `:focus-benefit/focus` to a focus ID and select `:focus-benefit/level`. |
| `focus-skill-bonuses` | The 21 bonus skill choices, linked to creation and advancement rules. |

For an Adventurer, keep the base profile and join the abilities of the two
selected partial classes. A Partial Warrior adds cumulative attack increments
at levels 1 and 5. A Warrior's printed `:class/starting-hp-roll` already
includes the first +2. Count that bonus only once. The advancement fields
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
       [(get ?bonus :focus-bonus/focus) ?id]
       [(get ?bonus :focus-bonus/skills) [?skill ...]]
       [(get ?focus :focus/required-classes) [?class ...]]
       [(get ?ability :ability/class) ?class]
       [(get ?ability :psychic/restricted?) ?restricted]
       [(get ?focus :focus/partial-psychic-initial-only?) ?limited]
       (or-join [?restricted ?limited ?skill]
         [(false? ?restricted)]
         (and [(true? ?restricted)] [(true? ?limited)] [(= ?skill ?initial)]))]
     (:collection/items (ch/foci snapshot)) (:collection/items (ch/focus-skill-bonuses snapshot))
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
| Systems | Three saves, four action types, eleven common actions, checks, injuries and hazards | Keep conflicting rulings. Page 50 calls dropping an item Instant. The summary on page 59 says On Turn. |
| Equipment and Vehicles | Vehicle combat, seven mount capacities, eight drone ranges, 16 fittings, 24 implants, special ammunition and Shock | The text leaves cycle mount capacity unspecified. Implant records retain the description for situational restrictions. |
| Starships | 45 fittings, 18 mods, 18 combat actions, spike travel, maintenance and field repairs | Keep unprinted component costs absent. Check each fitting description for prerequisites and exceptions. |
| The History of Space | Ordered events and years | Narrative context stays in the text. |
| Sector Creation | Star placement, primary-world table order, tags and world data | The GM can reconcile conflicting tags or reroll. Route decisions remain contextual. |
| Adventure Creation | Base awards, personal and group goals, loot thresholds, spending exclusions and rewards | The GM decides which missions merit a bonus. |
| Xenobestiary | Combat statistics, NPC Effort, swarms, poison treatment and 12 independent timing cells | Poison effect, onset and duration use separate rolls. Pairing all three fields by row would give incorrect outcomes. |
| Factions | Income, upkeep, nine actions and five special attacks linked to the 75-asset catalog | Asset descriptions can contain other non-attack abilities. |
| Game Master Resources | Trade, salvage guidelines, conversion rules, names and one-roll tables | Salvage rates are estimates. Skill equivalence and campaign pacing require judgment. |

### Join two chapters

The technique description says which save applies. The saving throw section
supplies the attribute choices. Keep these separate so the pair only has to
be defined once. Run this with a populated SWN database value named
`snapshot` and the namespace aliases below.

```clojure
(require '[com.shc.stars-without-numbers.chapters :as ch]
         '[datalevin.core :as d])

(d/q '[:find ?pair
       :in [?effect ...] [?save ...]
       :where
       [(get ?effect :technique-effect/technique) ?technique]
       [(= ?technique :technique/telepathic-assault)]
       [(get ?effect :technique/save) ?id]
       [(get ?save :db/ident) ?id]
       [(get ?save :save/best-modifier-from) ?pair]]
     (:collection/items (ch/technique-effects snapshot))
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
