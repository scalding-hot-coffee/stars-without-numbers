# Stars Without Number

## Authoring queries

- Keep one public function per book subsection in its defining `chapters.<chapter>` namespace. Each discoverable query takes `[db]`. Tag its var with `:query/book`, `:query/chapter`, `:query/kind` and inclusive printed `:query/pages` where available. Navigation helpers take zero-based PDF indexes.
- Keep the connection and db setup in a top-level `comment` and a runnable invocation immediately below each query. Use `query-vars` to discover queries.
- Keep book discovery, navigation and existing call aliases in `chapters.clj`. Require each new chapter there and add it to `chapter-namespaces`. New subsection functions are discovered automatically. Keep common PDF and table helpers in `chapters.shared`. Avoid dependencies between chapters when their results can be joined by reference.
- Use `(ch/query-symbols {})` for qualified names carrying Var metadata and `(ch/query-vars {})` for callable Vars. Both take the same metadata filters. Test uniqueness, symbol resolution and unchanged output after moving code. Keep short resource query names unique throughout the book.
- When prose and a table use different headings, preserve both and scope corrections to that subsection. Check a one-to-many heading such as Drive upgrades against each original catalog row.
- Write the joins, filtering, grouping and extraction in visible Datalevin Datalog. Different books can require different queries for equivalent entities. Keep their namespaced fields compatible. Derive names and labels from the source when possible.
- Aim for one substantial `d/q` per subsection. Keep joins, branching, aggregation and record construction together. Use `or-join` and nested `q` where appropriate. Share a query literal when multiple sections need the same relation. Existing subsection results may supply inputs when that avoids duplicating PDF extraction.
- Keep Clojure around the query limited to inputs, validation, resource wrapping and small reusable transformations. Avoid filtering broad query results afterward or precomputing the answers in lookup maps or callbacks. When refactoring, compare complete results and exercise exceptions such as partially recognized choices.
- Prefer small pure functions with minimal inputs and outputs. Inline single-use helpers unless isolating them makes important behavior testable. Keep imports and connection management in `db.clj`.

## Resource discovery

- Every var returned by `query-vars` must return one self-describing EDN map. Use `resource` with the query var to carry metadata and provenance into the result. Preserve the printed heading or chapter title in `:resource/name`. Share introduction patterns with chapter prose and keep the page of each extracted `:resource/description`.
- Use `:collection/items` for related records, `:sections/items` for prose and named vectors such as `:sequence/steps` for sequences. Structured rule fields live on the resource. Keep individual entries lean.

- Preserve `:query/kind` and add `:resource/kind` for structure. Use `:table`, `:collection`, `:sections`, `:sequence` or `:rule`. Include `:resource/entity` when the subject is clear. Avoid extra wrappers for individual records and raw navigation results.
- Give each table its own parent with `:resource/kind :table`, `:table/name`, ordered `:table/columns` and `:table/rows`. Match the parent's `:table/kind` to the var metadata. Use `:dice` for roll outcomes, `:lookup` for resolving an input and `:reference` for catalogs.
- Preserve source labels, units, footnotes in `:table/notes` and separate printed headings. Keep normalized identifiers separate from display names. Test header boundaries and actual cell values alongside counts. When an entity query contains tables, declare `:query/embedded-tables` with their kind and preserve the parent context in `query-tables`.

## Dice tables

- A single table returns a map with `:table/die` (a string such as `"2d6"`) and `:table/rows` (a set of maps). Keep `:table/die` only on the parent, including nested tables. Each row carries an integer `:table/roll` and its result fields.
- A query covering multiple independent tables returns a parent containing a set of these maps in `:table/tables`. Carry the distinguishing source fields on each parent. Use the same shape for nested tables. Preserve distinct outcomes that share a roll.
- Respect the book's numbering, including zero-based rolls, ranges and d66 digits where applicable. Use ordered vectors for procedures and timelines where order matters.

```clojure
(sort-by :table/roll (:table/rows (background-table db)))
```

## Design for querying the extracted resources

Use `db/transact-resources!` with the rulebook connection for combined development. Only derived entities carry `:swn/derived true`. Keep those numeric IDs out of character state. Verify all chapter results remain identical with and without the derived graph. For separate, versioned editions use `db/build-resources!` and `db/connect-resources`. Never target a published edition for in-place updates. Sheet keys belong to the PDF presentation layer in `sheet.clj`. Keep the book and generated sheets local.

- A named entity defines `:db/ident` once. Add every new scalar or set relationship to `resources/reference-attributes`. Exclude categories, field names, units and ordered vectors. Test that references resolve through real Datalog joins after reopening. Keep printed labels alongside any scoped alias.
- A field has one meaning and one reference cardinality. Keep checks distinct from damage. Keep operation types distinct from action timing. Qualify IDs by category when names repeat.
- Update the snapshot format version in the publisher when storage changes without an EDN change. Test replay, replacement, removal and invalid input. Keep publication outside chapter queries.
- Keep resource extraction read-only. Discovery must exclude navigation helpers and orchestration. Keep each tagged function independently callable with `[db]` and its result usable as EDN outside the REPL.
- Design each result around the joins a consumer will need. Preserve source identity, meaningful order, units and choices. Use compatible namespaced fields, value types and cardinalities across books. Distinguish a resource's identity from its display name and the query that produced it.
- Before publishing, check for collisions, mixed attribute types and unresolved references across the full set of results. Keep the PDF source graph distinguishable from derived resources so a subsequent extraction cannot match its own output.
- When changing ingestion, test a second run for duplicate entities and stale relationships. Verify representative joins against the transacted database, including a character-creation choice and its governing rule. Keep generated character state separate from reusable rule definitions.

## Writing tool queries

Carry the chapter query pattern into character generators and other tools. Give each distinct question a named function with its Datalog visible in the body. For example, a character generator could ask which skills a character may choose for a particular background roll. Join the stored character, outcome, option and rule data in the query.

- Use metadata to discover related queries by namespace and purpose. Keep tool queries outside the chapter ingestion selection. A read for the UI should never become a resource transaction simply because it has metadata.
- Take the database snapshot first and pass only the inputs the question needs. Keep signatures consistent within each discoverable group. Include REPL setup at the top and an example invocation below each function.
- Keep filtering, joins and aggregation in Datalog. Return self-describing EDN with compatible keys for like results. Keep user choices, random rolls and writes separate from reads so the same query can drive a UI, a generator or a test.

## Queryable rule facts

Store the facts a Datalog query needs to answer a game question. Use plain EDN values, namespaced attributes and references to shared definitions. Keep executable behavior in the consuming query. Avoid embedded Clojure, operation sequences, predicate trees and a general rules interpreter. An action type classifies a printed outcome.

- Prefer facts at their printed scope. Preserve the source text. Use separate queries when different sections supply the options, costs or exceptions. Share a definition only when its meaning and constraints match.
- Separate the candidates printed in the book from the choices legal for a particular character. Record how many may be selected. Never count every candidate as a grant.
- For example, `focus-skill-bonuses` joins `foci` to the skill catalogs. Its creation reference resolves to the ordinary skill receipts. Its advancement reference resolves to `focus-advancement-rules` on page 57. The same named bonus has different values in these contexts.
- Test an actual Datalog question with the returned data, including the book's examples when possible. See the Sniper and Gunslinger example in the chapter tests. Check that the complete result still round-trips through EDN.
- Use full and partial class IDs consistently across abilities and focus eligibility. Keep Adventurer's base profile separate from its two selected partials. Test cumulative benefits at their thresholds.
- For focus benefits, preserve the printed level text, use the focus ID and level as the join keys, and keep the skill bonus in its own query. Apply class restrictions at the character query. Unique Gift has no numbered level. Preserve the distinction between selection restrictions and limits on using a benefit.

## Action references

- Keep the PDFBox data faithful to the book. Extract resources in the subsection queries. Model reusable game rules as data in the game project. Keep game behavior out of the PDF and schema libraries.
- Before modeling a table, inventory its distinct outcomes and check them against the printed rules. Separate descriptive text from actions. Preserve the printed label, source and every roll, including repeated outcomes. Flag ambiguous labels for review.
- Give each distinct option a stable, namespaced `:db/ident`. Share a definition when the meaning and constraints agree. Identical wording across books can have different effects. Store behavior, parameters and eligible choices on the definition. Reference existing skills, groups and rules instead of copying them onto rows.
- Keep character state out of extraction. Resolve choices, limits and repeat effects when applying the action. Keep joins visible in Datalog.
- Keep `:table/result` textual. Put a keyword in `:table/action` and define the corresponding `:db/ident` once in a discoverable `:resource/entity :action` collection. Use the existing name field when a row already has one. A group of grants can have ordered references, such as `:background/quick-actions`. Preserve order when designing the future transaction schema.
- Use `label-ident` only where normalization is unique within a domain. Check for collisions, missing definitions, lost printed text, changed roll coverage and unknown choices. Only normalize labels with verified mechanics. Leave unrelated prose alone.

### SWN examples

The Free Edition has 280 Growth and Learning rows with 24 distinct outcomes. A row can reference this definition from `training-actions`.

```clojure
{:db/ident :training/mental-2
 :action/name "+2 Mental"
 :action/type :action/increase-attribute
 :action/points 2
 :action/attribute-group :attribute-group/mental
 :action/rule :swn.rule/attribute-growth}
```

- Resolve attribute groups and limits through `attribute-growth-rules`. A +2 can go to one eligible attribute or be divided between two. Torching reuses the six attributes, with its own permanent-loss rule and threshold.
- Named gains and choices use `:action/skills` for the set of eligible skill refs. Select one. A third receipt allows a replacement below level 1. Any Skill excludes psychic skills and cannot be picked directly on Learning. Keep page 27's level-0 prerequisite for bonus roll 20 distinct from an ordinary gain.
- Quick skills already include the free skill. Worker lists Work-0 last. Keep Psychic Skill repeat effects on the page 26 table. Check the context before sharing effects, especially for foci gained during advancement.

The following join runs over returned EDN with the REPL's `db` value. Keep it covered by the chapter tests.

```clojure
(require '[com.shc.stars-without-numbers.chapters :as ch]
         '[datalevin.core :as d])
(def training (ch/training-actions db))
(def growth (ch/attribute-growth-rules db))
(def rolls (for [bg (:collection/items (ch/background-details db))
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

## Extracting mechanics from a new book

1. Inventory each subsection on a populated snapshot. Compare the extracted names, page boundaries, level counts, repeated choices and exceptions to the printed pages. Save an EDN baseline locally before refactoring.
2. Write down a concrete question about the game. Store the smallest facts and relationships that let a Datalog query answer it. Keep the printed wording, source, labels and units recoverable. Use plain EDN. Keep expressions, predicate trees, interpreters, dice execution and character state out of the returned data.
3. Use a separate discoverable query for each distinct source subsection. Give like entities compatible attributes across books. Avoid a universal extractor for unrelated layouts. Aim for one visible `d/q` per query, with joins, alternatives, filtering and record construction in Datalog. Use `or-join` and nested `q` for alternatives and grouping. Share query literals for repeated relations. Keep surrounding Clojure to small inputs, validation and wrapping.
4. Identify shared entities with stable, namespaced `:db/ident` values. Preserve display names separately. Check normalized identifiers for collisions across sources and keep distinct meanings separate. Test that all references resolve, including every alternative in a choice. Use a dedicated keyword reference such as `:table/action` alongside a textual `:table/result`.
5. Put common costs, limits and timing on the governing rule. Link specific records to that rule. Distinguish an extra cost, a replacement and a waiver. Keep the duration of a benefit separate from the duration of its cost. Separate available options from the choices permitted for a particular character. Record prerequisites and exceptions at the scope where the book states them.
6. Test the printed examples, thresholds, conditional exceptions and at least one real Datalog join across the new entities. Compare every existing result to the baseline, allowing only intentional changes. Verify EDN print/read equality. Keep generated exports out of Git. Document the tested join, remaining prose-only judgments and game-specific exceptions here or in the project guide.

## Worked example from Stars Without Number

This is a portable REPL example using one real row from page 42 of SWN.
It runs without the SWN database. Use the equivalent subsection in this game
and keep its book and page identifiers. Production queries still take `[db]`.

In this project, compare `(core-techniques db)` and `(core-technique-levels db)` directly. The production query joins through `:technique-level/technique` and `:db/ident`. Page 42 uses meters, kilometers and planetary reach. Never give the latter an arbitrary distance.

### 1. Capture the text

The original `core-techniques` query grouped level numbers and descriptions
in `:technique/levels`. This is a minimal projection of that result.

```clojure
(require '[datalevin.core :as d])
(def example-cores [{:technique/name "Personal Apportation"
              :technique/levels {2 "The psychic can teleport up to 10 kilometers."}}])

(d/q '[:find ?name ?level ?text
       :in [?core ...]
       :where
       [(get ?core :technique/name) ?name]
       [(get ?core :technique/levels) [[?level ?text]]]]
     example-cores)
;; => #{["Personal Apportation" 2 "The psychic can teleport up to 10 kilometers."]}
```

### 2. Preserve the words and extract the measurement

The question is whether a particular distance is within range. Parse the
number once during extraction. Keep the original units in the text and
compare distances in meters. This example isolates the numeric branch.
The full `core-technique-levels` query also handles thousands separators
and the separate planetary scope at level 4.

```clojure
(def ranges
  (d/q '[:find (distinct ?entry) .
         :in [?core ...] ?pattern
         :where
         [(get ?core :technique/name) ?name]
         [(get ?core :technique/levels) [[?level ?text]]]
         [(re-find ?pattern ?text) [_ ?digits ?unit]]
         [(parse-long ?digits) ?distance]
         [(get {"meters" 1 "kilometers" 1000} ?unit) ?factor]
         [(* ?distance ?factor) ?meters]
         [(hash-map :technique/name ?name :technique/level ?level
                    :technique-level/text ?text :range/meters ?meters) ?entry]]
       example-cores #"up to (\d+) (meters|kilometers)"))
;; => #{{:technique/name "Personal Apportation" :technique/level 2
;;       :technique-level/text "The psychic can teleport up to 10 kilometers."
;;       :range/meters 10000}}
```

### 3. Ask a question using only the facts

Which of these distances fit the level's numeric limit? The consumer needs
no regex. Other requirements, such as a safe destination, remain separate.

```clojure
(d/q '[:find ?level ?distance
       :in [?row ...] [?distance ...]
       :where
       [(get ?row :technique/level) ?level]
       [(get ?row :range/meters) ?maximum]
       [(<= ?distance ?maximum)]]
     ranges [10000 10001])
;; => #{[2 10000]}
```

When adapting this pattern, include an exact boundary and a case on the
other side. Keep nonnumeric exceptions as their own facts. Add a separate
join test using the project's actual IDs, such as a class and its permitted
skills. Document a new example whenever a new kind of exception requires it.

## Keeping rule coverage honest

- Maintain the chapter coverage table in `docs/pdf-extraction.md`. List the facts a query answers and any conditions that still require reading the text. Count queries separately from records.
- When a footnote changes a cell, preserve the raw value and show a before-and-after query. See the page 67 Musket example. Test that projecting every enriched record back onto its original fields reproduces the source rows and count.
- When sources disagree, keep the readings with their page numbers. The page 50 Drop an Item action and the page 59 summary are an example. Let a future consumer choose a ruling.
- Exercise joins against actual subsection results. The Telepathic Assault test follows a save reference from Psionics to Systems. An unresolved reference should fail a test.

## Verification

Run `clojure -M:test` from the project root. To test separately from an open REPL, set `SWN_RULEBOOK_DIR` to a separate populated directory containing `db/`. Test the parent shape, parent-only die placement, printed roll coverage and source-specific exceptions. Keep generated databases and extracted assets local.
