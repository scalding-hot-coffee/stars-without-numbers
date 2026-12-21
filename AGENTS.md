# Stars Without Number

## Authoring queries

- Keep one public function per book subsection in `chapters.clj`. Each discoverable query takes `[db]`. Tag its var with `:query/book`, `:query/chapter`, `:query/kind` and inclusive printed `:query/pages` where available. Navigation helpers take zero-based PDF indexes.
- Keep the connection and db setup in a top-level `comment` and a runnable invocation immediately below each query. Use `query-vars` to discover queries.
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

The long-term goal is to discover query vars by namespace and metadata, run them against a single Datalevin snapshot, then transact their results back into the same database. Character generators and other tools should be able to query the resulting resources, relationships and rules directly in Datalog. This ingestion step is planned. Refine the chapter queries first.

- Keep resource extraction read-only. Discovery must exclude navigation helpers and orchestration. Keep each tagged function independently callable with `[db]` and its result usable as EDN outside the REPL.
- Design each result around the joins a consumer will need. Preserve source identity, meaningful order, units and choices. Use compatible namespaced fields, value types and cardinalities across books. Distinguish a resource's identity from its display name and the query that produced it.
- Before adding ingestion, check for collisions, mixed attribute types and unresolved references across the full set of results. Keep the PDF source graph distinguishable from derived resources so a subsequent extraction cannot match its own output.
- When implementing ingestion, test a second run for duplicate entities and stale relationships. Verify representative joins against the transacted database, including a character-creation choice and its governing rule. Keep generated character state separate from reusable rule definitions.

## Writing tool queries

Carry the `chapters.clj` pattern into character generators and other tools. Give each distinct question a named function with its Datalog visible in the body. For example, a character generator could ask which skills a character may choose for a particular background roll. Join the stored character, outcome, option and rule data in the query.

- Use metadata to discover related queries by namespace and purpose. Keep tool queries outside the chapter ingestion selection. A read for the UI should never become a resource transaction simply because it has metadata.
- Take the database snapshot first and pass only the inputs the question needs. Keep signatures consistent within each discoverable group. Include REPL setup at the top and an example invocation below each function.
- Keep filtering, joins and aggregation in Datalog. Return self-describing EDN with compatible keys for like results. Keep user choices, random rolls and writes separate from reads so the same query can drive a UI, a generator or a test.

## Queryable rule facts

Store the facts a Datalog query needs to answer a game question. Use plain EDN values, namespaced attributes and references to shared definitions. Keep executable behavior in the consuming query. Avoid embedded Clojure, operation sequences, predicate trees and a general rules interpreter. An action type classifies a printed outcome.

- Prefer facts at their printed scope. Preserve the source text. Use separate queries when different sections supply the options, costs or exceptions. Share a definition only when its meaning and constraints match.
- Separate the candidates printed in the book from the choices legal for a particular character. Record how many may be selected. Never count every candidate as a grant.
- For example, `focus-skill-bonuses` joins `foci` to the skill catalogs. Its creation reference resolves to the ordinary skill receipts. Its advancement reference resolves to `focus-advancement-rules` on page 57. The same named bonus has different values in these contexts.
- Test an actual Datalog question with the returned data, including the book's examples when possible. See the Sniper and Gunslinger example in the chapter tests. Check that the complete result still round-trips through EDN.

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

## Verification

Run `clojure -M:test` from the project root. To test separately from an open REPL, set `SWN_RULEBOOK_DIR` to a separate populated directory containing `db/`. Test the parent shape, parent-only die placement, printed roll coverage and source-specific exceptions. Keep generated databases and extracted assets local.
