# Stars Without Number

## Start with one playable question

Work through the following steps for the first subsection of a new book.
Repeat them as each mechanic lands. A whole-book review catches interactions
between chapters, but a bad shape is cheapest to fix before copying it.

1. Choose a concrete question a player would ask. Read the printed section,
   its tables, footnotes and continuations. Write down a known answer and
   a near miss before querying. Record the edition and both page systems.
2. Trace the answer back to its owner. Search existing books for definitions
   and relationships. Give each reusable entity one stable ident. Point
   occurrences at it and keep quantity, rank, roll or condition on the
   occurrence. Preserve distinct source claims when editions disagree.
3. Extract the subsection from the PDF alone. Keep the wording alongside
   typed facts. Prefer one visible Datalog query per question. A different
   layout can need different joins while returning the same entity shape.
   Check metadata discovery and the REPL example immediately.
4. Run every discovered extractor in scope and inspect its actual EDN.
   Start with a section or chapter, then include the other end of every
   cross-book reference. Check missing and repeated rows, headings, source
   order, parent-only dice, alternatives, exceptions and unresolved links.
   Compare representative results to the page, including the last row.
5. When adding publication, send the EDN through edn-schema and transact
   into an isolated database. Close and reopen it. Check identity, ref
   targets, cardinality, types and ordered values with Datalog. Repeat
   extraction on a combined copy and require equal EDN. An extractor can
   call another extractor but must never require a prior publication.
6. Answer the original question from published facts alone. Keep gameplay
   discovery separate. If a fact is missing, return to the extraction query.
   Do not decode idents, parse prose, copy constants or roll dice to make
   a gameplay test pass. Leave adjudication and player choices explicit.
7. Turn each discrepancy into a small test with an independently verified
   expectation. Fix the owner, rerun dependent queries and review the EDN
   diff. After a shared schema change repeat across all books from a fresh
   import. Keep generated data local and separate from active REPL files.

For a local review, bind `db` to a PDF snapshot and `ch` to the chapter
namespace. Use a fresh local output path. Include metadata explicitly
because printing a symbol normally drops it.

```clojure
(let [rows (mapv (fn [v]
                   {:resource/query (symbol v)
                    :metadata (select-keys (meta v) [:query/book :query/chapter
                                                     :query/kind :query/pages :query/pdf-pages])
                    :result (v db)})
                 (ch/query-vars {}))]
  (spit path (pr-str rows))
  (assert (= rows (clojure.edn/read-string (slurp path)))))
```

For gameplay, run every discovered query against each named input map.
Keep input, qualified query name, result and any exception together. Include
an empty map, a complete legal build, a partial build, overlapping grants,
a disallowed combination, a boundary and an unusual item. Change one choice
at a time. Verify which results should change and which should stay fixed.
Distinguish an unanswered question, zero legal choices and invalid input.
Check that an unavailable option grants nothing. Compare combined and
standalone results when both exist. Agreement checks isolation. Verify
the answers separately against the book. Record any unhandled cases.

A worked example from SWN illustrates why testing each reference alone
is insufficient. An Adventurer may choose two of three partial classes.
Each individual edge is legal. Compare an empty choice, one partial, each
legal pair and all three. Check focus grants, psychic skills, HP and attack
together. The last case must not receive all three sets of benefits.
Read the limit from the published choice. Apply the same check to any
limited choice in this book using its own source and limits.

For SWN, use the following form with the gameplay namespace aliased as
`gp` and a map of named characters in `cases`. Use the same cases on both
snapshots. Check every exception against the expected input contract.
The single-database regression questions under `test` are a separate suite.

```clojure
(into {}
      (for [[id character] cases]
        [id {:input character
             :results (into {}
                            (for [v (gp/query-vars {})]
                              [(symbol v)
                               (try (v db character)
                                    (catch Exception e
                                      {:error (ex-message e)
                                       :data (ex-data e)}))]))}]))
```

## Authoring queries

- Keep one public function per book subsection in its defining `chapters.<chapter>` namespace. Each discoverable query takes `[db]`. Tag its var with `:query/book`, `:query/chapter`, `:query/kind` and inclusive printed `:query/pages` where available. Navigation helpers take zero-based PDF indexes.
- Keep all REPL examples in one `comment` block at the end of each namespace. Separate examples with a blank line. Put connection and db setup first, then a runnable example for each function in declaration order, then connection cleanup. Use `query-vars` to discover queries.
- Keep book discovery, navigation and existing call aliases in `chapters.clj`. Require each new chapter there and add it to `chapter-namespaces`. New subsection functions are discovered automatically. Keep common PDF and table helpers in `chapters.shared`. Avoid dependencies between chapters when their results can be joined by reference.
- Use `(ch/query-symbols {})` for qualified names carrying Var metadata and `(ch/query-vars {})` for callable Vars. Both take the same metadata filters. Test uniqueness, symbol resolution and unchanged output after moving code. Store the defining Var's qualified symbol with `(symbol query)` in `:resource/query`. Check that it resolves to the same Var after an EDN round trip and database reopen.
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

## Extraction must work from the PDF alone

An extractor may read the PDF parse tree and call other extractors on the same snapshot, even when that repeats work. It may join the EDN they return in memory. Every extractor, including intermediate queries, must work before any game resources have been transacted. Execution order must never be a prerequisite.

For example, a focus query can call `(skills db)` and join its returned skill maps using `:in`. Looking up a previously published skill with `[?skill :skill/name ?name]` against the database during extraction would break a first import. Tools that run after publication can query those stored entities directly.

Verify both states on an isolated copy. Extract all results from the PDF alone, publish the game resources into that copy, and rerun every extractor. Compare the complete EDN for each qualified query, including intermediates. Treat any difference as a regression. Never clear a developer's database to perform this check.

## One owner for each fact, across every book

Apply this review to every new subsection, core book, supplement and edition. Carry this section into the project guide when starting another game.

1. Identify the subject of each fact before choosing keys. Ask which definition would change if the book corrected that fact. Search existing queries and all books for that definition, including aliases and earlier names. Give it one stable `:db/ident`. A table can itself define an entity when no separate profile exists.
2. Keep each source subsection independently queryable. Use compatible shapes for like entities across books. Share an ID when the rules, context and meaning agree. Scope distinct versions by source when they differ. Preserve provenance, printed aliases and source-specific exceptions. Flag ambiguous matches and keep the original wording until resolved.
3. Point every use at the owner. Catalog rows use `:row/<entity>` for the reference. Dice rows also carry `:table/roll`. The parent owns the die, columns, headings and shared context. The profile owns its name, summaries, full description, stats and grants. Leave roll numbers on rows. A rule, package, holding or choice uses a relationship key appropriate to that use.
4. Preserve what the relationship contributes. A package selects quantity and variant. A skill award specifies a level or choice. A supplement can override a cost for one situation. Keep each such fact where it applies. Preserve order, repeats and differing printed labels. Never infer a fixed target for an open choice.
5. Keep the complete printed inputs available to the extraction queries. Share a private source query when a table and its definitions need the same text. Publish each reusable fact once. A consumer should be able to follow refs in Datalog without parsing an ID, matching a display name or calling a lookup helper.

For example, a printed row might start as `{:table/roll 1 :background/name "Barbarian" :background/description "..."}`. After resolving the profile, the two records have different jobs.

```clojure
{:table/roll 1 :row/background :background/barbarian}
{:db/ident :background/barbarian :background/name "Barbarian"
 :background/summary "..." :background/description "..."}
```

Before finishing a book, check the full set of results together.

- Compare every reference-bearing record with its target for copied facts. Also scan for unlinked names and facts repeated under other keys. Common values alone do not prove duplication. Review ownership and scope.
- Check for multiple definitions, missing targets, self-links, silently collapsed rows and ambiguous aliases. Reconstruct printed rolls, labels, quantities and ordered selections through the links. Test both a repeated result and a source-specific exception.
- Register reference attributes in the project's transaction schema. Where publication exists, reopen the database and test a real join from the consuming row through to the rule or stat. Verify a repeated import preserves identities and counts. Test cross-book links whenever a supplement reuses a definition.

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
- For example, `focus-benefits` joins the printed bonus sentences to the skill catalogs. Its creation reference resolves to the ordinary skill receipts. Its advancement reference resolves to `focus-advancement-rules` on page 57. The same named bonus has different values in these contexts.
- Test an actual Datalog question with the returned data, including the book's examples when possible. See the Sniper and Gunslinger example in the chapter tests. Check that the complete result still round-trips through EDN.
- Use full and partial class IDs consistently across abilities and focus eligibility. Keep Adventurer's base profile separate from its two selected partials. Test cumulative benefits at their thresholds.
- For focus benefits, preserve the printed level text, use the focus ID and level to group abilities, and return bonus skills in the same collection as other grants. Apply class restrictions at the character query. Unique Gift has no numbered level. Preserve the distinction between selection restrictions and limits on using a benefit.

## Individual rules within a section

When a section lists independently usable rules, extract one entity per rule.
Use the printed bullets first. In a paragraph split only at a separate grant,
keeping examples, conditions, exclusions and alternate uses with their rule.
Preserve the description and position. Give the entity a stable identity
based on its subject and meaning. A change in ordering should leave IDs intact.
Share a definition only if wording, scope and conditions can all be preserved.
Use common attributes for common mechanics across different classes.

For example, the first extraction of Warrior stored the whole section under
`:class/abilities {"Class Abilities" "..."}`. The next put every mechanic on
one class-wide record. Both made it hard to tell which rule was limited to
once per scene. The current query separates the grants.

```clojure
;; Excerpt from classes
{:db/ident :class/warrior
 :class/abilities #{:ability/warrior-focus :ability/warrior-combat-luck
                    :ability/warrior-hit-points}}

;; Excerpt from class-abilities. Keep both alternatives on one shared use.
{:db/ident :ability/warrior-combat-luck
 :ability/class :class/warrior
 :ability/order 2
 :ability/type :ability/combat-luck
 :ability/uses-per-scene 1
 :ability/negate-hit? true
 :ability/convert-miss? true}
```

Store order on the entity when a direct reference set is used. Sort on
`:ability/order` for display. Keep the three partial profiles separate from
Adventurer. Only the chosen two contribute abilities.

### Linking printed rows to definitions

- Keep the source table and its detailed profiles discoverable separately. A page 9 row contains only `:table/roll` and `:row/background`. The referenced profile owns its name, short summary and full description. Keep row-specific facts such as quick skill order on the applicable row. A name match across unrelated domains proves nothing.
- A fixed skill roll names its skill, action and level separately. The printed Telepathy-0 becomes `{:row/skill :skill/telepathy :table/action :training/start-telepathy :skill/level 0}`. Page 236 converts a first-edition rating of 9 to level 5 on that same skill. Keep the context of the source rule. Ordinary advancement on page 57 still stops at 4.
- Never derive a skill or training identity from a numeric level, number of points or printed dice expression. Keep the target stable and store quantities on the applicable grant or rule. A starting skill and a repeatable gain have different behavior. Distinguish them by role. Keep choices and upgrades open until the character is known.
- Check both directions of a cross-chapter relationship. For example, the owner of a VI origin benefit and the owner of a character focus benefit each point to ability records with the same skill fields. When two columns contain the same category, use the same value type so a Datalog equality join actually matches.
- For a stat table with a unique first column, use the shared `:reference [attribute domain]` option. Strip the incoming link when constructing the definition. Use `index-table` for a pure catalog or roll index. Test that every printed field is recoverable through its link. Register links in `resources/reference-attributes` and test real joins in a reopened edition.
- Preserve quantity, units, selected technology and printed order on package entries. Use the catalog for damage, capacity and variant stats. Give numeric variant fields their own keys when printed columns contain mixed types such as "0/4". Check that a package can join directly on the numeric level.
- Model choices as grants on the owner. Adventurer has one ability with a pick count and refs to the options. Only the selected options confer their abilities. Keep a printed total separate from the base value used with additive grants.

### Focus abilities

The original queries produced a record per level plus a separate catalog of
skill bonuses. That made a level look like a single rule and put two copies
of its identity in different namespaces. Use one `:resource/entity :ability`
contract for class and focus queries. Keep the printed level in `:focus/levels`.
Follow `:focus/abilities` and sort by `:ability/level`, then `:ability/order`.
Use the owner, level and semantic type for stable IDs. Keep order independent.

For example, Gunslinger level 2 produces two ability records. Excerpts follow.

```clojure
[{:db/ident :ability/gunslinger-2-reload
  :ability/focus :focus/gunslinger :ability/level 2 :ability/order 1
  :ability/type :ability/reload :ability/uses-per-round 1}
 {:db/ident :ability/gunslinger-2-miss-damage
  :ability/focus :focus/gunslinger :ability/level 2 :ability/order 2
  :ability/type :ability/miss-damage :miss/damage "1d4"}]
```

Keep limits on the specific grant they constrain. A focus-wide restriction,
such as Armsman and Gunslinger on thrown weapons, belongs on the focus.
A bonus skill is another ability. Check `:ability/skill-picks` before granting
anything from `:ability/eligible-skills`. Shocking Assault offers one choice
between Punch and Stab. Preserve references to both creation and advancement
rules. Test the absence of bonus skills too, both directions of the links,
and that ordered descriptions reproduce every printed level.

## Naming relationships

- Name the edge from the owner's point of view. Prefer the target ident's
  namespace as the attribute name, as in
  `{:technique/discipline :discipline/telekinesis}`,
  `{:mount/vehicle :vehicle/gravtank}` and
  `{:slot/training :training/start-know :skill/level 0}`. Keep the role when it matters,
  as in `{:armor/improvement-skill :skill/fix}`. A package entry uses
  `:item/definition` because it can point to one of four catalogs.
- Avoid `-ref` suffixes and `/ref` attributes in game data. Register the
  relationship in `resources/reference-attributes` and test a join through
  the published entity. Keep Datalevin's own `:db.type/ref` unchanged.
- Check the previous edition's schema before reusing an attribute.
  For a printed label becoming a link, verify replacement with both
  derived and user-owned values. Reject upgrades of user-owned values.

## Action references

- Keep the PDFBox data faithful to the book. Extract resources in the subsection queries. Model reusable game rules as data in the game project. Keep game behavior out of the PDF and schema libraries.
- Before modeling a table, inventory its distinct outcomes and check them against the printed rules. Separate descriptive text from actions. Preserve the printed label, source and every roll, including repeated outcomes. Flag ambiguous labels for review.
- Give each distinct option a stable, namespaced `:db/ident`. Share a definition when the meaning and constraints agree. Identical wording across books can have different effects. Store behavior, parameters and eligible choices on the definition. Reference existing skills, groups and rules instead of copying them onto rows.
- Keep character state out of extraction. Resolve choices, limits and repeat effects when applying the action. Keep joins visible in Datalog.
- Keep `:table/result` textual. Put a keyword in `:table/action` and define the corresponding `:db/ident` once in a discoverable `:resource/entity :action` collection. Use the existing name field when a row already has one. A group of grants can have ordered references, such as `:background/quick-actions`. Use an ordered vector of maps such as `[{:slot/training :training/start-work :skill/level 0}]` so the transaction retains both position and a real ref.
- Use `label-ident` only where normalization is unique within a domain. Check for collisions, missing definitions, lost printed text, changed roll coverage and unknown choices. Only normalize labels with verified mechanics. Leave unrelated prose alone.

### SWN examples

The Free Edition has 280 Growth and Learning rows with 24 distinct outcomes. A row can reference this definition from `training-actions`.

```clojure
{:db/ident :training/increase-mental
 :action/name "+2 Mental"
 :action/type :action/increase-attribute
 :action/points 2
 :action/attribute-group :attribute-group/mental
 :action/rule :swn.rule/attribute-growth}
```

- Resolve attribute groups and limits through `attribute-growth-rules`. A +2 can go to one eligible attribute or be divided between two. Torching reuses the six attributes, with its own permanent-loss rule and threshold.
- Named gains and choices use `:action/skills` for the set of eligible skill refs. Select one. A third receipt allows a replacement below level 1. Any Skill excludes psychic skills and cannot be picked directly on Learning. Keep page 27's level-0 prerequisite for bonus roll 20 distinct from an ordinary gain.
- Quick skills already include the free skill. Worker lists Work-0 last. Follow `:psychic/selection` from page 26 to the Psychic bonus skill grant for repeat effects. Check the context before sharing effects, especially for foci gained during advancement.

The following join runs over returned EDN with the REPL's `db` value. Keep it covered by the chapter tests.

```clojure
(require '[com.shc.stars-without-numbers.chapters :as ch]
         '[datalevin.core :as d])
(def training (ch/training-actions db))
(def growth (ch/attribute-growth-rules db))
(def rolls (for [bg (:collection/items (ch/backgrounds db))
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

In this project, compare `(core-techniques db)` and `(core-technique-levels db)` directly. The intermediate query uses `:technique-level/technique`. In the published database join through `:ability/technique` and `:db/ident`. Page 42 uses meters, kilometers and planetary reach. Never give the latter an arbitrary distance.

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

## Review a chapter after extraction

Use the [cross-chapter audit](docs/chapter-audit.md) for examples and the
identity scan. Keep the following checks when applying this workflow to
another game.

1. **Load in two orders.** Try a fresh JVM and a scratch REPL where just
   the chapter's `ns` form has run. Load the index and its dependents. A
   loaded namespace can still lack its query Vars. Run the setup form and
   examples inside their defining namespaces. Keep cleanup at the end.
   When removing a query, check the chapter index, compatibility Vars,
   consumers, docs, and a warm REPL. Reloading a file can leave a retired
   Var discoverable. Compare qualified symbols and result keys.
2. **Read the whole entry.** Check the introduction, headings, level text,
   notes and exceptions before assigning scope. Armsman and Gunslinger
   restrict combined use with thrown weapons across the focus. Reload
   frequency belongs only to the reload grant. Test an unaffected sibling.
3. **Distinguish grants from choices.** Ask whether a character gets both
   effects, picks one, pays an alternative cost, or gets a later upgrade.
   Give independent grants separate identities. Keep a common trigger, cost
   or usage limit on its owner. Keep alternatives and their distinct costs
   under that owner. A replacement value and a cumulative increase need
   different tests. Do not infer grant boundaries from punctuation alone.
4. **Preserve the source.** Retain complete text and printed order. Check
   that the ordered descriptions reconstruct the source, with any whitespace
   normalization explicit. Test each level, missing levels, and the case where
   no skill is granted. Compare both the IDs per owner and the overall counts.
5. **Verify stored references.** Inspect the schema after reopening. Check
   actual joins from the owner to the grant and from the grant to its target.
   Scan keyword values matching known IDs and review exclusions explicitly.
   Lists with meaningful order, units and category tags require separate
   treatment. Before changing keyword storage to a ref, test the existing
   database and a clean build. A populated keyword attribute cannot simply
   be reinterpreted as an entity ID.
6. **Keep exports portable.** Publish the clean vector from `resources/extract`
   or use `db/build-resources!`. The combined graph includes `:swn/derived`
   on owned entities. Reading it back with `schema/read-tree` alone leaks
   that marker into the exported EDN. Compare the reopened standalone
   edition to fresh extraction, check for zero ownership markers, and
   verify the source graph survives a refresh. Never republish a snapshot
   from an unverified readback.

## Check the unit of a rule before extracting it

- Start from a question a stored query must answer. For Total Defense, the
  action pays once. The AC bonus and Shock immunity expire at different
  times. Keep the activation on the action, preserve its printed description
  and link two grants with their own durations. Use the same ordered
  `:ability` shape for other chapters. Give each grant one owner reference
  and a stable ID. Preserve prerequisites such as a maintained technique
  even when an optional benefit has no extra cost.
- Ask whether effects stack, replace a previous value, or are alternatives.
  Test a cumulative total and a replacement bonus separately. Keep mutually
  exclusive costs and outcomes together on the option. Keep shared limits
  on the enclosing rule. Test both eligible and excluded users and items.
- Keep separate rolls independent. On a printed poison row, the roll
  selects a cell in one column. Joining the three columns on roll number
  would invent a relationship. Likewise retain the stage, condition and
  consequence of each check when a procedure repeats.
- For inventories, link each occurrence to a canonical catalog definition.
  Count installed units separately from ammunition and cargo. Test plural
  names, aliases, explicit absence, base equipment and commas inside numbers.
  A holding needs an owner link even when its display name is already present.
- Preserve original amounts alongside numeric values, including scale,
  period and meaning. For prose options keep the complete prompt, category
  and order. Review all ambiguous punctuation and test reconstruction.
  A narrative suggestion does not grant anything to a character.
- Check the stored shape before writing Datalog against derived data.
  A set of declared ID references such as `:combat-action/abilities`
  joins directly to each definition. A nested collection of inline maps
  uses a container. Follow `[?ship :ship/loadout ?container]` then
  `[?container :schema/items ?installation]` before querying the component.
  Test the result count after reopening to catch silent empty joins.
- On a schema upgrade, exercise a populated previous edition and a clean
  one. Reject unrelated data before writes. Verify rollback of schema and
  facts on a forced failure. Test both ends of actual stored joins and
  compare the counts with the source rows.

## Publish a mechanic once

Run `(ch/query-vars {})` for the edition. Mark a reusable source projection
with `:query/intermediate? true` if a later query consumes all of its
mechanics. It stays callable and inspectable with
`(ch/query-symbols {:query/intermediate? true})`. Preserve the original
text on the owning record. Keep one authoritative grant per independent
effect and follow that grant from other views. A summary can duplicate
an effect even when all identities and refs are valid.

For example, Psychic Refinement at levels 1 and 3 used to publish
`:psychic/effort-bonus 1` on both the intermediate level and the grant.
Publishing just the two grants lets a level-3 query return 2. Include
`:with ?grant` when summing equal bonuses so Datalog keeps both sources.
By contrast, the +3 psionic save bonus supersedes the +2 bonus.

- Use `:ability/action` for direct activation and `:ability/duration` for
  effect duration. An extra action, a conditional exception or an owner's
  toggle can have different timing. Keep the condition with that fact.
- Use `:armor/base-ac` for a base and `:armor/ac-bonus` for an addition.
  Filter for applicable abilities before combining bonuses. Respect
  target restrictions such as primitive melee weapons for Dermal Armor.
- Keep activation costs on one record. For example, Holistic Optimization
  has one activation and two dependent effects linked by
  `:ability/requires-ability`. For alternatives test each condition and
  ensure resolving one outcome does not confer the others.
- Optional upgrades use `:ability/optional?`, `:ability/minimum-tl`
  and `:ability/cost-multiplier` when the book specifies those terms.
  Test the standard version, the upgrade, and the case where it is
  available but was never purchased. Keep designation requirements with
  each applicable grant.
- Ask game questions against the reopened edition. The examples in
  `game_questions_test.clj` and `psionic_abilities_test.clj` use Datalog
  directly. Include negative cases, branch boundaries and aggregates.
  Use source totals and text reconstruction to catch missing records.
  Use gameplay questions to catch legal joins that give the wrong result.

## Verification

Run `clojure -M:test` from the project root. To test separately from an open REPL, set `SWN_RULEBOOK_DIR` to a separate populated directory containing `db/`. Test the parent shape, parent-only die placement, printed roll coverage and source-specific exceptions. Keep generated databases and extracted assets local.

### Rules between an introduction and a named feature

Check each introduction against the printed page. A heading before the
first feature can introduce a separate rule. Give the rule one stable
identity and keep its printed name, description, page and mechanical
facts together. A printed section is a position in the book. Do not mint
a second identity for it. For example, Precognition refers directly to
`:swn.rule/bending-the-future` via `:discipline/rule` and to Oracle via
`:discipline/core`. Omit the rule link where there is no such heading.

Preserve reading order in the chapter index. When a rule owns its prose,
store only `:section/page`, `:section/index` and `:section/rule` at its
position. Verify the original title and paragraphs can be reconstructed
through that link. Test both direct and index references after publication.

For a mechanic shared across chapters, link each direct cost, exception or
recovery effect to that identity. Keep amounts, timing and who pays on
the source that specifies them. A reference alone never implies a cost.
For example, Psychic Succor owns the ordinary and mortally wounded
target costs. Tissue Integrity Field reaches them via `:technique/augments`.
Synthetic Adaptation changes who pays. An implant's permanent cost and a
grant's activation cost are different facts. Test an inherited cost and
a cross-chapter exception against the same rule after reopening the DB.

### Review the exported chapter, including continuations

1. Run every public query and each private extractor used in REPL examples.
   Save complete EDN keyed by qualified symbol outside the repo, read it back,
   and compare with the original values. Exclude helper results from publication
   and ownership counts. Review each subsection against the printed pages.
2. Verify the last entry before a sidebar and the first one after it. Check
   neighboring pages, timing variants, paragraphs split at a slash, and
   text that looks like a heading at the end of a paragraph. Compare the
   printed labels with the extracted set. Counts alone missed four actions
   on page 51 because the old test expected only the page 50 entries.
3. Follow each declared link and look for missing links in the other
   direction. Search for equipment names used as field names, loosely
   related keywords, redundant grant descriptions and equivalent modifiers
   under different keys. A valid reference registry cannot detect a
   relationship that was never modeled. Leave units and field selectors
   distinct from entity references.
4. A section can point directly to a definition or table. Keep each printed
   placement, including quick references. Both appearances of the skill
   difficulty table share an ID. Test that the chapter renders in printed
   order without copying table rows into another section's paragraphs.
   When the PDF extraction order conflicts with print, check both columns.
5. Keep calculation fields numeric and provide display fields for exceptions.
   Test the last open-ended row, such as XP for levels 11 and up. Re-run
   preparation and replacement on a copy of a previously published edition
   as well as testing first import. Field type changes can fail only on upgrade.

## Reviewing a whole book

- Run each chapter's queries on the same PDF snapshot and round-trip the
  outputs through EDN. Keep dumps outside the repository. Check the values
  against the printed pages, including continuations, sidebars, captions
  and repeated headings. Compare payloads before and after normalization.
  A complete count can hide a wrong join or a repeated description.
- Start with the printed row. For example, an early spike-drill result
  held a roll, a table name and a paragraph. The table owns the name and
  die. The row now holds the roll and a `:row/mishap` reference. The
  mishap owns the paragraph and its mechanics. Keep both printed matches
  on 16. Never key a collection solely by roll unless it is unique.
- Keep language, group and heading on the table. Use placement references
  in the chapter index to show where a table, catalog or sequence appears.
  Keep page-specific text that has no owner. For a repeated placement,
  verify that following the reference returns the same definition.
- For ordered references, use a vector of maps, for example
  `[{:world/table :swn.table/atmosphere} {:world/table :swn.table/temperature}]`.
  Register the inner attribute as a reference. Check the order using
  `:schema/index` after publication. An unordered set of idents works
  for choices whose order has no meaning.
- Verify three different properties. Extraction must work on the PDF
  alone, the published graph must resolve the links, and every query
  must return equal EDN with derived data present. Also reopen a copy
  of an older edition to catch incompatible attribute types.

- Check a second rendering path through the section index. Test the page
  and order of the definitions behind a catalog link. A shared section title
  can continue on a new page. Keep parent prose on its owner and attach only
  the specific clause to a grant when one paragraph grants several effects.
- Follow shared rules to their source. Equipment and ship mods use a single
  Maintenance score but have different failure and recovery terms. Armor
  and Armor Class affect different stages of an attack, even when the book
  uses the same skill to calculate a bonus.

## Gameplay regression queries

- Layer 1 reads the PDF graph. Layer 2 asks questions of the published
  resources. Keep the second layer out of chapter discovery and extraction.
  Run it against a reopened publication. A test should be able to answer
  the question without calling an extractor or parsing descriptive text.
- Keep the Datalog visible in the EDN files beside `game_questions_test.clj`
  under `gameplay/`. Each question takes one database. For a new question,
  record an independently checked expectation and include a concrete
  positive or negative example when row counts alone could hide a mistake.
- Trace the entire path from the source selection to the target. For
  example, a quick style row points to its focus table. Bind the level on
  that table before joining abilities. Joining by the style label and
  assuming level one would conceal a missing edge and a missing rule.
- Preserve printed placements separately from identity. Base of Influence
  appears under three categories. Count three listings when asking about
  the printed tables and one asset when asking about its shared rule.
  Treat a possible choice separately from a grant or a campaign event.
- Keep conflicting printed claims visible. Check both the stated value and
  the computed outcome, and leave adjudication to the consuming application.

## Layer 2 character creation

- Put reusable gameplay queries under `gameplay.<chapter>`. Discover them
  through `gameplay/query-vars` or `gameplay/query-symbols` using
  `:query/chapter` and `:query/step`. Keep them out of `chapters`.
  Each function takes `[db character]`. Use `{}` before any selections.
- The database supplies the game facts. The second argument supplies the
  choices made so far. Keep those values in EDN. For example,
  `{:character/background :background/pilot :character/skills {:skill/fix 0}}`.
  Use a set of idents for `:character/partial-classes`. Verify an allowed
  edge from the full class before granting a partial's benefits.
- When a gameplay query needs a fact still in prose, derive it at extraction
  time. For example, step one owns the roll order, fixed array, and optional
  replacement. The modifier table owns the score intervals. Keep rolled and
  freely assigned scores distinct.
- Test complete and incomplete characters against a reopened publication.
  Exercise both sides of restrictions. A Psychic gets the ordinary focus
  allowance even with no additional class focus. Missing choices must not
  silently produce new grants.

For character statistics, keep `:character/foci` as an ident-to-level map
and `:character/weapons` as a set of equipped weapon idents. Use a single
ident for each of `:character/armor` and `:character/shield`. A shield in
the character map means the character can use it against the attack.
Leave dice unevaluated. Expose the minimum, pre-minimum modifier and
post-minimum bonuses separately when the order changes a result.

Exercise each weapon profile. Distinguish the number of legal attacks
from the number of damage expressions. A grenade can use Shoot or Exert
and has one blast expression. A placed charge has a save and damage
without a conventional attack roll. Include a negative test for applying
a skill bonus outside the scope of its focus.

For partial characters, keep an unanswered question distinct from an
exhausted choice. For example, without a recognized full class
`available-foci` returns nil. When no hobby skills remain, preserve
`:training/pick-count` and return an empty `:character/skills` map.
Reject invalid inputs with `ex-info` at the question that consumes them.
Check mixed equipment sets, swapped armor and shield slots, zero and
fractional levels, and an over-budget selection alongside a valid one.
A catalog question can still show the choices needed to repair a build.

Check focus ranks and class restrictions against the published profiles.
Count earned focus levels using the advancement thresholds, and check
the same character immediately before and at a threshold. Leave category,
background fit and optional origin approval to the GM. Keep the starting
HP question distinct from calculating an advanced character's total HP.

## Character sheets and application vocabulary

Start with the sheet as a source. Compare the annotated example with the
full-size pages. Extract labels and printed instructions before designing
state. Keep repeated placements, even when several captions say "Name".
Text positions are baseline origins. Verify field boundaries independently
before using them for PDF output. A blank on the sheet is not necessarily
a value to persist.

Use the published graph to check a candidate key's meaning, value type,
cardinality and reference target. Check existing consumers as well.
A new use of a shared attribute can accidentally broaden an unscoped
Datalog join. Reuse the key when the semantics and storage agree. Keep
application identity and mutable state separate from printed rule terms
and calculated numbers. The sheet writer's flat keys are a rendering
interface. See [the sheet audit](docs/character-sheet.md) for examples.

## Publish multiple books in two passes

Group discoverable Vars by both `:query/book` and `:query/chapter`.
Keep a vector of zero-argument chapter functions over stable source database
values. Each invocation returns a fresh vector of resource maps. A cached
lazy sequence of results can retain the entire collection. Do not use it
as the input to a multi-book build.

1. Run each chapter once. Call edn-schema's `prepare-identities` and write
   just those identity assertions. Carry its `:inference` value to the next
   chapter. Keep one owner per identity across books. If two supplements
   define different things with the same name, resolve that ambiguity in
   extraction and test both references.
2. Install the final inferred schema. Run the same chapters again, using
   `prepare-content` with the final inference. Write one chapter at a time.
   Named subjects and reference values use lookup refs. Anonymous tempids
   belong to the current transaction. Never use a tempid in a later batch.
3. Test reversed chapter order, a cycle between books, mixed scalar and
   collection values, a duplicate owner, and a missing target in the final
   chapter. Verify joins after reopening and verify the prior edition
   survives failure. Compare one chapter at a time. Keep publication and
   player state separate.

## Persisted characters

Campaigns contain irreplaceable player decisions. Use a separate directory
under `campaigns/`, outside the rebuildable `data/` tree. Initialize once
from a published edition with `db/connect-campaign`. Never refresh the
edition inside a campaign or copy entity numbers between databases. Use
book idents for portability and resolve them inside the target transaction.

Keep the gameplay input shape on save and load. Use edn-schema for the
owned records and declare the character UUID identity explicitly. Link to
the book through `prepare-content` lookup refs. Check the target's meaning, including
that a partial class cannot be the full class. Schema inference cannot
decide ownership. Enumerate the owned edges and never follow arbitrary
outgoing refs for deletion. Keep derived totals out of character snapshots.

A save replaces the complete character. Exercise two different UUIDs with
the same name and skill, an unchanged save, an update, an omitted field,
empty collections, repeated inventory items, a failed write and a reopen
without a publication. Check stable character identity, no abandoned
children and unchanged shared book facts. For read queries on saved data,
use `:query/source :campaign` and the usual `[db character]` signature.
Scope the join to the UUID. See [the campaign examples](docs/campaigns.md).
