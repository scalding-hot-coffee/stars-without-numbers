# SWN chapter audit

The original audit covered the 165 discovered results outside Character Creation.
The other 23 results supplied the comparison model and some reference
targets. Page numbers are printed pages. Counts refer to the Revised Free
Edition and exclude navigation helpers. This is a review of extracted
records and selected source passages, not a line-by-line rules verification.

## Implemented changes

The revised edition has 267 published queries, two intermediate queries and 1,629 named entities.

### Review by printed chapter

Each query reads the PDF snapshot directly or calls another extraction query.
The chapter counts below exclude intermediate queries. The tests compare
results before and after publication on a copy of the source database.

| Chapter | Queries | What to check |
| --- | ---: | --- |
| Into the Waiting Night | 1 | Both introductory headings and paragraphs on page 1. |
| Character Creation | 24 | Class choices, focus benefits, and the two tables referencing the same backgrounds. |
| Psionics | 12 | Skill, discipline and core technique references, shared System Strain. |
| Systems | 37 | Printed actions, XP progression, saving throws and reusable rules. |
| Equipment and Vehicles | 58 | All 32 artifacts, 42 weapon profiles, 24 implants and seven technology levels. |
| Starships | 36 | Fourteen sensor modifiers and both printed outcomes of a 16 on the mishap table. |
| The History of Space | 2 | Thirty-one events, including both entries for 2665, ordered across two pages. |
| Sector Creation | 19 | Five ordered world tables, 100 tags and 1,636 individual suggestions. |
| Adventure Creation | 18 | One hundred seeds, 16 rewards, independent rolls and alternative XP methods. |
| Xenobestiary | 27 | Twenty alien lenses, three VI origins and all 216 poison combinations. |
| Factions | 22 | Eleven goals, 75 asset descriptions and 30 holdings across eight examples. |
| Game Master Resources | 11 | Twenty name tables and 24 one-roll tables with 2,240 results. |

### Checks after a fresh import

The combined edition contains 4,361 uses of 467 registered relationship
fields. Each target resolves to a single identity. All 48 quick character
scores join to their attribute definitions. All 118 psionic grants remain
available, including 34 with distinct clause text. The remaining grants
use the text of the technique or its core level.

The 75 ordinary faction assets and one tag-specific asset share the same
category keys as the goals. Eligibility also depends on the goal. Three
goals specify rival ownership. Their initial category join yields 25
Cunning, 26 Force and 25 Wealth assets before ownership filtering.

### Earlier review

The tables below preserve the original findings and acceptance cases.

| Area | Result |
| --- | --- |
| Reference storage | Nine fields now link 20 facts to definitions. The combined refresh checks ownership and upgrades eligible fields transactionally. |
| Psionics | `psionic-abilities` yields 118 grants from 30 core levels and 63 other effects. Choices, shared commitments and dependent benefits remain distinguishable. |
| Equipment | `cyberware-abilities` yields 46 grants. `equipment-mod-abilities` yields 14. Item-specific requirements stay on the applicable effect. |
| Systems | `combat-action-abilities` yields 16 grants for 15 activations, including separate durations for Total Defense. |
| Starships | 10 ships link 88 installations to a 73-entry catalog. Cargo, base drives and ammunition have separate quantities. |
| Other chapters | 30 holdings link to eight owners. Six poison effects have independent timing rolls. Two trade stages have distinct risk checks. All 16 rewards have numeric amounts. The 100 tag definitions retain 500 prompts and 1,636 ordered suggestions. |

### Second review

- The published graph contains one representation of each psionic grant
  and one risk record per trade stage. Two psionic inputs remain available
  through `:query/intermediate? true`.
- Abilities share activation, duration, base AC and additive AC keys.
  The default Dermal Armor profile has two standard grants and one optional
  upgrade. Body Sculpting uses the same upgrade fields.
- Slip Field, Holistic Optimization and Telekinetic Ram have independent
  effects linked to their shared activations. Snap Attack points to two
  possible attack actions with one selection.
- All ten ships link to their hulls. Two bays link to identified ship
  models. The generic Fighters have no inferred model.
- The reopened-database checks cover cumulative Effort, replacement
  bonuses, eligible upgrades, risk rolls, conditional outcomes and cargo
  bay occupants. See the [database queries](pdf-extraction.md#query-the-published-edition).

## 1. Resolved reference gaps

Both databases originally stored these attributes as keywords. They are now
declared in [resources.clj](../src/com/shc/stars_without_numbers/resources.clj).
The EDN retains the same IDs.

| Query | Page | Attribute | Values | Target |
| --- | ---: | --- | ---: | --- |
| `ship-crises` | 118 | `:row/crisis` | 10 | Full definition in `ship-crisis-effects` |
| `ship-crisis-effects` | 118 | `:crisis/save` | 1 | Physical save for VIP Imperiled |
| `ship-crisis-effects` | 118 | `:crew/no-npc-save` | 1 | Physical save for Crew Lost |
| `spike-drill-outcomes` | 111 | `:mishap/recheck` | 3 | Pilot |
| `pharmaceutical-effects` | 73 | `:healing/add-skill` | 1 | Heal for Lift |
| `pharmaceutical-effects` | 73 | `:stim/unwilling-save` | 1 | Physical save for Squeal |
| `faction-tags` | 224–225 | `:purchase/granted-asset` | 1 | Eugenics Cult to Gengineered Slaves |
| `faction-tags` | 224–225 | `:attack/during` | 1 | Imperialists to Seize Planet |
| `faction-tags` | 224–225 | `:homeworld/inherits` | 1 | Colonists to Planetary Government |

The migrated schema supports a direct join for all ten crises.

```clojure
(require '[datalevin.core :as d])

(d/q '[:find ?row ?crisis
       :where
       [?row :row/crisis ?crisis]
       [?crisis :crisis/description _]] db)
```

Check the ten crisis joins, three rechecks, two saves, two pharmaceutical
links and three faction links after reopening. Keep the original die and
roll coverage. The two outcomes for drill roll 16 must both survive.

### Repeat the scan

Use the whole book so cross-chapter targets are present. This scan flags
candidate values, not proof of a missing reference. It cannot find a target
that lacks an ID or one represented only by a display string.

```clojure
(require '[com.shc.stars-without-numbers.resources :as resources])

;; Run once against the rulebook db value.
(def records (resources/extract db))
(let [entities (filter map? (tree-seq coll? seq records))
      ids (into #{} (for [m entities [k v] m :when (= :db/ident k)] v))]
  (frequencies
   (for [m entities
         [attr value] m
         :when (and (not= attr :db/ident)
                    (not (contains? resources/reference-attributes attr)))
         target (if (or (set? value) (vector? value)) value [value])
         :when (and (keyword? target) (contains? ids target))]
     attr)))
```

The original scan also found 120 keyword entries in ordered
`:background/quick-actions` vectors. Each position now carries a `:slot/training`.
The scan returns no undeclared links to existing IDs. A second pass compared
printed names within each domain. The raw tables now link to weapon, armor,
general equipment, drone, cyberware, hull, ship component, faction asset and
opponent definitions. Vehicle mount rules link back to the vehicle catalog.
An unrelated occupation or alien lens can share a name with a profile, so
identical spelling alone did not justify a link.

## 2. Review rule boundaries

These are the original observations. Use the decision column as a regression checklist.

| Chapter and query | Evidence | Decision and acceptance test |
| --- | --- | --- |
| Psionics · `core-technique-levels`, p. 34 | Psychic Refinement level 0 combines detection and a +2 save bonus. Level 2 adds inspection and raises the bonus to +3. Levels 1 and 3 each add Effort. | Split the independent grants. At level 3 the save bonus should be +3 and additional Effort +2. Preserve all 30 original level texts across six techniques. |
| Psionics · `technique-effects`, pp. 33, 38 | Teratic Overload combines ordinary and covert costs and damage. Telekinetic Armory puts weapons and optional armor on one record. Each of 63 non-core techniques currently has one effect row. | Model Overload as alternatives under one per-target limit. The covert choice costs a day of Effort and does zero HP damage. Armory can grant armor and weapons from the same commitment. Avoid charging twice. |
| Systems · `combat-actions`, p. 50 | Total Defense spends the Main Action once. Melee Shock immunity lasts for the round and the AC bonus lasts until the next turn. | Keep activation and cost together. Query each duration independently. Preserve the differing Drop an Item timing on pp. 50 and 59. |
| Equipment and Vehicles · `cyberware-effects`, pp. 82–85 | Twitchlock Actuators combines a persistent Dexterity penalty with a reroll that costs two Strain. Toxin Injector stores lethal rounds and incapacitation hours together. | Charge Strain only on reroll. Model poison outcomes as a choice sharing one attack and save. Keep activation, passive and per-use costs distinct. |
| Equipment and Vehicles · `equipment-mods`, p. 91 | Customized stores both a weapon hit bonus and an armor AC bonus. | Test the designated user with a weapon, armor and shield. Only one bonus applies to an eligible item. |
| Starships · `example-starships`, pp. 104–107 | Ten ships carry strings for component lists. The Corvette has two plasma beams in one weapon entry. The 45 fitting, nine defense and 19 weapon detail rows lack stable IDs. | Give component definitions stable IDs before linking each installed component and its count. Separate ammunition and cargo quantities. A comma in 3,400 tons is part of a number. |
| Factions · `example-faction-assets`, p. 227 | Thirty holdings identify an example faction by name. The eight `example-factions` records lack IDs. Tags and asset definitions already have identities. | Add a stable owner reference if holdings need traversal. Preserve the printed asset label, rating and tag context. Keep the three missing faction links in section 1 separate. |
| Xenobestiary · `poison-table` and `poison-intervals`, p. 201 | Onset and duration have 12 parsed timing cells. Six effects are still text, including 1d4 damage per onset interval. | Extract effect type, dice and recurrence. Keep the three rolls independent. Choosing an effect must not fix the onset or duration. |
| Adventure Creation · `adventure-rewards`, p. 178 | Of 16 amounts, 13 are numbers. Two are millions expressed as strings, and one is a daily rate. | Keep the printed amount. Normalize numeric credits and distinguish daily rates from lump sums. Separate examples of wealth from payouts. |
| Sector Creation · `world-tags`, pp. 132–159 | All 100 tags have five text fields for possible enemies, friends, complications, things and places. | These are narrative suggestions, not simultaneous grants. If individual options are needed, verify boundaries and original order before splitting 500 fields. |
| Game Master Resources · `quick-trade-rules`, p. 235 | Purchase and sale share one risk rule. The text calls for a check before loading and another after sale, each with a penalty if the party bargained. | Test both triggers separately. A failed sale risks money and goods. Keep each bargaining penalty tied to its own deal. |
| The History of Space · `timeline`, pp. 126–127 | The chronology already has 31 ordered event entries. | Keep the sequence. No independent grant issue found. |
| Into the Waiting Night · `into-the-waiting-night-rules`, p. 1 | Two introductory sections. | Keep as prose. No grant extraction proposed. |

## 3. Publication check

The original combined graph marked its 13,332 derived entities for replacement.
Reading back the combined tree and publishing that value had copied
`:swn/derived` onto 6,304 maps in the standalone edition. Fresh extraction
matched all 188 records after excluding that field. The corrected standalone
edition has zero markers. Use `db/build-resources!` for future publications.

For REPL coverage, the source scan found an adjacent invocation for every
function in the chapter files. The index already checks for chapter namespaces
with no tagged queries. This does not detect a partially loaded chapter that
has defined some of its queries. Compare discovery against a fresh JVM when
investigating a missing symbol.
