# Rulebook review

The checked items below are implemented locally. Open questions remain for the next manual review.

## Agreed changes

- [x] Store the defining Var's fully qualified symbol in `:resource/query`. Check that it resolves to the same Var discovered by `ch/query-symbols`.
- [x] Model Adventurer's choice of two distinct partial classes as a class ability (printed page 18). All four primary classes should expose `:class/abilities`. The choice ability should reference three independently queryable options, Partial Expert, Partial Psychic and Partial Warrior. Keep the character's two selections separate from the available options. Verify that one direct ability query returns Expert, Psychic and Warrior with three grants each and Adventurer with one choice. Only selected options should contribute their grants.

### Equipment packages · printed page 25

- [x] Give armor and general equipment stable catalog IDs. Reuse existing weapon and pharmaceutical IDs. Associate printed descriptions with the corresponding definitions and retain variant-specific stats.
- [x] Follow the starship loadout pattern for all 10 packages. Preserve the printed label and order of all 81 entries. Link each identifiable item to its catalog definition, keeping quantity, units and selected variant on the package entry. Parse starting credits separately as a number. Verify aliases against the book and flag ambiguous matches instead of guessing.
- [x] Test the reopened database. From Soldier, follow the Combat Rifle reference to its catalog damage and magazine capacity, distinguish the 80 supplied rounds from that capacity, select the TL0 backpack and recover 100 credits. Verify the Compad link reaches the Communications description on page 71.

## Open questions

- Should abilities keep specialized attributes flat or group some into separate effect entities? Keep the current flat shape during review.
- Which attributes belong in `:ability/*` and which should use a specialized mechanical namespace?
- Can full and partial classes share identical grants while preserving their distinct printed wording and order? If so, should the class own the relationship in one direction?
- Should we prefix all quick-creation queries with `quick-`? Their existing names remain callable during review.

The Warrior now has a base `:class/starting-hp-roll` of 1d6 and a separate
`:class/printed-hp-roll` of 1d6+2. Apply the HP grant once to the base.
The package list does not specify the rope's technology, so its catalog
reference leaves the variant open.

### Training action IDs · low priority

Should a fixed proficiency such as `Pilot-0` keep its own action ID (`:training/pilot-0`) or should the table entry carry the level alongside a shared action and skill reference? Keep the current IDs during review.

Proposed conventions for either design

- Read the level from `:action/level`. Never parse a `:db/ident` to determine behavior.
- Keep proficiency caps in the relevant character creation and advancement rules so supplements can define different limits without a schema change.
- Define training actions only for outcomes found in the source. Avoid generating every skill and level combination.

### Audit the role of `training-actions`

- [x] Compare the 50 current definitions (24 starting skills, 22 skill gains, 3 attribute increases, 1 upgrade) with a model that shares action definitions and puts parameters on each outcome. Decide which outcomes warrant independent identities. Keep the ID question above open.
- [x] Trace `backgrounds`, `background-skills-table`, `psychic-skill-table` and `bonus-skill-table`. Evaluate direct refs to canonical skills for all 19 named bonus rows and six psychic rows. Preserve the distinction between starting at a fixed level, gaining a skill and upgrading an eligible skill on roll 20.
- [x] Compare action parameters and reuse, and test the retained design against choices, growth, quick actions, replacement, exclusion and the free skill. Verify named skill joins and order after reopening.

All 50 definitions have distinct parameters after removing labels and IDs.
The 306 table entries, 20 free skills and 120 ordered quick entries reuse
41 outcomes more than once. Four generic action types would still require
the parameters at those 446 sites, plus a way to identify Any Skill in
the replacement and exclusion rules. Retain shared definitions for now.
The numeric ID convention remains open. A direct `:row/skill` works for
named rows. The upgrade on 20 has no predetermined skill. The Psychic
table follows `:psychic/selection` to the class grant.

### Background lookup

- [x] Keep the page 9 d20 table and profiles separate. Both tables use `:row/background`. All 20 rolls resolve to a single profile, preserving the blurb and full description. The `backgrounds` query returns the profiles. Each d20 row contains only the roll and reference.

### Related chapters

- [x] Check printed rows against the corresponding weapon, armor, general equipment, drone, cyberware, ship component, hull, faction asset and opponent definitions. Keep raw columns and link each row to the right definition. Vehicle mount rules point to the catalog vehicle.
- [x] Check the 194 results for undeclared keyword links and missing targets. Verify that the combined database refresh retains the PDF and that a separately published edition reopens.

- [x] Replace copied catalog stats with typed row references. Keep package quantities and variant selections, faction holdings, vehicle mounts and special attack rules with their respective relationships.
- [x] Move short skill descriptions to the skill definitions. Keep world tag and crisis rolls on the index. Check all 84 ordered focus choices against their printed labels and linked definitions.
