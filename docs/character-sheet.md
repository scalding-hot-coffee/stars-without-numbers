# Character sheet audit

The Revised Free Edition has an annotated sheet on printed page 5 and
two unnumbered full-size pages at PDF positions 252 and 253. The latter
use 248 and 249 in the project's printed-page numbering. Run the three
queries from the comment block in `chapters/character_sheet.clj` against
the PDF snapshot, or discover them with
`(ch/query-vars {:query/chapter :character-sheet})`.

The full-size pages are rotated. Each placement gives the text origin
in points from the upper left of the upright landscape page. The annotated
page uses its own portrait coordinates. A placement can be a label, an
instruction, a title or a formula. Its coordinates do not describe a box.
The writer in `sheet.clj` still owns PDF field boundaries.

## Following the links

The front has 121 text placements, including 25 skills, six attributes,
three saves and System Strain. The back has 12 headings and an encumbrance
note. The 13 annotations on page 5 refer to all 18 creation steps. For
example, one annotation groups 4, 5 and 9 over the skill grid. It tells
us which steps use that part of the sheet. It cannot tell us which step
granted a particular character's Pilot level.

After publishing the new queries, use the sheet reference to read a skill
definition. The three columns are in physical order when sorted by x then y.

```clojure
(sort-by (juxt first second)
         (d/q '[:find ?x ?y ?id ?description
                :where
                [?placement :sheet/skill ?skill]
                [?placement :sheet/x ?x]
                [?placement :sheet/y ?y]
                [?skill :db/ident ?id]
                [?skill :skill/description ?description]]
              db))
```

## Implications for character data

| Printed evidence | What to keep |
| --- | --- |
| Skills and attributes | Point to existing definitions. The character owns a learned level or assigned score. Avoid a separate application attribute for each skill. |
| Foci | The six level boxes are printing capacity. Use the focus allowance rules to determine legal picks. |
| Weapons and armor | Five weapon rows and three armor rows repeat Name and Mods. Preserve item identity and per-item changes independently of print order. |
| Readied and stowed items | Reuse item definitions and counts. Readiness belongs to a character's possession. |
| Hitpoints and System Strain | Distinguish current amounts, permanent strain and maximums. The existing `:hp/remaining` on Die Hard is the result of a survival rule. |
| Saves and attack bonuses | Compute from the relevant facts when possible. Include the result in the print projection. |
| Current Goals | The creation rule asks for a goal. The back provides a larger text area. The label alone does not establish cardinality. |

Keep the flat keys accepted by the writer at the rendering boundary.
For example, the gameplay input uses `:character/goal` and a class ident,
while the PDF accepts `:character/goals` and a class display name.

The existing published schema declares `:score/attribute` and
`:item/definition` as refs. It declares `:attributes/attribute-score`,
`:skill/level`, `:focus/level` and `:item/count` as longs. These are
candidates for reuse, subject to checking their meaning and query scope.
For example, a query scanning every `:focus/level` could match a quick
creation table as well as a character's chosen focus. Start the join from
the appropriate owner. The presence of a keyword such as `:character/goal`
in a rule's list of required fields does not define a database attribute.
