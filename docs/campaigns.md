# Characters in a campaign

A campaign starts as a copy of a published resource database. It has its
own directory so you can rebuild the book without losing characters.
The first open needs a publication in `data/resources` or a custom second
argument. Later opens use the campaign alone, even if a newer edition
has been published. Back up the campaign independently. There is no
automatic edition migration.

## One character, two kinds of query

```clojure
(require '[com.shc.stars-without-numbers.db :as db]
         '[com.shc.stars-without-numbers.characters :as characters]
         '[com.shc.stars-without-numbers.gameplay :as gameplay]
         '[com.shc.stars-without-numbers.gameplay.character-creation :as creation]
         '[com.shc.stars-without-numbers.gameplay.characters :as saved]
         '[datalevin.core :as d])

(def conn (db/connect-campaign "campaigns/example"))
(def hero {:character/id (random-uuid)
           :character/name "Rin"
           :character/goal "Find the lost courier"
           :character/background :background/pilot
           :character/class :class/adventurer
           :character/partial-classes #{:class/partial-expert :class/partial-psychic}
           :character/level 1
           :character/attributes {:attribute/dexterity 14 :attribute/strength 10}
           :character/skills {:skill/pilot 0 :skill/telepathy 0}
           :character/foci {:focus/gunslinger 1}
           :character/weapons #{:weapon/laser-rifle}
           :character/inventory [{:item/definition :weapon/laser-rifle :item/count 1}]})

(def id (characters/save-character! conn hero))
(def snapshot (d/db conn))

;; Existing gameplay questions accept the reconstructed map.
(creation/armor-class snapshot (characters/load-character conn id))

;; These three read the stored selections and definitions together.
(gameplay/query-symbols {:query/source :campaign})
(saved/learned-skills snapshot {:character/id id})
(saved/class-abilities snapshot {:character/id id})
(saved/inventory snapshot {:character/id id})

;; Save a complete revised snapshot. Omitted fields are removed.
(characters/save-character! conn
  (assoc-in (characters/load-character conn id) [:character/skills :skill/pilot] 1))

(d/q '[:find ?name ?skill-name ?level
       :in $ ?id
       :where
       [?person :character/id ?id]
       [?person :character/name ?name]
       [?person :character/skills ?choice]
       [?choice :skill/level ?level]
       [?choice :selection/skill ?skill]
       [?skill :skill/name ?skill-name]]
     (d/db conn) id)

(d/close conn)
```

Only the UUID is required. A partial character may be saved. The writer
checks supported shapes, definition targets and class membership. Use
gameplay queries to check rule eligibility and calculate statistics.
Equipped weapons, armor and shield are separate from inventory. A saved
stack has a definition and a positive count. Duplicate stacks retain order.

## What gets stored

`characters/prepare` turns the skill map into owned records such as
`{:selection/skill :skill/pilot :skill/level 1}`. Focus ranks use
`:selection/focus` and `:focus/level`. Scores use `:score/attribute`
and `:attributes/attribute-score`. The references target the existing
book definitions, so edits never copy their names or descriptions.

The UUID identifies the root across saves. Changed snapshots replace the
owned rows in a transaction. Their internal entity ids are temporary
implementation details. Identical snapshots leave the rows intact. Keep a
single editor per character. Concurrent saves have no revision checks.
