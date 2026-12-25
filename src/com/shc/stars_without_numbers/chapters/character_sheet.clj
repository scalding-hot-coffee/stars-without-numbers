(ns com.shc.stars-without-numbers.chapters.character-sheet
  "Text origins in points from the upper left of each upright sheet.
   These locate printed labels and notes, not the boundaries of fillable fields."
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.character-creation :as creation]
            [com.shc.stars-without-numbers.chapters.psionics :as psionics]
            [com.shc.stars-without-numbers.chapters.systems :as systems]
            [com.shc.stars-without-numbers.chapters.shared :refer [page-runs resource]]))

;; Color changes split the printed reminders at vertical bars, sometimes
;; even between a sign and its number. Retain the first fragment's origin.
(defn- join-note [rows [x y text :as row]]
  (let [[left baseline label] (peek rows)]
    (if (and (= y baseline)
             (or (str/ends-with? label "|") (str/starts-with? text "|")
                 (str/ends-with? label "| +")))
      (conj (pop rows) [left y (str label (when-not (str/ends-with? label "+") " ") text)])
      (conj rows row))))

(defn- operands [db page]
  (into {} (d/q '[:find ?i ?v
                  :in $ ?printed
                  :where
                  [(+ ?printed 3) ?index]
                  [_ :PDDocument/getPages ?p]
                  [?p :schema/index ?index]
                  [?p :PDFStreamParser/parse ?t]
                  [?t :schema/index ?i]
                  (or [?t :schema/value ?v] [?t :Operator/getName ?v])]
                db page)))

;; The full sheets have quarter-turned text matrices [0 sx -sy 0 y x].
;; Td/TD move from the previous line origin, not the end of the last glyph.
(defn- sheet-text [db page]
  (let [tokens (operands db page)
        text (into {} (d/q page-runs db page))
        events (sort (concat (keys text)
                             (keep (fn [[i op]] (when (#{"Tm" "Td" "TD" "TL" "T*"} op) i)) tokens)))
        points #(double (/ (Math/round (double (* 100 %))) 100.0))]
    (loop [[i & more] events x 0 y 0 sx 0 sy 0 leading 0 lines (sorted-map)]
      (if i
        (let [op (tokens i)
              a (tokens (- i 2))
              b (tokens (dec i))]
          (case op
            "Tm" (recur more b a (tokens (- i 5)) (- (tokens (- i 4))) leading lines)
            "TL" (recur more x y sx sy b lines)
            "T*" (recur more x (+ y (* sy leading)) sx sy leading lines)
            ("Td" "TD") (recur more (+ x (* sx a)) (- y (* sy b)) sx sy
                               (if (= op "TD") (- b) leading) lines)
            (recur more x y sx sy leading
                   (if (= :ET (text i)) lines
                     (update lines [(points y) (points x)] str (text i))))))
        (reduce join-note []
                (for [[[y x] raw] lines
                      :let [label (-> raw (str/replace "™" "’") (str/replace #"\s+" " ") str/trim)]
                      :when (not (str/blank? label))]
                  [x y label]))))))

(defn character-sheet-front
  "Keep each printed occurrence. Resolve the sheet's skill, save and attribute labels."
  {:query/book :stars-without-number :query/chapter :character-sheet
   :query/pages [248 248] :query/kind :entities
   :resource/kind :collection :resource/entity :sheet-label :resource/name "Character Sheet"}
  [db]
  (let [items
        (d/q '[:find [?entry ...]
               :in [[?x ?y ?label]] ?profiles
               :where
               [(q [:find ?key ?id
                    :in [?profile ...] ?text
                    :where
                    [(get ?profile :db/ident) ?id]
                    (or-join [?profile ?text ?key]
                      (and [(get ?profile :skill/name) ?name] [(= ?name ?text)]
                           [(identity :sheet/skill) ?key])
                      (and [(get ?profile :attributes/attribute) ?name]
                           [(= (clojure.string/upper-case (subs ?name 0 3)) ?text)]
                           [(identity :sheet/attribute) ?key])
                      (and [(get ?profile :save/name) ?name] [(= ?name ?text)]
                           [(identity :sheet/save) ?key])
                      (and [(get ?profile :rule/name) ?name] [(= ?name ?text)]
                           [(identity :sheet/rule) ?key]))]
                   ?profiles ?label) ?refs]
               [(into (hash-map :sheet/x ?x :sheet/y ?y :sheet/label ?label) ?refs) ?entry]]
             (sheet-text db 248)
             (concat (:collection/items (creation/skills db))
                     (:collection/items (creation/psychic-skills db))
                     (:table/rows (creation/attribute-effects-table db))
                     (:collection/items (systems/saving-throws db))
                     [(psionics/system-strain-rules db)]))]
    (resource #'character-sheet-front :collection/items (vec (sort-by (juxt :sheet/y :sheet/x) items)))))

(defn character-sheet-back
  "Equipment, property, notes and other headings on the reverse."
  {:query/book :stars-without-number :query/chapter :character-sheet
   :query/pages [249 249] :query/kind :entities
   :resource/kind :collection :resource/entity :sheet-label :resource/name "Character Sheet"}
  [db]
  (resource #'character-sheet-back :collection/items
            (mapv (fn [[x y label]] {:sheet/x x :sheet/y y :sheet/label label})
                  (sheet-text db 249))))

(defn character-sheet-callouts
  "Page 5 prints groups of step numbers over the example sheet. Coordinates
   are on that portrait page. Each group points into the creation sequence."
  {:query/book :stars-without-number :query/chapter :character-sheet
   :query/pages [5 5] :query/kind :entities
   :resource/kind :collection :resource/entity :sheet-callout :resource/name "Character Sheet"}
  [db]
  (let [sequence (creation/character-creation-steps db)
        marks
        (d/q '[:find [?mark ...]
               :in $ ?numbers ?tokens ?separator
               :where
               [_ :PDDocument/getPages ?page]
               [?page :schema/index 8]
               [?page :PDPage/getCOSObject ?dict]
               [?dict :COSDictionary/CropBox ?cell]
               [?cell :schema/index 3]
               [?cell :schema/value ?height]
               [?page :PDFStreamParser/parse ?token]
               [?token :COSString/getString ?label]
               [(re-matches ?numbers ?label)]
               [?token :schema/index ?i]
               ;; Each annotation starts with its own 18-point text matrix.
               [(= "Tm" (get ?tokens (- ?i 1)))]
               [(= 18 (get ?tokens (- ?i 4)))]
               [(get ?tokens (- ?i 3)) ?x]
               [(get ?tokens (- ?i 2)) ?y]
               [(clojure.string/split ?label ?separator) ?parts]
               [(mapv parse-long ?parts) ?steps]
               [(hash-map :sheet/label ?label :sheet/steps ?steps :sheet/x ?x :sheet/y (- ?height ?y)) ?mark]]
             db #"\d+(?:, *\d+)*" (operands db 5) #", *")]
    (when-not (= (frequencies (map :step/number (:sequence/steps sequence)))
                 (frequencies (mapcat :sheet/steps marks)))
      (throw (ex-info "Character sheet callouts do not cover the creation sequence" {:marks marks})))
    (resource #'character-sheet-callouts
              {:sheet/sequence (:db/ident sequence)
               :collection/items (vec (sort-by (comp first :sheet/steps) marks))})))

(comment
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (character-sheet-front db)

  (character-sheet-back db)

  (character-sheet-callouts db)

  (d/close conn))
