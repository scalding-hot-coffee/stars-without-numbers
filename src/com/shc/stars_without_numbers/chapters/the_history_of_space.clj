(ns com.shc.stars-without-numbers.chapters.the-history-of-space
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource prose running-head chapter-rules]]))

(comment
  ;; Evaluate these forms once, then reuse db in the examples below.
  (require '[com.shc.stars-without-numbers.db :as rulebook])
  (def conn (rulebook/connect))
  (def db (d/db conn)))

(comment
  ;; Close the connection when you're done.
  (d/close conn))

;;; The History of Space

(defn the-history-of-space-rules
  {:query/book :stars-without-number :query/chapter :the-history-of-space
   :query/pages [121 127] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "The History of Space"}
  [db]
  (resource #'the-history-of-space-rules :sections/items
            (chapter-rules db #"(?ms)^(THE HISTORY OF SPACE\n.*?)^SECTOR CREATION$" 121
                           (str "THE HISTORY OF SPACE|In the Beginning|The First Wave of Colonization|Retrenchment and the Mandate|"
                                "MES and the Psionic Authority|First Contacts|Pretech, Psitech, and the Gates|The Second Wave|"
                                "The Scream and the Silence|The Silence Ends|A Timeline of the Future"))))

(comment
  (the-history-of-space-rules db))

(defn timeline
  {:query/book :stars-without-number :query/chapter :the-history-of-space
   :query/pages [126 127] :query/kind :entities
   :resource/kind :sequence :resource/entity :event
   :resource/name "A Timeline of the Future"}
  [db]
  (resource #'timeline :sequence/events
      (->> (d/q '[:find ?i ?entry
                  :in $ ?scope ?header ?event ?clean
                  :where
                  [_ :PDFTextStripper/getText ?text]
                  [(re-find ?scope ?text) [_ ?pages]]
                  [(clojure.string/replace ?pages ?header "") ?body]
                  [(re-seq ?event ?body) ?events]
                  [(map-indexed vector ?events) [[?i [_ ?digits ?raw]]]]
                  [(parse-long ?digits) ?year]
                  [(?clean ?raw) ?description]
                  [(hash-map :event/year ?year :event/description ?description) ?entry]]
                db #"(?ms)^A Timeline of the Future\n(.*?)^SECTOR CREATION$" running-head
                #"(?ms)^(\d{4}): (.*?)(?=^\d{4}: |\z)" prose)
           (into (sorted-map))
           vals
           vec)))

(comment
  (timeline db))
