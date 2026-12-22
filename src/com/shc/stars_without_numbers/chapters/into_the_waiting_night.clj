(ns com.shc.stars-without-numbers.chapters.into-the-waiting-night
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource chapter-rules]]))

(comment
  ;; Evaluate these forms once, then reuse db in the examples below.
  (require '[com.shc.stars-without-numbers.db :as rulebook])
  (def conn (rulebook/connect))
  (def db (d/db conn)))

(comment
  ;; Close the connection when you're done.
  (d/close conn))

;;; Into the Waiting Night

(defn into-the-waiting-night-rules
  {:query/book :stars-without-number :query/chapter :into-the-waiting-night
   :query/pages [1 1] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Into the Waiting Night"}
  [db]
  (resource #'into-the-waiting-night-rules :sections/items
            (chapter-rules db #"(?ms)^(A Word to Newbies\n.*?)^Rolling a Character$" 1
                           "A Word to Newbies|INTO THE WAITING NIGHT")))

(comment
  (into-the-waiting-night-rules db))
