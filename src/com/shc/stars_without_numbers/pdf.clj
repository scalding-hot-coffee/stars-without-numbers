(ns com.shc.stars-without-numbers.pdf
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [org.apache.pdfbox Loader]
           [org.apache.pdfbox.pdmodel PDDocument PDDocumentCatalog PDPage]
           [org.apache.pdfbox.pdmodel.interactive.documentnavigation.outline PDDocumentOutline PDOutlineItem]
           [technology.tabula ObjectExtractor]
           [technology.tabula.extractors BasicExtractionAlgorithm]))

(def pdf-url (io/resource "shared/StarsWithoutNumberRevised-FreeEdition-122917.pdf"))

(def pdf (Loader/loadPDF (.readAllBytes (io/input-stream pdf-url))))

(def root (.getDocumentOutline (.getDocumentCatalog pdf)))

(defprotocol Outline->data
  (->data [node doc]))

(extend-protocol Outline->data
  PDDocument
  (->data [node _doc]
    (->data (.getDocumentOutline (.getDocumentCatalog node)) node))
  PDDocumentOutline
  (->data [node doc]
    (mapv #(->data % doc) (.children node)))

  PDOutlineItem
  (->data [node doc]
    {:title    (.getTitle node)
     :page     (when-let [p (.findDestinationPage node doc)]
                (.indexOf (.getPages doc) p))
     :children (mapv #(->data % doc) (.children node))})

  PDPage
  (->data [node doc]
    (let [idx  (inc (.indexOf (.getPages doc) node))       ;; 0-based -> tabula wants 1-based
          page (.extract (ObjectExtractor. doc) idx)]
      (mapv (fn [table]
              (mapv (fn [row]
                      (mapv #(str/trim (.getText %)) row))
                    (.getRows table)))
            (.extract (BasicExtractionAlgorithm.) page))))

  nil
  (->data [_ _] nil))

(defn chapters
  "Top-level chapter nodes (PDOutlineItem objects), as a vector.
   No unpacking happens here - pass any node to ->data when you want
   it as data. Returns [] if the PDF has no outline."
  [doc]
  (vec (some-> doc .getDocumentCatalog .getDocumentOutline .children)))

(comment
  (->data (second (chapters pdf)) pdf))
