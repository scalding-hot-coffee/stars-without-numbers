(ns com.shc.stars-without-numbers.pdf
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [org.apache.pdfbox Loader]
           [org.apache.pdfbox.pdmodel PDDocument PDDocumentCatalog PDPage]
           [org.apache.pdfbox.pdmodel.interactive.documentnavigation.outline PDDocumentOutline PDOutlineItem]
           [org.apache.pdfbox.text PDFTextStripper]
           [technology.tabula ObjectExtractor]
           [technology.tabula.extractors BasicExtractionAlgorithm SpreadsheetExtractionAlgorithm]))

(defn load-pdf
  "Open the rulebook PDF as a PDDocument. Caller owns the lifecycle:
   (.close doc) when done — the document is not held open by this ns."
  []
  (Loader/loadPDF (.readAllBytes (io/input-stream
                                  (io/resource "shared/StarsWithoutNumberRevised-FreeEdition-122917.pdf")))))

(defprotocol Outline->data
  (->data [node doc]))

(defn extract-tables
  "All tables on a single PDF page (0-based `idx`) as raw data:
   a vector of tables, each a vector of rows, each a vector of trimmed
   cell strings — [[[cell]]]. Uses the given tabula extraction algorithm
   instance; defaults to the basic algorithm. Raw output, no interpretation:
   prose pages come back as one or two large pseudo-tables, and the two
   algorithms disagree on real stat tables, so callers that care should
   extract with both."
  ([doc idx]
   (extract-tables doc idx (BasicExtractionAlgorithm.)))
  ([doc idx algo]
   (let [page (.extract (ObjectExtractor. doc) (inc idx))] ;; tabula is 1-based
     (mapv (fn [table]
             (mapv (fn [row]
                     (mapv #(str/trim (.getText %)) row))
                   (.getRows table)))
           (.extract algo page)))))

(defn page-text
  "Raw text of a single PDF page (0-based `idx`) via PDFTextStripper,
   sorted by position. Guaranteed-complete text capture, independent of
   tabula's table heuristics."
  [doc idx]
  (let [s (doto (PDFTextStripper.)
            (.setSortByPosition true)
            (.setStartPage (inc idx))
            (.setEndPage (inc idx)))]
    (.getText s doc)))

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
    (extract-tables doc (.indexOf (.getPages doc) node)))

  nil
  (->data [_ _] nil))

(defn chapters
  "Top-level chapter nodes (PDOutlineItem objects), as a vector.
   No unpacking happens here - pass any node to ->data when you want
   it as data. Returns [] if the PDF has no outline."
  [doc]
  (vec (some-> doc .getDocumentCatalog .getDocumentOutline .children)))
