(ns com.shc.stars-without-numbers.pdf
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.shc.stars-without-numbers.pdf.layout :as layout])
  (:import [org.apache.pdfbox.pdmodel PDDocument PDDocumentCatalog PDPage]
           [org.apache.pdfbox.pdmodel.interactive.documentnavigation.outline PDDocumentOutline PDOutlineItem]
           [org.apache.pdfbox.text PDFTextStripper]
           [technology.tabula ObjectExtractor Table RectangularTextContainer]
           [technology.tabula.extractors BasicExtractionAlgorithm SpreadsheetExtractionAlgorithm]
           [java.security MessageDigest DigestInputStream]))

(defn book-source
  "The bundled rulebook URL, or nil if it is not on the classpath."
  []
  (io/resource "shared/StarsWithoutNumberRevised-FreeEdition-122917.pdf"))

(defn load-pdf
  "Open a PDF (defaults to the rulebook). Caller closes the PDDocument;
   opening this namespace does not open a document."
  ([] (load-pdf (book-source)))
  ([source]
   (with-open [in (io/input-stream source)]
     (PDDocument/load in))))

(defn document-info
  "Source provenance and metadata. The SHA-256 identifies the original bytes;
   keep that original for faithful editing or re-rendering. Layout extraction
   alone does not preserve all PDF resources or graphics semantics."
  [doc source]
  (let [digest (MessageDigest/getInstance "SHA-256")
        buffer (byte-array 16384)
        size (with-open [in (DigestInputStream. (io/input-stream source) digest)]
               (loop [total 0]
                 (let [n (.read in buffer)]
                   (if (neg? n) total (recur (+ total n))))))
        info (.getDocumentInformation doc)]
    {:sha256 (apply str (map #(format "%02x" (bit-and 255 %)) (.digest digest)))
     :source (str source) :byte-count size
     :page-count (.getNumberOfPages doc) :pdf-version (.getVersion doc)
     :metadata (into {} (keep (fn [k]
                                (when-let [v (.getCustomMetadataValue info k)] [k v])))
                     (.getMetadataKeys info))}))

(defn page-layout
  "Positioned text, drawing evidence and inferred tables with headers.
   Legacy tabula tables remain available separately via extract-tables."
  [doc idx]
  (layout/page-layout doc idx))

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
     (mapv #(->data % doc) (.extract algo page)))))

(defn page-text
  "Raw text of a single PDF page (0-based `idx`) via PDFTextStripper,
   sorted by position, independent of tabula's table heuristics. Text-only:
   not OCR, and not guaranteed complete for arbitrary PDF font encodings."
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

  Table
  (->data [node doc]
    (mapv (fn [row] (mapv #(->data % doc) row)) (.getRows node)))

  RectangularTextContainer
  (->data [node _doc]
    (str/trim (.getText node)))

  nil
  (->data [_ _] nil))

(defn chapters
  "Top-level chapter nodes (PDOutlineItem objects), as a vector.
   No unpacking happens here - pass any node to ->data when you want
   it as data. Returns [] if the PDF has no outline."
  [doc]
  (vec (some-> doc .getDocumentCatalog .getDocumentOutline .children)))
