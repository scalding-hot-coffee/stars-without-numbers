(ns com.shc.stars-without-numbers.pdf
  (:require [clojure.java.io :as io]
            [com.shc.stars-without-numbers.pdf.layout :as layout])
  (:import [org.apache.pdfbox.pdmodel PDDocument PDPage]
           [org.apache.pdfbox.pdmodel.interactive.documentnavigation.outline PDDocumentOutline PDOutlineItem]
           [org.apache.pdfbox.text PDFTextStripper]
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

(defprotocol Outline->data
  "Recursively extract PDF content. A document yields its outline tree;
   a page yields {:page-index :text :layout}.
   Extraction lives here; the loader only assigns database attributes/refs."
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
    (let [idx (.indexOf (.getPages doc) node)
          stripper (doto (PDFTextStripper.)
                     (.setSortByPosition true)
                     (.setStartPage (inc idx))
                     (.setEndPage (inc idx)))]
      {:page-index idx
       :text (.getText stripper doc)
       :layout (layout/->layout node doc)}))

  nil
  (->data [_ _] nil))
