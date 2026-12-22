(ns com.shc.stars-without-numbers.sheet-test
  (:require [clojure.test :refer [deftest is]]
            [com.shc.stars-without-numbers.sheet :as sheet])
  (:import [org.apache.pdfbox Loader]
           [org.apache.pdfbox.pdmodel.interactive.annotation PDAnnotationWidget]))

(deftest editable-sheet
  (let [file (java.io.File/createTempFile "character-" ".pdf")
        keys (map first (concat sheet/front sheet/back))
        values (zipmap keys (repeat "7"))]
    (try
      (is (apply distinct? keys))
      (is (thrown? clojure.lang.ExceptionInfo (sheet/write-sheet! file {:unknown 1})))
      (sheet/write-sheet! file values)
      (with-open [pdf (Loader/loadPDF file)]
        (let [form (.getAcroForm (.getDocumentCatalog pdf))
              fields (.getFields form)
              widgets (mapcat #(.getAnnotations %) (.getPages pdf))]
          (is (= 2 (.getNumberOfPages pdf)))
          (is (= (count values) (count widgets) (count fields)))
          (is (= values (into {} (map (fn [f] [(keyword (.getPartialName f)) (.getValueAsString f)]) fields))))
          (is (= (set (map #(.getCOSObject %) widgets))
                 (set (mapcat (fn [f] (map #(.getCOSObject %) (.getWidgets f))) fields))))
          (is (every? (fn [^PDAnnotationWidget w] (and (.isPrinted w) (.getNormalAppearanceStream w))) widgets))))
      (finally (.delete file)))))
