(ns com.shc.stars-without-numbers.pdf.layout
  "Layout evidence, before domain interpretation. Coordinates in :bounds are
   [left top width height] in PDF points, relative to the crop box. Graphics
   :commands retain PDF user-space coordinates as well. Keep the source PDF:
   this is extraction evidence, not a lossless PDF serialization."
  (:require [clojure.string :as str])
  (:import [java.awt.geom GeneralPath]
           [org.apache.pdfbox.contentstream PDFGraphicsStreamEngine]
           [org.apache.pdfbox.pdmodel PDDocument PDPage]
           [org.apache.pdfbox.pdmodel.common PDRectangle]
           [org.apache.pdfbox.pdmodel.font PDFont]
           [org.apache.pdfbox.pdmodel.graphics.color PDColor]
           [org.apache.pdfbox.pdmodel.interactive.annotation PDAnnotation]
           [org.apache.pdfbox.text PDFTextStripper TextPosition]
           [org.apache.pdfbox.util Matrix]))

(defprotocol Layout->data
  "Recursively convert PDF layout objects to plain evidence. Kept separate
   from Outline->data so layout-only enrichment need not repeat text and
   Tabula extraction. `doc` supplies ownership and page-index context."
  (->layout [node doc]))

(defn- box [r]
  [(.getLowerLeftX r) (.getLowerLeftY r) (.getWidth r) (.getHeight r)])

(defn- point [p] [(.getX p) (.getY p)])

(defn- extent [points]
  (let [xs (map first points) ys (map second points)
        x (apply min xs) y (apply min ys)]
    [x y (- (apply max xs) x) (- (apply max ys) y)]))

(defn- top-box [crop [x y w h]]
  [(- x (.getLowerLeftX crop)) (- (.getUpperRightY crop) y h) w h])

(defn- glyphs
  "Positioned Unicode text units from PDFBox (usually characters, sometimes
   ligatures). Preserve extraction order, font, baseline, advance, space width,
   direction and text matrix. Bounds use PDFBox's direction-adjusted frame."
  [doc idx]
  (let [result (atom [])
        stripper (proxy [PDFTextStripper] []
                   (processTextPosition [p]
                     (swap! result conj
                            (assoc (->layout p doc)
                                   :fill (->layout (.getNonStrokingColor (.getGraphicsState this)) doc)
                                   :stroke (->layout (.getStrokingColor (.getGraphicsState this)) doc)))
                     (proxy-super processTextPosition p)))]
    (.setStartPage stripper (inc idx))
    (.setEndPage stripper (inc idx))
    (.getText stripper doc)
    (mapv #(assoc %1 :id %2) @result (range))))

(defn- graphics
  "Capture painted vector paths (including each rectangle in compound paths),
   image placements, colors, line widths and clipping requests. Images are
   metadata/placements, not embedded image streams. Commands are user-space;
   bounds are crop-relative top-left. This does not recreate a renderer's
   complete transparency, clipping, font, image or resource state."
  [doc idx]
  (let [page (.getPage doc idx) crop (.getCropBox page)
        path (GeneralPath.) commands (atom []) rects (atom [])
        paths (atom []) images (atom []) clips (atom []) shadings (atom [])
        clear! (fn [] (.reset path) (reset! commands []) (reset! rects []))
        save! (fn [engine paint winding]
                (let [state (.getGraphicsState engine)
                      r (.getBounds2D path)]
                  (swap! paths conj
                         {:paint paint :winding winding
                          :bounds (top-box crop [(.getX r) (.getY r)
                                                 (.getWidth r) (.getHeight r)])
                          :commands @commands
                          :rectangles (mapv #(top-box crop (extent %)) @rects)
                          :fill (->layout (.getNonStrokingColor state) doc)
                          :stroke (->layout (.getStrokingColor state) doc)
                          :line-width (.getLineWidth state)}))
                (clear!))
        engine (proxy [PDFGraphicsStreamEngine] [page]
                 (appendRectangle [p0 p1 p2 p3]
                   (let [ps (mapv point [p0 p1 p2 p3])]
                     (swap! commands conj [:rectangle ps])
                     (swap! rects conj ps))
                   (.moveTo path (.getX p0) (.getY p0))
                   (doseq [p [p1 p2 p3]] (.lineTo path (.getX p) (.getY p)))
                   (.closePath path))
                 (moveTo [x y] (swap! commands conj [:move x y]) (.moveTo path x y))
                 (lineTo [x y] (swap! commands conj [:line x y]) (.lineTo path x y))
                 (curveTo [a b c d e f]
                   (swap! commands conj [:curve a b c d e f])
                   (.curveTo path a b c d e f))
                 (getCurrentPoint [] (.getCurrentPoint path))
                 (closePath [] (swap! commands conj [:close]) (.closePath path))
                 (endPath [] (clear!))
                 (clip [w] (swap! clips conj {:commands @commands :winding w}))
                 (drawImage [img]
                   (let [m (.getCurrentTransformationMatrix (.getGraphicsState this))]
                     (swap! images conj
                            {:width (.getWidth img) :height (.getHeight img)
                             :matrix (->layout m doc)})))
                 (shadingFill [name] (swap! shadings conj (.getName name)))
                 (strokePath [] (save! this :stroke nil))
                 (fillPath [w] (save! this :fill w))
                 (fillAndStrokePath [w] (save! this :fill-and-stroke w)))]
    (.processPage engine page)
    {:paths @paths :images @images :clips @clips :shadings @shadings}))

(defn- intersects-x? [[x _ w _] glyph]
  (let [[gx _ gw _] (:bounds glyph) mid (+ gx (/ gw 2))]
    (<= x mid (+ x w))))

(defn- in-band? [[_ top _ h] glyph]
  (<= top (:baseline glyph) (+ top h)))

(defn- same-line? [a b]
  (< (Math/abs (double (- (:baseline a) (:baseline b)))) 2.0))

(defn- text-line [gs]
  (let [ordered (vec (sort-by (comp first :bounds) gs))]
    (apply str
           (map-indexed
             (fn [i g]
               (let [prev (when (pos? i) (nth ordered (dec i)))
                     [x _ _ _] (:bounds g)
                     [px _ pw _] (:bounds prev)
                     gap (when prev (- x px pw))]
                 (str (when (and prev (> gap (* 0.25 (:space-width g)))
                                  (not (re-find #"\s$" (:text prev)))
                                  (not (re-find #"^\s" (:text g)))) " ")
                      (:text g))))
             ordered))))

(defn- text-lines [gs]
  (reduce (fn [lines g]
            (if (and (seq lines) (same-line? (first (peek lines)) g))
              (update lines (dec (count lines)) conj g)
              (conj lines [g])))
          [] (sort-by (juxt :baseline (comp first :bounds)) gs)))

(defn- cell [gs bounds]
  (let [selected (filter #(and (intersects-x? bounds %) (in-band? bounds %)) gs)
        lines (text-lines selected)]
    {:bounds bounds
     :lines (mapv text-line lines)
     :text (str/trim (str/replace (str/join " " (map text-line lines)) #"\s+" " "))
     :glyph-ids (mapv :id selected)}))

(defn- shaded-grid [path]
  ;; A compound fill containing repeated rectangular cells is evidence of
  ;; zebra-striping. A single panel/background is not a table candidate.
  (let [rs (:rectangles path)
        bands (sort-by first (distinct (map (fn [[_ y _ h]] [y h]) rs)))
        xs (sort (distinct (mapcat (fn [[x _ w _]] [x (+ x w)]) rs)))
        heights (map second bands)]
    (when (and (#{:fill :fill-and-stroke} (:paint path))
               (>= (count bands) 2) (>= (count xs) 3)
               (every? #(<= 6 % 60) heights)
               (< (- (apply max heights) (apply min heights)) 1.0)
               ;; Uniform zebra gaps, and identical columns in every band.
               (every? (fn [[[y h] [next-y _]]]
                         (< (Math/abs (double (- next-y y (* 2 h)))) 1.0))
                       (partition 2 1 bands))
               (every? (fn [[band-y _]]
                         (= (vec xs)
                            (vec (sort (distinct
                                        (mapcat (fn [[x _ w _]] [x (+ x w)])
                                                (filter (fn [[_ y]] (= y band-y)) rs)))))))
                       bands))
      {:bands bands :columns (vec xs)})))

(defn- grid-table [gs path-id {:keys [bands columns]}]
  (let [[top row-h] (first bands)
        left (first columns) width (- (last columns) left)
        [last-top last-h] (last bands)
        shaded-bottom (+ last-top last-h)
        ;; A final white row must contain text but not text flowing across
        ;; the column boundaries (e.g. the ranged-weapons table footnote).
        trailing (filter #(and (intersects-x? [left top width 0] %)
                                (< shaded-bottom (:baseline %) (+ shaded-bottom row-h))) gs)
        crossing? (some (fn [g]
                          (let [[x _ w _] (:bounds g)]
                            (and (not (str/blank? (:text g)))
                                 (some #(< x % (+ x w)) (butlast (rest columns))))))
                        trailing)
        final-row? (and (seq trailing) (not crossing?))
        bottom (+ shaded-bottom (if final-row? row-h 0))
        headers (filter #(and (intersects-x? [left top width 0] %)
                               (< (- top 18) (:baseline %) top)) gs)
        header-lines (text-lines headers)
        nearest (last header-lines)
        header-top (if (seq nearest)
                     (- (apply min (map #(second (:bounds %)) nearest)) 0.5)
                     top)
        row-edges (cond-> (vec (sort (distinct (mapcat (fn [[y h]] [y (+ y h)]) bands))))
                    final-row? (conj bottom))
        bounds-for (fn [y h]
                     (mapv (fn [[a b]] [a y (- b a) h]) (partition 2 1 columns)))
        rows (mapv (fn [[a b]]
                     (mapv #(cell gs %) (bounds-for a (- b a))))
                   (partition 2 1 row-edges))
        header (when (seq nearest)
                 (mapv #(cell nearest %) (bounds-for header-top (- top header-top))))
        ;; Shading sometimes includes narrow spacer rectangles. Keep those
        ;; in the geometric evidence, not as empty content columns.
        keep-columns (filterv (fn [i]
                                (some #(not (str/blank? (:text (nth % i))))
                                      (cond-> rows header (conj header))))
                              (range (dec (count columns))))
        content-columns (fn [cells]
                          (mapv #(assoc (nth cells %) :source-column %) keep-columns))]
    {:method :compound-shading-grid
     :evidence {:path-id path-id :shaded-bands (vec bands) :columns columns}
     :bounds [left header-top width (- bottom header-top)]
     :header-status (if (seq nearest) :inferred-preceding-line :not-found)
     :trailing-row-status (cond crossing? :rejected-cross-column-flow
                                final-row? :included
                                :else :not-found)
     :header (when header (content-columns header))
     :rows (mapv content-columns rows)}))

(defn- tables
  "Table candidates grounded in compound shaded-cell paths. Detects alternating
   row tables without mistaking each gray cell for a whole table. Header text
   is inferred from the nearest preceding line (within 18 points), explicitly
   labeled as a heuristic. Other table styles need other detectors."
  [{:keys [glyphs graphics rotation]}]
  (if (zero? rotation)
    (->> (:paths graphics)
         (map-indexed (fn [i path]
                        (when-let [grid (shaded-grid path)] (grid-table glyphs i grid))))
         (remove nil?)
         (sort-by (juxt (comp second :bounds) (comp first :bounds)))
         vec)
    []))

(extend-protocol Layout->data
  PDDocument
  (->layout [node _doc]
    ;; Whole-document traversal is available, but the loader converts one
    ;; page at a time so it need not retain the entire glyph tree in memory.
    {:pdf-version (.getVersion node)
     :page-count (.getNumberOfPages node)
     :pages (mapv #(->layout % node) (.getPages node))})

  PDPage
  (->layout [node doc]
    (let [idx (.indexOf (.getPages doc) node)
          raw {:format-version 1 :page-index idx
               :coordinate-system :crop-top-left-points
               :limitations [:not-a-lossless-pdf :no-ocr :headers-inferred
                             :shaded-grid-detector-only :clipping-not-resolved]
               :media-box (->layout (.getMediaBox node) doc)
               :crop-box (->layout (.getCropBox node) doc)
               :rotation (.getRotation node)
               :annotations (mapv (fn [a]
                                    (update (->layout a doc) :bounds
                                            #(when % (top-box (.getCropBox node) %))))
                                  (.getAnnotations node))
               :glyphs (glyphs doc idx)
               :graphics (graphics doc idx)}]
      (assoc raw :tables (tables raw))))

  TextPosition
  (->layout [node doc]
    {:text (.getUnicode node)
     :character-codes (vec (.getCharacterCodes node))
     :bounds [(.getXDirAdj node) (- (.getYDirAdj node) (.getHeightDir node))
              (.getWidthDirAdj node) (.getHeightDir node)]
     :baseline (.getYDirAdj node)
     :font (->layout (.getFont node) doc)
     :font-size (.getFontSizeInPt node)
     :space-width (.getWidthOfSpace node)
     :direction (.getDir node)
     :matrix (->layout (.getTextMatrix node) doc)})

  PDFont
  (->layout [node _doc] (.getName node))

  PDRectangle
  (->layout [node _doc] (box node))

  Matrix
  (->layout [node _doc]
    [(.getScaleX node) (.getShearY node) (.getShearX node)
     (.getScaleY node) (.getTranslateX node) (.getTranslateY node)])

  PDColor
  (->layout [node _doc]
    {:space (.getName (.getColorSpace node))
     :components (vec (.getComponents node))
     :rgb (try (.toRGB node) (catch java.io.IOException _ nil))})

  PDAnnotation
  (->layout [node doc]
    {:subtype (.getSubtype node) :contents (.getContents node)
     :flags (.getAnnotationFlags node)
     :bounds (->layout (.getRectangle node) doc)})

  nil
  (->layout [_ _] nil))

