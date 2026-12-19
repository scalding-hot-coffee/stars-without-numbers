(ns com.shc.stars-without-numbers.pdf.graph
  "Recursive conversion of extracted layout evidence into transactable entities.
   Records describe the nodes being traversed; ->tx returns plain entity maps.
   Keys are page-local structural addresses, not content hashes. The database
   already identifies a single book's pages by :page/number."
  (:require [clojure.string :as str]))

(def schema
  (merge
    (into {}
          (for [[type attrs]
                {:db.type/ref [:table/page :table/path :row/table :column/table
                               :cell/row :cell/column :glyph/page :glyph/font :graphic/page]
                 :db.type/string [:cell/text :cell/raw-text :glyph/text :graphic/subtype
                                  :graphic/contents :graphic/shading-name]
                 :db.type/keyword [:layout/kind :table/method :table/header-status
                                   :table/trailing-row-status :row/role :graphic/kind :graphic/paint
                                   :page/coordinate-system]
                 :db.type/long [:table/order :row/order :column/order :column/source-index
                                :cell/order :cell/source-column :glyph/order :graphic/order
                                :page/layout-source-version
                                :graphic/pixel-width :graphic/pixel-height :graphic/flags
                                :graphic/winding :page/layout-version :page/rotation]
                 :db.type/double [:layout/x :layout/y :layout/width :layout/height
                                  :glyph/baseline :glyph/font-size :glyph/space-width
                                  :glyph/direction :graphic/line-width]
                 ;; Atomic geometry/paint payloads, not nested content structure.
                 :db.type/idoc [:page/media-box :page/crop-box :page/layout-limitations
                                :table/evidence :glyph/character-codes :glyph/matrix
                                :glyph/fill :glyph/stroke :graphic/commands
                                :graphic/rectangles :graphic/fill :graphic/stroke
                                :graphic/matrix]}
                attr attrs]
            [attr {:db/valueType type :db/cardinality :db.cardinality/one}]))
    {:layout/key {:db/valueType :db.type/string :db/unique :db.unique/identity}
     :font/name {:db/valueType :db.type/string :db/unique :db.unique/identity}
     :page/layout-complete {:db/valueType :db.type/boolean}
     :cell/glyphs {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}}))

(defprotocol Layout->tx
  "Walk a typed evidence node, recursively returning flat entity maps.
   context carries structural parent addresses; no connection or effects."
  (->tx [node context]))

(defn- address [page & parts]
  (str page "/" (str/join "/" parts)))

(defn- bounds [data]
  (if-let [b (:bounds data)]
    (zipmap [:layout/x :layout/y :layout/width :layout/height] (map double b))
    {}))

(defn- present [m]
  (into {} (remove (comp nil? val)) m))

(defrecord Font [name]
  Layout->tx
  (->tx [_ _]
    (if name [{:font/name name :layout/kind :font}] [])))

(defrecord Glyph [data]
  Layout->tx
  (->tx [_ {:keys [page] :as context}]
    (conj (->tx (->Font (:font data)) context)
          (present
            (merge {:layout/key (address page "glyph" (:id data)) :layout/kind :glyph
                    :glyph/page [:page/number page] :glyph/order (:id data)
                    :glyph/text (:text data)
                    :glyph/font (when (:font data) [:font/name (:font data)])
                    :glyph/font-size (:font-size data) :glyph/baseline (:baseline data)
                    :glyph/space-width (:space-width data) :glyph/direction (:direction data)
                    :glyph/character-codes (:character-codes data) :glyph/matrix (:matrix data)
                    :glyph/fill (:fill data) :glyph/stroke (:stroke data)}
                   (bounds data))))))

(defrecord Graphic [kind order data]
  Layout->tx
  (->tx [_ {:keys [page]}]
    [(present
       (merge {:layout/key (address page "graphic" (name kind) order)
               :layout/kind :graphic :graphic/kind kind :graphic/order order
               :graphic/paint (:paint data)
               :graphic/page [:page/number page]
               :graphic/commands (:commands data) :graphic/rectangles (:rectangles data)
               :graphic/fill (:fill data) :graphic/stroke (:stroke data)
               :graphic/line-width (:line-width data) :graphic/winding (:winding data)
               :graphic/matrix (:matrix data)
               :graphic/pixel-width (:width data) :graphic/pixel-height (:height data)
               :graphic/subtype (:subtype data) :graphic/contents (:contents data)
               :graphic/flags (:flags data) :graphic/shading-name (:name data)}
              (bounds data)))]))

(defrecord Cell [order data]
  Layout->tx
  (->tx [_ {:keys [page table row]}]
    [(present
       (merge {:layout/key (str row "/cell/" order) :layout/kind :cell
               :cell/row [:layout/key row]
               :cell/column [:layout/key (str table "/column/" order)]
               :cell/order order :cell/source-column (:source-column data)
               :cell/text (:text data) :cell/raw-text (str/join "\n" (:lines data))
               :cell/glyphs (mapv #(vector :layout/key (address page "glyph" %))
                                 (:glyph-ids data))}
              (bounds data)))]))

(defrecord Row [role order cells]
  Layout->tx
  (->tx [_ {:keys [table] :as context}]
    (let [key (str table "/row/" order)]
      (into [{:layout/key key :layout/kind :row :row/table [:layout/key table]
              :row/role role :row/order order}]
            (mapcat (fn [[i cell]] (->tx (->Cell i cell) (assoc context :row key))))
            (map-indexed vector cells)))))

(defrecord Column [order data]
  Layout->tx
  (->tx [_ {:keys [table]}]
    [{:layout/key (str table "/column/" order) :layout/kind :column
      :column/table [:layout/key table] :column/order order
      :column/source-index (or (:source-column data) order)
      :layout/x (double (first (:bounds data)))
      :layout/width (double (nth (:bounds data) 2))}]))

(defrecord Table [order data]
  Layout->tx
  (->tx [_ {:keys [page] :as context}]
    (let [key (address page "table" order)
          context (assoc context :table key)
          columns (or (:header data) (first (:rows data)))]
      (into [(present
               (merge {:layout/key key :layout/kind :table :table/page [:page/number page]
                       :table/order order :table/method (:method data)
                       :table/header-status (:header-status data)
                       :table/trailing-row-status (:trailing-row-status data)
                       :table/path (when-let [p (get-in data [:evidence :path-id])]
                                     [:layout/key (address page "graphic" "path" p)])
                       :table/evidence (:evidence data)}
                      (bounds data)))]
            (concat
              (mapcat (fn [[i cell]] (->tx (->Column i cell) context))
                      (map-indexed vector columns))
              (when-let [header (:header data)] (->tx (->Row :header 0 header) context))
              (mapcat (fn [[i cells]] (->tx (->Row :body (inc i) cells) context))
                      (map-indexed vector (:rows data))))))))

(defrecord Page [data]
  Layout->tx
  (->tx [_ _]
    (let [page (:page-index data) context {:page page}]
      (into [{:page/number page :page/layout-version 2
              :page/layout-source-version (:format-version data)
              :page/rotation (:rotation data) :page/media-box (:media-box data)
              :page/crop-box (:crop-box data) :page/coordinate-system (:coordinate-system data)
              :page/layout-limitations (:limitations data)}]
            (concat
              (mapcat #(->tx (->Glyph %) context) (:glyphs data))
              (mapcat (fn [[kind values]]
                        (mapcat (fn [[i v]] (->tx (->Graphic kind i v) context))
                                (map-indexed vector values)))
                      [[:path (get-in data [:graphics :paths])]
                       [:image (get-in data [:graphics :images])]
                       [:clip (get-in data [:graphics :clips])]
                       [:annotation (:annotations data)]
                       [:shading (map #(hash-map :name %) (get-in data [:graphics :shadings]))]])
              (mapcat (fn [[i table]] (->tx (->Table i table) context))
                      (map-indexed vector (:tables data))))))))

(extend-protocol Layout->tx
  nil
  (->tx [_ _] []))

(def page-node-rules
  "Ownership follows actual refs; no copied parent-path/page fields on cells."
  '[[(page-node ?node ?page) [?node :glyph/page ?page]]
    [(page-node ?node ?page) [?node :graphic/page ?page]]
    [(page-node ?node ?page) [?node :table/page ?page]]
    [(page-node ?node ?page) [?node :column/table ?t] [?t :table/page ?page]]
    [(page-node ?node ?page) [?node :row/table ?t] [?t :table/page ?page]]
    [(page-node ?node ?page) [?node :cell/row ?r] [?r :row/table ?t] [?t :table/page ?page]]])
