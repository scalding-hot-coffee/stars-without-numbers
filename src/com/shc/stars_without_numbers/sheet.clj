(ns com.shc.stars-without-numbers.sheet
  "Fill the two character sheet pages in the Revised Free Edition."
  (:require [clojure.java.io :as io])
  (:import [org.apache.pdfbox Loader]
           [org.apache.pdfbox.cos COSName]
           [org.apache.pdfbox.multipdf LayerUtility]
           [org.apache.pdfbox.pdmodel PDDocument PDPage PDPageContentStream PDResources]
           [org.apache.pdfbox.pdmodel.common PDRectangle]
           [org.apache.pdfbox.pdmodel.font PDType1Font Standard14Fonts$FontName]
           [org.apache.pdfbox.pdmodel.interactive.form PDAcroForm PDTextField]
           [org.apache.pdfbox.util Matrix]))

;; [key left top width height] in landscape points from the upper left.
(def front
  (concat
   [[:character/name 75 46 186 12] [:character/background 159 82 106 40]
    [:character/class 159 151 104 18] [:character/level 188 184 20 15]
    [:character/xp 246 185 18 13] [:character/homeworld 75 213 108 12]
    [:character/employer 75 234 108 12] [:character/species 75 255 108 12]
    [:character/attack 336 198 20 15] [:character/skill-points 497 198 20 15]
    [:character/hp 527 62 103 46] [:character/max-hp 639 52 20 15]
    [:character/strain 527 145 103 28] [:character/permanent-strain 639 135 20 15]
    [:character/cybernetics 527 282 240 53] [:character/techniques 527 359 240 163]
    [:character/effort 527 547 214 38] [:character/max-effort 749 538 18 15]
    [:character/credits 276 562 115 22] [:character/debts 405 562 109 22]]
   (for [[i k] (map-indexed vector [:physical :evasion :mental])]
     [(keyword "save" (name k)) (+ 538 (* i 43.5)) 226 21 15])
   (for [[i k] (map-indexed vector [:strength :dexterity :constitution :intelligence :wisdom :charisma])
         [domain dx width] [["attribute" 0 20] ["modifier" 22 25]]]
     [(keyword domain (name k)) (+ (if (even? i) 715 701) dx) (+ 80 (* i 27.8)) width 13])
   (for [[x skills] [[332 [:administer :connect :exert :fix :heal :know :lead :notice :perform]]
                     [416 [:pilot :program :punch :shoot :sneak :stab :survive :talk :trade]]
                     [500 [:work :biopsionics :metapsionics :precognition :telekinesis :telepathy :teleportation]]]
         [i skill] (map-indexed vector skills)]
     [(keyword "skill" (name skill)) x (+ 46 (* i 13.9)) 17 12])
   (for [[group n top columns]
         [["focus" 6 247 [["name" 275 217 26] ["level" 497 19 13 9]]]
          ["weapon" 5 296 [["name" 62 88 12] ["mods" 56 94 12 14] ["range" 164 15 12]
                           ["ammo" 183 14 12] ["damage" 164 33 12 14] ["attack" 221 40 12 7]]]
          ["armor" 3 491 [["name" 63 179 12] ["mods" 56 186 12 14] ["ac" 246 19 13 9]]]]
         i (range n)
         [k x w h offset] columns]
     [(keyword (str group "-" (inc i)) k) x (+ top (* 34.75 i) (or offset 0)) w h])
   (for [i (range 10)]
     [(keyword "readied" (str "item-" (inc i))) (+ 275 (* 122 (quot i 5))) (+ 470 (* 13.9 (mod i 5))) 106 12])))

(def back
  [[:character/stowed 24 36 228 247] [:character/unencumbered 24 307 239 65]
   [:character/storage 24 397 239 79] [:character/assets 24 502 239 78]
   [:character/notes 276 36 239 148] [:character/vehicles 276 210 239 162]
   [:character/starships 276 397 239 183] [:character/achievements 527 36 239 148]
   [:character/aliases 527 210 239 79] [:character/contacts 527 314 239 79]
   [:character/languages 527 418 239 38] [:character/goals 527 481 239 99]])

(defn write-sheet!
  "Write a new editable two-page PDF. Supply a flat map keyed by front and back."
  [file values]
  (let [known (into #{} (map first) (concat front back))
        unknown (remove known (keys values))
        font (PDType1Font. Standard14Fonts$FontName/HELVETICA)]
    (when (seq unknown)
      (throw (ex-info "Unknown character sheet fields" {:keys unknown})))
    (with-open [book (Loader/loadPDF (with-open [in (io/input-stream
                                                      (io/resource "shared/StarsWithoutNumberRevised-FreeEdition-122917.pdf"))]
                                       (.readAllBytes in)))
                out (PDDocument.)]
      (let [form (PDAcroForm. out)
            layers (LayerUtility. out)]
        (.setAcroForm (.getDocumentCatalog out) form)
        (.setDefaultResources form (doto (PDResources.) (.put (COSName/getPDFName "Helv") font)))
        (.setDefaultAppearance form "/Helv 9 Tf 0 g")
        (doseq [[index fields] [[251 front] [252 back]]]
          (let [page (PDPage. (PDRectangle. 792 612))]
            (.addPage out page)
            (with-open [stream (PDPageContentStream. out page)]
              (.transform stream (Matrix. 0 -1 1 0 0 612))
              (.drawForm stream (.importPageAsForm layers book (int index))))
            (doseq [[key x y w h] fields]
              (let [field (PDTextField. form)
                    widget (first (.getWidgets field))
                    value (str (get values key))
                    multi? (>= h 26)
                    size (if multi? 10 (min 10 (/ (* 1000.0 (- w 3)) (max 1 (.getStringWidth font value)))))]
                (when (or (< size 6)
                          (and (not multi?) (re-find #"[\r\n]" value)))
                  (throw (ex-info "Value too long for character sheet" {:field key})))
                (.setPartialName field (subs (str key) 1))
                (.setMultiline field multi?)
                (.setDefaultAppearance field (str "/Helv " (int size) " Tf 0 g"))
                (when (< w 50) (.setQ field 1))
                (.setRectangle widget (PDRectangle. x (- 612 y h) w h))
                (.setPage widget page)
                (.setPrinted widget true)
                (.add (.getFields form) field)
                (.add (.getAnnotations page) widget)
                (.setValue field value)))))
        (.save out (io/file file))))))

(comment
  (write-sheet! "data/sheet.pdf" {:character/name "Mira Vale" :skill/shoot 1}))
