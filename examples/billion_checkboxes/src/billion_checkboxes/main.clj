(ns billion-checkboxes.main
  (:require
   [billion-checkboxes.qrcode :as qrcode]
   [clojure.math :as math]
   [hyperlith.core :as h :refer [defaction defview defc]]
   [hyperlith.extras.ui.virtual-scroll :as vs]
   [hyperlith.impl.sqlite :as d]))

(set! *warn-on-reflection* true)
;; (set! *unchecked-math* :warn-on-boxed)

(def ^:const cell-size-px 32)
(def ^:const chunk-size 16)
(def ^:const chunk-size-px (* cell-size-px chunk-size))
(def ^:const board-size (->> (math/pow chunk-size 2)
                          (/ 1000000000)
                          math/sqrt
                          math/ceil
                          int))
(def ^:const board-size-px (* cell-size-px chunk-size board-size))
(def ^:const size (* board-size chunk-size))
(def ^:const states
  [0 1 2 3 4 5 6 7 8 9 10 11 12 13 14])

(def palette
  [0xFF004D
   0x29ADFF
   0x00E436
   0xFFA300
   0xFF77A8
   0x7E2553
   0xFFCCAA
   0x1D2B53
   0xAB5236
   0xFFEC27
   0x008751
   0xC2C3C7
   0x83769C
   0x5F574F])

(def icon
  (h/static-asset
    {:body         (h/load-resource "check.png")
     :content-type "image/png"}))

(def black "#000000")
(def white "#FFF1E8")

(def css
  (let [accent "#FFA300"]
    (h/static-css
      [h/default-styles

       [:html
        {:font-family "Arial, Helvetica, sans-serif"
         :font-size   :1.0rem
         :color       black
         :background  white}]

       [:.pe-none
        {:pointer-events :none
         :user-select    :none}]

       ["@keyframes pop"
        "{  0% {transform: scale(1);}
           25% {transform: scale(0.8);}
          100% {transform: scale(1);}}"]

       ["input[type=\"number\"]::-webkit-outer-spin-button,
         input[type=\"number\"]::-webkit-inner-spin-button"
        {:-webkit-appearance :none :margin 0}]
       ["input[type=\"number\"]" { :-moz-appearance :textfield}]

       ["::-webkit-scrollbar"
        {:background white :width :10px :height :10px}]
       ["::-webkit-scrollbar-corner" {:background white}]
       ["::-webkit-scrollbar-track" {:background white}]
       ["::-webkit-scrollbar-thumb"
        {:background    black
         :border-radius :0.15em}]

       [:.main
        {:height         :100dvh
         :max-height     :100dvh
         :width          :100dvw
         :max-width      :100dvw
         :gap            :5px
         :display        :flex
         :flex-direction :column}]

       [:.view-wrapper
        {:min-height (str cell-size-px "px")
         :min-width  (str cell-size-px "px")
         :position       :relative}]

       ["@position-try --above"
        {:position-area "top span-right"
         :margin "0 0 8px 0"}]

       [:.control-anchor
        {:position       :fixed
         :left           :16px
         :bottom         :24px
         :z-index        4
         :pointer-events :none}]

       [:.control-wrapper
        {:display        :flex
         :gap            :5px
         :flex-direction :row
         :align-items    :center
         :padding        :8px
         :background     white
         :border         "0.15em solid currentColor"
         :border-radius  :0.15em
         :font-size      :1.2rem}]

       [:.chunk
        {:background               white
         :display                  :grid
         :grid-template-rows
         (str "repeat("chunk-size","cell-size-px"px)")
         :grid-template-columns
         (str "repeat("chunk-size","cell-size-px"px)")
         :grid-column              (str "span " chunk-size)
         :grid-row                 (str "span " chunk-size)
         :contain                  :strict
         :contain-intrinsic-height (str (* chunk-size cell-size-px)"px")
         :contain-intrinsic-width  (str (* chunk-size cell-size-px)"px")}]

       [:.box
        {:position       :relative
         :width          "100%"
         :height         "100%"
         :box-sizing     :border-box
         :font           :inherit
         :font-size      :1.2rem
         :color          :currentColor
         :display        :grid
         :place-content  :center
         :pointer-events :all}]

       (let [padding 5]
         [".box::before"
          {:content        "\"\""
           :position       :absolute
           :inset          (str padding "px")
           :border         "0.15em solid currentColor"
           :border-radius  "0.15em"
           :pointer-events :none}])

       (map-indexed
         (fn [i x]
           [(str ".box[data-color='"(inc i)"']::before, "
              ".palette-item[data-color='"(inc i)"'], "
              ".palette-current[data-color='"(inc i)"']")
            {:background-color (format "#%06X" x)}])
         palette)

       [".box[data-color]:not([data-color='0'])::after"
        {:content    "\"\""
         :width      "0.50em"
         :height     "0.50em"
         :clip-path  "polygon(14% 44%, 0 65%, 50% 100%, 100% 16%, 80% 0%, 43% 62%)"
         :box-shadow (str "inset 1em 1em " white)}]

       [:.pop
        {;; Animation that depresses the element
         :animation      "pop .3s ease"
         ;; Disable element until this class is removed
         :pointer-events :none}]

       [:.palette
        {:anchor-name    :--palette-anchor
         :pointer-events :none}]

       [:.palette-current
        {:height         :2.3rem
         :aspect-ratio   "1/1"
         :font-size      :1.2rem
         :border-radius  :0.15em
         :border         "0.15em solid currentColor"
         :pointer-events :all
         :padding        :5px}]

       [:.palette-popover
        {:position              :fixed
         :position-anchor       :--palette-anchor
         :position-area         :top
         :margin                :16px
         :font-size             :1.2rem
         :z-index               5
         :display               :grid
         :grid-template-columns "repeat(7, 2rem)"
         :gap                   :8px
         :padding               :8px
         :background            white
         :border                "0.15em solid currentColor"
         :border-radius         :0.15em
         :pointer-events        :all}]

       [:.palette-item
        {:aspect-ratio   "1/1"
         :border-radius  :0.15em}]

       [:.info
        {:anchor-name    :--info-anchor
         :pointer-events :none
         :position       :relative}]

       [:.info-button
        {:height         :2.3rem
         :aspect-ratio   "1/1"
         :font-size      :1.2rem
         :border-radius  :0.15em
         :border         "0.15em solid currentColor"
         :pointer-events :all
         :padding        :5px
         :text-align     :center}]

       [:.info-popover
        {:position        :fixed
         :position-anchor :--info-anchor
         :position-area   :top
         :margin          :16px
         :font-size       :1.2rem
         :z-index         5
         :padding         :8px
         :background      white
         :border          "0.15em solid currentColor"
         :border-radius   :0.15em
         :pointer-events  :all}]

       ["input[type=\"number\"]:focus"
        {:outline       :none
         :border-radius :0.15em
         :border        (str "0.15em solid " accent)}]

       [:a {:color accent}]

       [:.jump-input
        {:background     white
         :width          :4.3rem
         :font-size      :1.2rem
         :border-radius  :0.15em
         :border         "0.15em solid currentColor"
         :padding        :5px
         :pointer-events :all}]

       [:.button
        {:background     white
         :font-size      :1.2rem
         :border-radius  :0.15em
         :border         "0.15em solid currentColor"
         :padding        :5px
         :pointer-events :all}]

       [:.toast
        {:backdrop-filter "blur(5px)"
         :position        :absolute
         :top             0
         :left            0
         :width           :100%
         :height          :100%
         :display         :grid
         :place-items     :center
         :text-align      :center
         :z-index         10
         :animation       :none}]

       [:.toast-card
        {:pointer-events :none
         :background     white
         :font-size      :1.2rem
         :border-radius  :0.15em
         :border         "0.15em solid currentColor"
         :padding        :10px}]

       [:.qrcode
        {:border-radius :15px
         :padding       :8px
         :margin-top    :8px}]])))

(defn get-session-data [db sid]
  (-> (d/q db '{select [data]
                from   session
                where  [= id ?sid]
                limit  1}
        {:sid sid}
        (fn [stmt]
          (-> (d/text stmt 0)
            h/json->edn)))
    first))

(defn get-tab-data [db sid tabid]
  (-> (get-session-data db sid) :tabs (get (keyword tabid))))

(defn update-tab-data! [db sid tabid update-fn]
  (let [tabid    (keyword tabid)
        old-data (get-session-data db sid)
        new-data (update-in old-data [:tabs tabid] update-fn)]
    (if old-data
      (d/q db '{update session
                set    {data ?new-data}
                where  [= id ?sid]}
        {:sid sid :new-data (h/edn->json new-data)})
      (d/q db '{insert-into session
                values      [{:id   ?sid
                              :data ?new-data}]}
        {:sid sid :new-data (h/edn->json new-data)}))))

(def ^byte/1 blank-chunk
  (byte-array (* chunk-size chunk-size)))

(defn close-popovers!
  ([db sid tabid]
   (close-popovers! db sid tabid nil))
  ([db sid tabid selected]
   (let [popovers (disj #{:palette-open :info-open} selected)]
     (update-tab-data! db sid tabid
       #(apply assoc % (mapcat (fn [p] [p false]) popovers))))))

(defaction handler-scroll {:path "/scroll"}
  [{::h/keys [sid tabid tx!] {:keys [view-x view-y]} :body}]
  (tx!
    (fn [db _]
      (update-tab-data! db sid tabid
        #(assoc %
           :x (max (int view-x) 0)
           :y (max (int view-y) 0))))))

(defaction handler-resize {:path "/resize"}
  [{::h/keys [sid tabid tx!] {:keys [view-h view-w]} :body}]
  (when (and view-h view-w)
    (tx!
      (fn [db _]
        (update-tab-data! db sid tabid
          #(assoc %
             :height (max (int view-h) 0)
             :width  (max (int view-w) 0)))))))

(defaction handler-palette {:path "/palette"}
  [{::h/keys [sid tabid tx!] {:keys [targetid]} :body}]
  (let [color (parse-long targetid)]
    ;; 0 is an empty color (used for clearing)
    (when (<= 0 color (dec (count states)))
      (tx!
        (fn [db _]
          (update-tab-data! db sid tabid
            #(assoc % :color color :palette-open false)))))))

(defaction handler-check {:path "/check"}
  [{::h/keys                    [sid tabid tx!]
    {:keys [targetid parentid]} :body}]
  (when (and targetid parentid)
    (let [cell-id  (int (parse-long targetid))
          chunk-id (int (parse-long parentid))]
      (when (and
              (>= (dec (* chunk-size chunk-size)) cell-id  0)
              (>= (dec (* board-size board-size)) chunk-id 0))
        (tx!
          (fn [db chunk-cache]
            (close-popovers! db sid tabid)
            (let [user-color (or (:color (get-tab-data db sid tabid)) 1)
                  chunk      (or (@chunk-cache chunk-id)
                               (-> (d/q db '{select [data]
                                             from   chunk
                                             where  [= id ?chunk-id]}
                                     {:chunk-id chunk-id}
                                     (fn [stmt] (d/blob stmt 0)))
                                 first)
                               (do
                                 (d/q db
                                   '{insert-into chunk
                                     values      [{id   ?chunk-id
                                                   v    1
                                                   data ?blank-chunk}]}
                                   {:chunk-id    chunk-id
                                    :blank-chunk blank-chunk})
                                 (java.util.Arrays/copyOf blank-chunk
                                   (alength blank-chunk))))]
              (swap! chunk-cache assoc chunk-id
                (do (aset-byte chunk cell-id
                      (if (= (byte 0) (aget (bytes chunk) cell-id))
                        (byte user-color)
                        (byte 0)))
                    chunk)))))))))

(defaction handler-palette-toggle {:path "/palette-toggle"}
  [{::h/keys [sid tabid tx!]}]
  (tx!
    (fn [db _]
      (close-popovers! db sid tabid :palette-open)
      (update-tab-data! db sid tabid #(update % :palette-open not)))))

(defaction handler-info-toggle {:path "/info-toggle"}
  [{::h/keys [sid tabid tx!]}]
  (tx!
    (fn [db _]
      (close-popovers! db sid tabid :info-open)
      (update-tab-data! db sid tabid #(update % :info-open not)))))

(defn scroll-to-xy-js [^long x ^long y]
  (str
    "$_view.scroll(" (int (* (/ x size) board-size-px))
    "," (int (* (/ y size) board-size-px)) ");"))

(defaction handler-jump {:path "/jump"}
  [{::h/keys [sid tabid tx!] {:keys [jumpx jumpy]} :body}]
  (tx!
    (fn [db _]
      (close-popovers! db sid tabid)
      (update-tab-data! db sid tabid
        #(assoc % :jump-x jumpx :jump-y jumpy :jump-id (h/new-uid))))))

(defaction handler-share {:path "/share"}
  [{::h/keys [sid tabid tx!] {:keys [jumpx jumpy]} :body}]
  (tx!
    (fn [db _]
      (close-popovers! db sid tabid)
      (update-tab-data! db sid tabid
        #(assoc % :share-x jumpx :share-y jumpy :share-id (h/new-uid))))))

(defc Checkbox [id state]
  {:key [Checkbox id state]}
  [:div {:class      "box"
         :data-color state
         :data-id    id}])

(defn xy->chunk-ids
  [{:keys [x-offset-items y-offset-items x-rendered-items y-rendered-items]}]
  (into []
    (mapcat (fn [y]
              (let [start (+ x-offset-items (* y board-size))]
                (range start (+ start x-rendered-items)))))
    (range y-offset-items (+ y-offset-items y-rendered-items))))

(defc Chunk [id v cells]
  {:key [Chunk id v]}
  [:div
   {:class       "chunk"
    :id          (str "chunk-" id)
    :data-ignore true
    :data-id     id
    :data-action (handler-check :path)}
   (into []
     (map-indexed
       (fn [local-id state]
         (Checkbox local-id state)))
     cells)])

(defc EmptyChecks []
  {:key EmptyChecks}
  (into []
    (map-indexed (fn [local-id box] (Checkbox local-id box)))
    blank-chunk))

(defc EmptyChunk [id]
  {:key [EmptyChunk id]}
  [:div
   {:class             "chunk"
    :id                (str "chunk-" id)
    :data-ignore-morph true
    :data-ignore       true
    :data-id           id
    :data-action       (handler-check :path)}
   (EmptyChecks)])

(defn UserView
  [db offset-data]
  {:content
   (->> (xy->chunk-ids offset-data)
     (mapv (fn [chunk-id]
             (or (first
                   (d/q db
                     '{select [id v data]
                       from   chunk
                       where  [= id ?chunk-id]}
                     {:chunk-id chunk-id}
                     (fn [stmt]
                       (Chunk (d/int stmt 0) (d/int stmt 1) (d/blob stmt 2)))))
               (EmptyChunk chunk-id)))))})

(def copy-xy-to-clipboard-js "navigator.clipboard.writeText(`https://checkboxes.andersmurphy.com?x=${$jumpx}&y=${$jumpy}`)")

(defc PalettePopover []
  {:key [PalettePopover]}
  [:div {:class "palette-popover"}
   (mapv (fn [state]
           [:div
            {:data-id     state
             :data-action (handler-palette :path)
             :data-color  state
             :class       "palette-item"}])
     (subvec states 1))])

(defc Palette [current-selected open?]
  {:key [Palette current-selected open?]}
  [:div {:class "palette"}
   [:div {:class       "palette-current"
          :data-id     current-selected
          :data-color  current-selected
          :data-action (handler-palette-toggle :path)}]
   (when open?
     (PalettePopover))])

(def shim-headers
  [[:link {:id "css" :rel "stylesheet" :type "text/css" :href (css :path)}]
   [:title "One billion checkboxes"]
   [:link {:rel "icon" :type "image/png" :href (:path icon)}]
   [:meta {:content "So many checkboxes" :name "description"}]])

(defn scroll->cell-xy-js [n]
  (str "Math.round((" n "/" board-size-px ")*" size ")"))

(def on-mouse-down-js
  (str
    "if (evt.target?.dataset.action || evt.target.parentElement?.dataset.action) {"
    "evt.target.classList.add('pop');"
    "$targetid = evt.target?.dataset.id;"
    "$parentid = evt.target.parentElement?.dataset.id;"
    "@post(`${evt.target?.dataset.action || evt.target.parentElement?.dataset.action}`);"
    "setTimeout(() => evt.target.classList.remove('pop'), 300)"
    "}"))

(defc InfoPopover []
  {:key InfoPopover}
  [:div {:class "info-popover"}
   [:h1 {:class "pe-none"} "One Billion Checkboxes"]
   [:p "Built using "
    [:a {:href "https://clojure.org/"} "Clojure"]
    " and "
    [:a {:href "https://data-star.dev"} "Datastar"]
    " - "
    [:a {:href "https://github.com/andersmurphy/hyperlith/blob/master/examples/billion_checkboxes/src/billion_checkboxes/main.clj"} "source"]
    " - "
    [:a {:href "https://andersmurphy.com/about"} "blog"]]])

(defc Info [open?]
  {:key [Info open?]}
  [:div {:class "info"}
   [:div {:class       "info-button"
          :data-action (handler-info-toggle :path)}
    [:strong {:class "pe-none"} "?"]]
   (when open? (InfoPopover))])

(defc Jump []
  {:key Jump}
  [[:h2 "X:"]
   [:input {:class "jump-input"
            :type  "number" :data-bind "jumpx"
            :data-effect
            (str  "$view-x;@peek(() => {$jumpx = "(scroll->cell-xy-js "$view-x")"})")}]
   [:h2 "Y:"]
   [:input
    {:class "jump-input"
     :type  "number" :data-bind "jumpy"
     :data-effect
     (str  "$view-y;@peek(() => {$jumpy = "(scroll->cell-xy-js "$view-y")"})")}]
   [:div {:class "button" :data-action (handler-jump :path)}
    [:strong {:class "pe-none"} "JUMP"]]])

(defc Share []
  {:key Share}
  [:div {:class             "button"
         :data-action       (handler-share :path)
         :data-on:mousedown copy-xy-to-clipboard-js}
   [:strong {:class "pe-none"} "SHARE"]])

(def Virtual
  (vs/virtual
    {:id                  "view"
     :data-ref            "_view"
     :scroll-handler-path (handler-scroll :path)
     :resize-handler-path (handler-resize :path)}))

(defview handler-root
  {:path "/" :shim-headers shim-headers :br-window-size 24}
  [{:keys [db]}
   {::h/keys      [sid tabid]
    {:strs [x y]} :query-params
    :as           _req}]
  (let [init-jump-x                                     (h/parse-long x 0)
        init-jump-y                                     (h/parse-long y 0)
        tab-data                                        (get-tab-data db sid tabid)
        {:keys [x y height width share-id
                share-x share-y jump-x jump-y jump-id palette-open
                info-open]}
        tab-data]
    [[:link {:id "css" :rel "stylesheet" :type "text/css" :href (css :path)}]
     [:main
      {:id                "morph"
       :class             "main"
       :data-on:mousedown on-mouse-down-js}
      [:div {:class "view-wrapper"}
       (Virtual
         {:x       {:item-size          chunk-size-px
                    :buffer-items       1
                    :max-rendered-items 5
                    :scroll-pos         x
                    :view-size          width
                    :item-count-fn      (fn [] board-size)
                    :chunk-size         chunk-size}
          :y       {:item-size          chunk-size-px
                    :buffer-items       1
                    :max-rendered-items 5
                    :scroll-pos         y
                    :view-size          height
                    :item-count-fn      (fn [] board-size)
                    :chunk-size         chunk-size}
          :item-fn (partial UserView db)})
       [:div
        {:class     "control-anchor"
         ;; firefox sometimes preserves scroll on refresh and we don't want that
         :data-init (scroll-to-xy-js init-jump-x init-jump-y)}
        [:div {:class "control-wrapper"
               :style {:anchor-name :--jump-anchor :pointer-events :none}}
         (Jump)]
        [:div {:class "control-wrapper"
               :style {:position               :fixed
                       :position-anchor        :--jump-anchor
                       :position-area          :right
                       :position-try-fallbacks :--above
                       :margin                 :8px}}
         (Share)
         (Palette (or (:color tab-data) 1) palette-open)
         (Info info-open)]]]
      (when share-id
        [:div {:id share-id :data-ignore-morph true}
         [:div {:data-on:mousedown "el.remove()" :class "toast"}
          [:div {:class "toast-card"}
           [:p [:strong (str "X: " share-x " Y: " share-y)]]
           [:p [:strong "SHARE URL COPIED TO CLIPBOARD"]]
           [:div {:class "qrcode"}
            (qrcode/url->qrcode-svg
              (str "https://checkboxes.andersmurphy.com?x="
                share-x "&y=" share-y)
              {:dark black :light white})]]]])
      (when jump-id
        (h/execute-expr jump-id (scroll-to-xy-js jump-x jump-y)))]]))

(defn migrations [db]
  ;; Note: all this code must be idempotent
  ;; Create tables
  (println "Running migrations...")
  (d/q db
    '{raw "CREATE TABLE IF NOT EXISTS chunk(id INTEGER PRIMARY KEY, v INTEGER, data BLOB)"})
  (d/q db
    '{raw "CREATE TABLE IF NOT EXISTS session(id TEXT PRIMARY KEY, data TEXT) WITHOUT ROWID"}))

(defn batch-fn [{:keys [db]} thunks]
  (let [chunk-cache (atom {})]
    (d/with-write-tx [db db]
      (run! (fn [thunk] (thunk db chunk-cache)) thunks)
      (run! (fn [[chunk-id new-chunk]]
              (d/q db '{update chunk
                        set    {id   ?chunk-id
                                v    [+ v 1]
                                data ?new-chunk}
                        where  [= id ?chunk-id]}
                {:chunk-id chunk-id :new-chunk new-chunk}))
        @chunk-cache))))

(def routes
  (->> (mapv :routes
         [h/datastar
          h/datastar-source-map
          icon
          css
          handler-scroll
          handler-resize
          handler-palette
          handler-check
          handler-jump
          handler-share
          handler-root
          handler-palette-toggle
          handler-info-toggle])
    (apply merge)))

(def app
  {:domain   "checkboxes.andersmurphy.com"
   :name     "checkboxes"
   :db       {:name          "database.db"
              :migrations    migrations
              :pragma-writer {:cache_size 15625}
              :pragma
              {:cache_size 2000
               :page_size  4096
               ;; 100GB
               :mmap_size  100000000000}}
   :routes   #'routes
   :batch-fn #'batch-fn})
