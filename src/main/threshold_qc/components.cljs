(ns threshold-qc.components
  "Presentational UI components. Components here take the data and event
  handlers they need as arguments; app state and data loading live in
  `threshold-qc.core` and `threshold-qc.loaders`."
  (:require [clojure.string :as str]
            [goog.object :as gobj]
            [reagent.core :as r]
            [ag-grid-react :refer [AgGridReact]]
            [react-resizable-panels :refer [Group Panel Separator]]
            [threshold-qc.explain :as explain]
            [threshold-qc.run-id :as run-id]))

(def ag-grid-react (r/adapt-react-class AgGridReact))

;; Resizable layout
;;
;; Thin wrappers around react-resizable-panels. A `panel-group` lays out its
;; `panel` children in a row (:orientation "horizontal") or column
;; ("vertical"); put a `resize-handle` between panels to let users drag
;; the boundary. Panel sizes given as strings are percentages, unless they
;; end in "px".

(def panel-group (r/adapt-react-class Group))

(def ^:private panel* (r/adapt-react-class Panel))

(defn panel
  "A resizable panel. Its content is given the panel's full height so
  tables inside can size themselves with height: 100%."
  [props & children]
  (into [panel* (update props :style #(merge {:height "100%"} %))] children))

(def separator (r/adapt-react-class Separator))

(defn resize-handle []
  [separator {:className "resize-handle"}])

;; Expanding a panel over the others

(defn drawer
  "Fills its panel or, when expanded, extends down over the panels below without
  changing their size. Pressing Escape inside it collapses it. Styled by the .drawer
  rules in style.css."
  [{:keys [expanded? on-toggle]} & children]
  (into [:div.drawer {:class (when expanded? "drawer-expanded")
                      :on-key-down (fn [^js e]
                                     (when (and expanded? (= "Escape" (.-key e)))
                                       (on-toggle false)))}]
        children))

(defn expand-button
  "Expands or collapses a `drawer`. `label` says what there is more of."
  [{:keys [expanded? on-toggle label]}]
  [:button.expand-button {:type "button"
                          :aria-expanded (boolean expanded?)
                          :on-click #(on-toggle (not expanded?))}
   (if expanded? (str "▲ Show fewer " label) (str "▼ Show more " label))])

;; Header

(defn header
  "Page header: title and app version on the left, logo on the right.
  Styled by the .app-header rules in style.css."
  [{:keys [title app-version]}]
  [:header.app-header
   [:div.app-title
    [:h1 title]
    [:span.app-version app-version]]
   [:img {:src "images/logo.svg" :alt "BCCDC logo" :height "48px"}]])

(defn demo-notice
  "A notice that the site is showing demo data. Renders nothing without a
  message."
  [message]
  (when message
    [:div.demo-notice {:role "note"} message]))

;; Errors

(defn error-banner
  "Lists data files that failed to load, each with Retry and Dismiss.
  `errors` is a seq of [url request] pairs (see
  threshold-qc.requests/errors). Renders nothing when there are no
  errors."
  [{:keys [errors on-dismiss]}]
  (when (seq errors)
    [:div.error-banner {:role "alert"}
     (for [[url {:keys [label message retry]}] errors]
       ^{:key url}
       [:div.error-banner-item
        [:span [:strong "Couldn't load " label ": "] message]
        [:span.error-banner-actions
         [:button {:on-click retry} "Retry"]
         [:button {:on-click #(on-dismiss url) :aria-label "Dismiss"} "×"]]])]))

(def error-boundary
  "Catches errors thrown while rendering its children, so a bug in one panel
  shows a message there instead of blanking the whole page.

  The error has to live in React state set by getDerivedStateFromError:
  React re-renders the boundary straight after that, before
  componentDidCatch runs, so anything set later is too late."
  (r/create-class
   {:display-name "ErrorBoundary"
    :get-derived-state-from-error (fn [e] #js {:error e})
    :component-did-catch (fn [_this e _info]
                           (js/console.error "Render error caught by boundary" e))
    :reagent-render
    (fn [& children]
      (let [^js this (r/current-component)
            ^js state (.-state this)
            error (when state (.-error state))]
        (if error
          [:div.panel-error
           [:p [:strong "Something went wrong displaying this panel."]]
           [:p.panel-error-detail (str (or (ex-message error) (.-message ^js error) error))]
           [:button {:on-click #(.setState this #js {:error nil})} "Try again"]]
          (into [:<>] children))))}))

;; Cells

(defn- select-contents!
  "Select all the text inside DOM element `el`."
  [el]
  (some-> (js/window.getSelection) (.selectAllChildren el)))

(defn- copy-button
  "Copies `text` to the clipboard and briefly shows a tick. Needs a secure
  context (https or localhost); clipboard failures fall back to selecting
  the text so the user can press Ctrl+C."
  [_text _select-fallback!]
  (let [copied? (r/atom false)]
    (fn [text select-fallback!]
      [:button.copy-button
       {:type "button"
        :title "Copy to clipboard"
        :aria-label (str "Copy " text)
        :on-click (fn [e]
                    (.stopPropagation e)
                    (-> (js/navigator.clipboard.writeText text)
                        (.then (fn []
                                 (reset! copied? true)
                                 (js/setTimeout #(reset! copied? false) 1500)))
                        (.catch (fn [_] (select-fallback!)))))}
       (if @copied? "✓" "⧉")])))

(defn- id-cell
  [{:keys [value copy-button? on-open]}]
  (let [text-el (atom nil)
        select! #(some-> @text-el select-contents!)]
    [:span.id-cell
     (when on-open
       [:button.open-button {:type "button"
                             :title "Show everything about this library"
                             :aria-label (str "Open " value)
                             :on-click #(on-open value)}
        "▤"])
     [:span.id-cell-text {:ref #(reset! text-el %)
                          :on-double-click select!}
      value]
     (when (and copy-button? value js/navigator.clipboard)
       [copy-button value select!])]))

(defn id-cell-renderer
  "Returns a cellRenderer for ID columns. IDs like
  20251201_SH01234_0012_ASC2104829-SC3 contain a \"-\", which the browser
  treats as a word break; double-clicking these cells selects the whole ID
  instead. With `copy-button?`, a copy button appears when the row is
  hovered. In a table with an `on-open-library` handler (see `library-table`),
  libraries get a button that calls it."
  [& {:keys [copy-button?]}]
  (fn [^js params]
    (let [value (.-value params)
          on-open (some-> ^js (.-context params) (gobj/get "openLibrary"))]
      (r/as-element [id-cell {:value value
                              :copy-button? copy-button?
                              :on-open (when (and on-open (not (gobj/getValueByKeys params "data" "not_a_library"))) on-open)}]))))

(defn link-cell-renderer
  "Returns a cellRenderer that shows the cell's URL as a link labelled
  `text`, opening in a new tab."
  [text]
  (fn [^js params]
    (when-let [href (.-value params)]
      (r/as-element [:a.link-button {:href href :target "_blank" :rel "noopener noreferrer"} text]))))

(defn ncbi-genome-url
  "The NCBI page for a genome assembly accession, or nil if `reference` isn't one
  (e.g. if it's the name of a local file)."
  [reference]
  (when (and (string? reference) (re-matches #"GC[AF]_\d+(\.\d+)?" reference))
    (str "https://www.ncbi.nlm.nih.gov/datasets/genome/" reference "/")))

(defn reference-cell-renderer
  "Shows the name of a reference genome, linked to NCBI if possible."
  [^js params]
  (let [reference (.-value params)]
    (if-let [href (ncbi-genome-url reference)]
      (r/as-element [:a {:href href :target "_blank" :rel "noopener noreferrer"} reference])
      reference)))

(defn project-report-url
  "The MultiQC report for only the libraries of a project in `run`, or nil if there isn't
  one. Runs that were collected before the collector copied these have none."
  [{:keys [run_id multiqc_project_ids]} project-id]
  (when (some #{project-id} multiqc_project_ids)
    (str "data/multiqc/" run_id "/" project-id "_multiqc.html")))

(defn project-report-link
  "The name of a project, linked to its MultiQC report if `href` isn't nil."
  [project-id href]
  (if href
    [:a.project-link {:href href :target "_blank" :rel "noopener noreferrer"
                      :title (str "Open the MultiQC report for " project-id " in this run")}
     project-id]
    project-id))

(defn- project-cell
  "Finds the link itself, rather than being given it: ag-grid doesn't draw a cell again
  if another run is selected and it has the same library, in the same project."
  [project-id report-url]
  [:span [project-report-link project-id (when report-url @(r/track report-url project-id))]])

(defn project-cell-renderer
  "Shows the library's project, linked to its MultiQC report by the table's
  `project-report` (see `library-table`)."
  [^js params]
  (when-let [project-id (.-value params)]
    (r/as-element [project-cell project-id (some-> ^js (.-context params) (gobj/get "projectReport"))])))

(defn chips-that-fit
  "How many of `labels` can be shown as chips in a cell that's `width` pixels wide,
  leaving room to say how many others there are. At least one."
  [labels width]
  (let [available (- width 24) ; the cell's padding
        chip-widths (map #(+ 17 (* 6.2 (count %))) labels) ; approximate: 11px text, padding and gap
        fits (count (take-while #(<= % available) (reductions + chip-widths)))]
    (if (= fits (count labels))
      fits
      (max 1 (count (take-while #(<= % (- available 24)) (reductions + chip-widths)))))))

(defn chips-cell-renderer
  "Shows a comma-separated list as chips: as many as fit, then e.g. \"+2\". The rest
  are in the cell's tooltip."
  [^js params]
  (when-let [value (.-value params)]
    (let [labels (str/split value #", ")
          shown (chips-that-fit labels (.getActualWidth (.-column params)))
          others (- (count labels) shown)]
      (r/as-element
       [:span.chips
        (for [label (take shown labels)]
          ^{:key label} [:span.chip label])
        (when (pos? others)
          [:span.chip-overflow (str "+" others)])]))))

(defn- redraw-chips!
  "Fit the chips to their columns again after a column has been resized."
  [^js e]
  (when (.-finished e)
    (let [api (.-api e)
          columns (filter #(= chips-cell-renderer (.-cellRenderer (.getColDef ^js %))) (.getColumns ^js api))]
      (when (seq columns)
        (.refreshCells ^js api (clj->js {:columns (map #(.getColId ^js %) columns) :force true}))))))

(defn fixed
  "A valueFormatter showing numbers with `decimals` decimal places. Values
  stay numbers in the row data, so sorting and number filters work on them.
  Missing values are shown blank. If `decimals` is nil, numbers are shown in
  full. Those that are too small to show aren't zero, so they're shown as e.g. \"<0.01\"."
  [decimals]
  (fn [^js params]
    (let [v (.-value params)]
      (cond
        (not (number? v)) ""
        (nil? decimals) (str v)
        :else (or (explain/too-small v decimals) (.toFixed v decimals))))))

(defn link-column
  "Column def for a column of links."
  [field header-name text]
  {:field field
   :headerName header-name
   :cellRenderer (link-cell-renderer text)
   :width 85
   :minWidth 85
   :suppressSizeToFit true
   :sortable false
   :filter false
   :floatingFilter false})

;; Tables

(def default-col-def
  ;; A JS object, so that it's the same one each time (see `column-defs`).
  ;; :minWidth stops sizeColumnsToFit squeezing headers into unreadable
  ;; stubs in a narrow table; it scrolls sideways instead.
  #js {:minWidth 100
       :sortable true
       :resizable true
       :filter true
       :floatingFilter true})

(defn today-iso-date
  "Today's local date as YYYY-MM-DD, for export file names."
  []
  (let [d (js/Date.)
        pad #(.padStart (str %) 2 "0")]
    (str (.getFullYear d) "-" (pad (inc (.getMonth d))) "-" (pad (.getDate d)))))

(defn- width-beside-scrollbar
  "The width of the grid inside element `el` that its vertical scrollbar doesn't
  cover. ag-grid draws the scrollbar on top of the rows, and doesn't allow for
  it when fitting columns, so it would hide part of the last one."
  [^js el]
  (let [width-of (fn [selector]
                   (if-let [^js child (.querySelector el selector)] (.-clientWidth child) 0))]
    (- (width-of ".ag-root-wrapper") (width-of ".ag-body-vertical-scroll"))))

(defn- table
  "An ag-grid table that fills its container, with an Export CSV button
  below it when `export-file-name` is given. `opts` is merged over the
  defaults shared by every table on the page.

  `loading?` shows ag-grid's loading overlay; `no-rows-message` is shown
  when there are no rows; `on-first-data-rendered` is called with the grid
  event once rows appear, `on-grid-ready` with the grid's API, and `on-size-changed` when the table's size changes.
  `toolbar` is shown after the Export CSV button. Columns are fitted to the table's width unless
  `size-to-fit?` is false."
  [_props _opts]
  (let [grid-api (atom nil)
        fit? (atom true)
        container (atom nil)
        ;; ag-grid doesn't redraw a no-rows overlay that's already showing
        ;; when overlayNoRowsTemplate changes, so the message would go stale
        ;; (e.g. after a run is deselected). This overlay component reads
        ;; the message from a ratom instead, so it updates in place.
        message (r/atom nil)
        no-rows-overlay (r/reactify-component (fn [] [:span @message]))]
    (fn [{:keys [loading? no-rows-message on-first-data-rendered on-grid-ready on-size-changed export-file-name size-to-fit? toolbar]
          :or {size-to-fit? true}}
         opts]
      (reset! message (or no-rows-message "No rows"))
      (reset! fit? size-to-fit?)
      (let [fit-now! (fn [^js e]
                       (when (and @fit? @container (not (.isDestroyed (.-api e))))
                         (let [width (width-beside-scrollbar @container)]
                           ;; It's 0 or less while the table is hidden.
                           (when (pos? width)
                             (.sizeColumnsToFit (.-api e) width)))))
            fit! (fn [^js e]
                   (fit-now! e)
                   ;; When a hidden table is shown, its scrollbar isn't drawn yet.
                   (when-let [^js scrollbar (some-> ^js @container (.querySelector ".ag-body-vertical-scroll"))]
                     (when (zero? (.-clientWidth scrollbar))
                       (js/requestAnimationFrame #(fit-now! e)))))]
        [:div.table-panel
         [:div.ag-theme-balham.table-grid {:ref #(reset! container %)}
          [ag-grid-react
           (merge {:loading (boolean loading?)
                   :noRowsOverlayComponent no-rows-overlay
                   :defaultColDef default-col-def
                   :theme "legacy"
                   :pagination false
                   ;; Thin headers leave more room for rows. Headers that need two
                   ;; lines are still given them.
                   :groupHeaderHeight 20
                   :headerHeight 28
                   :floatingFiltersHeight 26
                   ;; So that there's always a scrollbar for `width-beside-scrollbar`
                   ;; to measure, even before there are any rows.
                   :alwaysShowVerticalScroll true
                   :enableCellTextSelection true
                   :enableBrowserTooltips true
                   :onGridReady (fn [^js e]
                                  (reset! grid-api (.-api e))
                                  (when on-grid-ready (on-grid-ready (.-api e))))
                   ;; When it's given different columns
                   :onNewColumnsLoaded fit!
                   :onFirstDataRendered (fn [^js e]
                                          (fit! e)
                                          (when on-first-data-rendered (on-first-data-rendered e)))
                   :onGridSizeChanged (fn [^js e]
                                        (fit! e)
                                        (when on-size-changed (on-size-changed e)))
                   :onColumnResized redraw-chips!}
                  opts)]]
         (when export-file-name
           [:div.table-toolbar
            [:button {:on-click #(some-> ^js @grid-api
                                         (.exportDataAsCsv #js {:fileName (export-file-name)}))}
             "Export CSV"]
            toolbar])]))))

;; Column definitions

(def ^:private header-font
  "The font of the tables' headers, which depends on what's installed. nil outside a
  browser."
  (delay
    (when (exists? js/document)
      (let [el (js/document.createElement "div")]
        (set! (.-className el) "ag-theme-balham")
        (.appendChild js/document.body el)
        (let [style (js/getComputedStyle el)
              font (str "600 " (.-fontSize style) " " (.-fontFamily style))]
          (.remove el)
          font)))))

(def ^:private text-width
  "The width in pixels of `text` in a table header. Estimated outside a browser."
  (let [context (delay (.getContext (js/document.createElement "canvas") "2d"))]
    (memoize (fn [text]
               (if-let [font @header-font]
                 (do (set! (.-font ^js @context) font)
                     (.-width (.measureText ^js @context text)))
                 (* 6.5 (count text)))))))

(defn header-width
  "How wide a column has to be for its `header` to fit on one line."
  [header]
  (+ 27 (js/Math.ceil (text-width header)))) ; 24 is the cell's padding

(defn- column-widths
  "ag-grid options for a column that's wide enough for its header if the table has room
  for it, but can be narrowed to `min-width`, with the header on two lines, if not."
  [header min-width]
  {:width (max min-width (header-width header))
   :minWidth min-width
   :wrapHeaderText true
   :autoHeaderHeight true})

(defn- fixed-width
  "Like `column-widths`, for a column that isn't widened to fill the table, since its
  values are always short."
  [header min-width]
  (let [width (max min-width (header-width header))]
    {:width width :minWidth width :suppressSizeToFit true}))

(defn verdict-class
  "The qc-* class (see style.css) for the colour of a verdict. nil if there's none."
  [verdict]
  (when (some? verdict)
    (get {"PASS" "qc-pass" "match" "qc-pass"
          "WARN" "qc-warn" "mixed" "qc-warn"
          "FAIL" "qc-fail" "mismatch" "qc-fail"
          ;; Also a pass in routine-sequence-qc-site
          "PASS_WITH_WARNINGS" "qc-pass"}
         verdict
         "qc-undetermined")))

(def verdict-class-rules
  "cellClassRules colouring run QC and speccheck results, and species check verdicts, via
  the qc-* classes in style.css. Verdicts that aren't a call either way
  (e.g. \"no_hit\") are grey. Cells without a verdict aren't coloured."
  (into {}
        (map (fn [class] [class (fn [^js params] (= class (verdict-class (.-value params))))]))
        ["qc-pass" "qc-warn" "qc-fail" "qc-undetermined"]))

(def ^:private verdict-class-rules-unless-negative
  "`verdict-class-rules`, for verdicts that don't say whether a negative control is good."
  (update-vals verdict-class-rules
               (fn [rule]
                 (fn [^js params]
                   (and (not= "negative" (gobj/getValueByKeys params "data" "control")) (rule params))))))

(defn- scaled-value-getter
  "A valueGetter that multiplies `field` by `scale`, so that sorting and
  filtering use the value that's displayed. Missing values stay missing."
  [field scale]
  (fn [^js params]
    (let [v (gobj/getValueByKeys params "data" field)]
      (when (number? v) (* scale v)))))

(def ^:private verdict-filter
  "Filter options for verdicts. By default, ag-grid looks for the text anywhere in the
  value, so \"match\" would also find \"mismatch\"."
  {:filter "agTextColumnFilter"
   :filterParams {:defaultOption "startsWith"}})

(defn column-def
  "Turn a column (or group of columns) from `threshold-qc.columns` into an
  ag-grid column definition."
  [{:keys [field col-id header doc type decimals scale width columns tooltip-field starts-with? plain-if-negative? group-tooltip?]
    :or {width 100}}]
  (if columns
    {:headerName header
     :children (map column-def columns)}
    (merge (column-widths header width)
           {:field field
            :colId (or col-id field)
            :headerName header
            :headerTooltip doc
            :tooltipField (or tooltip-field field)}
           (when group-tooltip?
             {:tooltipField nil
              :tooltipValueGetter (fn [^js params]
                                    (or (explain/species-group {:species_group (gobj/getValueByKeys params "data" "species_group")})
                                        (.-value params)))})
           (case type
             :id {:width 165
                  :minWidth 165
                  :pinned "left"
                  :filter "agTextColumnFilter"
                  :cellRenderer (id-cell-renderer)}
             :number (cond-> {:type "numericColumn"
                              :filter "agNumberColumnFilter"
                              :tooltipField nil
                              :valueFormatter (fixed decimals)
                              ;; So that exported files only have numbers, not \"<0.01\"
                              :useValueFormatterForExport false}
                       scale (assoc :valueGetter (scaled-value-getter field scale)))
             :verdict (merge (fixed-width header 95)
                             verdict-filter
                             {:cellClassRules (if plain-if-negative?
                                                verdict-class-rules-unless-negative
                                                verdict-class-rules)})
             :alert (merge (fixed-width header 80)
                           {:filter "agTextColumnFilter"
                            :cellClassRules {"qc-fail" (fn [^js params] (some? (.-value params)))}})
             :chips {:filter "agTextColumnFilter"
                     :cellRenderer chips-cell-renderer}
             :project {:filter "agTextColumnFilter"
                       :tooltipField nil
                       :cellRenderer project-cell-renderer}
             :reference {:filter "agTextColumnFilter"
                         :cellRenderer reference-cell-renderer}
             :text (if starts-with? verdict-filter {:filter "agTextColumnFilter"})))))

(defn- show-column
  "ag-grid leaves a column hidden unless it's told otherwise."
  [{:keys [children] :as column-def}]
  (if children
    (assoc column-def :children (map show-column children))
    (assoc column-def :hide false)))

(def column-defs
  "ag-grid column definitions for `columns`, from `threshold-qc.columns`, and for
  `hidden-columns`, which the grid only keeps the filters and sorting of. The same
  columns always give the same JS array: if ag-grid were given a new one each time a
  table is rendered, it would undo any changes to the columns' widths."
  (memoize (fn [columns hidden-columns]
             (clj->js (concat (map #(show-column (column-def %)) columns)
                              (map #(assoc (column-def %) :hide true) hidden-columns))))))

;; Sequencing runs table

(defn local-date
  "The date part of an ISO 8601 timestamp, as written by the collector (in its
  own time zone)."
  [timestamp]
  (when (string? timestamp)
    (first (str/split timestamp #"T"))))

(defn threshold-text
  "Describe the threshold of a checked metric, e.g. \"Must be above 70%\". nil
  if it has none."
  [{:keys [threshold pass_above_or_below]} unit]
  (when (some? threshold)
    (str "Must be " (when pass_above_or_below (str pass_above_or_below " ")) threshold unit)))

(defn run-qc-metric-column-def
  "Runs table column for a metric from `threshold-qc.columns/platforms`.
  The cell is highlighted if the metric failed, and its tooltip shows the
  threshold that was applied to that run."
  [{:keys [metric header doc decimals unit]}]
  (let [metric-field (fn [^js params field]
                       (gobj/getValueByKeys params "data" "qc_metrics" metric field))]
    (merge
     (column-widths header 80)
     {:colId metric
      :headerName header
      :headerTooltip doc
      :type "numericColumn"
      :filter "agNumberColumnFilter"
      :valueGetter #(metric-field % "value")
      :valueFormatter (fixed decimals)
      :tooltipValueGetter #(threshold-text {:threshold (metric-field % "threshold")
                                            :pass_above_or_below (metric-field % "pass_above_or_below")}
                                           unit)
      :cellClassRules {"qc-fail" #(= "FAIL" (metric-field % "pass_fail"))
                       "qc-undetermined" #(= "UNDETERMINED" (metric-field % "pass_fail"))}})))

(defn- make-sequencing-runs-column-defs
  "`metrics` are from `threshold-qc.columns/platform-metrics`."
  [metrics]
  (into
   [{:field "run_id"
     :headerName "Run ID"
     ;; Fits the longest ones, from PromethIONs
     :width 360
     :minWidth 360
     :filter "agTextColumnFilter"
     :cellRenderer (id-cell-renderer :copy-button? true)
     :comparator run-id/compare-run-ids
     :sort "desc"}
    (merge
     (fixed-width "Run QC" 85)
     verdict-filter
     {:field "run_qc_check.overall_qc_pass_fail"
      :headerName "Run QC"
      :headerTooltip "Overall result of the run-level QC check"
      :cellClassRules verdict-class-rules
      :tooltipValueGetter (fn [^js params]
                            (when (nil? (.-value params))
                              "There's no QC check for this run"))})
    (merge
     (column-widths "Sequencer" 90)
     {:field "sequencer_type"
      :headerName "Sequencer"
      :filter "agTextColumnFilter"})
    (link-column "multiqc_link" "MultiQC" "MultiQC")
    (merge
     (column-widths "Libraries" 80)
     {:field "num_libraries"
      :headerName "Libraries"
      :headerTooltip "Number of libraries"
      :type "numericColumn"
      :filter "agNumberColumnFilter"})
    (merge
     (fixed-width "Failed Tasks" 80)
     {:field "num_failed_tasks"
      :headerName "Failed Tasks"
      :headerTooltip "Number of pipeline steps that failed, so their results are missing"
      :type "numericColumn"
      :filter "agNumberColumnFilter"
      :cellClassRules {"qc-fail" (fn [^js params] (pos? (.-value params)))}
      :tooltipValueGetter (fn [^js params]
                            (when (nil? (.-value params))
                              "It isn't known whether any steps failed"))})
    (merge
     (column-widths "Pipeline Version" 85)
     {:field "pipeline_version"
      :headerName "Pipeline Version"
      :headerTooltip "Version of threshold that the run was analyzed with"
      :filter "agTextColumnFilter"})
    (merge
     (column-widths "Collected" 90)
     {:field "timestamp_collected"
      :headerName "Collected"
      :headerTooltip "When the results were added to this site"
      :tooltipField "timestamp_collected"
      :filter "agTextColumnFilter"
      :valueFormatter (fn [^js params] (or (local-date (.-value params)) ""))})]
   (map run-qc-metric-column-def metrics)))

(def sequencing-runs-column-defs
  "Memoized for the same reason as `column-defs`, and to keep the sort order."
  (memoize (comp clj->js make-sequencing-runs-column-defs)))

(defn sequencing-runs-table
  "Sequencing runs table. One run may be selected at a time. `view-name` is used to
  name the exported file.
  Also takes :loading?, :no-rows-message, :on-first-data-rendered,
  :on-size-changed and :toolbar (see `table`)."
  [{:keys [row-data metrics view-name on-selection-changed] :as props}]
  [table (assoc props
                :export-file-name #(str (today-iso-date) "_" view-name "_sequencing_runs.csv"))
   {:columnDefs (sequencing-runs-column-defs metrics)
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -run_id))
    :rowSelection {:mode "singleRow" :checkboxes true}
    :onSelectionChanged on-selection-changed}])

;; Library tables

(def ^:private grid-context
  "What the tables' cells can use, as well as their own data."
  (memoize (fn [on-open-library project-report]
             #js {:openLibrary on-open-library :projectReport project-report})))

(defn- library-filters
  "The :library-ids (a set) that match the grid's filters, and the :col-ids of the
  columns that have one. nil if it has no filters."
  [^js api]
  (when (.isAnyFilterPresent api)
    (let [ids (volatile! (transient #{}))]
      (.forEachNodeAfterFilter api (fn [^js node] (vswap! ids conj! (.-id node))))
      {:library-ids (persistent! @ids)
       :col-ids (vec (js-keys (.getFilterModel api)))})))

(defn library-table
  "A table with a row for each library in the selected run. `columns` are from
  `threshold-qc.columns`, and `view-name` is used to name the exported file.
  Different columns can be given to the same table to change what it shows. The
  filters and sorting of those that are then in `hidden-columns` still apply.
  Also takes :loading?, :no-rows-message, :size-to-fit? and :on-grid-ready (see
  `table`).

  `on-filtered` is called with the table's `library-filters` whenever they, or the
  libraries that match them, may have changed. `on-open-library` is called with the ID
  of a library when its button is clicked. `project-report` gives the URL of a project's
  MultiQC report, or nil. It's called again if an atom that it uses changes. Neither may
  change between renders."
  [{:keys [row-data run-id columns hidden-columns view-name on-filtered on-open-library project-report] :as props}]
  [table (assoc props :export-file-name #(str run-id "_" view-name ".csv"))
   {:columnDefs (column-defs columns hidden-columns)
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -library_id))
    ;; Some views leave out libraries, so rows would slide around when changing tabs.
    :animateRows false
    :context (grid-context on-open-library project-report)
    ;; Also covers a different run being selected: the filters stay, but match
    ;; other libraries.
    :onModelUpdated (fn [^js e] (on-filtered (library-filters (.-api e))))}])

(defn failed-tasks-table
  "A table with a row for each pipeline task that failed in the selected run.
  Takes the same props as `library-table`."
  [{:keys [row-data run-id columns view-name on-open-library] :as props}]
  [table (assoc props :export-file-name #(str run-id "_" view-name ".csv"))
   {:columnDefs (column-defs columns nil)
    :context (grid-context on-open-library nil)
    :rowData row-data}])

(defn tabs
  "A row of tabs, with a `note` after them, and `status` at the far right, if there are
  any (hiccup or strings). `items` are maps with an :id and a :label."
  [{:keys [items selected on-select label note status]}]
  [:div.tabs {:role "group" :aria-label label}
   (for [{:keys [id label]} items]
     ^{:key id}
     [:button.tab {:type "button"
                   :aria-pressed (= id selected)
                   :on-click #(on-select id)}
      label])
   (when note
     [:span.tabs-note {:role "status"} note])
   (when status
     [:span.tabs-status status])])
