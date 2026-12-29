(ns threshold-qc.components
  "Presentational UI components. Components here take the data and event
  handlers they need as arguments; app state and data loading live in
  `threshold-qc.core` and `threshold-qc.loaders`."
  (:require [clojure.string :as str]
            [goog.object :as gobj]
            [reagent.core :as r]
            [ag-grid-react :refer [AgGridReact]]
            [react-resizable-panels :refer [Group Panel Separator]]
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
  [{:keys [value copy-button?]}]
  (let [text-el (atom nil)
        select! #(some-> @text-el select-contents!)]
    [:span.id-cell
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
  hovered."
  [& {:keys [copy-button?]}]
  (fn [^js params]
    (r/as-element [id-cell {:value (.-value params)
                            :copy-button? copy-button?}])))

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
  full."
  [decimals]
  (fn [^js params]
    (let [v (.-value params)]
      (cond
        (not (number? v)) ""
        (nil? decimals) (str v)
        :else (.toFixed v decimals)))))

(defn link-column
  "Column def for a column of links."
  [field header-name text]
  {:field field
   :headerName header-name
   :cellRenderer (link-cell-renderer text)
   :width 90
   :minWidth 90
   :sortable false
   :filter false
   :floatingFilter false})

;; Tables

(def default-col-def
  ;; :minWidth stops sizeColumnsToFit squeezing headers into unreadable
  ;; stubs in a narrow table; it scrolls sideways instead.
  {:minWidth 100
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
  event once rows appear. Columns are fitted to the table's width unless
  `size-to-fit?` is false."
  [_props _opts]
  (let [grid-api (atom nil)
        container (atom nil)
        ;; ag-grid doesn't redraw a no-rows overlay that's already showing
        ;; when overlayNoRowsTemplate changes, so the message would go stale
        ;; (e.g. after a run is deselected). This overlay component reads
        ;; the message from a ratom instead, so it updates in place.
        message (r/atom nil)
        no-rows-overlay (r/reactify-component (fn [] [:span @message]))]
    (fn [{:keys [loading? no-rows-message on-first-data-rendered export-file-name size-to-fit?]
          :or {size-to-fit? true}}
         opts]
      (reset! message (or no-rows-message "No rows"))
      (let [fit! (fn [^js e] (when (and size-to-fit? @container)
                             (.sizeColumnsToFit (.-api e) (width-beside-scrollbar @container))))]
        [:div.table-panel
         [:div.ag-theme-balham.table-grid {:ref #(reset! container %)}
          [ag-grid-react
           (merge {:loading (boolean loading?)
                   :noRowsOverlayComponent no-rows-overlay
                   :defaultColDef default-col-def
                   :theme "legacy"
                   :pagination false
                   ;; So that there's always a scrollbar for `width-beside-scrollbar`
                   ;; to measure, even before there are any rows.
                   :alwaysShowVerticalScroll true
                   :enableCellTextSelection true
                   :enableBrowserTooltips true
                   :onGridReady (fn [^js e] (reset! grid-api (.-api e)))
                   :onFirstDataRendered (fn [^js e]
                                          (fit! e)
                                          (when on-first-data-rendered (on-first-data-rendered e)))
                   :onGridSizeChanged fit!
                   :onColumnResized redraw-chips!}
                  opts)]]
         (when export-file-name
           [:div.table-toolbar
            [:button {:on-click #(some-> ^js @grid-api
                                         (.exportDataAsCsv #js {:fileName (export-file-name)}))}
             "Export CSV"]])]))))

;; Column definitions

(def verdict-class-rules
  "cellClassRules colouring run QC and speccheck results, and species check verdicts, via
  the qc-* classes in style.css. Verdicts that aren't a call either way
  (e.g. \"no_hit\") are grey. Cells without a verdict aren't coloured."
  (let [classes {"PASS" "qc-pass" "match" "qc-pass"
                 "WARN" "qc-warn"
                 "FAIL" "qc-fail" "mismatch" "qc-fail"
                 ;; Also a pass in routine-sequence-qc-site
                 "PASS_WITH_WARNINGS" "qc-pass"}
        class-of (fn [^js params]
                   (when-some [v (.-value params)]
                     (get classes v "qc-undetermined")))]
    (into {}
          (map (fn [class] [class #(= class (class-of %))]))
          ["qc-pass" "qc-warn" "qc-fail" "qc-undetermined"])))

(defn- scaled-value-getter
  "A valueGetter that multiplies `field` by `scale`, so that sorting and
  filtering use the value that's displayed. Missing values stay missing."
  [field scale]
  (fn [^js params]
    (let [v (gobj/getValueByKeys params "data" field)]
      (when (number? v) (* scale v)))))

(defn column-def
  "Turn a column (or group of columns) from `threshold-qc.columns` into an
  ag-grid column definition."
  [{:keys [field header doc type decimals scale width columns tooltip-field]
    :or {width 100}}]
  (if columns
    {:headerName header
     :children (map column-def columns)}
    (merge {:field field
            :headerName header
            :headerTooltip doc
            ;; Fitting the columns to the table may widen them, but not make
            ;; them too narrow to read.
            :width width
            :minWidth width
            :wrapHeaderText true
            :autoHeaderHeight true
            :tooltipField (or tooltip-field field)}
           (case type
             :id {:width 150
                  :minWidth 150
                  :pinned "left"
                  :filter "agTextColumnFilter"
                  :cellRenderer (id-cell-renderer)}
             :number (cond-> {:type "numericColumn"
                              :filter "agNumberColumnFilter"
                              :tooltipField nil
                              :valueFormatter (fixed decimals)}
                       scale (assoc :valueGetter (scaled-value-getter field scale)))
             :verdict {:filter "agTextColumnFilter"
                       :cellClassRules verdict-class-rules}
             :alert {:filter "agTextColumnFilter"
                     :cellClassRules {"qc-fail" (fn [^js params] (some? (.-value params)))}}
             :chips {:filter "agTextColumnFilter"
                     :cellRenderer chips-cell-renderer}
             :reference {:filter "agTextColumnFilter"
                         :cellRenderer reference-cell-renderer}
             :text {:filter "agTextColumnFilter"}))))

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
  "Runs table column for a metric from `threshold-qc.columns/run-qc-metrics`.
  The cell is highlighted if the metric failed, and its tooltip shows the
  threshold that was applied to that run."
  [{:keys [metric header doc decimals unit]}]
  (let [metric-field (fn [^js params field]
                       (gobj/getValueByKeys params "data" "qc_metrics" metric field))]
    {:colId metric
     :headerName header
     :headerTooltip doc
     :width 115
     :wrapHeaderText true
     :autoHeaderHeight true
     :type "numericColumn"
     :filter "agNumberColumnFilter"
     :valueGetter #(metric-field % "value")
     :valueFormatter (fixed decimals)
     :tooltipValueGetter #(threshold-text {:threshold (metric-field % "threshold")
                                           :pass_above_or_below (metric-field % "pass_above_or_below")}
                                          unit)
     :cellClassRules {"qc-fail" #(= "FAIL" (metric-field % "pass_fail"))
                      "qc-undetermined" #(= "UNDETERMINED" (metric-field % "pass_fail"))}}))

(defn sequencing-runs-column-defs
  "`metric-groups` are from `threshold-qc.columns/run-qc-metric-groups`."
  [metric-groups]
  (into
    [{:field "run_id"
      :headerName "Run ID"
      :width 330
      :filter "agTextColumnFilter"
      :cellRenderer (id-cell-renderer :copy-button? true)
      :comparator run-id/compare-run-ids
      :sort "desc"}
     {:field "run_qc_check.overall_qc_pass_fail"
      :headerName "Run QC"
      :headerTooltip "Overall result of the run-level QC check"
      :width 85
      :minWidth 85
      :filter "agTextColumnFilter"
      :cellClassRules verdict-class-rules
      :tooltipValueGetter (fn [^js params]
                            (when (nil? (.-value params))
                              "There's no QC check for this run"))}
     {:field "sequencer_type"
      :headerName "Sequencer"
      :width 105
      :filter "agTextColumnFilter"}
     (link-column "multiqc_link" "MultiQC" "MultiQC")
     {:field "num_libraries"
      :headerName "Libraries"
      :headerTooltip "Number of libraries"
      :width 100
      :type "numericColumn"
      :filter "agNumberColumnFilter"}
     {:field "num_failed_tasks"
      :headerName "Failed Tasks"
      :headerTooltip "Number of pipeline steps that failed, so their results are missing"
      :width 100
      :type "numericColumn"
      :filter "agNumberColumnFilter"
      :cellClassRules {"qc-fail" (fn [^js params] (pos? (.-value params)))}
      :tooltipValueGetter (fn [^js params]
                            (when (nil? (.-value params))
                              "It isn't known whether any steps failed"))}
     {:field "pipeline_version"
      :headerName "Pipeline Version"
      :headerTooltip "Version of threshold that the run was analyzed with"
      :width 130
      :filter "agTextColumnFilter"}
     {:field "timestamp_collected"
      :headerName "Collected"
      :headerTooltip "When the results were added to this site"
      :tooltipField "timestamp_collected"
      :width 120
      :filter "agTextColumnFilter"
      :valueFormatter (fn [^js params] (or (local-date (.-value params)) ""))}]
    (for [{:keys [header metrics]} metric-groups]
      {:headerName header
       :children (map run-qc-metric-column-def metrics)})))

(defn sequencing-runs-table
  "Sequencing runs table. One run may be selected at a time.
  Also takes :loading?, :no-rows-message and :on-first-data-rendered
  (see `table`).

  Columns keep their own widths rather than being fitted to the panel, so
  widening the panel reveals more of them."
  [{:keys [row-data metric-groups on-selection-changed] :as props}]
  [table (assoc props
                :size-to-fit? false
                :export-file-name #(str (today-iso-date) "_sequencing_runs.csv"))
   {:columnDefs (sequencing-runs-column-defs metric-groups)
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -run_id))
    :rowSelection {:mode "singleRow" :checkboxes true}
    :onSelectionChanged on-selection-changed}])

;; Library tables

(defn- filtered-library-ids
  "The set of IDs of the libraries that match the grid's filters, or nil if it has none."
  [^js api]
  (when (.isAnyFilterPresent api)
    (let [ids (volatile! (transient #{}))]
      (.forEachNodeAfterFilter api (fn [^js node] (vswap! ids conj! (.-id node))))
      (persistent! @ids))))

(defn library-table
  "A table with a row for each library in the selected run. `columns` are from
  `threshold-qc.columns`, and `view-name` is used to name the exported file.
  Also takes :loading?, :no-rows-message and :size-to-fit? (see `table`).

  `on-filtered`, if given, is called with the set of library IDs that match the
  table's filters, or nil if it has none, whenever that may have changed."
  [{:keys [row-data run-id columns view-name on-filtered] :as props}]
  [table (assoc props :export-file-name #(str run-id "_" view-name ".csv"))
   (cond-> {:columnDefs (map column-def columns)
            :rowData row-data
            :getRowId (fn [^js params] (.. params -data -library_id))}
     ;; Also covers a different run being selected: the filters stay, but match
     ;; other libraries.
     on-filtered (assoc :onModelUpdated (fn [^js e] (on-filtered (filtered-library-ids (.-api e))))))])

(defn failed-tasks-table
  "A table with a row for each pipeline task that failed in the selected run.
  Takes the same props as `library-table`."
  [{:keys [row-data run-id columns view-name] :as props}]
  [table (assoc props :export-file-name #(str run-id "_" view-name ".csv"))
   {:columnDefs (map column-def columns)
    :rowData row-data}])

(defn tabs
  "A row of tabs, with a `note` after them if there is one. `items` are maps with
  an :id and a :label."
  [{:keys [items selected on-select label note]}]
  [:div.tabs {:role "group" :aria-label label}
   (for [{:keys [id label]} items]
     ^{:key id}
     [:button.tab {:type "button"
                   :aria-pressed (= id selected)
                   :on-click #(on-select id)}
      label])
   (when note
     [:span.tabs-note {:role "status"} note])])
