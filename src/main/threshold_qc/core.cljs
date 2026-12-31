(ns threshold-qc.core
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [reagent.dom.client :as rdomc]
            [ag-grid-community :as ag-grid-community]
            [threshold-qc.columns :as columns]
            [threshold-qc.components :as c]
            [threshold-qc.library-view :as library-view]
            [threshold-qc.loaders :as loaders]
            [threshold-qc.requests :as requests]
            [threshold-qc.state :refer [db]]))

(def title "Threshold QC")

(def app-version "v0.1.0")

;; Event handlers

(defn selected-platform
  "The ID of the platform whose tab is selected. The first, to begin with."
  [db-state]
  (or (:selected-platform db-state) (:id (first columns/platforms))))

(defn- show-platform-run
  "Make :selected-run-id, whose libraries are shown, the run that's selected in the
  runs table of the selected platform. nil if there isn't one."
  [db-state]
  (assoc db-state :selected-run-id (get-in db-state [:selected-run-ids (selected-platform db-state)])))

(defn select-run
  "Record that `run-id` was selected in the runs table of `platform`, or that no run is
  selected there if it's nil. Each platform has its own selected run."
  [db-state platform run-id]
  (cond-> (show-platform-run (assoc-in db-state [:selected-run-ids platform] run-id))
    run-id (assoc :runs-expanded? false)))

(defn select-platform [db-state platform]
  (show-platform-run (assoc db-state :selected-platform platform)))

(defn run-selected
  "selectionChanged handler for the runs table of `platform`: load library QC for the
  newly selected run, and collapse the runs table if it was expanded, since it
  covers the libraries. The event also fires when a run is deselected; then there's
  nothing to load, and the libraries table is cleared."
  [platform ^js e]
  (let [^js row (first (.getSelectedRows (.-api e)))
        run-id (when row (.-run_id row))]
    (when run-id
      (loaders/load-library-qc run-id))
    (swap! db select-run platform run-id)))

(defonce ^{:doc "ag-grid API of the libraries table"} libraries-grid (atom nil))

(defonce ^{:doc "ag-grid filter models of the libraries table, by platform"} library-filter-models (atom {}))

(defn select-platform!
  "Each platform has its own filters on the libraries table, as well as its own
  selected run."
  [platform]
  (let [previous (selected-platform @db)]
    (when (not= platform previous)
      (when-let [^js api @libraries-grid]
        (swap! library-filter-models assoc previous (.getFilterModel api))
        (.setFilterModel api (get @library-filter-models platform)))
      (swap! db select-platform platform))))

(defn restore-run-selection
  "Select the run recorded in the db once the runs grid of `platform` has rows. The
  grid forgets its selection when it remounts (in development, Reagent remounts the
  whole app on every hot reload), and this keeps the checkbox in step with the
  libraries table."
  [platform ^js e]
  (when-let [run-id (get-in @db [:selected-run-ids platform])]
    (some-> (.getRowNode (.-api e) run-id) (.setSelected true))))

(defn show-selected-run
  "Keep the selected run in sight when the runs table changes size: it may have been
  far down the list when the table was expanded."
  [^js e]
  (when-let [run-id (:selected-run-id @db)]
    (when-let [^js node (.getRowNode (.-api e) run-id)]
      ;; It has no row index if it doesn't match the table's filters.
      (when (some? (.-rowIndex node))
        ;; Not just at the edge, where the horizontal scrollbar can cover it.
        (.ensureNodeVisible (.-api e) node "middle")))))

(defn expand-runs! [expanded?]
  (swap! db assoc :runs-expanded? expanded?))

(defn select-view! [view-id]
  (swap! db assoc :selected-view view-id))

(defn libraries-filtered!
  "Record the libraries table's filters (see `threshold-qc.components/library-table`)."
  [filters]
  (when (not= filters (:library-filters @db))
    (swap! db assoc :library-filters filters)))

(defn clear-library-filters! []
  (some-> ^js @libraries-grid (.setFilterModel nil)))

(defn- shown-library-ids
  "The IDs of the libraries in the table, as it's filtered and sorted."
  [^js api]
  (let [ids (volatile! [])]
    (.forEachNodeAfterFilterAndSort api (fn [^js node] (vswap! ids conj (.-id node))))
    @ids))

(defn open-library! [library-id]
  (let [ids (some-> @libraries-grid shown-library-ids)]
    (swap! db assoc :library-view {:library-id library-id
                                   :ids (if (some #{library-id} ids) ids [library-id])})))

(defn step-library
  "Show the library that's `n` after the open one (before it, if `n` is negative), if
  there is one."
  [db-state n]
  (let [{:keys [library-id ids]} (:library-view db-state)
        index (first (keep-indexed (fn [i id] (when (= id library-id) i)) ids))]
    (if-let [next-id (when index (get ids (+ index n)))]
      (assoc-in db-state [:library-view :library-id] next-id)
      db-state)))

(defn step-library! [n]
  (swap! db step-library n))

(defn close-library!
  "Close the library view, and leave the table at the library that was shown last."
  []
  (let [library-id (get-in @db [:library-view :library-id])]
    (swap! db dissoc :library-view)
    (when-let [^js api @libraries-grid]
      (when-let [^js node (.getRowNode api library-id)]
        (when (some? (.-rowIndex node))
          (.ensureNodeVisible api node)
          (.flashCells api #js {:rowNodes #js [node]}))))))

(defn dismiss-error! [url]
  (swap! db requests/dismiss url))

;; Row data for tables

(defn add-multiqc-link
  "Not every run has a MultiQC report."
  [{:keys [run_id has_multiqc_report] :as run}]
  (cond-> run
    has_multiqc_report (assoc :multiqc_link (str "data/multiqc/" run_id "_multiqc.html"))))

(defn index-qc-metrics
  "Add :qc_metrics to `run`: its :checked_metrics as a map keyed by metric
  name, e.g. {\"ErrorRate\" {:metric \"ErrorRate\" :value 0.5 ...}}, so that
  the runs table can have a column for each metric."
  [run]
  (assoc run :qc_metrics (into {}
                               (map (juxt :metric identity))
                               (get-in run [:run_qc_check :checked_metrics]))))

(defn count-failed-tasks
  "Add :num_failed_tasks to `run`. It's nil if it isn't known whether any
  failed: older analyses have no record of it."
  [{:keys [failed_tasks] :as run}]
  (assoc run :num_failed_tasks (some-> failed_tasks count)))

(defn runs-row-data [runs]
  (->> runs
       (map add-multiqc-link)
       (map index-qc-metrics)
       (map count-failed-tasks)))

(defn selected-run [db-state]
  (some #(when (= (:selected-run-id db-state) (:run_id %)) %) (:runs db-state)))

(defn- project-report
  "The URL of a project's MultiQC report for the selected run, if there is one."
  [project-id]
  (c/project-report-url (selected-run @db) project-id))

(defn failed-tasks
  "The tasks that failed in the selected run. nil if that isn't known."
  [db-state]
  (:failed_tasks (selected-run db-state)))

(defn library-row-data
  "Library QC for the selected run. Empty rather than nil if there's none:
  ag-grid ignores nil row data, and would keep showing the libraries of the
  previously selected run.

  Each library gets an :any_failed_tasks flag: \"Yes\", or nil if none are known
  to have failed for it. It also gets the names of its :expected_taxa, or their IDs from
  versions of threshold that didn't record the names; the :species_expected_pct that
  decided its species check; and its :assembly_qc_checks, separated by commas."
  [db-state]
  (let [failed? (into #{} (map :tag) (failed-tasks db-state))]
    (mapv #(assoc %
                  :any_failed_tasks (when (failed? (:library_id %)) "Yes")
                  :species_expected_pct (case (:species_id_method %)
                                          "sylph" (:sylph_expected_pct %)
                                          "kraken2" (or (:bracken_expected_pct %) (:kraken2_expected_pct %))
                                          nil)
                  :expected_taxa (or (:expected_taxa_names %) (:expected_taxids %))
                  :assembly_qc_checks (some->> (columns/assembly-checks (:speccheck_reasons %)) (str/join ", ")))
          (get-in db-state [:library-qc (:selected-run-id db-state)]))))

(defn matching-libraries
  "The `records` of libraries that match the libraries table's filters."
  [db-state records]
  (if-let [{:keys [library-ids]} (:library-filters db-state)]
    (filterv (comp library-ids :library_id) records)
    records))

(defn likely-cause
  "What a task's exit status usually means, or nil if it could be anything."
  [exit-status]
  (case exit-status
    (137 247) "Out of memory"
    (140 143) "Out of time, or cancelled"
    (126 127) "Software not found"
    nil))

(defn matching-failed-tasks
  "The selected run's failed tasks, without those of libraries that don't match
  the libraries table's filters. Tasks that aren't for a library are always included."
  [db-state records]
  (let [library? (into #{} (map :library_id) records)
        hidden (set/difference library?
                               (into #{} (map :library_id) (matching-libraries db-state records)))]
    (into []
          (comp (remove (comp hidden :tag))
                (map #(assoc %
                             :likely_cause (likely-cause (:exit_status %))
                             :not_a_library (not (library? (:tag %))))))
          (failed-tasks db-state))))

(defn library-failed-tasks
  "The tasks that failed for a library. nil if that isn't known."
  [db-state library-id]
  (some->> (failed-tasks db-state)
           (filter #(= library-id (:tag %)))
           (mapv #(assoc % :likely_cause (likely-cause (:exit_status %))))))

(defn filter-note
  "Says how the libraries are filtered, since the filters may be on columns that the
  selected view doesn't show. nil if they aren't."
  [db-state views records]
  (when-let [{:keys [col-ids]} (:library-filters db-state)]
    (str (count (matching-libraries db-state records)) " of " (count records)
         " libraries, filtered by " (str/join ", " (map #(columns/column-label views %) col-ids)))))

(defn results-note
  "Says how many of the run's libraries are in a view that only shows those with
  :results. nil if it shows them all."
  [{:keys [results]} shown records]
  (when (< (count shown) (count records))
    (str (count shown) " of " (count records) " libraries have " results)))

(defn selected-view
  "The one of `views` whose tab is selected. The first, to begin with."
  [db-state views]
  (or (some #(when (= (:id %) (:selected-view db-state)) %) views)
      (first views)))

;; Loading and empty states

(defn runs-no-rows-message [db-state platform-label]
  (if (= :error (get-in db-state [:requests loaders/runs-url :status]))
    "Sequencing runs couldn't be loaded (see the message above)"
    (str "No " platform-label " runs")))

(defn library-no-rows-message
  "`view` is the selected one, and `records` are for all of the run's libraries."
  [db-state view records]
  (let [run-id (:selected-run-id db-state)]
    (cond
      (nil? run-id) "Select a run to see its libraries"
      (= :error (get-in db-state [:requests (loaders/library-qc-url run-id) :status]))
      "Library QC couldn't be loaded (see the message above)"
      (seq records) (str "No libraries in this run have " (:results view))
      :else "No library QC for this run")))

(defn failed-tasks-no-rows-message [db-state]
  (cond
    (nil? (:selected-run-id db-state)) "Select a run to see its failed tasks"
    (nil? (failed-tasks db-state)) "It isn't known whether any tasks failed in this run"
    :else "No failed tasks"))

(defn library-qc-loading?
  "True while the selected run's library QC is being loaded."
  [db-state]
  (when-let [run-id (:selected-run-id db-state)]
    (requests/loading? db-state {:kind :library-qc :run-id run-id})))

;; Layout
;;
;; The page is a flex column (.app in style.css): the header and any
;; notices take the height they need and .app-body fills the rest. Inside
;; the body are two tables in a column of resizable panels: the sequencing runs,
;; with tabs for the platforms, and the selected run's libraries, with tabs to
;; choose what's shown about them.
;; The runs table is short, and can be expanded over the top of the other, which
;; stays as it is underneath. Each panel has its own error boundary, so a
;; rendering bug in one table leaves the other working.

(defn- runs-panel
  "Tabs for the sequencing platforms, and a table of the runs of the selected one. The
  other's table is only hidden, so that its filters, sorting and selected run are
  kept."
  [db-state]
  (let [runs-by-platform (group-by columns/run-platform (:runs db-state))
        loading? (requests/loading? db-state {:kind :sequencing-runs})
        selected (selected-platform db-state)]
    [:div.tabbed-panel
     [c/tabs {:items (for [{:keys [id label]} columns/platforms]
                       {:id id :label (str label " (" (count (runs-by-platform id)) ")")})
              :selected selected
              :on-select select-platform!
              :label "Sequencing platform"}]
     (for [{:keys [id label] :as platform} columns/platforms
           :let [runs (runs-by-platform id)]]
       ^{:key id}
       [:div.tabbed-panel-content {:style (when (not= id selected) {:display "none"})}
        [c/sequencing-runs-table {:row-data (runs-row-data runs)
                                  :metrics (columns/platform-metrics platform runs)
                                  :view-name (name id)
                                  :loading? loading?
                                  :no-rows-message (runs-no-rows-message db-state label)
                                  :on-first-data-rendered #(restore-run-selection id %)
                                  :on-size-changed show-selected-run
                                  :on-selection-changed #(run-selected id %)
                                  :toolbar [c/expand-button {:expanded? (:runs-expanded? db-state)
                                                             :on-toggle expand-runs!
                                                             :label "sequencing runs"}]}]])]))

(defn- libraries-panel
  "Tabs, and the table for the selected one. All but the \"Failed Tasks\" tab show
  different columns of the same table, so that its filters, sorting and scroll
  position are kept. It's only hidden while \"Failed Tasks\" is selected, for the
  same reason."
  [_props]
  (let [last-records (atom nil)]
    (fn [{:keys [db-state records]}]
      ;; While a run is loading, keep the columns that the last one had, so that
      ;; filters on them aren't lost.
      (when (seq records) (reset! last-records records))
      (let [views (columns/views @last-records)
            {selected :id} (selected-view db-state views)
            failed-tasks? (= selected (:id columns/failed-tasks-view))
            {:keys [id columns fit?] :or {fit? true} :as view} (if failed-tasks?
                                                                 (first views)
                                                                 (selected-view db-state views))
            shown (columns/libraries-in-view view records)
            run-id (:selected-run-id db-state)]
        [:div.tabbed-panel
         [c/tabs {:items views
                  :selected selected
                  :on-select select-view!
                  :label "Library details"
                  :note (if-let [note (filter-note db-state views shown)]
                          [:<> [:span.tabs-note-text {:title note} note] [:button {:type "button" :on-click clear-library-filters!} "Clear filters"]]
                          (when-let [note (results-note view shown records)]
                            [:span.tabs-note-text {:title note} note]))
                  ;; The run may have been scrolled out of sight in the table above.
                  :status (when run-id
                            (str "Current Run: " run-id))}]
         [:div.tabbed-panel-content {:style (when failed-tasks? {:display "none"})}
          [c/library-table {:row-data shown
                            :run-id run-id
                            :loading? (library-qc-loading? db-state)
                            :no-rows-message (library-no-rows-message db-state view records)
                            :columns columns
                            :hidden-columns (columns/other-columns views id)
                            :view-name (if (= id :overview) "library_qc" (name id))
                            :size-to-fit? fit?
                            :on-grid-ready #(reset! libraries-grid %)
                            :on-filtered libraries-filtered!
                            :on-open-library open-library!
                            :project-report project-report}]]
         (when failed-tasks?
           [:div.tabbed-panel-content
            [c/failed-tasks-table {:row-data (matching-failed-tasks db-state records)
                                   :run-id run-id
                                   :no-rows-message (failed-tasks-no-rows-message db-state)
                                   :columns (:columns columns/failed-tasks-view)
                                   :view-name (name selected)
                                   :on-open-library open-library!}]])]))))

(defn- open-library-view
  "The dialog for the library that was opened. nil if none is."
  [db-state records]
  (let [{:keys [library-id ids]} (:library-view db-state)
        run (selected-run db-state)]
    (when-let [record (some #(when (= library-id (:library_id %)) %) records)]
      [library-view/library-view {:record record
                                  :records records
                                  :run run
                                  :platform (some #(when (= (columns/run-platform run) (:id %)) %) columns/platforms)
                                  :failed-tasks (library-failed-tasks db-state library-id)
                                  :ids ids
                                  :filtered? (some? (:library-filters db-state))
                                  :site (str title " " app-version)
                                  :demo-message (get-in db-state [:demo :message])
                                  :on-step step-library!
                                  :on-close close-library!}])))

(defn app
  "Root component."
  []
  (let [db-state @db
        records (library-row-data db-state)]
    [:div.app
     [c/header {:title title :app-version app-version}]
     [c/demo-notice (get-in db-state [:demo :message])]
     [c/error-banner {:errors (requests/errors db-state)
                      :on-dismiss dismiss-error!}]
     [:div.app-body
      [c/panel-group {:orientation "vertical" :style {:height "100%"}}

       [c/panel {:id "runs"
                 ;; Shows about four runs. Keeps its height when the window
                 ;; is resized.
                 :defaultSize "235px"
                 :minSize "150px"
                 :groupResizeBehavior "preserve-pixel-size"}
        [c/drawer {:expanded? (:runs-expanded? db-state)
                   :on-toggle expand-runs!}
         [c/error-boundary
          [runs-panel db-state]]]]

       [c/resize-handle]

       [c/panel {:id "libraries" :minSize "20"}
        [c/error-boundary
         [libraries-panel {:db-state db-state
                           :records records}]]]]]
     [c/error-boundary
      [open-library-view db-state records]]]))

;; Startup

(defonce root
  (when (exists? js/document)
    (rdomc/create-root (.getElementById js/document "app"))))

(defn render
  "Render the app into the root app div."
  []
  (rdomc/render root [app]))

(defn ^:dev/after-load re-render
  "Hot-reload hook called by shadow-cljs after code changes.
  Re-renders from root so that new component definitions take effect.
  State is preserved because it lives in the `defonce` app state db atom."
  []
  (render))

(defn ^:export init!
  "Exported entry point called by shadow-cljs on page load."
  []
  (.registerModules ag-grid-community/ModuleRegistry #js [ag-grid-community/AllCommunityModule])
  (loaders/load-demo-notice)
  (loaders/load-sequencing-runs)
  (render))
