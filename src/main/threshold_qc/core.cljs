(ns threshold-qc.core
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [reagent.dom.client :as rdomc]
            [ag-grid-community :as ag-grid-community]
            [threshold-qc.columns :as columns]
            [threshold-qc.components :as c]
            [threshold-qc.loaders :as loaders]
            [threshold-qc.requests :as requests]
            [threshold-qc.state :refer [db]]))

(def title "Threshold QC")

(def app-version "v0.1.0")

;; Event handlers

(defn run-selected
  "selectionChanged handler for the runs table: load library QC for the newly
  selected run. The event also fires when a run is deselected; then there's
  nothing to load, and the library tables are cleared."
  [^js e]
  (let [^js row (first (.getSelectedRows (.-api e)))
        run-id (when row (.-run_id row))]
    (when run-id
      (loaders/load-library-qc run-id))
    (swap! db assoc :selected-run-id run-id)))

(defn restore-run-selection
  "Select the run recorded in the db once the runs grid has rows. The grid
  forgets its selection when it remounts (in development, Reagent remounts
  the whole app on every hot reload), and this keeps the checkbox in step
  with the library tables."
  [^js e]
  (when-let [run-id (:selected-run-id @db)]
    (some-> (.getRowNode (.-api e) run-id) (.setSelected true))))

(defn select-view! [view-id]
  (swap! db assoc :selected-view view-id))

(defn libraries-filtered!
  "Record which libraries match the overview's filters (nil if it has none), so
  that the tables below it only show those."
  [library-ids]
  (when (not= library-ids (:filtered-library-ids @db))
    (swap! db assoc :filtered-library-ids library-ids)))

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

(defn runs-row-data [db-state]
  (->> (:runs db-state)
       (map add-multiqc-link)
       (map index-qc-metrics)
       (map count-failed-tasks)))

(defn failed-tasks
  "The tasks that failed in the selected run. nil if that isn't known."
  [db-state]
  (let [run-id (:selected-run-id db-state)]
    (:failed_tasks (some #(when (= run-id (:run_id %)) %) (:runs db-state)))))

(defn library-row-data
  "Library QC for the selected run. Empty rather than nil if there's none:
  ag-grid ignores nil row data, and would keep showing the libraries of the
  previously selected run.

  Each library gets an :any_failed_tasks flag: \"Yes\", or nil if none are known
  to have failed for it. It also gets the :kraken2_verdict_pct that threshold
  compared with its cutoff: Bracken's estimate if there is one, else kraken2's;
  the top species, in the same way; the names of its :expected_taxa, or their IDs from versions of threshold that
  didn't record the names; and its :assembly_qc_checks, separated by commas."
  [db-state]
  (let [failed? (into #{} (map :tag) (failed-tasks db-state))]
    (mapv #(assoc %
                  :any_failed_tasks (when (failed? (:library_id %)) "Yes")
                  :kraken2_verdict_pct (or (:bracken_expected_pct %) (:kraken2_expected_pct %))
                  :kraken2_or_bracken_top_species (or (:bracken_top_species %) (:kraken2_top_taxon %))
                  :expected_taxa (or (:expected_taxa_names %) (:expected_taxids %))
                  :assembly_qc_checks (some->> (columns/assembly-checks (:speccheck_reasons %)) (str/join ", ")))
          (get-in db-state [:library-qc (:selected-run-id db-state)]))))

(defn matching-libraries
  "The `records` of libraries that match the overview's filters."
  [db-state records]
  (if-let [ids (:filtered-library-ids db-state)]
    (filterv (comp ids :library_id) records)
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
  the overview's filters. Tasks that aren't for a library are always included."
  [db-state records]
  (let [hidden (set/difference (into #{} (map :library_id) records)
                               (into #{} (map :library_id) (matching-libraries db-state records)))]
    (into []
          (comp (remove (comp hidden :tag))
                (map #(assoc % :likely_cause (likely-cause (:exit_status %)))))
          (failed-tasks db-state))))

(defn filter-note
  "Says that the tables below the overview are filtered too. nil if they aren't."
  [db-state records]
  (when (:filtered-library-ids db-state)
    (str "Filtered by the table above: " (count (matching-libraries db-state records)) " of " (count records) " libraries")))

(defn selected-view
  "The one of `views` whose tab is selected. The first, to begin with."
  [db-state views]
  (or (some #(when (= (:id %) (:selected-view db-state)) %) views)
      (first views)))

;; Loading and empty states

(defn runs-no-rows-message [db-state]
  (if (= :error (get-in db-state [:requests loaders/runs-url :status]))
    "Sequencing runs couldn't be loaded (see the message above)"
    "No sequencing runs"))

(defn library-no-rows-message [db-state]
  (let [run-id (:selected-run-id db-state)]
    (cond
      (nil? run-id) "Select a run to see its libraries"
      (= :error (get-in db-state [:requests (loaders/library-qc-url run-id) :status]))
      "Library QC couldn't be loaded (see the message above)"
      :else "No library QC for this run")))

(defn details-no-rows-message
  "For the tables below the overview, which are also empty if nothing matches its
  filters."
  [db-state]
  (if (and (= #{} (:filtered-library-ids db-state)) (seq (library-row-data db-state)))
    "No libraries match the filters above"
    (library-no-rows-message db-state)))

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
;; the body, resizable panels put the runs table on the left, and two tables
;; of the selected run's libraries on the right: an overview, and a choice of
;; more detailed views below it. Each panel has its own error boundary, so a
;; rendering bug in one table leaves the others working.

(defn- detail-panel
  "Tabs, and the library table for the selected one. `table-props` are shared
  with the overview table, whose filters apply here too."
  [db-state {records :row-data :as table-props}]
  (let [views (columns/views records)
        {:keys [id fit?] :as view :or {fit? true}} (selected-view db-state views)]
    [:div.tabbed-panel
     [c/tabs {:items views
              :selected id
              :on-select select-view!
              :label "Library details"
              :note (filter-note db-state records)}]
     [:div.tabbed-panel-content
      ;; Keyed, so that each view gets a new table, with its columns sized to
      ;; fit.
      ^{:key id}
      (let [props (assoc table-props
                         :row-data (matching-libraries db-state records)
                         :no-rows-message (details-no-rows-message db-state)
                         :columns (:columns view)
                         :view-name (name id)
                         :size-to-fit? fit?)]
        (if (= id (:id columns/failed-tasks-view))
          [c/failed-tasks-table (assoc props
                                       :row-data (matching-failed-tasks db-state records)
                                       :loading? false
                                       :no-rows-message (failed-tasks-no-rows-message db-state))]
          [c/library-table props]))]]))

(defn app
  "Root component."
  []
  (let [db-state @db
        table-props {:row-data (library-row-data db-state)
                     :run-id (:selected-run-id db-state)
                     :loading? (library-qc-loading? db-state)
                     :no-rows-message (library-no-rows-message db-state)}]
    [:div.app
     [c/header {:title title :app-version app-version}]
     [c/demo-notice (get-in db-state [:demo :message])]
     [c/error-banner {:errors (requests/errors db-state)
                      :on-dismiss dismiss-error!}]
     [:div.app-body
      [c/panel-group {:orientation "horizontal" :style {:height "100%"}}

       [c/panel {:id "runs"
                 ;; Fits the run ID and run QC columns; widen it to see the
                 ;; rest. Keeps its width when the window is
                 ;; resized.
                 :defaultSize "485px"
                 :minSize "250px"
                 :groupResizeBehavior "preserve-pixel-size"}
        [c/error-boundary
         [c/sequencing-runs-table {:row-data (runs-row-data db-state)
                                   :metric-groups (columns/run-qc-metric-groups (:runs db-state))
                                   :loading? (requests/loading? db-state {:kind :sequencing-runs})
                                   :no-rows-message (runs-no-rows-message db-state)
                                   :on-first-data-rendered restore-run-selection
                                   :on-selection-changed run-selected}]]]

       [c/resize-handle]

       [c/panel {:id "libraries" :minSize "30"}
        [c/panel-group {:orientation "vertical"}
         [c/panel {:id "overview" :defaultSize "50" :minSize "10"}
          [c/error-boundary
           [c/library-table (assoc table-props
                                   :columns columns/overview
                                   :on-filtered libraries-filtered!
                                   :view-name "library_qc")]]]
         [c/resize-handle]
         [c/panel {:id "details" :minSize "10"}
          [c/error-boundary
           [detail-panel db-state table-props]]]]]]]]))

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
