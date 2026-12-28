(ns threshold-qc.core
  (:require [clojure.string :as str]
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

(defn failed-tasks-by-library
  "Map of library ID to a description of the tasks that failed for it, e.g.
  \"SHOVILL, BUSCO_BUSCO\". Tasks that aren't for a library are included too,
  under whatever they were for."
  [tasks]
  (update-vals (group-by :tag tasks)
               #(str/join ", " (distinct (map :process %)))))

(defn library-row-data
  "Library QC for the selected run. Empty rather than nil if there's none:
  ag-grid ignores nil row data, and would keep showing the libraries of the
  previously selected run.

  Each library gets a :failed_tasks, describing the tasks that failed for it."
  [db-state]
  (let [failed (failed-tasks-by-library (failed-tasks db-state))]
    (mapv #(assoc % :failed_tasks (get failed (:library_id %)))
          (get-in db-state [:library-qc (:selected-run-id db-state)]))))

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
  with the overview table."
  [db-state table-props]
  (let [views (columns/views (:row-data table-props))
        {:keys [id fit?] :as view :or {fit? true}} (selected-view db-state views)]
    [:div.tabbed-panel
     [c/tabs {:items views
              :selected id
              :on-select select-view!
              :label "Library details"}]
     [:div.tabbed-panel-content
      ;; Keyed, so that each view gets a new table, with its columns sized to
      ;; fit.
      ^{:key id}
      (let [props (assoc table-props
                         :columns (:columns view)
                         :view-name (name id)
                         :size-to-fit? fit?)]
        (if (= id (:id columns/failed-tasks-view))
          [c/failed-tasks-table (assoc props
                                       :row-data (or (failed-tasks db-state) [])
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
                 ;; Fits the run ID, run QC, sequencer and MultiQC columns;
                 ;; widen it to see the rest. Keeps its width when the window is
                 ;; resized.
                 :defaultSize "710px"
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
