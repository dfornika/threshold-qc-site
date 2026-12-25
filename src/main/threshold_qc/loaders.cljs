(ns threshold-qc.loaders
  "Loading the data files written by threshold-qc-collector.

  Every load goes through `requests/fetch-json!`, which records progress and
  failures under :requests in the db (see threshold-qc.requests), and
  only stores a file if it has the expected shape. Checking the HTTP status
  alone isn't enough: a dev server (or a misconfigured web server) may
  answer a request for a missing file with index.html and a 200 status."
  (:require [threshold-qc.requests :as requests]
            [threshold-qc.state :refer [db]]))

(def runs-url "data/sequencing_runs.json")

(defn records?
  "True if `x` is a sequence of maps, the shape of every QC data file."
  [x]
  (and (sequential? x) (every? map? x)))

(defn sequencing-runs?
  [x]
  (and (records? x) (every? :run_id x)))

(defn load-sequencing-runs
  "Load the list of sequencing runs and store it in the db."
  []
  (requests/fetch-json! db runs-url
                        {:label "Sequencing runs"
                         :valid? sequencing-runs?
                         :tags {:kind :sequencing-runs}
                         :on-success #(swap! db assoc :runs %)}))

(defn library-qc?
  [x]
  (and (records? x) (every? :library_id x)))

(defn library-qc-url [run-id]
  (str "data/library-qc/" run-id "_library_qc.json"))

(defn load-library-qc
  "Load library QC for a run and store it in the db."
  [run-id]
  (requests/fetch-json! db (library-qc-url run-id)
                        {:label (str "Library QC for " run-id)
                         :valid? library-qc?
                         :tags {:kind :library-qc :run-id run-id}
                         :on-success #(swap! db assoc-in [:library-qc run-id] %)}))

(defn load-demo-notice
  "Load the notice that marks a demo deployment (written by
  scripts/generate-demo-data.py). A real deployment has no such file, so a
  missing file isn't an error."
  []
  (requests/fetch-json! db "data/demo.json"
                        {:label "Demo notice"
                         :valid? map?
                         :optional? true
                         :on-success #(swap! db assoc :demo %)}))
