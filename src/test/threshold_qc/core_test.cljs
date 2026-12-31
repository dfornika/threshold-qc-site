(ns threshold-qc.core-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [threshold-qc.components :as c]
            [threshold-qc.core :as core]
            [threshold-qc.library-view :as library-view]
            [threshold-qc.loaders :as loaders]))

(deftest runs-row-data-test
  (let [[with-report without] (core/runs-row-data [{:run_id "R1" :has_multiqc_report true}
                                                   {:run_id "R2" :has_multiqc_report false}])]
    (is (= "data/multiqc/R1_multiqc.html" (:multiqc_link with-report)))
    (is (nil? (:multiqc_link without)))))

(deftest project-report-url-test
  (let [run {:run_id "R1" :multiqc_project_ids ["a.b" "c"]}]
    (is (= "data/multiqc/R1/a.b_multiqc.html" (c/project-report-url run "a.b")))
    (is (nil? (c/project-report-url run "d")))
    (is (nil? (c/project-report-url run nil)))
    (testing "collected before there were any"
      (is (nil? (c/project-report-url {:run_id "R1"} "c"))))))

(deftest index-qc-metrics-test
  (let [check {:metric "ErrorRate" :value 0.5}]
    (is (= {"ErrorRate" check}
           (:qc_metrics (core/index-qc-metrics {:run_qc_check {:checked_metrics [check]}}))))
    (is (= {} (:qc_metrics (core/index-qc-metrics {:run_qc_check nil}))))))

(deftest threshold-text-test
  (is (= "Must be below 2%" (c/threshold-text {:threshold 2 :pass_above_or_below "below"} "%")))
  (is (nil? (c/threshold-text {} "%"))))

(deftest library-row-data-test
  (let [db-state {:selected-run-id "R1" :library-qc {"R1" [{:library_id "L1"}]}}]
    (is (= [{:library_id "L1" :any_failed_tasks nil :species_expected_pct nil :expected_taxa nil :assembly_qc_checks nil}]
           (core/library-row-data db-state)))
    (testing "expected taxa are shown by ID if the pipeline didn't record their names"
      (is (= ["Mycobacteriaceae" "1762"]
             (map :expected_taxa
                  (core/library-row-data
                   (assoc-in db-state [:library-qc "R1"]
                             [{:library_id "L1" :expected_taxids "1762" :expected_taxa_names "Mycobacteriaceae"}
                              {:library_id "L2" :expected_taxids "1762"}]))))))
    (testing "the percentage that decided the species check is from the tool that decided it"
      (is (= [98 46.02 43.94 0 nil]
             (map :species_expected_pct
                  (core/library-row-data
                   (assoc-in db-state [:library-qc "R1"]
                             [{:species_id_method "sylph" :sylph_expected_pct 98 :bracken_expected_pct 46.02}
                              {:species_id_method "kraken2" :sylph_expected_pct 98 :kraken2_expected_pct 43.94 :bracken_expected_pct 46.02}
                              {:species_id_method "kraken2" :kraken2_expected_pct 43.94 :bracken_expected_pct nil}
                              {:species_id_method "kraken2" :kraken2_expected_pct 0.5 :bracken_expected_pct 0}
                              {:species_id_method "none" :sylph_expected_pct 98}]))))))
    (testing "empty, not nil, if there's no data"
      (is (= [] (core/library-row-data (dissoc db-state :selected-run-id))))
      (is (= [] (core/library-row-data (assoc db-state :selected-run-id "R2")))))))

(deftest failed-tasks-test
  (let [tasks [{:process "SHOVILL" :tag "L1"}
               {:process "CHECKM2_PREDICT" :tag "L1"}
               {:process "CHECKM2_PREDICT" :tag "L1"}
               {:process "FETCH_REFERENCE_GENOME" :tag "GCF_1.1"}
               {:process "MULTIQC" :tag nil}]
        db-state {:runs [{:run_id "R1" :failed_tasks tasks}
                         {:run_id "R2" :failed_tasks []}
                         {:run_id "R3"}]
                  :library-qc {"R1" [{:library_id "L1"} {:library_id "L2"}]}}
        select #(assoc db-state :selected-run-id %)]
    (testing "none and unknown aren't the same"
      (is (= [5 0 nil] (map :num_failed_tasks (core/runs-row-data (:runs db-state)))))
      (is (= "No failed tasks" (core/failed-tasks-no-rows-message (select "R2"))))
      (is (re-find #"isn't known" (core/failed-tasks-no-rows-message (select "R3")))))
    (testing "only the libraries that tasks failed for are flagged"
      (is (= ["Yes" nil] (map :any_failed_tasks (core/library-row-data (select "R1"))))))
    (is (= tasks (core/failed-tasks (select "R1"))))))

(deftest matching-libraries-test
  (let [records [{:library_id "L1"} {:library_id "L2"}]
        db-state {:selected-run-id "R1"
                  :library-qc {"R1" records}
                  :runs [{:run_id "R1" :failed_tasks [{:tag "L1"} {:tag "L2"} {:tag "GCF_1.1"}]}]}
        views [{:id :a :columns [{:field "n50" :header "N50"}]}]
        filtered #(assoc db-state :library-filters {:library-ids % :col-ids ["n50"]})]
    (testing "everything is shown if there are no filters"
      (is (= records (core/matching-libraries db-state records)))
      (is (= 3 (count (core/matching-failed-tasks db-state records))))
      (is (nil? (core/filter-note db-state views records))))
    (testing "only libraries that match, and tasks that aren't for a library"
      (is (= [{:library_id "L2"}] (core/matching-libraries (filtered #{"L2"}) records)))
      (is (= ["L2" "GCF_1.1"] (map :tag (core/matching-failed-tasks (filtered #{"L2"}) records))))
      (is (= "1 of 2 libraries, filtered by N50" (core/filter-note (filtered #{"L2"}) views records))))
    (testing "nothing matches"
      (is (= [] (core/matching-libraries (filtered #{}) records))))))

(deftest select-run-test
  (let [selected (-> {:runs-expanded? true}
                     (core/select-run :illumina "I1"))]
    (is (= "I1" (:selected-run-id selected)))
    (is (false? (:runs-expanded? selected)))
    (testing "deselecting it"
      (is (nil? (:selected-run-id (core/select-run selected :illumina nil)))))
    (testing "each platform has its own selected run"
      (let [nanopore (core/select-platform selected :nanopore)]
        (is (nil? (:selected-run-id nanopore)))
        (is (= "N1" (:selected-run-id (core/select-run nanopore :nanopore "N1"))))
        (is (= "I1" (-> (core/select-run nanopore :nanopore "N1")
                        (core/select-platform :illumina)
                        :selected-run-id)))))))

(deftest step-library-test
  (let [step #(get-in (core/step-library {:library-view {:library-id %1 :ids ["A" "B" "C"]}} %2) [:library-view :library-id])]
    (is (= ["B" "A" "A" "C"] [(step "A" 1) (step "B" -1) (step "A" -1) (step "C" 1)])))
  (is (= {} (core/step-library {} 1))))

(deftest library-failed-tasks-test
  (let [db-state {:selected-run-id "R1" :runs [{:run_id "R1" :failed_tasks [{:tag "L1" :exit_status 137} {:tag "L2"}]} {:run_id "R2"}]}]
    (is (= ["Out of memory"] (map :likely_cause (core/library-failed-tasks db-state "L1"))))
    (is (= [] (core/library-failed-tasks db-state "L3")))
    (is (nil? (core/library-failed-tasks (assoc db-state :selected-run-id "R2") "L1")))))

(deftest results-note-test
  (is (= "1 of 2 libraries have assembly results" (core/results-note {:results "assembly results"} [{}] [{} {}])))
  (is (nil? (core/results-note {:results "assembly results"} [{} {}] [{} {}]))))

(deftest selected-view-test
  (let [views [{:id :a} {:id :b}]]
    (is (= {:id :b} (core/selected-view {:selected-view :b} views)))
    (is (= {:id :a} (core/selected-view {} views)))))

(deftest messages-test
  (is (= "Select a run to see its libraries" (core/library-no-rows-message {} {} [])))
  (is (= "No library QC for this run" (core/library-no-rows-message {:selected-run-id "R1"} {} [])))
  (is (= "No libraries in this run have assembly results"
         (core/library-no-rows-message {:selected-run-id "R1"} {:results "assembly results"} [{:library_id "L1"}])))
  (is (re-find #"couldn't be loaded"
               (core/library-no-rows-message {:selected-run-id "R1"
                                              :requests {(loaders/library-qc-url "R1") {:status :error}}}
                                             {} [])))
  (is (= "No Nanopore runs" (core/runs-no-rows-message {} "Nanopore")))
  (is (re-find #"couldn't be loaded"
               (core/runs-no-rows-message {:requests {loaders/runs-url {:status :error}}} "Nanopore"))))

(deftest loaders-validation-test
  (is (loaders/sequencing-runs? [{:run_id "R1"}]))
  (is (not (loaders/sequencing-runs? "<!DOCTYPE html>")))
  (is (not (loaders/sequencing-runs? [{:other 1}])))
  (is (loaders/library-qc? [{:library_id "L1"}]))
  (is (not (loaders/library-qc? [{:sample "L1"}]))))

(deftest verdict-class-rules-test
  (let [classes (fn [value]
                  (set (for [[class pred] c/verdict-class-rules
                             :when (pred #js {:value value})]
                         class)))]
    (is (= #{"qc-pass"} (classes "PASS") (classes "match")))
    (is (= #{"qc-warn"} (classes "WARN") (classes "mixed")))
    (is (= #{"qc-fail"} (classes "FAIL") (classes "mismatch")))
    (is (= #{"qc-undetermined"} (classes "no_hit") (classes "something_new")))
    (is (= #{} (classes nil)))))

(deftest column-def-test
  (testing "scaled numbers"
    (let [{:keys [valueGetter valueFormatter]} (c/column-def {:field "f" :type :number :scale 100 :decimals 1})
          value #(valueGetter #js {:data (clj->js %)})]
      (is (= 50 (value {:f 0.5})))
      (is (= 0 (value {:f 0})))
      (is (nil? (value {:f nil})))
      (is (= "50.0" (valueFormatter #js {:value 50})))
      (is (= "" (valueFormatter #js {:value nil})))
      (is (= "0.0" (valueFormatter #js {:value 0})))
      (is (= "<0.1" (valueFormatter #js {:value 0.04})))))
  (testing "some verdicts aren't coloured for negative controls"
    (let [coloured? (fn [column control]
                      (let [rules (:cellClassRules (c/column-def (merge {:field "f" :header "F" :type :verdict} column)))]
                        (boolean ((get rules "qc-pass") #js {:value "match" :data #js {:control control}}))))]
      (is (= [true false true] [(coloured? {:plain-if-negative? true} nil)
                                (coloured? {:plain-if-negative? true} "negative")
                                (coloured? {} "negative")]))))
  (testing "groups"
    (is (= ["a" "b"] (map :field (:children (c/column-def {:header "G"
                                                           :columns [{:field "a" :type :text}
                                                                     {:field "b" :type :number}]})))))))

(deftest ncbi-genome-url-test
  (is (= "https://www.ncbi.nlm.nih.gov/datasets/genome/GCF_000195955.2/" (c/ncbi-genome-url "GCF_000195955.2")))
  (is (nil? (c/ncbi-genome-url "in_house_reference")))
  (is (nil? (c/ncbi-genome-url nil))))

(deftest chips-that-fit-test
  (let [labels ["Completeness" "Contigs" "N50" "Genome Size"]]
    (is (= 4 (c/chips-that-fit labels 1000)))
    (is (= 2 (c/chips-that-fit labels 220)))
    (testing "there's always at least one"
      (is (= 1 (c/chips-that-fit labels 30))))))

(deftest likely-cause-test
  (is (= "Out of memory" (core/likely-cause 137)))
  (is (nil? (core/likely-cause 1)))
  (is (nil? (core/likely-cause nil))))

(deftest local-date-test
  (is (= "2026-12-24" (c/local-date "2026-12-24T23:30:00-08:00")))
  (is (nil? (c/local-date nil))))

(deftest print-file-name-test
  (is (= "R1-L1" (library-view/print-file-name "R1" "L1"))))

(deftest compared-libraries-test
  (let [library (fn [id sample-type project] {:library_id id :sample_type sample-type :project_id project})
        records [(library "A" "isolate" "p") (library "B" "isolate" "p") (library "C" "isolate" "q") (library "D" "metagenomic" "p")]
        ids #(map :library_id (library-view/compared-libraries (first records) records %))]
    (is (= ["B"] (ids false)))
    (is (= ["B" "C"] (ids true)))
    (testing "controls are left out"
      (let [records (conj records (assoc (library "NTC" "isolate" "p") :control "negative"))]
        (is (= ["B"] (map :library_id (library-view/compared-libraries (first records) records false))))
        (is (= ["A" "B"] (map :library_id (library-view/compared-libraries (last records) records false))))))))
