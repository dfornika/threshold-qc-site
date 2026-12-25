(ns threshold-qc.core-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [threshold-qc.components :as c]
            [threshold-qc.core :as core]
            [threshold-qc.loaders :as loaders]))

(deftest runs-row-data-test
  (let [[with-report without] (core/runs-row-data {:runs [{:run_id "R1" :has_multiqc_report true}
                                                          {:run_id "R2" :has_multiqc_report false}]})]
    (is (= "data/multiqc/R1_multiqc.html" (:multiqc_link with-report)))
    (is (nil? (:multiqc_link without)))))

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
    (is (= [{:library_id "L1"}] (core/library-row-data db-state)))
    (testing "empty, not nil, if there's no data"
      (is (= [] (core/library-row-data (dissoc db-state :selected-run-id))))
      (is (= [] (core/library-row-data (assoc db-state :selected-run-id "R2")))))))

(deftest selected-view-test
  (let [views [{:id :a} {:id :b}]]
    (is (= {:id :b} (core/selected-view {:selected-view :b} views)))
    (is (= {:id :a} (core/selected-view {} views)))))

(deftest messages-test
  (is (= "Select a run to see its libraries" (core/library-no-rows-message {})))
  (is (= "No library QC for this run" (core/library-no-rows-message {:selected-run-id "R1"})))
  (is (re-find #"couldn't be loaded"
               (core/library-no-rows-message {:selected-run-id "R1"
                                              :requests {(loaders/library-qc-url "R1") {:status :error}}})))
  (is (= "No sequencing runs" (core/runs-no-rows-message {})))
  (is (re-find #"couldn't be loaded"
               (core/runs-no-rows-message {:requests {loaders/runs-url {:status :error}}}))))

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
    (is (= #{"qc-warn"} (classes "WARN")))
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
      (is (= "" (valueFormatter #js {:value nil})))))
  (testing "groups"
    (is (= ["a" "b"] (map :field (:children (c/column-def {:header "G"
                                                          :columns [{:field "a" :type :text}
                                                                    {:field "b" :type :number}]})))))))

(deftest local-date-test
  (is (= "2026-12-24" (c/local-date "2026-12-24T23:30:00-08:00")))
  (is (nil? (c/local-date nil))))
