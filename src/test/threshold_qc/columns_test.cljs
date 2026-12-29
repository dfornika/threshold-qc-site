(ns threshold-qc.columns-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [threshold-qc.columns :as columns]))

(deftest all-fields-columns-test
  (let [records [{:library_id "L1" :zebra nil :aardvark "x" :raw_bases nil}
                 {:library_id "L2" :zebra 1.5 :aardvark nil :raw_bases nil}]
        result (columns/all-fields-columns records)]
    (testing "every field in the data is shown, known ones first"
      (is (= ["library_id" "raw_bases" "aardvark" "zebra"] (map :field result))))
    (testing "a field is numeric if any library has a number for it"
      (is (= {"aardvark" :text "zebra" :number}
             (select-keys (into {} (map (juxt :field :type)) result) ["aardvark" "zebra"]))))
    (is (empty? (columns/all-fields-columns [])))))

(deftest views-test
  (testing "no field appears twice in a view, since ag-grid would rename the second"
    (doseq [columns (cons columns/overview (map :columns columns/detail-views))
            :let [fields (map :field (columns/leaf-columns columns))]]
      (is (apply distinct? fields))))
  (testing "every view fits beside the runs table on a 1900 pixel wide screen"
    (doseq [columns (cons columns/overview (map :columns columns/detail-views))]
      (is (< (transduce (map #(case (:type %) :id 150 (:width % 100))) + (columns/leaf-columns columns)) 1380))))
  (testing "every view starts with the library ID"
    (doseq [columns (cons columns/overview (map :columns columns/detail-views))]
      (is (= "library_id" (:field (first columns)))))))

(deftest run-qc-metric-groups-test
  (testing "metrics that aren't known to the site are still shown"
    (let [runs [{:run_qc_check {:checked_metrics [{:metric "NewMetric"} {:metric "ErrorRate"}]}}
                {:run_qc_check nil}]
          metrics (map :metric (mapcat :metrics (columns/run-qc-metric-groups runs)))]
      (is (= "NewMetric" (last metrics)))
      (is (apply distinct? metrics)))))
