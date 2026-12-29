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

(deftest assembly-checks-test
  (testing "the same check from two tools, or written in either of speccheck's ways, is shown once"
    (is (= ["Completeness" "Contigs" "N50" "Genome Size"]
           (columns/assembly-checks (str "Checkm.Completeness >=91 (qualibact-v1.1); Checkm.# contigs <=500 (qualibact-v1.1); "
                                         "Quast.# contigs (>= 0 bp) <=500 (qualibact-v1.1); Quast.N50 >=15000 (qualibact-v1.1); "
                                         "N50 <15000.0; Quast.Total length (>= 0 bp) >=4300000 (custom)")))))
  (testing "species criteria, whose value has a space"
    (is (= ["Species"] (columns/assembly-checks "Sylph.species_name regex^Escherichia coli (qualibact-v1.1)"))))
  (testing "a check without a threshold, or that isn't known, isn't dropped"
    (is (= ["GC" "Something_New"] (columns/assembly-checks "Checkm.GC_Content; Tool.Something_New >=3 (custom)"))))
  (testing "none"
    (is (nil? (columns/assembly-checks "none")))
    (is (nil? (columns/assembly-checks nil)))))

(deftest run-qc-metric-groups-test
  (testing "metrics that aren't known to the site are still shown"
    (let [runs [{:run_qc_check {:checked_metrics [{:metric "NewMetric"} {:metric "ErrorRate"}]}}
                {:run_qc_check nil}]
          metrics (map :metric (mapcat :metrics (columns/run-qc-metric-groups runs)))]
      (is (= "NewMetric" (last metrics)))
      (is (apply distinct? metrics)))))
