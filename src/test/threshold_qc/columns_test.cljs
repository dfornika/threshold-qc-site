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
    (doseq [columns (map :columns columns/main-views)
            :let [fields (map :field (columns/leaf-columns columns))]]
      (is (apply distinct? fields))))
  (testing "every view fits on a 1900 pixel wide screen"
    (doseq [columns (map :columns columns/main-views)]
      (is (< (transduce (map #(case (:type %) :id 165 (:width % 100))) + (columns/leaf-columns columns)) 1860))))
  (testing "every view starts with the library ID"
    (doseq [columns (map :columns columns/main-views)]
      (is (= "library_id" (:field (first columns)))))))

(deftest libraries-in-view-test
  (let [records [{:library_id "aligned" :alignment_mean_depth_x 0 :assembler nil}
                 {:library_id "empty-assembly" :alignment_mean_depth_x nil :assembly_n_contigs 0}
                 {:library_id "neither" :alignment_mean_depth_x nil :raw_bases 5}]
        shown (fn [id]
                (map :library_id (columns/libraries-in-view (some #(when (= id (:id %)) %) (columns/views records)) records)))]
    (is (= ["aligned"] (shown :alignment)))
    (is (= ["empty-assembly"] (shown :assembly)))
    (is (= ["aligned" "empty-assembly" "neither"] (shown :overview) (shown :all)))))

(deftest other-columns-test
  (let [views [{:id :a :columns [{:field "x" :header "X"} {:header "G" :columns [{:field "y" :header "Y"}]}]}
               {:id :b :columns [{:field "x" :header "X"} {:field "z" :header "Z"} {:field "y" :col-id "raw:y" :header "y"}]}
               {:id :failed-tasks :columns [{:field "tag" :header "Tag"}]}]]
    (is (= ["raw:y" "z"] (map columns/col-id (columns/other-columns views :a))))
    (is (= ["y"] (map columns/col-id (columns/other-columns views :b))))
    (is (= ["X" "G Y" "y" "unknown"] (map #(columns/column-label views %) ["x" "y" "raw:y" "unknown"])))))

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

(deftest platform-metrics-test
  (let [[illumina nanopore] columns/platforms
        runs [{:run_qc_check {:checked_metrics [{:metric "NewMetric"} {:metric "ErrorRate"}]}}
              {:run_qc_check nil}]
        metrics (columns/platform-metrics illumina runs)]
    (testing "metrics that aren't known to the site are still shown"
      (is (= "NewMetric" (:metric (last metrics))))
      (is (apply distinct? (map :metric metrics))))
    (testing "one that's usually from the other platform keeps its header"
      (is (= "Error Rate (%)" (:header (nth (columns/platform-metrics nanopore runs) 3)))))
    (testing "without any runs"
      (is (= (:metrics nanopore) (columns/platform-metrics nanopore nil))))))
