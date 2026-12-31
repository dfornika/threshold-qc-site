(ns threshold-qc.explain-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [threshold-qc.explain :as explain]))

(deftest parse-reason-test
  (let [parse (comp (juxt :label :op :value :source) explain/parse-reason)]
    (testing "speccheck's own reasons give the rule"
      (is (= ["Completeness" :>= "91" "QualiBact"] (parse "Checkm.Completeness >=91 (qualibact-v1.1)")))
      (is (= ["Contigs" :<= "500" "QualiBact"] (parse "Quast.# contigs (>= 0 bp) <=500 (qualibact-v1.1)")))
      (is (= ["Genome Size" :>= "4300000" "speccheck default"] (parse "Checkm.Genome size (bp) >=4300000 (speccheck-default)")))
      (is (= ["Depth" :>= "30" "custom"] (parse "DepthParser.short.Depth >=30 (custom)")))
      (is (= ["Species" :regex "^Escherichia coli" "QualiBact"] (parse "Sylph.species_name regex^Escherichia coli (qualibact-v1.0)"))))
    (testing "the ones from the QualiBact comparison say what was wrong, so the rule is the opposite"
      (is (= ["N50" :>= "15000.0" "QualiBact"] (parse "N50 <15000.0")))
      (is (= ["Contigs" :<= "500.0" "QualiBact"] (parse "no_of_contigs >500.0"))))
    (testing "only a name"
      (is (= ["GC" nil nil "QualiBact"] (parse "Checkm.GC_Content"))))))

(deftest failed-checks-test
  (testing "the same rule in both notations, and from two tools, is given once"
    (let [checks (explain/failed-checks {:speccheck_overall_qc "FAIL" :speccheck_qualibact_qc "FAIL"
                                         :assembly_n50_bp 12345 :assembly_checkm2_completeness_pct 88.5
                                         :speccheck_reasons "Checkm.Completeness >=91 (qualibact-v1.1); Quast.N50 >=15000 (speccheck-default); N50 <15000.0"})]
      (is (= [["Completeness" "At least 91%" "88.50%"] ["N50" "At least 15,000 bp" "12,345 bp"]]
             (map (juxt :label :needed :measured) checks)))
      (is (= ["speccheck default" "QualiBact"] (:sources (second checks))))
      (is (= {:value 88.5 :cutoff 91 :op :>=} (select-keys (first checks) [:value :cutoff :op])))))
  (testing "cutoffs are scaled like the measurement"
    (is (= [["At most 5.7 Mb" "7.13 Mb"]]
           (map (juxt :needed :measured)
                (explain/failed-checks {:assembly_total_length_bp 7129950 :speccheck_reasons "Quast.Total length (>= 0 bp) <=5700000 (qualibact-v1.0)"})))))
  (testing "a measurement that isn't recorded, or that contradicts the result, isn't charted"
    (is (= [[nil false nil] ["1" true nil]]
           (map (juxt :measured :contradicts? :value)
                (explain/failed-checks {:sylph_n_hits 1 :speccheck_reasons "Checkm.GC >=50 (custom); Sylph.number_of_genomes =1 (custom)"})))))
  (testing "failed or a warning"
    (let [severities (fn [overall qualibact]
                       (map :severity (explain/failed-checks {:speccheck_overall_qc overall :speccheck_qualibact_qc qualibact
                                                              :speccheck_reasons "Busco.Missing <=5 (speccheck-default); N50 <23000.0"})))]
      (is (= ["WARN" "WARN"] (severities "WARN" "WARN")))
      (is (= ["FAIL" "WARN"] (severities "FAIL" "WARN")))
      (testing "isn't known if either result could be the reason for it"
        (is (= [nil nil] (severities "FAIL" "FAIL"))))))
  (is (= [] (explain/failed-checks {:speccheck_reasons "none"}))))

(def checks
  [{:tool "Checkm" :metric "GC" :value 51.0 :operator "<=" :warn_cutoff 50.88 :fail_cutoff 51.13 :source "qualibact-v1.0" :status "WARN"}
   {:tool "Checkm" :metric "GC" :value 51.0 :operator ">=" :warn_cutoff 50.25 :fail_cutoff 50.09 :source "qualibact-v1.0" :status "PASS"}
   {:tool "Quast" :metric "GC (%)" :value 50.6 :operator "<=" :warn_cutoff 50.88 :fail_cutoff 51.13 :source "qualibact-v1.0" :status "PASS"}
   {:tool "Quast" :metric "Total length (>= 0 bp)" :value 6400000 :operator "<=" :warn_cutoff 5700000 :fail_cutoff 6300000 :source "qualibact-v1.0" :status "FAIL"}
   {:tool "Fastp" :metric "after_filtering_q30_rate" :value 0.912 :operator ">=" :warn_cutoff 0.8 :fail_cutoff 0.7 :source "bactscout" :status "PASS"}
   {:tool "Sylph" :metric "number_of_genomes" :value 1 :operator "=" :warn_cutoff nil :fail_cutoff 1 :source "qualibact-v1.0" :status "PASS"}
   {:tool "Sylph" :metric "species_name" :value "Escherichia coli" :operator "regex" :warn_cutoff nil :fail_cutoff "^Escherichia coli" :source "custom" :status "PASS"}
   {:tool "Busco" :metric "Missing" :value nil :operator "<=" :warn_cutoff 2 :fail_cutoff nil :source "custom" :status "NOT_EVALUATED"}])

(deftest all-checks-test
  (let [rows (explain/all-checks {:assembly_checks checks})]
    (is (= [["Genome Size" "FAIL" "6.40 Mb" "At most 5.7 Mb" "Over 6.3 Mb"]
            ["GC" "WARN" "CheckM2 51.00%, QUAST 50.60%" "50.25 to 50.88%" "Under 50.09% or over 51.13%"]
            ["Species" "PASS" "Escherichia coli" "Escherichia coli" "Anything else"]
            ["Genomes Found" "PASS" "1" "Exactly 1" "Anything else"]
            ["Q30" "PASS" "91.2%" "At least 80%" "Under 70%"]
            ["BUSCO Missing" "NOT_EVALUATED" nil "At most 2%" nil]]
           (map (juxt :label :status :measured :passes :fails) rows)))
    (is (= {:values [51.0 50.6] :passes {:lower 50.25 :upper 50.88} :not-fails {:lower 50.09 :upper 51.13} :percent? nil}
           (:chart (second rows)))))
  (testing "not recorded isn't the same as none"
    (is (nil? (explain/all-checks {})))
    (is (= [] (explain/all-checks {:assembly_checks []}))))
  (is (= "5 checks: 1 failed, 1 gave a warning, 3 passed. The result is that of the worst one."
         (explain/assembly-qc {:speccheck_overall_qc "FAIL" :assembly_checks checks})))
  (is (= "Passed all 1 check." (explain/assembly-qc {:speccheck_overall_qc "PASS" :assembly_checks [(nth checks 4)]})))
  (is (re-find #"didn't record which" (explain/assembly-qc {:speccheck_overall_qc "PASS"}))))

(deftest species-group-test
  (is (re-find #"^Species group: E\. coli / Shigella\. Its members" (explain/species-group {:species_group "E. coli / Shigella"})))
  (is (nil? (explain/species-group {:species_group nil}))))

(deftest too-small-test
  (is (= ["<0.01" "<1" nil nil nil]
         [(explain/too-small 0.0036 2) (explain/too-small 0.2 0) (explain/too-small 0.006 2) (explain/too-small 0 2) (explain/too-small -0.001 2)])))

(deftest sample-qc-test
  (is (= "There's little enough data for a negative control: <0.01 Mb after trimming, and up to 0.1 Mb is allowed. 4.35% of the reads were host."
         (explain/sample-qc {:sample_qc "PASS" :sample_qc_reasons "trimmed_bases 3571 <= 100000" :trimmed_bases 3571 :dehost_host_pct 4.35})))
  (is (= "There's too much data for a negative control: 0.3 Mb after trimming, over the limit of 0.1 Mb for a warning."
         (explain/sample-qc {:sample_qc "WARN" :sample_qc_reasons "trimmed_bases 302143 > 100000" :trimmed_bases 302143})))
  (is (= "There's too much data for a negative control: 7.76 Mb after trimming, over the limit of 1 Mb."
         (explain/sample-qc {:sample_qc "FAIL" :sample_qc_reasons "trimmed_bases 7760000 > 1000000" :trimmed_bases 7760000})))
  (testing "reasons that this site doesn't know are shown as they are"
    (is (= "other 5 > 1" (explain/sample-qc {:sample_qc "FAIL" :sample_qc_reasons "other 5 > 1" :trimmed_bases 5}))))
  (is (re-find #"^Not done" (explain/sample-qc {}))))

(deftest assembly-qc-test
  (let [isolate {:sample_type "isolate" :assembly_n_contigs 50 :species_verdict "match"}]
    (is (re-find #"only for isolates" (explain/assembly-qc {:sample_type "metagenomic"})))
    (is (re-find #"negative controls aren't assembled" (explain/assembly-qc (-> isolate (dissoc :assembly_n_contigs) (assoc :control "negative")))))
    (is (re-find #"no results from an assembly" (explain/assembly-qc (dissoc isolate :assembly_n_contigs))))
    (is (re-find #"didn't confirm" (explain/assembly-qc (assoc isolate :species_verdict "mismatch"))))
    (is (re-find #"wasn't recorded" (explain/assembly-qc isolate)))
    (is (re-find #"^One check wasn't passed" (explain/assembly-qc (assoc isolate :speccheck_overall_qc "WARN" :speccheck_reasons "N50 <23000.0"))))))

(deftest species-check-test
  (testing "sylph goes by the most abundant species"
    (is (= "The most abundant species that sylph found is Escherichia coli (93.74% of reads), which wasn't expected."
           (explain/species-check {:species_id_method "sylph" :species_verdict "mismatch" :sylph_verdict "mismatch" :expected_taxids "485"
                                   :sylph_top_species_name "Escherichia coli" :sylph_top_sequence_abundance_pct 93.74}))))
  (let [kraken2 {:species_id_method "kraken2" :species_verdict "mismatch" :kraken2_verdict "mismatch" :expected_taxids "1762"
                 :kraken2_expected_pct 43.94 :bracken_expected_pct 46.02 :sample_type "amplicon_targeted"}]
    (testing "kraken2 goes by the share of the classified reads"
      (is (re-find #"^46.02% of the classified reads .* Bracken's estimate\. A match needs at least 70% by default" (explain/species-check kraken2))))
    (testing "the default cutoff isn't given if it can't be the one that was used"
      (is (nil? (:cutoff (explain/kraken2-expected (assoc kraken2 :bracken_expected_pct 80)))))
      (is (nil? (re-find #"70" (explain/species-check (assoc kraken2 :bracken_expected_pct 80))))))
    (testing "with the cutoffs that were recorded"
      (let [recorded (assoc kraken2 :kraken2_min_expected_pct 60 :kraken2_min_classified_pct 50 :bracken_top_species "Mycobacterium avium")]
        (is (= "46.02% of the classified reads are in the expected taxa, by Bracken's estimate. A match needs at least 60%. The most abundant species is Mycobacterium avium, which was expected, so it's likely the right species mixed with something else."
               (explain/species-check (assoc recorded :species_verdict "mixed" :kraken2_verdict "mixed"))))
        (is (re-find #"without Bracken" (explain/species-check (-> recorded (assoc :species_verdict "mixed" :kraken2_verdict "mixed") (dissoc :bracken_expected_pct)))))
        (is (re-find #"which wasn't expected\.$" (explain/species-check recorded)))))
    (testing "the other tool disagrees"
      (is (re-find #"sylph disagrees: by its result, it's a match" (explain/species-check (assoc kraken2 :sylph_verdict "match"))))))
  (testing "not done"
    (is (re-find #"no expected species" (explain/species-check {:species_id_method "sylph" :species_verdict "not_checked"})))
    (is (re-find #"set up not to" (explain/species-check {:species_id_method "none" :species_verdict "not_checked" :expected_taxids "562"}))))
  (is (= "No result was recorded." (explain/species-check {}))))

(deftest failed-run-metrics-test
  (is (= ["Q30 is 52.5% (must be above 75%)"]
         (explain/failed-run-metrics
          {:run_qc_check {:checked_metrics [{:metric "PercentGtQ30" :value 52.5 :threshold 75 :pass_above_or_below "above" :pass_fail "FAIL"}
                                            {:metric "ErrorRate" :value 1 :pass_fail "PASS"}]}}
          [{:metric "PercentGtQ30" :header "Q30 (%)" :unit "%" :decimals 2}]))))

(deftest median-test
  (is (= [nil 3 2.5] (map explain/median [[] [5 3 1] [4 1 2 3]]))))

(deftest sylph-match-rule-test
  (is (= "Needed for a match: the most abundant species is an expected one, at any percentage."
         (explain/sylph-match-rule {:sylph_verdict "mismatch" :sample_type "isolate"})))
  (is (re-find #"any expected species, .* under Assembly QC"
               (explain/sylph-match-rule {:sylph_verdict "match" :sample_type "metagenomic"
                                          :assembly_checks [{:tool "Sylph" :metric "top_sequence_abundance_percent"}]})))
  (is (nil? (explain/sylph-match-rule {:sylph_verdict "not_checked"})))
  (testing "not when there was a cutoff"
    (let [record {:species_id_method "sylph" :species_verdict "mixed" :sylph_verdict "mixed" :kraken2_verdict "match" :expected_taxids "573"
                  :sylph_expected_pct 62.5 :sylph_min_expected_pct 70 :sylph_top_species_name "Klebsiella pneumoniae"}]
      (is (nil? (explain/sylph-match-rule (assoc record :sylph_verdict "match"))))
      (is (= {:pct 62.5 :cutoff 70} (explain/sylph-expected record)))
      (is (re-find #"^62.5\d*% of the reads that sylph identified .* at least 70%\. .* mixed with something else\. kraken2 disagrees: by its result, it's a match\.$"
                   (explain/species-check record))))))
