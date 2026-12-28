(ns threshold-qc.columns
  "Which fields of the library QC data, and which run QC metrics, are shown,
  and how.

  The library QC fields are the columns of threshold's sample_summary.csv, which the
  collector passes through under the same names (except that `sample` is
  `library_id`). They're described in threshold's docs/output.md.

  To show a new metric, add it to one of the `views` below. Until then, it's
  in the \"All Fields\" view, which is built from whatever is in the data."
  (:require [clojure.set :as set]))

;; Column constructors. These return plain maps, which
;; `threshold-qc.components` turns into ag-grid column definitions:
;;
;;   :field    field of the library QC record
;;   :header   column header
;;   :doc      header tooltip
;;   :type     :text, :number, :verdict (coloured), :alert (red unless blank)
;;             or :id
;;   :decimals decimal places shown (numbers only)
;;   :scale    multiply the value by this for display (numbers only)
;;   :width    minimum width, in pixels

(defn- text [field header doc & {:as opts}]
  (merge {:field field :header header :doc doc :type :text} opts))

(defn- number [field header doc & {:as opts}]
  (merge {:field field :header header :doc doc :type :number :decimals 2} opts))

(defn- verdict [field header doc & {:as opts}]
  (merge {:field field :header header :doc doc :type :verdict} opts))

(defn- megabases [field header doc]
  (number field header doc :scale 1e-6))

(defn- integer [field header doc]
  (number field header doc :decimals 0))

(defn- fraction-as-percent [field header doc]
  (number field header doc :scale 100))

(defn- group [header & columns]
  {:header header :columns columns})

;; Run QC metrics

(def run-qc-metrics
  "Groups of run QC metrics, in the order they're shown in the runs table.
  `:metric` is the name used in a run's :checked_metrics. Metrics that aren't
  listed here are added by `run-qc-metric-groups`."
  [{:header "Illumina Run QC"
    :metrics [{:metric "ErrorRate" :header "Error Rate (%)" :decimals 2 :unit "%"
               :doc "Sequencing error rate, estimated from PhiX"}
              {:metric "PercentPf" :header "Pass Filter (%)" :decimals 2 :unit "%"
               :doc "Percentage of clusters that passed filter"}
              {:metric "PercentGtQ30" :header "Q30 (%)" :decimals 2 :unit "%"
               :doc "Percentage of bases with a quality score over 30"}
              {:metric "PercentAligned" :header "PhiX Aligned (%)" :decimals 2 :unit "%"
               :doc "Percentage of reads that aligned to PhiX"}
              {:metric "YieldTotal" :header "Yield (Gb)" :decimals 2 :unit " Gb"
               :doc "Total yield, in gigabases"}]}
   {:header "Nanopore Run QC"
    :metrics [{:metric "PercentReadsPassed" :header "Reads Passed (%)" :decimals 2 :unit "%"
               :doc "Percentage of reads that passed basecaller quality filtering"}
              {:metric "NumReadsPassed" :header "Reads Passed" :decimals 0 :unit ""
               :doc "Number of reads that passed basecaller quality filtering"}
              {:metric "ReadN50" :header "Read N50 (bp)" :decimals 0 :unit " bp"
               :doc "N50 of the reads that passed"}]}
   {:header "Run QC"
    :metrics [{:metric "SumSampleFastqFileSizesMb" :header "Fastq Data (MB)" :decimals 0 :unit " MB"
               :doc "Total size of the fastq files of all samples"}]}])

(defn run-qc-metric-groups
  "`run-qc-metrics`, with any others that are in the data added to the last
  group."
  [runs]
  (let [known (into #{} (comp (mapcat :metrics) (map :metric)) run-qc-metrics)
        other (->> runs
                   (mapcat #(get-in % [:run_qc_check :checked_metrics]))
                   (keep :metric)
                   (remove known)
                   distinct
                   sort
                   (map (fn [metric] {:metric metric :header metric :unit ""})))]
    (update-in run-qc-metrics [(dec (count run-qc-metrics)) :metrics] into other)))

;; Columns that appear in more than one view

(def library-id
  {:field "library_id" :header "Library ID" :type :id})

(def project-id
  (text "project_id" "Project ID" "Project ID, from the samplesheet" :width 150))

;; threshold chooses which tool decides the species of each library, sylph or
;; kraken2, so these can come from either.

(def species-verdict
  (verdict "species_verdict" "Species Check"
           "Whether the species that was found is one that was expected for the library.\nDecided by sylph or kraken2: see \"Decided By\" in the \"Species\" tab below."
           :width 130))

(def top-species
  (text "species_top_name" "Top Species" "Most abundant species, found by the tool that decided the species check" :width 200))

(def top-species-reads
  (number "species_top_pct" "Species Reads (%)" "Percentage of all reads that are the top species"))

(def host-reads
  (number "dehost_host_pct" "Host Reads (%)" "Percentage of reads that were removed as host"))

(def any-failed-tasks
  {:field "any_failed_tasks" :header "Failed Tasks" :type :alert
   :doc "Whether any pipeline steps failed for the library, so their results are missing.\nThey're listed in the \"Failed Tasks\" tab below, with any that aren't for a single library."})

(def clean-bases
  (megabases "clean_bases" "Clean Bases (Mb)" "Bases left after trimming and removing host reads"))

(def clean-depth
  (number "naive_clean_depth_x" "Est. Depth (x)"
          "Clean bases / target genome size. Blank if the size isn't known.\nCounts all clean reads, including any from contaminants."))

;; Views

(def overview
  "The columns that answer the main questions about each library: is it the
  right organism, is it contaminated, is there enough data, and is it good
  quality?

  speccheck isn't run if the species check fails, so its result must always
  be shown along with the species check."
  [library-id
   project-id
   (text "sample_type" "Sample Type" "Sample type, from the samplesheet")
   species-verdict
   (verdict "speccheck_overall_qc" "Assembly QC"
            "Overall result from speccheck.\nBlank if it wasn't run: it needs an assembled isolate that didn't fail its species check."
            :tooltip-field "speccheck_reasons")
   any-failed-tasks
   top-species
   top-species-reads
   host-reads
   clean-bases
   clean-depth
   (text "speccheck_reasons" "Assembly QC Notes" "Why the library didn't pass assembly QC" :width 300)])

(def detail-views
  "Views offered as tabs, in order. The \"All Fields\" view is added by `views`."
  [{:id :species
    :label "Species"
    :columns
    [library-id
     (group "Expected"
            (text "expected_taxids" "Expected Taxa" "NCBI taxonomy IDs that the library was checked against")
            (text "expected_taxids_source" "Source" "Whether the expected taxa were set for the sample, or for its project"))
     (group "Result"
            species-verdict
            (text "species_id_method" "Decided By" "Which tool decided the species check, chosen by project or sample type")
            top-species
            top-species-reads)
     (group "sylph"
            (verdict "sylph_verdict" "Verdict" "Whether sylph found the expected taxa" :width 130)
            (text "sylph_top_species_name" "Top Species" "Most abundant species found by sylph" :width 200)
            (number "sylph_top_sequence_abundance_pct" "Species Reads (%)" "Percentage of all reads that sylph assigned to the top species")
            (number "sylph_top_adjusted_ani_pct" "ANI (%)" "Average nucleotide identity to the top genome")
            (integer "sylph_n_hits" "Genomes Found" "Number of genomes found")
            (number "sylph_classified_pct" "Classified (%)" "Percentage of all reads assigned to any genome"))
     (group "kraken2"
            (verdict "kraken2_verdict" "Verdict" "Whether kraken2 found the expected taxa" :width 130)
            (text "kraken2_top_taxon" "Top Taxon" "Most abundant taxon" :width 200)
            (number "kraken2_expected_pct" "Expected (%)" "Percentage of the classified reads that are in the expected taxa")
            (number "kraken2_classified_pct" "Classified (%)" "Percentage of all reads classified"))
     (group "Bracken"
            (text "bracken_top_species" "Top Species" "Most abundant species. Illumina only." :width 200)
            (number "bracken_top_pct" "Top Species (%)" "Percentage of the classified reads that are the top species")
            (number "bracken_expected_pct" "Expected (%)" "Percentage of the classified reads that are in the expected taxa"))
     (text "species_check_concordance" "Concordance" "Whether sylph and kraken2 agree" :width 130)]}

   {:id :depth
    :label "Reads & Depth"
    :columns
    [library-id
     (megabases "raw_bases" "Raw Bases (Mb)" "Bases sequenced")
     clean-bases
     host-reads
     (number "fastp_duplication_pct" "Duplication (%)" "Duplicate reads, estimated by fastp. Illumina only.")
     (megabases "naive_target_size_bp" "Target Size (Mb)" "Genome size used to estimate depth")
     (text "naive_target_size_source" "Size Source" "Where the target size came from: the samplesheet, the reference genome, or a table of species")
     (number "naive_raw_depth_x" "Raw Depth (x)" "Raw bases / target size")
     (number "naive_clean_depth_x" "Clean Depth (x)" "Clean bases / target size")]}

   {:id :alignment
    :label "Alignment"
    :columns
    [library-id
     (number "alignment_mean_depth_x" "Mean Depth (x)" "Mean depth over the reference")
     (number "alignment_median_depth_x" "Median Depth (x)" "Median depth over the reference")
     (fraction-as-percent "alignment_ref_bases_at_1x_frac" "Covered at 1x (%)" "Percentage of the reference covered at least once")
     (fraction-as-percent "alignment_ref_bases_at_10x_frac" "Covered at 10x (%)" "Percentage of the reference covered at least 10 times")
     (fraction-as-percent "alignment_reads_aligned_frac" "Reads Aligned (%)" "Percentage of reads that aligned to the reference")
     (number "alignment_fold_80_penalty" "Fold-80 Penalty" "How much more sequencing 80% of the reference would need to reach the mean depth. 1 is even coverage.")
     (integer "alignment_median_insert_size_bp" "Insert Size (bp)" "Median insert size. Paired Illumina reads only.")]}

   {:id :assembly
    :label "Assembly"
    :columns
    [library-id
     (text "assembler" "Assembler" "Assembler used")
     (integer "assembly_n_contigs" "Contigs" "Number of contigs")
     (megabases "assembly_total_length_bp" "Length (Mb)" "Total assembly length")
     (integer "assembly_n50_bp" "N50 (bp)" "Assembly N50")
     (number "assembly_genome_fraction_pct" "Genome Fraction (%)" "Percentage of the reference covered by the assembly")
     (group "CheckM2"
            (number "assembly_checkm2_completeness_pct" "Completeness (%)" "Estimated completeness")
            (number "assembly_checkm2_contamination_pct" "Contamination (%)" "Estimated contamination"))
     (group "BUSCO"
            (number "assembly_busco_complete_pct" "Complete (%)" "Complete genes, both single-copy and duplicated")
            (number "assembly_busco_duplicated_pct" "Duplicated (%)" "Duplicated genes")
            (number "assembly_busco_missing_pct" "Missing (%)" "Missing genes")
            (text "assembly_busco_lineage" "Lineage" "BUSCO lineage used" :width 180))]}])

(def failed-tasks-view
  "Unlike the other views, this has a row for each of the run's :failed_tasks."
  {:id :failed-tasks
   :label "Failed Tasks"
   :columns
   [{:field "tag" :header "Library ID" :type :id
     :doc "Some steps are for something else: e.g. for FETCH_REFERENCE_GENOME, this is the accession of the genome"}
    (text "process" "Step" "The pipeline process that failed" :width 220)
    (integer "exit_status" "Exit Status" "Exit status of the last attempt. 137 usually means that it ran out of memory. Blank if there wasn't one.")
    (integer "attempts" "Attempts" "Number of times that it was tried")]})

(defn leaf-columns
  "The columns in `columns`, including those inside groups."
  [columns]
  (mapcat #(or (:columns %) [%]) columns))

(def ^:private known-fields
  "Fields that have a place in some view, in the order they're shown."
  (->> (cons overview (map :columns detail-views))
       (mapcat leaf-columns)
       (map :field)
       distinct
       vec))

(defn all-fields-columns
  "A column for every field in `records`, under its original name and without
  any scaling: the known fields first, then the rest alphabetically."
  [records]
  (let [present (into #{} (comp (mapcat keys) (map name)) records)
        known (filter present known-fields)
        other (sort (set/difference present (set known-fields)))]
    (for [field (concat known other)]
      (if (= field (:field library-id))
        library-id
        {:field field
         :header field
         :width 200
         :type (if (some #(number? (get % (keyword field))) records) :number :text)}))))

(defn views
  "All of the views offered as tabs, for a run's library QC `records`."
  [records]
  (conj detail-views
        failed-tasks-view
        {:id :all
         :label "All Fields"
         :fit? false
         :columns (all-fields-columns records)}))
