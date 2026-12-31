(ns threshold-qc.columns
  "Which fields of the library QC data, and which run QC metrics, are shown,
  and how.

  The library QC fields are the columns of threshold's sample_summary.csv, which the
  collector passes through under the same names (except that `sample` is
  `library_id`). They're described in threshold's docs/output.md.

  To show a new metric, add it to one of the `views` below. Until then, it's
  in the \"All Fields\" view, which is built from whatever is in the data."
  (:require [clojure.set :as set]
            [clojure.string :as str]))

;; Column constructors. These return plain maps, which
;; `threshold-qc.components` turns into ag-grid column definitions:
;;
;;   :field    field of the library QC record
;;   :header   column header
;;   :doc      header tooltip
;;   :type     :text, :number, :verdict (coloured), :alert (red unless blank),
;;             :chips (a list of labels), :reference (linked to NCBI if it's an
;;             assembly accession) or :id
;;   :decimals decimal places shown (numbers only)
;;   :scale    multiply the value by this for display (numbers only)
;;   :width    minimum width, in pixels. Columns are made wide enough for their header
;;             to fit on one line if there's room, so this is only needed for wide
;;             values, or to allow a header to wrap more or less on small screens.
;;   :plain-if-negative?  don't colour it for negative controls (:verdict only)
;;   :group-tooltip?  the tooltip explains the library's species group, if it has one
;;   :starts-with?  filter by the start of the value, as for verdicts (:text only)
;;   :col-id   identifies the column, if the field alone doesn't

(defn- text [field header doc & {:as opts}]
  (merge {:field field :header header :doc doc :type :text} opts))

(defn- number [field header doc & {:as opts}]
  (merge {:field field :header header :doc doc :type :number :decimals 2} opts))

(defn- verdict [field header doc & {:as opts}]
  (merge {:field field :header header :doc doc :type :verdict} opts))

(defn- megabases [field header doc & {:as opts}]
  (number field header doc (merge {:scale 1e-6} opts)))

(defn- integer [field header doc & {:as opts}]
  (number field header doc (merge {:decimals 0} opts)))

(defn- fraction-as-percent [field header doc]
  (number field header doc :scale 100))

(defn- group [header & columns]
  {:header header :columns columns})

;; Run QC metrics

(def platforms
  "The sequencing platforms, each of which has a tab in the runs table. `:metrics` are
  its run QC metrics, in the order they're shown. `:metric` is the name used in a
  run's :checked_metrics. Metrics that aren't listed here are added by
  `platform-metrics`."
  [{:id :illumina
    :label "Illumina"
    :metrics [{:metric "ErrorRate" :header "Error Rate (%)" :decimals 2 :unit "%"
               :doc "Sequencing error rate, estimated from PhiX"}
              {:metric "PercentPf" :header "Pass Filter (%)" :decimals 2 :unit "%"
               :doc "Percentage of clusters that passed filter"}
              {:metric "PercentGtQ30" :header "Q30 (%)" :decimals 2 :unit "%"
               :doc "Percentage of bases with a quality score over 30"}
              {:metric "PercentAligned" :header "PhiX Aligned (%)" :decimals 2 :unit "%"
               :doc "Percentage of reads that aligned to PhiX"}
              {:metric "YieldTotal" :header "Yield (Gb)" :decimals 2 :unit " Gb"
               :doc "Total yield, in gigabases"}
              {:metric "SumSampleFastqFileSizesMb" :header "Fastq Data (MB)" :decimals 0 :unit " MB"
               :doc "Total size of the fastq files of all samples"}]}
   {:id :nanopore
    :label "Nanopore"
    :metrics [{:metric "PercentReadsPassed" :header "Reads Passed (%)" :decimals 2 :unit "%"
               :doc "Percentage of reads that passed basecaller quality filtering"}
              {:metric "NumReadsPassed" :header "Reads Passed" :decimals 0 :unit ""
               :doc "Number of reads that passed basecaller quality filtering"}
              {:metric "ReadN50" :header "Read N50 (bp)" :decimals 0 :unit " bp"
               :doc "N50 of the reads that passed"}]}])

(defn run-platform
  "The ID of the platform that `run` was sequenced on. The collector records the
  instrument type of Illumina runs, and \"nanopore\" for all nanopore ones."
  [{:keys [sequencer_type]}]
  (if (= "nanopore" sequencer_type) :nanopore :illumina))

(defn platform-metrics
  "The run QC metrics of `platform`, followed by any others that its `runs` have."
  [{:keys [metrics]} runs]
  (let [known (into #{} (map :metric) metrics)
        ;; A metric may only be expected of the other platform.
        described (into {} (comp (mapcat :metrics) (map (juxt :metric identity))) platforms)]
    (->> runs
         (mapcat #(get-in % [:run_qc_check :checked_metrics]))
         (keep :metric)
         (remove known)
         distinct
         sort
         (map (fn [metric] (get described metric {:metric metric :header metric :unit ""})))
         (into metrics))))

;; Columns that appear in more than one view

(def library-id
  {:field "library_id" :header "Library ID" :type :id})

(def project-id
  {:field "project_id" :header "Project ID" :type :project :width 165
   :doc "Project ID, from the samplesheet. Links to a MultiQC report of only that project's libraries in this run, if there is one."})

;; threshold chooses which tool decides the species of each library, sylph or
;; kraken2, so these can come from either.

(def species-verdict
  (verdict "species_verdict" "Species Check"
           "Whether the species that was found is one that was expected for the library.\n\"mixed\" is the expected species, but with too many reads from others.\nDecided by sylph or kraken2: see \"Tool\" in the \"Species\" tab.\nNot coloured for negative controls, where a match isn't good news."
           :width 110
           :plain-if-negative? true
           :group-tooltip? true))

(def expected-taxa
  (text "expected_taxa" "Expected Taxa" "What the library was checked against. Hover over one for its NCBI taxonomy ID."
        :width 185
        :tooltip-field "expected_taxids"))

(def top-species
  (text "species_top_name" "Top Species" "Most abundant species, found by the tool that decided the species check" :width 185
        :group-tooltip? true))

(def top-species-reads
  (number "species_top_pct" "Species Reads (%)" "Percentage of all reads that are the top species" :width 90))

(def assembly-verdict
  (verdict "speccheck_overall_qc" "Assembly QC"
           "Overall result from speccheck.\nBlank if it wasn't run: it needs an assembled isolate that didn't fail its species check. Negative controls aren't assembled."
           :width 95
           :plain-if-negative? true
           :tooltip-field "speccheck_reasons"))

(def assembly-checks-not-passed
  {:field "assembly_qc_checks" :header "Checks Not Passed" :type :chips :width 170
   :tooltip-field "speccheck_reasons"
   :doc "Assembly QC checks that the library failed, or got a warning for. Hover over them for the thresholds."})

(def host-reads
  (number "dehost_host_pct" "Host Reads (%)" "Percentage of reads that were removed as host" :width 85))

(def any-failed-tasks
  {:field "any_failed_tasks" :header "Failed Tasks" :type :alert :width 80
   :doc "Whether any pipeline steps failed for the library, so their results are missing.\nThey're listed in the \"Failed Tasks\" tab, with any that aren't for a single library."})

(def sample-qc
  (verdict "sample_qc" "Sample QC"
           "For negative controls: whether there's little enough data, by their trimmed bases. Hover over it for the limit.\nBlank for other libraries, or if the pipeline didn't check it. Earlier versions don't."
           :width 95
           :tooltip-field "sample_qc_reasons"))

(def trimmed-bases
  (megabases "trimmed_bases" "Trimmed Bases (Mb)"
             "Bases left after trimming, including host reads. Negative controls are judged by this.\nEarlier versions of the pipeline didn't record it."
             :width 85))

(def clean-bases
  (megabases "clean_bases" "Clean Bases (Mb)" "Bases left after trimming and removing host reads" :width 85))

(def clean-depth
  (number "naive_clean_depth_x" "Est. Depth (x)"
          "Clean bases / target genome size. Blank if the size isn't known.\nCounts all clean reads, including any from contaminants."
          :width 85))

;; What each tool found. kraken2 leaves out reads that several species share. Bracken
;; estimates which ones they came from, so the two can disagree, above all if few reads
;; are specific to one species.

(def sylph-top-species
  (text "sylph_top_species_name" "Top Species" "Most abundant species found by sylph" :width 185))

(def sylph-top-species-reads
  (number "sylph_top_sequence_abundance_pct" "Species Reads (%)" "Percentage of all reads that sylph assigned to the top species" :width 90))

(def kraken2-top-species
  (text "kraken2_top_taxon" "Top Species"
        "Species with the most reads by kraken2's own count, which leaves out reads that several species share"
        :width 185))

(def kraken2-top-species-reads
  (number "kraken2_top_pct" "Species Reads (%)"
          "Percentage of the classified reads that are the top species, by kraken2's own count.\nEarlier versions of the pipeline didn't put it in the results."
          :width 90))

(def bracken-top-species
  (text "bracken_top_species" "Top Species"
        "Most abundant species by Bracken's estimate, which shares out the reads that kraken2 couldn't assign to one species.\nIt isn't reliable if kraken2 itself found few reads of that species. Only run for Illumina."
        :width 185))

(def bracken-top-species-reads
  (number "bracken_top_pct" "Species Reads (%)"
          "Percentage of the classified reads that are the top species, by Bracken's estimate"
          :width 90))

(def species-check-result
  (assoc species-verdict :header "Result"))

(def species-check-tool
  (text "species_id_method" "Tool" "Which tool decided the result, chosen by project or sample type" :width 70))

;; Views
;;
;; Each view should fit on a 1900 pixel wide screen without scrolling sideways, so
;; keep the total of its columns' widths under 1860.

(def overview
  "The columns that answer the main questions about each library: is it the
  right organism, is it contaminated, is there enough data, and is it good
  quality?

  speccheck isn't run if the species check fails, so its result must always
  be shown along with the species check."
  [library-id
   (assoc project-id :width 150)
   (text "sample_type" "Sample Type" "Sample type, from the samplesheet" :width 130)
   (text "control" "Control" "Whether the library is a positive or negative control. Blank if it isn't one, or was analyzed with an earlier version of the pipeline." :width 80)
   sample-qc
   (assoc expected-taxa :width 150)
   species-verdict
   (assoc top-species :width 150)
   top-species-reads
   assembly-verdict
   (assoc assembly-checks-not-passed :width 125)
   any-failed-tasks
   host-reads
   trimmed-bases
   clean-bases
   clean-depth])

(def main-views
  "Views offered as tabs, in order. `views` adds the \"Failed Tasks\" and \"All Fields\" views.

  One with :results is about a step that isn't done for every library, and only shows the
  libraries that have a value in it (see `libraries-in-view`). :results is what to call
  those values."
  [{:id :overview
    :label "Overview"
    :columns overview}

   ;; The answer, and what each tool found. The evidence for it is in the next view,
   ;; which repeats some columns so that there's no need to go back and forth.
   {:id :species
    :label "Species"
    :columns
    [library-id
     expected-taxa
     (group "Species Check"
            species-check-result
            species-check-tool
            (number "species_expected_pct" "Expected Taxa Reads (%)"
                    "Percentage of the reads that the tool identified that are in the expected taxa, which decides the result.\nFor kraken2, it's Bracken's estimate if there is one. Earlier versions of the pipeline didn't record it for sylph."
                    :width 110)
            (text "species_group" "Species Group"
                  "The group of species that the top species is in, if any. A group's members count as the same species, because they can't be told apart reliably. So finding one of them is a match for any other."
                  :width 150
                  :group-tooltip? true))
     (group "sylph" sylph-top-species sylph-top-species-reads)
     (group "kraken2" kraken2-top-species kraken2-top-species-reads)
     (group "Bracken" bracken-top-species bracken-top-species-reads)]}

   {:id :species-numbers
    :label "Species Details"
    :columns
    [library-id
     (assoc expected-taxa :width 140)
     (group "Species Check" species-check-result species-check-tool)
     (group "sylph"
            (number "sylph_expected_pct" "Expected Taxa Reads (%)"
                    "Percentage of the reads that sylph identified that are in the expected taxa.\nEarlier versions of the pipeline didn't record it."
                    :width 110)
            (assoc sylph-top-species :width 150)
            (assoc sylph-top-species-reads :width 80)
            (number "sylph_top_adjusted_ani_pct" "ANI (%)" "Average nucleotide identity to the top genome" :width 70)
            (integer "sylph_n_hits" "Genomes Found" "Number of genomes found" :width 85)
            (number "sylph_classified_pct" "Classified (%)" "Percentage of all reads assigned to any genome" :width 90))
     (group "kraken2"
            (number "kraken2_expected_pct" "Expected Taxa Reads (%)"
                    "Percentage of the classified reads that are in the expected taxa, by kraken2's own count"
                    :width 110)
            (assoc kraken2-top-species :width 150)
            (assoc kraken2-top-species-reads :width 80)
            (number "kraken2_classified_pct" "Classified (%)" "Percentage of all reads classified" :width 90))
     (group "Bracken"
            (number "bracken_expected_pct" "Expected Taxa Reads (%)"
                    "Percentage of the classified reads that are in the expected taxa, by Bracken's estimate"
                    :width 110)
            (assoc bracken-top-species :width 150)
            (assoc bracken-top-species-reads :width 80))]}

   {:id :depth
    :label "Reads & Depth"
    :columns
    [library-id
     (megabases "raw_bases" "Raw Bases (Mb)" "Bases sequenced")
     trimmed-bases
     clean-bases
     host-reads
     (number "fastp_duplication_pct" "Duplication (%)" "Duplicate reads, estimated by fastp. Illumina only.")
     (megabases "naive_target_size_bp" "Target Size (Mb)" "Genome size used to estimate depth")
     (text "naive_target_size_source" "Size Source" "Where the target size came from: the samplesheet, the reference genome, or a table of species")
     (number "naive_raw_depth_x" "Raw Depth (x)" "Raw bases / target size")
     (number "naive_clean_depth_x" "Clean Depth (x)" "Clean bases / target size")]}

   {:id :alignment
    :label "Alignment"
    :results "alignment results"
    :columns
    [library-id
     {:field "alignment_reference" :header "Reference" :type :reference :width 150
      :doc "Genome that the reads were aligned to. NCBI assemblies link to their record.\nUsually a representative of the species, not the library's own strain."}
     (number "alignment_mean_depth_x" "Mean Depth (x)" "Mean depth over the reference")
     (number "alignment_median_depth_x" "Median Depth (x)" "Median depth over the reference")
     (fraction-as-percent "alignment_ref_bases_at_10x_frac" "Covered at 10x (%)" "Percentage of the reference covered at least 10 times")
     (fraction-as-percent "alignment_ref_bases_at_30x_frac" "Covered at 30x (%)" "Percentage of the reference covered at least 30 times")
     (fraction-as-percent "alignment_ref_bases_at_50x_frac" "Covered at 50x (%)" "Percentage of the reference covered at least 50 times")
     (fraction-as-percent "alignment_reads_aligned_frac" "Reads Aligned (%)" "Percentage of reads that aligned to the reference")
     (integer "alignment_median_insert_size_bp" "Insert Size (bp)" "Median insert size. Paired Illumina reads only.")]}

   {:id :assembly
    :label "Assembly"
    :results "assembly results"
    :columns
    [library-id
     assembly-verdict
     assembly-checks-not-passed
     (text "assembler" "Assembler" "Assembler used" :width 85)
     (integer "assembly_n_contigs" "Contigs" "Number of contigs" :width 80)
     (megabases "assembly_total_length_bp" "Length (Mb)" "Total assembly length" :width 80)
     (integer "assembly_n50_bp" "N50 (bp)" "Assembly N50" :width 90)
     (number "assembly_genome_fraction_pct" "Genome Fraction (%)" "Percentage of the reference covered by the assembly" :width 90)
     (group "CheckM2"
            (number "assembly_checkm2_completeness_pct" "Completeness (%)" "Estimated completeness" :width 110)
            (number "assembly_checkm2_contamination_pct" "Contamination (%)" "Estimated contamination" :width 110))
     (group "BUSCO"
            (number "assembly_busco_complete_pct" "Complete (%)" "Complete genes, both single-copy and duplicated" :width 90)
            (number "assembly_busco_duplicated_pct" "Duplicated (%)" "Duplicated genes" :width 95)
            (number "assembly_busco_missing_pct" "Missing (%)" "Missing genes" :width 80))]}])

(def failed-tasks-view
  "Unlike the other views, this has a row for each of the run's :failed_tasks."
  {:id :failed-tasks
   :label "Failed Tasks"
   :columns
   [{:field "tag" :header "Library ID" :type :id
     :doc "Some steps are for something else: e.g. for FETCH_REFERENCE_GENOME, this is the accession of the genome"}
    (text "process" "Step" "The pipeline process that failed" :width 220)
    (integer "exit_status" "Exit Status" "Exit status of the last attempt. 137 usually means that it ran out of memory. Blank if there wasn't one.")
    (integer "attempts" "Attempts" "Number of times that it was tried" :width 90)
    (text "likely_cause" "Likely Cause" "Guessed from the exit status. Blank if it could be anything." :width 180)
    (text "message" "Message" "The last few lines that the step printed. Blank if it printed nothing, or was run with an older version of the pipeline.\nThe full log is in the analysis output directory, in summary/failed_task_logs." :width 500)]})

(def ^:private assembly-check-labels
  "Labels for the metrics that speccheck checks. The same one can come from more
  than one tool, or be checked twice under different names."
  {"Completeness" "Completeness"
   "Completeness_Specific" "Completeness"
   "Contamination" "Contamination"
   "# contigs" "Contigs"
   "# contigs (>= 0 bp)" "Contigs"
   "Total_Contigs" "Contigs"
   "no_of_contigs" "Contigs"
   "N50" "N50"
   "N50 (scaffolds)" "N50"
   "Contig_N50" "N50"
   "longest" "Longest Contig"
   "Genome size (bp)" "Genome Size"
   "Genome_Size" "Genome Size"
   "Total length" "Genome Size"
   "Total length (>= 0 bp)" "Genome Size"
   "GC" "GC"
   "GC (%)" "GC"
   "GC_Content" "GC"
   "Total_Coding_Sequences" "Coding Seqs"
   "Ns per 100 kbp" "Ns"
   "Complete" "BUSCO Complete"
   "Missing" "BUSCO Missing"
   "species_name" "Species"
   "speciesName" "Species"
   "genusName" "Genus"
   "confidence" "Species Confidence"
   "number_of_genomes" "Genomes Found"
   "top_sequence_abundance_percent" "Species Reads"
   "after_filtering_q30_rate" "Q30"
   "Depth" "Depth"})

(defn split-reasons
  "The separate reasons in speccheck's `reasons`, which look like
  \"Checkm.Completeness >=91 (qualibact-v1.1); N50 <15000.0\"."
  [reasons]
  (->> (str/split (or reasons "") #";")
       (map str/trim)
       (remove #{"" "none"})))

(defn check-label
  "The label of the check in one of speccheck's reasons. One that isn't known is shown
  by its own name."
  [reason]
  (let [;; The tool's name. Depth has one for each type of reads.
        check (str/replace reason #"^(DepthParser\.\w+|[A-Za-z]\w*)\.(?=\S)" "")
        ;; Names can contain spaces and comparisons, so look for the known ones first.
        known (filter #(str/starts-with? (str check " ") (str % " ")) (keys assembly-check-labels))]
    (if (seq known)
      (assembly-check-labels (apply max-key count known))
      (first (str/split check #" ")))))

(defn assembly-checks
  "The labels of the checks in speccheck's `reasons`, each only once. nil if there are
  none."
  [reasons]
  (->> (split-reasons reasons) (map check-label) distinct seq))

(defn leaf-columns
  "The columns in `columns`, including those inside groups."
  [columns]
  (mapcat #(or (:columns %) [%]) columns))

(defn libraries-in-view
  "The `records` of the libraries that a view shows: all of them, unless it has :results.
  Then it's only those with a value in any of its columns, other than their ID."
  [{:keys [results columns]} records]
  (if results
    (let [fields (into [] (comp (map :field) (remove #{(:field library-id)}) (map keyword)) (leaf-columns columns))]
      (filterv (fn [record] (some #(some? (get record %)) fields)) records))
    records))

(def ^:private known-columns
  "Columns that have a place in some view, in the order they're shown."
  (mapcat (comp leaf-columns :columns) main-views))

(def ^:private known-fields
  (vec (distinct (map :field known-columns))))

(def ^:private known-number-fields
  (into #{} (comp (filter #(= :number (:type %))) (map :field)) known-columns))

(defn- verdict-field?
  "Whether a field has a verdict. Not all of those are in one of the `main-views`."
  [field]
  (or (str/ends-with? field "_verdict")
      (some #(and (= :verdict (:type %)) (= field (:field %))) known-columns)))

(defn col-id
  "Columns with the same ID in different views are the same column, so they share
  their filter and sorting."
  [column]
  (or (:col-id column) (:field column)))

(def ^:private list-fields
  "Fields that aren't a single value, so they can't be columns."
  #{"assembly_checks"})

(defn all-fields-columns
  "A column for every field in `records`, under its original name and without
  any scaling: the known fields first, then the rest alphabetically."
  [records]
  (let [present (into #{} (comp (mapcat keys) (map name) (remove list-fields)) records)
        known (filter present known-fields)
        other (sort (set/difference present (set known-fields)))]
    (for [field (concat known other)]
      (if (= field (:field library-id))
        library-id
        {:field field
         ;; Unlike the same field in other views, this isn't scaled.
         :col-id (str "raw:" field)
         :header field
         :width 200
         :starts-with? (boolean (verdict-field? field))
         :type (if (or (known-number-fields field)
                       (some #(number? (get % (keyword field))) records))
                 :number
                 :text)}))))

(defn views
  "All of the views offered as tabs, for a run's library QC `records`."
  [records]
  (conj main-views
        failed-tasks-view
        {:id :all
         :label "All Fields"
         :fit? false
         :columns (all-fields-columns records)}))

(defn other-columns
  "The columns of `views` that aren't in the one with ID `view-id`. Those of the
  \"Failed Tasks\" view aren't included, since it isn't about libraries."
  [views view-id]
  (let [library-views (remove #(= (:id failed-tasks-view) (:id %)) views)
        columns-of (comp leaf-columns :columns)
        shown (into #{} (comp (filter #(= view-id (:id %))) (mapcat columns-of) (map col-id)) library-views)]
    (->> (mapcat columns-of library-views)
         (remove (comp shown col-id))
         (reduce (fn [by-id column] (update by-id (col-id column) #(or % column))) {})
         vals
         (sort-by col-id)
         vec)))

(defn column-label
  "A name for the column with ID `id` that makes sense outside its view, e.g.
  \"sylph Verdict\"."
  [views id]
  (or (first (for [{:keys [columns]} views
                   {:keys [header columns] :as column} columns
                   leaf (or columns [column])
                   :when (= id (col-id leaf))]
               (if columns (str header " " (:header leaf)) (:header leaf))))
      id))
