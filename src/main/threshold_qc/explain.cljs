(ns threshold-qc.explain
  "Explains how a library's QC results were decided, from its library QC record.

  The rules themselves are threshold's: see bin/check_species.py for the species
  check, and docs/usage.md (\"speccheck criteria\") for assembly QC. Nothing here
  decides anything: if the record doesn't say why, neither does the explanation."
  (:require [clojure.string :as str]
            [threshold-qc.columns :as columns]))

(defn format-number
  "`value` with `decimals` decimal places, and commas between thousands."
  [value decimals]
  (.toLocaleString value "en-CA" #js {:minimumFractionDigits decimals :maximumFractionDigits decimals}))

(defn too-small
  "What to show for a `value` that isn't zero, but would be rounded to it, e.g. \"<0.01\".
  nil for any other."
  [value decimals]
  (let [smallest (js/Math.pow 10 (- decimals))]
    (when (and (pos? value) (zero? (js/Number (.toFixed value decimals))))
      (str "<" (.toFixed smallest decimals)))))

(defn- format-cutoff
  "Like `format-number`, but without trailing zeros: at least 91%, not 91.00%."
  [value decimals]
  (.toLocaleString value "en-CA" #js {:maximumFractionDigits decimals}))

;; Assembly QC

(def ^:private check-metrics
  "What the checks (by their label, see `threshold-qc.columns/check-label`) measure.
  `:field` is where the library QC record has the measurement, if it has. A measurement
  is multiplied by `:scale`, as is the cutoff, before it's shown."
  {"Completeness" {:field :assembly_checkm2_completeness_pct :unit "%" :decimals 2 :percent? true
                   :about "How much of the species' expected gene set was found in the assembly"}
   "Contamination" {:field :assembly_checkm2_contamination_pct :unit "%" :decimals 2
                    :about "Genes that should only be there once, but were found more often"}
   "Contigs" {:field :assembly_n_contigs :decimals 0
              :about "Number of pieces that the assembly is in"}
   "N50" {:field :assembly_n50_bp :unit " bp" :decimals 0
          :about "Half of the assembly is in contigs at least this long"}
   "Genome Size" {:field :assembly_total_length_bp :scale 1e-6 :unit " Mb" :decimals 2
                  :about "Total length of the assembly, compared with what's usual for the species"}
   "BUSCO Complete" {:field :assembly_busco_complete_pct :unit "%" :decimals 1 :percent? true
                     :about "Genes shared by nearly all of the lineage that were found complete"}
   "BUSCO Missing" {:field :assembly_busco_missing_pct :unit "%" :decimals 1
                    :about "Genes shared by nearly all of the lineage that weren't found"}
   "Species Reads" {:field :sylph_top_sequence_abundance_pct :unit "%" :decimals 2 :percent? true
                    :about "Percentage of all reads that sylph assigned to the most abundant species"}
   "Genomes Found" {:field :sylph_n_hits :decimals 0
                    :about "Number of genomes that sylph found in the reads"}
   "Depth" {:field :alignment_mean_depth_x :unit "x" :decimals 1
            :about "Mean depth over the reference genome"}
   "GC" {:unit "%" :decimals 2 :about "GC content of the assembly"}
   "Coding Seqs" {:decimals 0 :about "Number of genes predicted in the assembly"}
   "Longest Contig" {:unit " bp" :decimals 0 :about "Length of the longest contig"}
   "Ns" {:decimals 0 :about "Unknown bases in the assembly, per 100 kb"}
   "Q30" {:scale 100 :unit "%" :decimals 1 :percent? true
          :about "Percentage of bases with a quality score of at least 30, after trimming"}
   "Species" {:about "The species that the result was for"}})

(def ^:private check-order
  ["Species" "Genomes Found" "Species Reads" "Q30" "Depth" "Contamination" "Completeness" "BUSCO Complete" "BUSCO Missing"
   "Genome Size" "GC" "Contigs" "N50" "Longest Contig" "Coding Seqs" "Ns"])

(def ^:private source-names
  [[#"^qualibact" "QualiBact"]
   [#"^speccheck-default" "speccheck default"]
   [#"^threshold" "threshold default"]
   [#"^bactscout" "BactScout"]])

(defn- source-name [source]
  (or (some (fn [[pattern source-name]] (when (re-find pattern source) source-name)) source-names)
      source))

(defn parse-reason
  "Parse one of the reasons in :speccheck_reasons into a map with the check's :label, and
  the rule that wasn't met: :op (:>=, :<=, := , :> , :< or :regex) and :value (a string).

  There are two kinds, which mean opposite things. speccheck's own give the rule, and
  where it's from: \"Checkm.Completeness >=91 (qualibact-v1.1)\" had to be at least 91.
  Those from its comparison with QualiBact say what was wrong instead:
  \"N50 <15000.0\" was less than 15000."
  [reason]
  (let [[_ rule source] (re-matches #"(.*\S) \(([^()]*)\)" reason)
        [_ _ op value] (re-matches #"(.*) (>=|<=|=|<|>|regex)(\S.*)" (or rule reason))
        ;; Without an operator, what looked like the source is part of the name.
        source (when op source)]
    {:label (columns/check-label reason)
     :op (when op
           (if source
             (keyword op)
             ({"<" :>= ">" :<= "<=" :> ">=" :<} op (keyword op))))
     :value value
     :source (if source (source-name source) "QualiBact")
     :qualibact-comparison? (and (some? op) (nil? source))
     :reason reason}))

(defn- meets? [op measured cutoff]
  (case op
    :>= (>= measured cutoff)
    :<= (<= measured cutoff)
    :> (> measured cutoff)
    :< (< measured cutoff)
    := (= measured cutoff)
    nil))

(defn- rule-text [{:keys [op value]} cutoff-text]
  (case op
    :>= (str "At least " cutoff-text)
    :<= (str "At most " cutoff-text)
    :> (str "More than " cutoff-text)
    :< (str "Less than " cutoff-text)
    := (str "Exactly " cutoff-text)
    :regex (str/replace value #"^\^|\$$" "")
    nil))

(defn- severity
  "Whether the check in a parsed reason was failed (\"FAIL\") or only gave a warning
  (\"WARN\"). nil if the record doesn't tell. The overall result is the worse of
  speccheck's own, which isn't recorded, and that of its comparison with QualiBact.
  speccheck only gives the reasons for its worst result, so they're all the same."
  [{:keys [qualibact-comparison?]} {:keys [speccheck_overall_qc speccheck_qualibact_qc]}]
  (cond
    (= "WARN" speccheck_overall_qc) "WARN"
    (and qualibact-comparison? (= "WARN" speccheck_qualibact_qc)) "WARN"
    (and (not qualibact-comparison?) (= "FAIL" speccheck_overall_qc) (not= "FAIL" speccheck_qualibact_qc)) "FAIL"))

(defn failed-checks
  "The assembly QC checks that a library didn't pass. The same rule for the same metric,
  checked by several tools, is only given once. Each has:

    :label, :about  the metric
    :needed         the rule, in words
    :measured       the measurement, as text. nil if the record doesn't have it.
    :contradicts?   whether that measurement meets the rule. The check must have used a
                    different one, e.g. from another tool.
    :value, :cutoff, :op, :percent?  the same as numbers, for a chart. Only if it has both.
    :severity       \"FAIL\", \"WARN\", or nil if it isn't known
    :sources        where the rule is from
    :reasons        speccheck's own words"
  [{:keys [speccheck_reasons species_top_name] :as record}]
  (let [checks (for [reason (columns/split-reasons speccheck_reasons)
                     :let [{:keys [label op value source] :as parsed} (parse-reason reason)
                           {:keys [field scale unit decimals percent? about] :or {scale 1 decimals 2}} (check-metrics label)
                           cutoff (when (and value (re-matches #"-?[\d.]+(e[+-]?\d+)?" value)) (js/parseFloat value))
                           measured (get record field)
                           contradicts? (boolean (and (number? measured) cutoff (meets? op measured cutoff)))]]
                 (cond-> {:label label
                          :about about
                          :needed (rule-text parsed (if cutoff (str (format-cutoff (* scale cutoff) decimals) unit) value))
                          :measured (cond
                                      (number? measured) (str (format-number (* scale measured) decimals) unit)
                                      (and (= label "Species") species_top_name) species_top_name)
                          :contradicts? contradicts?
                          :severity (severity parsed record)
                          :source source
                          :reason reason}
                   (and (number? measured) cutoff (not contradicts?)) (assoc :value (* scale measured)
                                                                             :cutoff (* scale cutoff)
                                                                             :op op
                                                                             :percent? percent?)))]
    (->> (group-by (juxt :label :needed) checks)
         ;; group-by doesn't keep the order.
         (sort-by (fn [[_ [{:keys [reason]}]]] (count (take-while #(not= reason (:reason %)) checks))))
         (mapv (fn [[_ same]]
                 (-> (first same)
                     (dissoc :source :reason)
                     (assoc :severity (or (some #{"FAIL"} (map :severity same)) (some :severity same))
                            :sources (vec (distinct (map :source same)))
                            :reasons (mapv :reason same))))))))

(def ^:private tool-names
  {"Checkm" "CheckM2", "Quast" "QUAST", "Busco" "BUSCO", "Sylph" "sylph", "Fastp" "fastp", "Depth" "riker"})

(def ^:private statuses ["FAIL" "WARN" "PASS" "NOT_EVALUATED"]) ; worst first

(defn- limits
  "Combine the rules for a metric into the range that passes, and the one that doesn't
  fail: each has a :lower and an :upper end, if it has any. Of several rules, the
  strictest counts."
  [checks]
  (let [cutoffs (fn [operators columns]
                  (for [check checks
                        :when (operators (:operator check))
                        column columns
                        :let [cutoff (get check column)]
                        :when (number? cutoff)]
                    cutoff))
        strictest (fn [f values] (when (seq values) (apply f values)))
        both [:warn_cutoff :fail_cutoff]]
    {:passes {:lower (strictest max (cutoffs #{">=" ">"} both))
              :upper (strictest min (cutoffs #{"<=" "<"} both))}
     :not-fails {:lower (strictest max (cutoffs #{">=" ">"} [:fail_cutoff]))
                 :upper (strictest min (cutoffs #{"<=" "<"} [:fail_cutoff]))}}))

(defn all-checks
  "Every assembly QC check that was made, in one row for each metric, even if several
  tools or rules checked it: those that weren't passed first. nil if the record doesn't
  have them, because an earlier version of threshold was used. Each has:

    :label, :about  the metric
    :status         the worst result of its checks
    :measured       the measurement, as text. With the tools' names if they differ.
    :passes, :fails what passes, and what fails, in words. :fails is nil if nothing does.
    :chart          for metrics that have limits: the :values, the :passes and :not-fails
                    ranges (see `limits`), and whether they're a :percent?
    :details        each separate check, in words"
  [{:keys [assembly_checks]}]
  (when assembly_checks
    (->> (group-by (comp columns/check-label :metric) assembly_checks)
         (map (fn [[label checks]]
                (let [{:keys [scale unit decimals percent? about] :or {scale 1 decimals 2}} (check-metrics label)
                      scaled #(if (number? %) (* scale %) %)
                      checks (map #(-> % (update :value scaled) (update :warn_cutoff scaled) (update :fail_cutoff scaled)) checks)
                      cutoff-text #(if (number? %) (str (format-cutoff % decimals) unit) (str/replace (str %) #"^\^|\$$" ""))
                      value-text #(if (number? %) (str (format-number % decimals) unit) %)
                      ;; The comparison with QualiBact uses the other tools' measurements.
                      by-tool (->> (or (seq (remove #(= "QualiBact" (:tool %)) checks)) checks)
                                   (filter (comp some? :value))
                                   (map (juxt #(tool-names (:tool %) (:tool %)) (comp value-text :value)))
                                   distinct)
                      {:keys [passes not-fails] :as ranges} (limits checks)
                      exact (some #(when (#{"=" "regex"} (:operator %)) %) checks)
                      worst (some (set (map :status checks)) statuses)]
                  {:label label
                   :about about
                   :status worst
                   :measured (cond
                               (empty? by-tool) nil
                               (apply = (map second by-tool)) (second (first by-tool))
                               :else (str/join ", " (map #(str/join " " %) by-tool)))
                   :passes (let [{:keys [lower upper]} passes]
                             (cond
                               exact (str (when (= "=" (:operator exact)) "Exactly ") (cutoff-text (or (:warn_cutoff exact) (:fail_cutoff exact))))
                               (and lower upper) (str (format-cutoff lower decimals) " to " (cutoff-text upper))
                               lower (str "At least " (cutoff-text lower))
                               upper (str "At most " (cutoff-text upper))))
                   :fails (let [{:keys [lower upper]} not-fails]
                            (cond
                              (:fail_cutoff exact) "Anything else"
                              (or lower upper) (str/join " or " (remove nil? [(when lower (str "Under " (cutoff-text lower)))
                                                                              (when upper (str (if lower "over " "Over ") (cutoff-text upper)))]))))
                   :chart (when-let [values (seq (distinct (filter number? (map :value checks))))]
                            (when (some some? (vals passes))
                              (assoc ranges :values values :percent? percent?)))
                   :details (for [{:keys [tool metric value operator warn_cutoff fail_cutoff source status]} checks]
                              (str status ": " (tool-names tool tool) " " metric " " (value-text value) " (must be " operator " "
                                   (str/join ", or " (remove nil? [(when (some? warn_cutoff) (str (cutoff-text warn_cutoff) " to pass"))
                                                                   (when (some? fail_cutoff) (str (cutoff-text fail_cutoff) " not to fail"))]))
                                   "; " source ")"))})))
         (sort-by (juxt #(.indexOf (to-array statuses) (:status %)) #(.indexOf (to-array check-order) (:label %)) :label)))))

(defn- count-text [n singular]
  (str n " " singular (when (not= 1 n) "s")))

(defn assembly-qc
  "How the assembly QC result was decided, in words."
  [{:keys [speccheck_overall_qc sample_type control assembly_n_contigs species_verdict] :as record}]
  (let [n (count (failed-checks record))
        by-status (frequencies (map :status (all-checks record)))
        made (reduce + (vals (dissoc by-status "NOT_EVALUATED")))]
    (cond
      (and speccheck_overall_qc (pos? made))
      (str (if (= made (by-status "PASS"))
             (str "Passed all " (count-text made "check") ".")
             (str (count-text made "check") ": "
                  (str/join ", " (for [[status text] [["FAIL" "failed"] ["WARN" "gave a warning"] ["PASS" "passed"]]
                                       :when (by-status status)]
                                   (str (by-status status) " " text)))
                  ". The result is that of the worst one.")))

      (= "PASS" speccheck_overall_qc)
      "The assembly passed, but this analysis didn't record which checks were made. Later versions of the pipeline do."

      (and speccheck_overall_qc (zero? n))
      "The checks that it didn't pass weren't recorded."

      speccheck_overall_qc
      (str (if (= 1 n) "One check wasn't passed. " (str n " checks weren't passed. "))
           "The result is that of the worst one. This analysis didn't record the checks that were passed"
           (when (= "FAIL" speccheck_overall_qc) ", or that only gave a warning")
           ". Later versions of the pipeline do.")

      (and sample_type (not= "isolate" sample_type))
      (str "Not done: it's only for isolates, and the sample type is \"" sample_type "\".")

      (and (= "negative" control) (nil? assembly_n_contigs))
      "Not done: negative controls aren't assembled."

      (nil? assembly_n_contigs)
      "Not done: there are no results from an assembly to check."

      (not (contains? #{"match" "mixed" "not_checked"} species_verdict))
      "Not done: the thresholds depend on the species, and the species check didn't confirm it."

      :else
      "Not done. The reason wasn't recorded.")))

;; Sample QC

(defn sample-qc
  "How the sample QC result of a negative control was decided, in words."
  [{:keys [sample_qc sample_qc_reasons trimmed_bases dehost_host_pct]}]
  (let [megabases #(str (or (too-small (/ % 1e6) 2) (format-cutoff (/ % 1e6) 2)) " Mb")
        limit (some->> sample_qc_reasons (re-find #"^trimmed_bases \S+ (?:<=|>) (\d+(?:\.\d+)?)$") second js/Number)]
    (str (cond
           (nil? sample_qc) "Not done: either it isn't known how much data there is, or this version of the pipeline didn't check it."
           (or (nil? trimmed_bases) (nil? limit)) (or sample_qc_reasons "The reason wasn't recorded.")
           (= "PASS" sample_qc) (str "There's little enough data for a negative control: " (megabases trimmed_bases)
                                     " after trimming, and up to " (megabases limit) " is allowed.")
           :else (str "There's too much data for a negative control: " (megabases trimmed_bases)
                      " after trimming, over the limit of " (megabases limit)
                      (if (= "WARN" sample_qc) " for a warning." ".")))
         (when dehost_host_pct
           (str " " (or (too-small dehost_host_pct 2) (format-number dehost_host_pct 2)) "% of the reads were host.")))))

;; Species check

(def kraken2-defaults
  "threshold's default cutoffs, for analyses that didn't record the ones that were used."
  {:min-expected-pct 70
   :min-metagenomic-pct 1
   :min-classified-pct 50})

(defn- percent [value]
  (str (format-number value 2) "%"))

(defn kraken2-expected
  "The share of the classified reads that are in the expected taxa, which kraken2's verdict
  is based on: its :pct, the :cutoff, whether that was :recorded? or is the default (nil if
  the verdict shows that it wasn't), and whether the share was :estimated? by Bracken. nil
  if there's none."
  [{:keys [bracken_expected_pct kraken2_expected_pct kraken2_verdict kraken2_min_expected_pct sample_type]}]
  (when-let [pct (or bracken_expected_pct kraken2_expected_pct)]
    (let [default (kraken2-defaults (if (= "metagenomic" sample_type) :min-metagenomic-pct :min-expected-pct))]
      {:pct pct
       :estimated? (some? bracken_expected_pct)
       :recorded? (some? kraken2_min_expected_pct)
       :cutoff (or kraken2_min_expected_pct
                   (when (case kraken2_verdict
                           "match" (>= pct default)
                           "mismatch" (< pct default)
                           false)
                     default))})))

(defn sylph-expected
  "The same for sylph: the :pct of the reads that it identified that are in the expected
  taxa, and the :cutoff. nil for metagenomic samples, which don't have one, and analyses
  from before sylph's verdict had one."
  [{:keys [sylph_expected_pct sylph_min_expected_pct]}]
  (when (and sylph_expected_pct sylph_min_expected_pct)
    {:pct sylph_expected_pct
     :cutoff sylph_min_expected_pct}))

(defn- share-explanation
  "Why a share of the reads gave a `verdict`. `share` says what it is, and `top-species` is
  the name of the most abundant one."
  [verdict share cutoff top-species]
  (str share ". A match needs at least " (format-cutoff cutoff 2) "%."
       (when-let [top (when top-species (str " The most abundant species is " top-species))]
         (case verdict
           "match" (str top ".")
           "mixed" (str top ", which was expected, so it's likely the right species mixed with something else.")
           "mismatch" (str top ", which wasn't expected.")
           nil))))

(defn- sylph-explanation
  [{:keys [sylph_verdict sylph_top_species_name sylph_top_sequence_abundance_pct sample_type] :as record}]
  (let [found (str (or sylph_top_species_name "the top genome")
                   (when sylph_top_sequence_abundance_pct (str " (" (percent sylph_top_sequence_abundance_pct) " of reads)")))
        metagenomic? (= "metagenomic" sample_type)
        {:keys [pct cutoff]} (sylph-expected record)]
    (cond
      (and pct (#{"match" "mixed" "mismatch"} sylph_verdict))
      (share-explanation sylph_verdict (str (percent pct) " of the reads that sylph identified are in the expected taxa") cutoff sylph_top_species_name)

      :else
      (case sylph_verdict
        "match" (if metagenomic?
                  "sylph found an expected species. For metagenomic samples, it doesn't have to be the most abundant one."
                  (str "The most abundant species that sylph found is " found ", which was expected."))
        "mismatch" (if metagenomic?
                     "sylph didn't find any of the expected species."
                     (str "The most abundant species that sylph found is " found ", which wasn't expected."))
        "no_hit" "sylph didn't find any genome. That's usual for a blank, and can also mean that there were too few reads, or that the species isn't in the database."
        "unresolved" "The top genome that sylph found isn't in the pipeline's list of genomes, so its species isn't known."
        nil))))

(defn sylph-match-rule
  "What sylph's result has to be for a match, in words, if there's no cutoff to show. nil
  if there is, or the result wasn't a match or a mismatch."
  [{:keys [sylph_verdict sample_type assembly_checks] :as record}]
  (when (and (#{"match" "mismatch"} sylph_verdict) (nil? (sylph-expected record)))
    (str "Needed for a match: "
         (if (= "metagenomic" sample_type)
           "any expected species, at any percentage."
           "the most abundant species is an expected one, at any percentage.")
         (when (some #(= ["Sylph" "top_sequence_abundance_percent"] ((juxt :tool :metric) %)) assembly_checks)
           " The percentage is checked separately, under Assembly QC (Species Reads)."))))

(defn- kraken2-explanation
  [{:keys [kraken2_verdict kraken2_classified_pct kraken2_min_classified_pct bracken_top_species kraken2_top_taxon sample_type] :as record}]
  (let [{:keys [pct cutoff estimated? recorded?]} (kraken2-expected record)
        share (when pct
                (str (percent pct) " of the classified reads are in the expected taxa"
                     (when estimated? ", by Bracken's estimate")))
        rule (when cutoff (str "at least " cutoff "% by default"))]
    (cond
      (and recorded? (#{"match" "mixed" "mismatch"} kraken2_verdict))
      (str (share-explanation kraken2_verdict share cutoff (when (not= "metagenomic" sample_type)
                                                             (if estimated? bracken_top_species kraken2_top_taxon)))
           (when (and (= "mixed" kraken2_verdict) (not estimated?))
             " It could also be pure: without Bracken, reads that several species share don't count."))

      :else
      (case kraken2_verdict
        "match" (str share (if rule (str ". A match needs " rule ".") ", which was enough for a match."))
        "mismatch" (str share (if rule (str ". A match needs " rule ".") ", which wasn't enough for a match.")
                        " It doesn't matter which species is the most abundant.")
        "low_classified" (str "kraken2 could only classify " (if kraken2_classified_pct (percent kraken2_classified_pct) "a few")
                              " of the reads, which is too few to say. It needs at least "
                              (if kraken2_min_classified_pct
                                (str kraken2_min_classified_pct "%.")
                                (str (:min-classified-pct kraken2-defaults) "%, unless the pipeline was set up differently.")))
        "no_hit" "kraken2 didn't classify any reads."
        nil))))

(defn species-group
  "What the library's species group means, in words. nil if it isn't in one."
  [{:keys [species_group]}]
  (when species_group
    (str "Species group: " species_group
         ". Its members count as the same species, because they can't be told apart reliably.")))

(defn species-check
  "How the species check's result was decided, in words."
  [{:keys [species_verdict species_id_method expected_taxids sylph_verdict kraken2_verdict] :as record}]
  (let [other-verdict (case species_id_method "sylph" kraken2_verdict "kraken2" sylph_verdict nil)
        other-tool (case species_id_method "sylph" "kraken2" "kraken2" "sylph" nil)]
    (str/join
     " "
     (remove nil?
             [(cond
                (nil? species_verdict) "No result was recorded."
                (= "none" species_id_method) "Not done: the pipeline is set up not to check the species for this project or sample type."
                (and (= "not_checked" species_verdict) (nil? expected_taxids)) "Not done: no expected species was given for the library or its project."
                :else (or (if (= "kraken2" species_id_method)
                            (kraken2-explanation record)
                            (sylph-explanation record))
                          "The reason for this result isn't known to this site."))
              (when (and (#{"match" "mixed" "mismatch"} species_verdict) (#{"match" "mixed" "mismatch"} other-verdict)
                         (not= species_verdict other-verdict))
                (str other-tool " disagrees: by its result, it's " (when (not= "mixed" other-verdict) "a ") other-verdict "."))]))))

;; Run QC

(defn failed-run-metrics
  "The run-level QC metrics that `run` failed, in words."
  [run metrics]
  (let [described (into {} (map (juxt :metric identity)) metrics)]
    (for [{:keys [metric value threshold pass_above_or_below pass_fail]} (get-in run [:run_qc_check :checked_metrics])
          :when (= "FAIL" pass_fail)
          :let [{:keys [header unit decimals]} (described metric)]]
      (str (str/replace (or header metric) #" \([^)]*\)$" "") " is "
           (if (number? value) (format-cutoff value (or decimals 2)) "unknown") unit
           (when (some? threshold)
             (str " (must be " (when pass_above_or_below (str pass_above_or_below " ")) threshold unit ")"))))))

;; Comparison with other libraries

(defn median [values]
  (let [sorted (vec (sort values))
        n (count sorted)
        middle (quot n 2)]
    (cond
      (zero? n) nil
      (odd? n) (sorted middle)
      :else (/ (+ (sorted (dec middle)) (sorted middle)) 2))))
