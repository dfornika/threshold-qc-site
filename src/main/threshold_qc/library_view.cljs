(ns threshold-qc.library-view
  "A dialog with everything about one library: first how its QC results were decided
  (in words, from `threshold-qc.explain`), then how it compares with the rest of its
  run, then all of its measurements."
  (:require [clojure.string :as str]
            [reagent.core :as r]
            [threshold-qc.columns :as columns]
            [threshold-qc.components :as c]
            [threshold-qc.explain :as explain]))

;; Small parts

(defn- verdict-chip [verdict]
  [:span.verdict-chip {:class (c/verdict-class verdict)} (or verdict "none")])

(defn- neutral-chip
  "A verdict that isn't coloured for negative controls, where it isn't good or bad."
  [{:keys [control]} verdict]
  (if (= "negative" control)
    [:span.verdict-chip verdict]
    [verdict-chip verdict]))

(defn- section [title verdict & children]
  (into [:section.library-section
         [:h3 title (cond
                      (string? verdict) [verdict-chip verdict]
                      verdict verdict)]]
        children))

(defn- pct-of [value maximum]
  (str (* 100 (/ (min maximum (max 0 value)) maximum)) "%"))

;; Charts

(defn- share-bar
  "One bar for all of the reads, split into `parts`: [label percentage class] each.
  `cutoff`, if there is one, is the percentage that the first part has to reach.
  `note` explains what a match needs, if that isn't a cutoff."
  [{:keys [title parts cutoff note]}]
  (let [parts (filter (fn [[_ pct]] (pos? pct)) parts)
        text (fn [[label pct]] (str label ": " (explain/format-number pct 2) "%"))]
    [:figure.share
     [:figcaption title]
     [:div.share-bar {:role "img" :aria-label (str/join ", " (map text parts))}
      (for [[label pct class :as part] parts]
        ^{:key label} [:div {:class (str "share-part " class) :style {:flex-grow pct} :title (text part)}])
      (when cutoff [:div.share-cutoff {:style {:left (str cutoff "%")}}])]
     [:div.share-legend
      (for [[label pct class] parts]
        ^{:key label}
        [:span [:span {:class (str "share-key " class)}] label " " [:strong (explain/format-number pct 2) "%"]])
      (when cutoff [:span [:span.share-cutoff-key] "Needed for a match"])]
     (when note [:p.share-note note])]))

(defn- cutoff-chart
  "Where a value is, compared with the range that passes (shaded)."
  [{:keys [value cutoff op percent? passed?]}]
  (let [maximum (if percent? 100 (* 1.25 (max value cutoff)))
        x (pct-of cutoff maximum)
        above? (contains? #{:>= :>} op)]
    [:svg.cutoff-chart {:role "img"
                        :aria-label (str "Measured " (explain/format-number value 2) ", cutoff " (explain/format-number cutoff 2))}
     [:rect.cutoff-track {:x 0 :y 7 :width "100%" :height 8 :rx 4}]
     (when-not (= := op)
       [:rect.cutoff-passes {:x (if above? x 0) :y 7 :height 8 :rx 4
                             :width (if above? (pct-of (- maximum cutoff) maximum) x)}])
     [:line.cutoff-line {:x1 x :x2 x :y1 1 :y2 21}]
     [:circle {:class (if passed? "cutoff-value cutoff-value-passed" "cutoff-value")
               :cx (pct-of value maximum) :cy 11 :r 5}]]))

(defn- limits-chart
  "Where the measurements are, compared with what passes, gives a warning and fails."
  [{:keys [values passes not-fails percent?]}]
  (let [ends (filter some? (mapcat vals [passes not-fails]))
        lowest (apply min (concat values ends))
        highest (apply max (concat values ends))
        margin (* 0.25 (- highest lowest))
        [low high] (cond
                     ;; Zoom in on ranges: the genome size and GC content are never near 0.
                     (and (:lower passes) (:upper passes)) [(- lowest margin) (+ highest margin)]
                     percent? [0 100]
                     :else [0 (* 1.25 highest)])
        x #(* 100 (/ (- (min high (max low %)) low) (max (- high low) 1e-9)))
        zone (fn [class {:keys [lower upper]}]
               (let [start (x (or lower low))
                     end (x (or upper high))]
                 [:rect {:class class :y 5 :height 12 :x (str start "%") :width (str (max 0 (- end start)) "%")}]))]
    [:svg.cutoff-chart {:role "img" :aria-label "The measurement, compared with the limits"}
     [zone "zone-fail" nil]
     [zone "zone-warn" not-fails]
     [zone "zone-pass" passes]
     (for [value values]
       ^{:key value} [:circle.strip-this {:cx (str (x value) "%") :cy 11 :r 5.5}])]))

(defn- strip-plot
  "A dot for each library, with this one on top, and a line at the median."
  [{:keys [value others median show]}]
  (let [everything (cons value others)
        low (apply min everything)
        high (apply max everything)
        x #(if (= low high) "50%" (str (+ 2 (* 96 (/ (- % low) (- high low)))) "%"))]
    [:svg.strip-plot {:role "img" :aria-label (str "From " (show low) " to " (show high) ", median " (show median))}
     [:line.strip-axis {:x1 0 :x2 "100%" :y1 9 :y2 9}]
     (map-indexed (fn [i other] ^{:key i} [:circle.strip-other {:cx (x other) :cy 9 :r 3.5}]) others)
     [:line.strip-median {:x1 (x median) :x2 (x median) :y1 2 :y2 16}]
     [:circle.strip-this {:cx (x value) :cy 9 :r 5.5}]]))

;; How the results were decided

(defn- expected-text [{:keys [expected_taxa expected_taxids_source]}]
  (if expected_taxa
    (str expected_taxa
         (case expected_taxids_source "sample" " (set for this library)" "project" " (set for its project)" ""))
    "Nothing in particular"))

(defn- expected-bar
  "A bar of shares of all reads, although the verdicts go by shares of the ones that the
  tool identified (`classified` percent): the cutoff is drawn where it would be."
  [{:keys [title label pct classified cutoff verdict other unknown note]}]
  (let [of-all #(/ (* % classified) 100)]
    [share-bar {:title title
                :note note
                :cutoff (some-> cutoff of-all)
                :parts [[label (of-all pct) "share-main"]
                        [other (of-all (- 100 pct)) (if (= "mismatch" verdict) "share-unexpected" "share-other")]
                        [unknown (- 100 classified) "share-unknown"]]}]))

(defn- sylph-bar [{:keys [sylph_top_species_name sylph_top_sequence_abundance_pct sylph_classified_pct sylph_verdict] :as record}]
  (when (and sylph_top_sequence_abundance_pct sylph_classified_pct)
    (if-let [{:keys [pct cutoff]} (explain/sylph-expected record)]
      [expected-bar {:title "sylph: all reads" :label "Expected taxa" :pct pct :classified sylph_classified_pct
                     :cutoff cutoff :verdict sylph_verdict :other "Other genomes" :unknown "Not identified"}]
      (let [other (max 0 (- sylph_classified_pct sylph_top_sequence_abundance_pct))]
        [share-bar {:title "sylph: all reads"
                    :note (explain/sylph-match-rule record)
                    :parts [[(or sylph_top_species_name "Top genome") sylph_top_sequence_abundance_pct
                             (if (= "mismatch" sylph_verdict) "share-unexpected" "share-main")]
                            ["Other genomes" other "share-other"]
                            ["Not identified" (max 0 (- 100 sylph_top_sequence_abundance_pct other)) "share-unknown"]]}]))))

(defn- kraken2-bar [{:keys [kraken2_verdict kraken2_classified_pct bracken_top_species bracken_top_pct] :as record}]
  (when kraken2_classified_pct
    (let [{:keys [pct cutoff estimated?]} (explain/kraken2-expected record)
          [label share] (cond
                          pct ["Expected taxa" pct]
                          (and bracken_top_species bracken_top_pct) [bracken_top_species bracken_top_pct])]
      (when share
        [expected-bar {:title (if (or bracken_top_pct estimated?) "kraken2 and Bracken: all reads" "kraken2: all reads")
                       :label label :pct share :classified kraken2_classified_pct
                       :cutoff cutoff :verdict kraken2_verdict :other "Other taxa" :unknown "Not classified"}]))))

(defn- species-section [{:keys [species_verdict species_id_method] :as record}]
  [section "Species Check" [neutral-chip record (or species_verdict "not recorded")]
   [:p (explain/species-check record)]
   (when (= "negative" (:control record))
     [:p "For a negative control, this only says what was found. A match isn't good news."])
   [:dl.facts
    [:dt "Expected"] [:dd (expected-text record)]
    [:dt "Decided by"] [:dd (or species_id_method "Not recorded")]]
   (when-let [group (explain/species-group record)]
     [:p group])
   (if (= "kraken2" species_id_method)
     [:<> [kraken2-bar record] [sylph-bar record]]
     [:<> [sylph-bar record] [kraken2-bar record]])])

(defn- failed-check-rows [checks]
  [:table.checks
   [:thead [:tr [:th "Check"] [:th "Measured"] [:th "Needed"] [:th.checks-chart "Passes in the green"] [:th "Rule from"]]]
   [:tbody
    (for [{:keys [label about needed measured severity sources reasons value contradicts?] :as check} checks]
      ^{:key (str label needed)}
      [:tr {:title (str/join "\n" reasons)}
       [:th {:scope "row"} label (when severity [:<> " " [verdict-chip severity]])
        [:div.checks-about about]]
       [:td.checks-measured (or measured [:span.missing "Not in the summary"])]
       [:td (or needed "Not recorded")]
       [:td (cond
              value [cutoff-chart check]
              contradicts? [:span.checks-about "This value would pass. The check may have used another tool's."])]
       [:td (str/join ", " sources)]])]])

(defn- check-rows [checks]
  [:table.checks
   [:thead [:tr [:th "Check"] [:th "Result"] [:th "Measured"] [:th "Passes"] [:th "Fails"]
            [:th.checks-chart [:span.zone-key.zone-key-pass] "passes " [:span.zone-key.zone-key-warn] "warning " [:span.zone-key.zone-key-fail] "fails"]]]
   [:tbody
    (for [{:keys [label about status measured passes fails chart details]} checks]
      ^{:key label}
      [:tr {:title (str/join "\n" (cons about details))}
       [:th {:scope "row"} label
        (when (#{"FAIL" "WARN"} status) [:div.checks-about about])]
       [:td [verdict-chip (if (= "NOT_EVALUATED" status) "not checked" status)]]
       [:td.checks-measured (or measured [:span.missing "No value"])]
       [:td passes]
       [:td (or fails [:span.missing "Never"])]
       [:td (when chart [limits-chart chart])]])]])

(defn- sample-qc-section [{:keys [control sample_qc] :as record}]
  (when (= "negative" control)
    [section "Sample QC" (or sample_qc "not done")
     [:p (explain/sample-qc record)]]))

(defn- assembly-section [{:keys [speccheck_overall_qc] :as record}]
  (let [all-checks (explain/all-checks record)
        failed-checks (explain/failed-checks record)]
    [section "Assembly QC" (or speccheck_overall_qc "not done")
     [:p (explain/assembly-qc record)]
     (cond
       (seq all-checks) [check-rows all-checks]
       (seq failed-checks) [failed-check-rows failed-checks])]))

(defn- failed-tasks-section [failed-tasks]
  (cond
    (nil? failed-tasks) nil
    (seq failed-tasks)
    [section "Failed Tasks" nil
     [:p "These pipeline steps failed, so their results are missing."]
     [:table.checks
      [:thead [:tr [:th "Step"] [:th "Likely Cause"] [:th "Message"]]]
      [:tbody
       (for [[i {:keys [process likely_cause exit_status message]}] (map-indexed vector failed-tasks)]
         ^{:key i}
         [:tr [:th {:scope "row"} process]
          [:td (or likely_cause (str "Exit status " (or exit_status "not recorded")))]
          [:td (or message [:span.missing "None"])]])]]]))

(defn- run-section [run platform]
  (let [failed (explain/failed-run-metrics run (:metrics platform))]
    (when (= "FAIL" (get-in run [:run_qc_check :overall_qc_pass_fail]))
      [section "Run QC" "FAIL"
       [:p "The whole sequencing run failed its QC, which may have affected this library. "
        (when (seq failed) (str (str/join "; " failed) "."))]])))

;; Comparison with the rest of the run

(def ^:private compared-fields
  ["clean_bases" "naive_clean_depth_x" "dehost_host_pct" "fastp_duplication_pct" "species_top_pct"
   "assembly_n_contigs" "assembly_n50_bp" "assembly_total_length_bp"
   "assembly_checkm2_completeness_pct" "assembly_checkm2_contamination_pct"])

(def ^:private columns-by-field
  (into {} (comp (mapcat (comp columns/leaf-columns :columns)) (map (juxt :field identity)))
        ;; The headers in the overview are the clearest ones on their own.
        (reverse columns/main-views)))

(defn- show-value [{:keys [type scale decimals]} value]
  (cond
    (nil? value) nil
    (= :number type) (let [value (* (or scale 1) value)]
                       (or (explain/too-small value decimals) (explain/format-number value decimals)))
    :else (str value)))

(defonce ^{:private true
           :doc "Whether to compare with the libraries of all projects, not only the library's own."}
  all-projects?
  (r/atom false))

(defn compared-libraries
  "The other libraries to compare one with: those in `records` with the same sample type
  and, unless `all?`, the same project. Controls are left out, because they aren't
  typical: negative ones should have next to nothing in them."
  [{:keys [library_id sample_type project_id]} records all?]
  (filter #(and (not= library_id (:library_id %))
                (nil? (:control %))
                (= sample_type (:sample_type %))
                (or all? (= project_id (:project_id %))))
          records))

(defn- comparison-section [{:keys [sample_type project_id] :as record} records]
  (let [all? @all-projects?
        others (compared-libraries record records all?)
        choice (fn [label for-all?]
                 [:button.choice {:type "button"
                                  :aria-pressed (= all? for-all?)
                                  :on-click #(reset! all-projects? for-all?)}
                  label " (" (count (compared-libraries record records for-all?)) ")"])
        rows (for [field compared-fields
                   :let [k (keyword field)
                         value (get record k)
                         values (filter number? (map k others))]
                   :when (and (number? value) (seq values))]
               [(columns-by-field field) value values])]
    [section "Compared with This Run" nil
     [:div.choices {:role "group" :aria-label "Compare with"}
      [choice (or project_id "No project") false]
      [choice "All projects" true]]
     [:p (if (seq others)
           (str "Each grey dot is another " sample_type " library in this run"
                (if all? ", from any project." (if project_id ", from the same project." ", also without a project."))
                " The blue one is this library, and the line is the median."
                (when (some :control records) " Controls are left out."))
           (str "This run has no other " sample_type " libraries" (if all? "." " from this project.")))]
     (when (seq rows)
       [:table.comparison
        [:thead [:tr [:th] [:th.number "This One"] [:th.comparison-chart "Lowest to highest"] [:th.number "Median"]]]
        [:tbody
         (for [[{:keys [field header doc] :as column} value values] rows
               :let [show #(show-value column %)
                     median (explain/median (cons value values))]]
           ^{:key field}
           [:tr
            [:th {:scope "row" :title doc} header]
            [:td.number.comparison-this (show value)]
            [:td [strip-plot {:value value :others values :median median :show show}]]
            [:td.number (show median)]])]])]))

(defn- coverage-section [record]
  (let [depths [[1 :alignment_ref_bases_at_1x_frac] [10 :alignment_ref_bases_at_10x_frac]
                [30 :alignment_ref_bases_at_30x_frac] [50 :alignment_ref_bases_at_50x_frac]]
        known (filter (fn [[_ field]] (number? (get record field))) depths)
        url (c/ncbi-genome-url (:alignment_reference record))]
    (when (seq known)
      [section "Coverage of the Reference" nil
       (when-let [reference (:alignment_reference record)]
         [:p "Aligned to " (if url [:a {:href url :target "_blank" :rel "noopener noreferrer"} reference] reference)
          ", which is usually a representative of the species, not this library's own strain."])
       [:table.comparison
        [:tbody
         (for [[depth field] known
               :let [pct (* 100 (get record field))]]
           ^{:key depth}
           [:tr
            [:th {:scope "row"} "At least " depth "x"]
            [:td.comparison-this (explain/format-number pct 1) "%"]
            [:td.comparison-chart [:div.meter [:div.meter-fill {:style {:width (pct-of pct 100)}}]]]])]]])))

;; All measurements

(defn- measurements [record]
  [:section.library-section
   [:h3 "All Measurements"]
   [:div.measurements
    (for [{:keys [id label columns]} ;; Everything in these two is somewhere else in the dialog.
          (remove (comp #{:overview :species} :id) columns/main-views)]
      ^{:key id}
      [:div.measurement-group
       [:h4 label]
       [:dl
        (for [{:keys [header columns] :as column} columns
              [i {:keys [field doc] :as leaf}] (map-indexed vector (or columns [column]))
              :when (not (#{"library_id" "assembly_qc_checks"} field))]
          ^{:key field}
          [:<>
           (when (and columns (zero? i)) [:dt.measurement-tool header])
           [:dt {:title doc} (:header leaf)]
           [:dd (or (show-value leaf (get record (keyword field))) [:span.missing "–"])]])]])]])

;; Printing, which is also how to save it as a PDF. The layout is in style.css, under
;; "@media print".

(defn print-file-name
  "What browsers suggest calling the PDF: they use the page's title. The run is first, so
  that files from the same one sort together."
  [run-id library-id]
  (str/join "-" (remove nil? [run-id library-id])))

(defn- css-string [text]
  (str "\"" (str/replace text #"[\"\\\\\n<]" " ") "\""))

(defn- print-details
  "A line for the top of the first page that says where the printout is from, and a footer
  for every page. While it's printing, the page's title is `file-name`."
  [_props]
  (let [file-name (atom nil)
        date-element (atom nil)
        title (atom nil)
        before-print (fn []
                       (when-let [^js element @date-element]
                         (set! (.-textContent element) (c/today-iso-date)))
                       (when-not @title (reset! title js/document.title))
                       (set! js/document.title @file-name))
        after-print (fn []
                      (when @title (set! js/document.title @title))
                      (reset! title nil))]
    (r/create-class
     {:display-name "PrintDetails"
      :component-did-mount (fn [_]
                             (js/window.addEventListener "beforeprint" before-print)
                             (js/window.addEventListener "afterprint" after-print))
      :component-will-unmount (fn [_]
                                (js/window.removeEventListener "beforeprint" before-print)
                                (js/window.removeEventListener "afterprint" after-print)
                                (after-print))
      :reagent-render
      (fn [{:keys [library-id run site demo-message]}]
        (let [{:keys [run_id pipeline_version]} run]
          (reset! file-name (print-file-name run_id library-id))
          [:div.print-only.print-details
           [:style (str "@page { @bottom-left { content: "
                        (css-string (str/join "  ·  " (remove nil? [library-id run_id (when demo-message "DEMO DATA")])))
                        "; } }")]
           (when demo-message [:p [:strong demo-message]])
           [:p (str/join " · " (remove nil? [(when pipeline_version (str "Analyzed with threshold " pipeline_version)) site]))
            " · Printed " [:span {:ref #(reset! date-element %)}]]]))})))

;; The dialog

(defn library-view
  "The dialog. `ids` are the libraries that Previous and Next go through, in order.
  `on-step` is called with -1 or 1 to go to one of those. `failed-tasks` are this
  library's. nil if it isn't known whether any failed. `site` is the site's name and
  version, and `demo-message` is set if it's showing demo data."
  [_props]
  (let [dialog (atom nil)]
    (fn [{:keys [record records run platform failed-tasks ids filtered? site demo-message on-step on-close]}]
      (let [{:keys [library_id project_id sample_type control species_verdict speccheck_overall_qc sample_qc]} record
            index (.indexOf (to-array ids) library_id)
            first? (<= index 0)
            last? (= index (dec (count ids)))]
        [:dialog.library-view
         {:ref (fn [^js el]
                 (reset! dialog el)
                 (when (and el (not (.-open el))) (.showModal el)))
          :aria-label (str "Library " library_id)
          :on-close on-close
          ;; A click on the backdrop is on the dialog itself: its contents cover the rest.
          :on-click #(when (= (.-target %) @dialog) (.close ^js @dialog))
          :on-key-down (fn [^js e]
                         (when-not (or (.-altKey e) (.-ctrlKey e) (.-metaKey e) (.-shiftKey e))
                           (case (.-key e)
                             "ArrowLeft" (do (.preventDefault e) (on-step -1))
                             "ArrowRight" (do (.preventDefault e) (on-step 1))
                             nil)))}
         [:div.library-view-body
          [:header.library-view-header
           [:h2 library_id]
           (when (= "negative" control)
             [:span.library-view-verdicts
              "Sample QC" [verdict-chip (or sample_qc "not done")]])
           [:span.library-view-verdicts
            "Species Check" [neutral-chip record (or species_verdict "not recorded")]]
           [:span.library-view-verdicts
            "Assembly QC" [verdict-chip (or speccheck_overall_qc "not done")]]
           [:span.library-view-context
            (interpose " · " (remove nil? [(when project_id
                                             ^{:key "project"} [c/project-report-link project_id (c/project-report-url run project_id)])
                                           sample_type
                                           (when control (str control " control"))
                                           (:run_id run)]))]
           [:span.library-view-nav
            [:span (inc index) " of " (count ids) (when filtered? " (filtered)")]
            [:button {:type "button" :disabled first? :on-click #(on-step -1) :title "Left arrow key"} "◀ Previous"]
            [:button {:type "button" :disabled last? :on-click #(on-step 1) :title "Right arrow key"} "Next ▶"]
            [:button {:type "button" :on-click #(js/window.print)
                      :title "Opens the print window. Choose \"Save as PDF\" as the printer."}
             "Save as PDF…"]
            [:button {:type "button" :on-click #(.close ^js @dialog) :title "Escape key"} "Close"]]]
          [print-details {:library-id library_id :run run :site site :demo-message demo-message}]
          [:div.library-view-content {:tab-index 0}
           [:div.library-view-columns
            [:div
             [run-section run platform]
             [failed-tasks-section failed-tasks]
             [sample-qc-section record]
             [species-section record]
             [assembly-section record]]
            [:div
             [comparison-section record records]
             [coverage-section record]]]
           [measurements record]]]]))))
