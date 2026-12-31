# Threshold QC Site

A site for reviewing quality control data for Illumina and nanopore sequencing runs that have been analyzed with
[threshold](https://github.com/BCCDC-PHL/threshold).

# Data

It's a static site, that reads the files written by [threshold-qc-collector](https://github.com/BCCDC-PHL/threshold-qc-collector) from `data/`:

| File | Used for |
|---|---|
| `sequencing_runs.json` | The list of sequencing runs, their run-level QC checks, and the pipeline tasks that failed |
| `library-qc/<SEQUENCING_RUN_ID>_library_qc.json` | The library tables. Loaded when a run is selected |
| `multiqc/<SEQUENCING_RUN_ID>_multiqc.html` | Linked to from the list of sequencing runs |
| `multiqc/<SEQUENCING_RUN_ID>/<PROJECT_ID>_multiqc.html` | Linked to from the project IDs of its libraries, if the project is in the sequencing run's `multiqc_project_ids` |

The library QC fields are the columns of threshold's `sample_summary.csv`, which are described in
[its documentation](https://github.com/BCCDC-PHL/threshold/blob/main/docs/output.md#column-dictionary).

Each sequencing run's `run_qc_check` has the results of its run-level QC check, or is `null` if there isn't one. Illumina and nanopore runs have different metrics.

Its `failed_tasks` are the pipeline tasks that failed, so their results are missing. They're matched to libraries by their `tag`. It's `null` if it isn't known
whether any failed, which is also how it's shown for runs that were collected before the collector had this field.

## Adding or changing a column

Edit [`columns.cljs`](src/main/threshold_qc/columns.cljs). It lists the columns in each tab of the libraries table, and the run QC metrics of each sequencing platform.
Library fields that aren't listed there are still shown in the "All Fields" tab, and run QC metrics at the end of the list of sequencing runs, so nothing needs to be changed here when the pipeline adds a metric.
If the pipeline renames a field, its column will be blank until it's renamed here too.

Each column's `:width` is its minimum. Columns are widened to fit their headers on one line where there's room. Keep the total for each tab under 1860, so that it fits on a 1900 pixel wide screen without scrolling sideways. There's a test for this.

The tabs show different columns of the same table, so filters and sorting still apply after changing tabs. The "Alignment" and "Assembly" tabs leave out the libraries that have no values there, since those steps aren't done for every library (`:results` in `columns.cljs`). Each sequencing platform has its own filters. The "Failed Tasks" tab has a table of its own, which leaves out the libraries that don't match the filters.

## Single-library view

The button beside a library's ID opens a view of that library, which explains how its QC results were decided. The left and right arrow keys go through the libraries in the table, as it's filtered and sorted.

Its "Save as PDF…" button opens the browser's print window. The layout for that is in `style.css`, under `@media print`, and is made for letter-size paper.

[`explain.cljs`](src/main/threshold_qc/explain.cljs) has the explanations. They follow threshold's rules, so if those change, update it too:

- How the species check decides, in `bin/check_species.py`, and its cutoffs. For runs that were analyzed before threshold recorded them (`sylph_min_expected_pct`, `kraken2_min_expected_pct` and `kraken2_min_classified_pct`), sylph's verdict had none, and the defaults are used for kraken2's.
- How sample QC judges negative controls, in `sample_qc_reasons` (`bin/qc_rules.py`).
- Which libraries get an assembly QC result, in `subworkflows/local/speccheck.nf`.
- The checks that assembly QC made, in `assembly_checks`. For runs that were analyzed before threshold recorded them, there's only `speccheck_reasons`, in speccheck's own format, which leaves out the ones that were passed.

# Development

The site is written in [ClojureScript](https://clojurescript.org/), and built with [shadow-cljs](https://github.com/thheller/shadow-cljs).
You'll need a JDK (21 or later), [Clojure](https://clojure.org/guides/install_clojure), and Node.js.

```
npm install
npm run demo-data    # Generate made-up data, in target/demo
npm run dev
```

Then open http://localhost:9511 for the demo data, or http://localhost:9510 for data that you've copied to `resources/public/data`.

To run the tests:

```
npm test
```

# Deployment

```
scripts/create-deployment.sh
```

This writes `target/deploy/threshold-qc.tar.gz`. Extract it on the web server, and make the collector's output directory available as `data`, beside `index.html`.
