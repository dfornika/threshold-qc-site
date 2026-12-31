#!/usr/bin/env python3
"""
Generate a made-up demo dataset, in the format written by threshold-qc-collector.

Output layout (under --output-dir):

    data/sequencing_runs.json
    data/demo.json                                   (marks the data as a demo)
    data/library-qc/<run_id>_library_qc.json
    data/multiqc/<run_id>_multiqc.html               (placeholder page)
    data/multiqc/<run_id>/<project_id>_multiqc.html  (placeholder page)

The output is the same every time for a given --seed. Uses only the Python
standard library.
"""

import argparse
import datetime
import json
import operator
import random
import re
import shutil

from pathlib import Path

# The columns of threshold's sample_summary.csv, in order. `sample` is renamed
# to `library_id` by the collector.
FIELDS = """
library_id platform sample_type samplesheet_expected_taxid project_id tags control
dehost_host_pct
expected_taxids expected_taxa_names expected_taxids_source
species_id_method species_verdict species_top_name species_top_pct
sylph_verdict sylph_matched_taxid
sylph_top_species_name species_group sylph_top_species_taxid
sylph_top_accession sylph_top_adjusted_ani_pct
sylph_top_taxonomic_abundance_pct sylph_top_sequence_abundance_pct
sylph_n_hits sylph_dbs sylph_classified_pct
sylph_expected_pct sylph_min_expected_pct
kraken2_verdict kraken2_expected_pct kraken2_classified_pct kraken2_top_taxon kraken2_top_pct
kraken2_dbs bracken_expected_pct bracken_top_species bracken_top_pct
kraken2_min_expected_pct kraken2_min_classified_pct
species_check_concordance
assembler assembly_n_contigs assembly_total_length_bp assembly_n50_bp
assembly_genome_fraction_pct assembly_checkm2_completeness_pct
assembly_checkm2_contamination_pct assembly_quast_genomic_features_complete
assembly_quast_genomic_features_partial assembly_busco_complete_pct
assembly_busco_duplicated_pct assembly_busco_missing_pct
assembly_busco_lineage
raw_bases trimmed_bases clean_bases naive_raw_depth_x naive_clean_depth_x
naive_target_size_bp naive_target_size_source fastp_duplication_pct
alignment_reference alignment_mean_depth_x alignment_median_depth_x alignment_ref_bases_at_1x_frac
alignment_ref_bases_at_10x_frac alignment_ref_bases_at_30x_frac alignment_ref_bases_at_50x_frac alignment_fold_80_penalty
alignment_reads_aligned_frac alignment_median_insert_size_bp
speccheck_overall_qc speccheck_reasons
sample_qc sample_qc_reasons
""".split()

# Name: (NCBI taxonomy ID, genome size in bp, number of genes, BUSCO lineage)
SPECIES = {
    "Salmonella enterica": ("28901", 4_800_000, 4500, "enterobacterales_odb12"),
    "Escherichia coli": ("562", 5_100_000, 4700, "enterobacterales_odb12"),
    "Klebsiella pneumoniae": ("573", 5_500_000, 5200, "enterobacterales_odb12"),
    "Mycobacterium tuberculosis": ("1773", 4_400_000, 4000, "mycobacteriales_odb12"),
    "Neisseria gonorrhoeae": ("485", 2_200_000, 2100, "neisseriales_odb12"),
    "Listeria monocytogenes": ("1639", 2_900_000, 2850, "bacillales_odb12"),
}

# NCBI's reference genomes. One is a local file, which has no accession.
REFERENCES = {
    "Salmonella enterica": "GCF_000006945.2",
    "Escherichia coli": "GCF_000005845.2",
    "Klebsiella pneumoniae": "GCF_000240185.1",
    "Mycobacterium tuberculosis": "GCF_000195955.2",
    "Neisseria gonorrhoeae": "GCF_013030075.1",
    "Listeria monocytogenes": "lmono_in_house",
}

TAXON_NAMES = {taxid: name for name, (taxid, *_) in SPECIES.items()} | {"1762": "Mycobacteriaceae", "620": "Shigella"}

PROJECTS = {
    "salmonella_surveillance": "Salmonella enterica",
    "stec_surveillance": "Escherichia coli",
    "carbapenemase": "Klebsiella pneumoniae",
    "tb_genomics": "Mycobacterium tuberculosis",
    "gonorrhoea_amr": "Neisseria gonorrhoeae",
    "listeria_surveillance": "Listeria monocytogenes",
}

# Sequencer type, as the collector writes it: (min libraries, max libraries, bases per library)
SEQUENCERS = {
    "miseq": (8, 16, 3e8),
    "nextseq": (32, 64, 7e8),
    "i100": (12, 32, 5e8),
    "nanopore": (6, 24, 4e8),
}

# Run QC metrics: (lowest value, highest value, threshold, which side of it passes)
RUN_QC_METRICS = {
    "illumina": {
        "ErrorRate": (0.2, 1.2, 2.0, "below"),
        "PercentPf": (75, 95, 70, "above"),
        "PercentGtQ30": (82, 96, 75, "above"),
        "PercentAligned": (0.8, 6, 0.5, "above"),
        "YieldTotal": (6, 60, 1, "above"),
        "SumSampleFastqFileSizesMb": (2_000, 30_000, 500, "above"),
    },
    "nanopore": {
        "PercentReadsPassed": (75, 95, 70, "above"),
        "ReadN50": (4_500, 12_000, 4_000, "above"),
        "NumReadsPassed": (400_000, 3_000_000, 100_000, "above"),
    },
}

# What happens to a library, and how often
OUTCOMES = {"good": 80, "low_depth": 6, "contaminated": 5, "wrong_species": 4, "metagenomic": 5, "targeted": 5}


# Runs that fail run QC, counting back from the latest: the metric that they fail
FAILED_RUNS = {1: "PercentGtQ30", 4: "ReadN50"}


# Runs with many more libraries than usual, counting back from the latest: how many
LARGE_RUNS = {2: 384}


def alnum(rng, n, alphabet="ABCDEFGHJKLMNPQRSTUVWXYZ0123456789"):
    return "".join(rng.choices(alphabet, k=n))


def make_run_id(sequencer_type, date, number, rng):
    """A run ID that the collector would recognize."""
    if sequencer_type == "miseq":
        return f"{date:%y%m%d}_M00999_{number:04d}_000000000-{alnum(rng, 5)}"
    if sequencer_type == "nextseq":
        return f"{date:%y%m%d}_VH00999_{number}_AA{alnum(rng, 7)}"
    if sequencer_type == "i100":
        return f"{date:%Y%m%d}_SH00999_{number:04d}_ASC{alnum(rng, 7, '0123456789')}-SC3"
    flowcell_and_id = f"{alnum(rng, 5, '0123456789')}_{alnum(rng, 8, '0123456789abcdef')}"
    if rng.random() < 0.7:
        return f"{date:%Y%m%d}_{rng.randint(9, 17):02d}30_X{rng.randint(1, 5)}_FAX{flowcell_and_id}"
    return f"{date:%Y%m%d}_{rng.randint(9, 17):02d}30_P2S_00999-{rng.randint(0, 1)}_PAX{flowcell_and_id}"


def verdict_for(expected_pct, top_is_expected):
    """threshold's rule for both sylph and kraken2, with its default cutoff"""
    if expected_pct >= 70:
        return "match"
    return "mixed" if top_is_expected else "mismatch"


def concordance(record):
    sylph, kraken2 = record["sylph_verdict"], record["kraken2_verdict"]
    calls = [verdict in ("match", "mixed", "mismatch") for verdict in (sylph, kraken2)]
    if all(calls):
        return f"agree_{sylph}" if sylph == kraken2 else "disagree"
    return "sylph_only" if calls[0] else "kraken2_only" if calls[1] else "no_call"


def as_earlier_version(record):
    """
    Change a library QC record to what earlier versions of threshold would have given:
    sylph's verdict went by the top species only, there was no "mixed", and neither the
    cutoffs nor the checks were recorded.
    """
    for tool, verdict in [("sylph", "match"), ("kraken2", "mismatch")]:
        if record[f"{tool}_verdict"] == "mixed":
            record[f"{tool}_verdict"] = verdict
            if record["species_id_method"] == tool:
                record["species_verdict"] = verdict
    record["species_check_concordance"] = concordance(record)
    for field in ["sylph_expected_pct", "sylph_min_expected_pct", "kraken2_min_expected_pct", "kraken2_min_classified_pct"]:
        del record[field]
    record["speccheck_qualibact_qc"] = record["speccheck_overall_qc"]
    record["assembly_checks"] = None


def make_library(library_id, sequencer_type, outcome, rng):
    """A library QC record, with the species check's result from the tool that decided it."""
    record = make_measurements(library_id, sequencer_type, outcome, rng)
    if outcome == "targeted":
        # sylph can't find a genome from a few genes, so threshold goes by kraken2 for these.
        record.update({"species_id_method": "kraken2", "species_verdict": record["kraken2_verdict"], "species_top_name": record["bracken_top_species"],
                       "species_top_pct": record["bracken_top_pct"]})
    else:
        record.update({"species_id_method": "sylph", "species_verdict": record["sylph_verdict"], "species_top_name": record["sylph_top_species_name"],
                       "species_top_pct": record["sylph_top_sequence_abundance_pct"]})
    # E. coli and Shigella are in the same species group, so one is a match for the other.
    if record["project_id"] == "stec_surveillance" and record["species_verdict"] == "match" and random.Random(library_id).random() < 0.3:
        record.update({"project_id": "shigella_surveillance", "samplesheet_expected_taxid": "620", "expected_taxids": "620",
                       "kraken2_top_taxon": "Shigella sonnei"})
        if record["bracken_top_species"]:
            record["bracken_top_species"] = "Shigella sonnei"
    record["species_check_concordance"] = concordance(record)
    record["expected_taxa_names"] = TAXON_NAMES.get(record["expected_taxids"])
    return record


def make_measurements(library_id, sequencer_type, outcome, rng):
    """
    A library QC record. Anything that threshold wouldn't measure for this kind
    of library is None.
    """
    nanopore = sequencer_type == "nanopore"
    project_id, expected = rng.choice(list(PROJECTS.items()))
    expected_taxid = SPECIES[expected][0]
    found = expected
    if outcome == "wrong_species":
        found = rng.choice([species for species in SPECIES if species != expected])
    taxid, genome_size, num_genes, lineage = SPECIES[found]

    raw_bases = int(SEQUENCERS[sequencer_type][2] * rng.uniform(0.5, 1.6))
    if outcome == "low_depth":
        raw_bases //= 12
    host_pct = rng.uniform(5, 60) if outcome == "metagenomic" else rng.uniform(0, 0.4)
    clean_bases = int(raw_bases * rng.uniform(0.9, 0.97) * (1 - host_pct / 100))

    record = dict.fromkeys(FIELDS)
    record.update({
        "library_id": library_id,
        "platform": "nanopore" if nanopore else "illumina",
        "sample_type": "isolate",
        "project_id": project_id,
        "dehost_host_pct": round(host_pct, 4),
        "sylph_dbs": "gtdb.syldb;viral.syldb",
        "kraken2_dbs": "standard",
        "sylph_min_expected_pct": 70,
        "kraken2_min_expected_pct": 70,
        "kraken2_min_classified_pct": 50,
        "raw_bases": raw_bases,
        "trimmed_bases": int(clean_bases / (1 - host_pct / 100)),
        "clean_bases": clean_bases,
        "fastp_duplication_pct": None if nanopore else round(rng.uniform(1, 15), 4),
    })

    if outcome == "negative_control":
        clean_bases = rng.randint(1_000, 4_000)
        # A few have some data that shouldn't be there, or a lot of host reads.
        clean_bases, host_pct = random.Random(library_id).choices([(clean_bases, 4.35), (300_000, 0.05), (90_000, 96.4)], [6, 1, 1])[0]
        trimmed_bases = int(clean_bases / (1 - host_pct / 100))
        failed = [(result, limit) for result, limit in (("FAIL", 1_000_000), ("WARN", 100_000)) if trimmed_bases > limit]
        result, limit = failed[0] if failed else ("PASS", 100_000)
        record.update({
            "project_id": project_id,
            "control": "negative",
            "raw_bases": trimmed_bases + rng.randint(5_000, 400_000),
            "trimmed_bases": trimmed_bases,
            "clean_bases": clean_bases,
            "dehost_host_pct": host_pct,
            "sample_qc": result,
            "sample_qc_reasons": f"trimmed_bases {trimmed_bases} {'>' if failed else '<='} {limit}",
            "sylph_verdict": "no_hit",
            "sylph_n_hits": 0,
            "sylph_classified_pct": 0,
            "kraken2_verdict": "not_checked",
            "kraken2_classified_pct": round(rng.uniform(0, 20), 2),
        })
        return record

    if outcome == "targeted":
        record.update({
            "sample_type": "amplicon_targeted",
            "project_id": "tb_amr_amplicon",
            "expected_taxids": "1762",
            "expected_taxids_source": "project",
            "sylph_verdict": "no_hit",
            "sylph_n_hits": 0,
            "sylph_classified_pct": 0,
            "kraken2_verdict": "match",
            "kraken2_expected_pct": round(rng.uniform(90, 97), 2),
            "kraken2_classified_pct": round(rng.uniform(98, 99.9), 2),
            "kraken2_top_taxon": "Mycobacterium avium",
            "kraken2_top_pct": 61.38,
            "bracken_expected_pct": round(rng.uniform(97, 99.8), 2),
            "bracken_top_species": "Mycobacterium avium",
            "bracken_top_pct": round(rng.uniform(95, 97), 2),
        })
        # Mixed: the top species is an expected one, but most of the reads aren't.
        if rng.random() < 0.25:
            record.update({
                "kraken2_verdict": "mixed",
                "kraken2_expected_pct": 43.94,
                "kraken2_top_taxon": "Rothia mucilaginosa",
                "kraken2_top_pct": 18.72,
                "bracken_expected_pct": 46.02,
                "bracken_top_pct": 26.41,
            })
        return record

    if outcome == "metagenomic":
        abundance = rng.uniform(5, 30)
        record.update({
            "sample_type": "metagenomic",
            "project_id": "metagenomics",
            "sylph_verdict": "not_checked",
            "sylph_n_hits": rng.randint(12, 60),
            "sylph_classified_pct": round(rng.uniform(40, 80), 2),
            "kraken2_verdict": "not_checked",
            "sylph_min_expected_pct": None,
            "kraken2_min_expected_pct": 1,
            "kraken2_min_classified_pct": None,
        })
    else:
        abundance = rng.uniform(55, 80) if outcome == "contaminated" else rng.uniform(92, 99)
        right_species = outcome != "wrong_species"
        # kraken2 classifies some reads as the expected species even if there's none.
        expected_pct = min(99.9, abundance + 1) if right_species else rng.uniform(0, 1)
        sylph_classified = min(99.5, abundance * (rng.uniform(1.1, 1.8) if outcome == "contaminated" else 1.02))
        sylph_expected = 100 * abundance / sylph_classified if right_species else 0
        record.update({
            "samplesheet_expected_taxid": expected_taxid,
            "expected_taxids": expected_taxid,
            "expected_taxids_source": "sample",
            "sylph_verdict": verdict_for(sylph_expected, right_species),
            "sylph_matched_taxid": taxid if right_species else None,
            "sylph_expected_pct": round(sylph_expected, 2),
            "sylph_n_hits": rng.randint(2, 3) if outcome == "contaminated" else 1,
            "sylph_classified_pct": round(sylph_classified, 2),
            "kraken2_verdict": verdict_for(expected_pct, right_species),
            "kraken2_expected_pct": round(expected_pct * 0.95, 2),
        })
        if not nanopore:
            record["bracken_expected_pct"] = round(expected_pct, 2)

    record.update({
        "species_group": "E. coli / Shigella" if found == "Escherichia coli" else None,
        "sylph_top_species_name": found,
        "sylph_top_species_taxid": taxid,
        "sylph_top_accession": f"GCF_{alnum(rng, 9, '0123456789')}.1",
        "sylph_top_adjusted_ani_pct": round(rng.uniform(98.2, 99.95), 2),
        "sylph_top_sequence_abundance_pct": round(abundance, 2),
        "sylph_top_taxonomic_abundance_pct": round(min(100, abundance * 1.01), 2),
        "kraken2_classified_pct": round(rng.uniform(88, 99.5), 2),
        "kraken2_top_taxon": found,
        "kraken2_top_pct": round(min(99.9, abundance + 1) * 0.8, 2),
    })
    if not nanopore:
        record.update({
            "bracken_top_species": found,
            "bracken_top_pct": round(min(99.9, abundance + 1), 2),
        })
    if outcome == "metagenomic":
        return record

    record.update({
        "naive_target_size_bp": genome_size,
        "naive_target_size_source": "reference",
        "naive_raw_depth_x": round(raw_bases / genome_size, 3),
        "naive_clean_depth_x": round(clean_bases / genome_size, 3),
    })
    low_depth = outcome == "low_depth"
    contaminated = outcome == "contaminated"
    length = int(genome_size * (rng.uniform(1.2, 1.5) if contaminated else rng.uniform(0.98, 1.03)))
    contigs = rng.randint(1, 8) if nanopore else rng.randint(20, 90)
    if low_depth or contaminated:
        contigs *= 9
    complete = rng.uniform(80, 92) if low_depth else rng.uniform(99, 100)
    busco_missing = (100 - complete) * 0.7
    record.update({
        "assembler": "dragonflye" if nanopore else "shovill",
        "assembly_n_contigs": contigs,
        "assembly_total_length_bp": length,
        "assembly_n50_bp": int(length / max(1, contigs / 5)),
        "assembly_checkm2_completeness_pct": round(complete, 2),
        "assembly_checkm2_contamination_pct": round(rng.uniform(8, 40) if contaminated else rng.uniform(0, 0.9), 2),
        "assembly_busco_complete_pct": round(100 - (100 - complete), 1),
        "assembly_busco_duplicated_pct": round(rng.uniform(5, 20) if contaminated else rng.uniform(0, 0.5), 1),
        "assembly_busco_missing_pct": round(busco_missing, 1),
        "assembly_busco_lineage": lineage,
    })
    if outcome == "wrong_species":
        # Not given a reference, or checked by speccheck.
        record.update({"naive_target_size_source": "table"})
        return record

    mean_depth = clean_bases / genome_size * rng.uniform(0.85, 0.95)
    genes = int(num_genes * complete / 100 * rng.uniform(0.95, 0.99))
    record.update({
        "assembly_genome_fraction_pct": round(complete * rng.uniform(0.93, 0.98), 3),
        "assembly_quast_genomic_features_complete": genes,
        "assembly_quast_genomic_features_partial": int((num_genes - genes) * 0.3),
        "alignment_reference": REFERENCES[found],
        "alignment_mean_depth_x": round(mean_depth, 2),
        "alignment_median_depth_x": float(round(mean_depth * 0.98)),
        "alignment_ref_bases_at_1x_frac": round(rng.uniform(0.94, 0.99), 5),
        "alignment_ref_bases_at_10x_frac": round(rng.uniform(0.05, 0.4) if mean_depth < 10 else rng.uniform(0.91, 0.94), 5),
        "alignment_ref_bases_at_30x_frac": round(max(0, min(0.905, (mean_depth - 15) / 40)) * rng.uniform(0.98, 1), 5),
        "alignment_ref_bases_at_50x_frac": round(max(0, min(0.88, (mean_depth - 30) / 60)) * rng.uniform(0.97, 1), 5),
        "alignment_fold_80_penalty": round(rng.uniform(1.2, 1.7), 2),
        "alignment_reads_aligned_frac": round(abundance / 100 * rng.uniform(0.95, 0.99), 5),
        "alignment_median_insert_size_bp": None if nanopore else float(rng.randint(250, 420)),
    })

    qc, reasons, checks = check_assembly(record, nanopore)
    record.update({
        "speccheck_overall_qc": qc,
        "speccheck_reasons": reasons,
        "assembly_checks": checks,
    })
    return record


def check_assembly(record, nanopore):
    """
    The result, reasons and checks that speccheck would give, by a few made-up rules. Its
    reasons are the rules that weren't met.
    """
    size, length = record["naive_target_size_bp"], record["assembly_total_length_bp"]
    species = record["sylph_top_species_name"]
    rules = [  # tool, metric, value, operator, cutoffs for a warning and for a failure, source
        ("Sylph", "top_sequence_abundance_percent", record["sylph_top_sequence_abundance_pct"], ">=", 85, 70, "threshold"),
        ("Sylph", "number_of_genomes", record["sylph_n_hits"], "=", None, 1, "qualibact-v1.0"),
        ("Sylph", "species_name", species, "regex", None, f"^{species}", "qualibact-v1.0"),
        ("Checkm", "Completeness", record["assembly_checkm2_completeness_pct"], ">=", 99.1, 91, "qualibact-v1.1"),
        ("Checkm", "Contamination", record["assembly_checkm2_contamination_pct"], "<=", 0.85, 4, "qualibact-v1.1"),
        ("Quast", "Total length (>= 0 bp)", length, "<=", round(size * 1.1), round(size * 1.15), "qualibact-v1.1"),
        ("Quast", "Total length (>= 0 bp)", length, ">=", round(size * 0.92), round(size * 0.9), "qualibact-v1.1"),
        ("Checkm", "Genome size (bp)", length, "<=", round(size * 1.1), round(size * 1.15), "qualibact-v1.1"),
        ("Checkm", "Genome size (bp)", length, ">=", round(size * 0.92), round(size * 0.9), "qualibact-v1.1"),
        ("Busco", "Complete", record["assembly_busco_complete_pct"], ">=", 98, 95, "speccheck-default"),
        ("Busco", "Missing", record["assembly_busco_missing_pct"], "<=", 2, 5, "speccheck-default"),
    ]
    if not nanopore:
        rules += [
            ("Fastp", "after_filtering_q30_rate", round(0.88 + (length % 100) / 1000, 4), ">=", 0.8, 0.7, "bactscout-a442af6"),
            ("Quast", "# contigs (>= 0 bp)", record["assembly_n_contigs"], "<=", 350, 500, "qualibact-v1.1"),
            ("Quast", "N50", record["assembly_n50_bp"], ">=", 50000, 40000, "qualibact-v1.1"),
        ]
    met = {"<=": operator.le, ">=": operator.ge, "=": operator.eq, "regex": lambda value, pattern: re.match(pattern, value) is not None}

    checks, reasons = [], {"WARN": [], "FAIL": []}
    for tool, metric, value, symbol, warn, fail, source in rules:
        status = "PASS"
        for severity, cutoff in [("WARN", warn), ("FAIL", fail)]:
            if cutoff is not None and not met[symbol](value, cutoff):
                status = severity
                reasons[severity].append(f"{tool}.{metric} {symbol}{cutoff} ({source})")
        checks.append({"tool": tool, "metric": metric, "operator": symbol, "source": source, "status": status,
                       "value": value, "warn_cutoff": warn, "fail_cutoff": fail})
    qc = next((severity for severity in ["FAIL", "WARN"] if reasons[severity]), "PASS")
    return qc, "; ".join(reasons.get(qc, [])) or "none", checks


def fail_tasks(library_qc, rng):
    """
    Make some of the pipeline's tasks fail, as the collector writes them. The results
    that are missing because of that are removed from `library_qc`.
    """
    failed_tasks = []
    for process, prefix, exit_status, message in [
        ("CHECKM2_PREDICT", "assembly_checkm2_", 137, None),
        ("RIKER_MULTI", "alignment_", 1, "Reading alignments | error: failed to read BAM record | Caused by: unexpected end of file"),
    ]:
        for record in library_qc:
            fields = [field for field in FIELDS if field.startswith(prefix)]
            if record[fields[0]] is not None and rng.random() < 0.02:
                record.update(dict.fromkeys(fields))
                failed_tasks.append({"process": process, "tag": record["library_id"], "exit_status": exit_status, "attempts": 3, "message": message})
    if rng.random() < 0.1:
        # Not for a single library
        failed_tasks.append({"process": "FETCH_REFERENCE_GENOME", "tag": "GCF_000000000.1", "exit_status": 1, "attempts": 3, "message": "Error: no genomes found for GCF_000000000.1"})
    return failed_tasks


def make_run_qc_check(sequencer_type, failed_metric, rng):
    """A run-level QC check, as the collector writes it."""
    platform = "nanopore" if sequencer_type == "nanopore" else "illumina"
    checked_metrics = []
    for metric, (low, high, threshold, side) in RUN_QC_METRICS[platform].items():
        failed = metric == failed_metric
        value = threshold * (0.7 if side == "above" else 1.6) if failed else rng.uniform(low, high)
        checked_metrics.append({
            "metric": metric,
            "threshold": threshold,
            "pass_above_or_below": side,
            "value": round(value, 2) if high < 1000 else int(value),
            "pass_fail": "FAIL" if failed else "PASS",
        })
    return {
        "checked_metrics": checked_metrics,
        "overall_qc_pass_fail": "FAIL" if failed_metric else "PASS",
    }


def write_json(path, data):
    path.write_text(json.dumps(data, indent=2) + "\n")


def generate(output_dir, num_runs, seed, end):
    rng = random.Random(seed)
    failures_rng = random.Random(seed)
    data_dir = Path(output_dir) / "data"
    # Only replace data that this script wrote.
    if data_dir.exists():
        if not (data_dir / "demo.json").exists():
            raise SystemExit(f"{data_dir} exists, and isn't demo data. Not replacing it.")
        shutil.rmtree(data_dir)
    for name in ["library-qc", "multiqc"]:
        (data_dir / name).mkdir(parents=True)
    write_json(data_dir / "demo.json", {
        "message": "Demo site: all runs, libraries and QC results shown here are made up.",
    })

    runs = []
    for i in range(num_runs):
        date = end - datetime.timedelta(days=5 * (num_runs - 1 - i) + rng.randint(0, 4))
        # In turn, so that there are some of each
        sequencer_type = list(SEQUENCERS)[i % len(SEQUENCERS)]
        run_id = make_run_id(sequencer_type, date, 100 + i, rng)
        low, high, _ = SEQUENCERS[sequencer_type]

        library_qc = []
        for n in range(1, LARGE_RUNS.get(num_runs - 1 - i) or rng.randint(low, high)):
            outcome = rng.choices(list(OUTCOMES), weights=list(OUTCOMES.values()))[0]
            library_id = f"DEMO{date:%y}-{i:03d}{n:03d}"
            library_qc.append(make_library(library_id, sequencer_type, outcome, rng))
        library_qc.append(make_library(f"NTC-{date:%y%m%d}", sequencer_type, "negative_control", rng))
        library_qc.append(make_library(f"POS-{date:%y%m%d}", sequencer_type, "good", rng) | {"control": "positive"})

        # The oldest run has no MultiQC report, pipeline version, failed tasks or
        # run QC check, which the collector allows.
        complete = i > 0
        failed_tasks = fail_tasks(library_qc, failures_rng) if complete else None
        for record in library_qc:
            record.setdefault("assembly_checks", [])
            if i < num_runs // 4:
                as_earlier_version(record)
        write_json(data_dir / "library-qc" / f"{run_id}_library_qc.json", library_qc)
        if complete:
            (data_dir / "multiqc" / f"{run_id}_multiqc.html").write_text(
                f"<!DOCTYPE html><title>MultiQC</title><p>Demo placeholder for the MultiQC report of {run_id}.</p>\n")
        # Runs that were collected earlier don't have the projects' reports.
        project_ids = sorted({record["project_id"] for record in library_qc}) if i >= num_runs // 4 else None
        for project_id in project_ids or []:
            (data_dir / "multiqc" / run_id).mkdir(exist_ok=True)
            (data_dir / "multiqc" / run_id / f"{project_id}_multiqc.html").write_text(
                f"<!DOCTYPE html><title>MultiQC</title><p>Demo placeholder for the MultiQC report of {project_id} in {run_id}.</p>\n")
        runs.append({
            "run_id": run_id,
            "sequencer_type": sequencer_type,
            "num_libraries": len(library_qc),
            "has_multiqc_report": complete,
            **({} if project_ids is None else {"multiqc_project_ids": project_ids}),
            "pipeline_version": "0.1.0" if complete else None,
            "failed_tasks": failed_tasks,
            "run_qc_check": make_run_qc_check(sequencer_type, FAILED_RUNS.get(num_runs - 1 - i), rng) if complete else None,
            "timestamp_collected": f"{date + datetime.timedelta(days=2)}T09:30:00-08:00",
        })

    write_json(data_dir / "sequencing_runs.json", runs)
    print(f"Wrote {len(runs)} runs to {data_dir}")


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("-o", "--output-dir", default="target/demo", help="Default: %(default)s")
    parser.add_argument("-n", "--num-runs", type=int, default=40, help="Default: %(default)s")
    parser.add_argument("--seed", type=int, default=1, help="Default: %(default)s")
    parser.add_argument("--end", type=datetime.date.fromisoformat, default=datetime.date(2026, 12, 20),
                        help="Date of the latest run. Default: %(default)s")
    args = parser.parse_args()
    generate(args.output_dir, args.num_runs, args.seed, args.end)


if __name__ == "__main__":
    main()
