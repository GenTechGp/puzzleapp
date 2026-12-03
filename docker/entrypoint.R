#!/usr/bin/env Rscript
suppressPackageStartupMessages(library(puzzleapp))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) {
  stop("Usage: <preprocess|pipeline|webapp|cohort-counts> [args...]   (preprocess <config.yaml> [--no-md5]; webapp [port] [host])")
}
subcommand <- args[1]
rest <- args[-1]

switch(subcommand,
  preprocess = {
    # --no-md5: do not write the <tsv>.md5 sidecars used for provenance
    # (existing ones are left in place, with a warning)
    usage <- "Usage: preprocess <config.yaml> [--no-md5]"
    flags <- rest[startsWith(rest, "--")]
    rest  <- rest[!startsWith(rest, "--")]
    if (length(rest) != 1 || any(flags != "--no-md5")) stop(usage)
    run_preprocess(config_yaml = rest[1], write_md5 = !("--no-md5" %in% flags))
  },
  pipeline = {
    if (length(rest) < 2) stop("Usage: pipeline <config.yaml> <filter_table.tsv> [output_dir]")
    output_dir <- if (length(rest) >= 3) rest[3] else "pipeline_output"
    run_pipeline(config_yaml = rest[1], filter_table = rest[2], output_dir = output_dir)
  },
  webapp = {
    # webapp [port] [host]. 0.0.0.0 is needed under Docker (-p forwards to the
    # container's interface). Under Singularity the app shares the host network,
    # so on a shared machine pass 127.0.0.1 and reach it through an SSH tunnel.
    # Access needs the ?token=... URL printed at startup; set PUZZLEAPP_TOKEN
    # to choose the token.
    port <- if (length(rest) >= 1) as.integer(rest[1]) else 8888
    host <- if (length(rest) >= 2) rest[2] else "0.0.0.0"
    run_app(port = port, host = host)
  },
  "cohort-counts" = {
    # Builds the paths$snvs_cohort_counts table from a cohort VCF with bcftools
    if (length(rest) < 2 || length(rest) > 3) {
      stop("Usage: cohort-counts <cohort.vcf.gz> <out.tsv.gz> [threads]")
    }
    script <- system.file("scripts", "make_cohort_counts.sh", package = "puzzleapp")
    quit(status = system2("bash", shQuote(c(script, rest))), save = "no")
  },
  stop("Unknown subcommand: ", subcommand,
       ". Expected one of: preprocess, pipeline, webapp, cohort-counts")
)
