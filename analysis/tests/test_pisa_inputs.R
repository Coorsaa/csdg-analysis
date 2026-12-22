#!/usr/bin/env Rscript
# Check the primary analysis inputs from the compendium root without survey data.
suppressPackageStartupMessages(library(data.table))
source("analysis/shared/study_helpers.R")
source("analysis/shared/output.R")
source("analysis/pisa/prepare_data.R")

root = tempfile("pisa-inputs-")
data_dir = file.path(root, "data", "PISA")
dir.create(data_dir, recursive = TRUE)
dir.create(file.path(root, "analysis", "pisa"), recursive = TRUE)
required = c(
  "data/PISA/pisa2018_reading_compactv2.csv",
  "data/PISA/pisa2018_reading_compactv2_manifest.csv",
  "analysis/pisa/preprocess_PISA_v2.R",
  "analysis/preprocessing_review.md",
  "analysis/protocol.yml"
)
for (file in required) writeLines(file, file.path(root, file))
for (file in file.path(root, required)) {
  absent = paste0(file, ".absent")
  stopifnot(file.rename(file, absent))
  error = tryCatch(.analysis_pisa_inputs(root), error = identity)
  stopifnot(file.rename(absent, file), inherits(error, "error"), grepl(file, conditionMessage(error), fixed = TRUE))
}

check_provenance = function(documents = character()) {
  inputs = .analysis_pisa_inputs(root)
  stopifnot(setequal(unname(inputs), c(file.path(root, required), documents)))
  files = .run_contract_file_records(inputs, "analysis input")
  checksums = rbindlist(lapply(names(inputs), function(role) .input_record(inputs[[role]], role)))
  stopifnot(identical(files$role, checksums$role), identical(files$sha256, checksums$sha256))
  .analysis_run_signature(list(tree_hash = "test"), inputs[["pisa_preprocess_source"]], inputs, list(), "PISA")
}
signature = check_provenance()
writeLines("unrelated local copy", file.path(data_dir, "preprocess_PISA_v2.R"))
stopifnot(identical(signature, check_provenance()))
documents = file.path(data_dir, c(
  "PISA2018_CODEBOOK.xlsx", "STUDENTS questionnaire PISA 2018 main.pdf", "Skalenhandbuch_PISA2018_openaccess.pdf"
))
for (i in seq_along(documents)) {
  writeLines(basename(documents[i]), documents[i])
  updated = check_provenance(documents[seq_len(i)])
  stopifnot(!identical(signature, updated))
  signature = updated
}
cat("PISA input and provenance checks passed.\n")
