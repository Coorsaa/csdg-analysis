# Run in a fresh R session from the compendium root, preferably in a project library.
# Rscript setup.R [--survey] [--check]
args = commandArgs(trailingOnly = TRUE)
if (!all(args %in% c("--survey", "--check"))) stop("Use --survey and/or --check.")
if (getRversion() < "4.5.0") stop("The analyses require R 4.5 or newer.")
check = "--check" %in% args
options(repos = c(CRAN = "https://cloud.r-project.org"))
src = "../mlr3autoiml_0.4.1.tar.gz"
# Pin the interoperating learner libraries together. The survey extract requires extra readers.
versions = c(mlr3 = "1.6.0", mlr3learners = "0.12.0", mlr3pipelines = "0.11.0",
  mlr3tuning = "1.6.0", mlr3fselect = "1.5.0", mlr3measures = "1.3.0",
  xgboost = "1.7.11.1", xplainfi = "1.2.0")
deps = c("checkmate", "data.table", "digest", "ggplot2", "glmnet", "jsonlite", "lavaan", "lgr", "mlr3misc",
  "paradox", "patchwork", "pbivnorm", "pdftools", "png", "R6", "ragg", "ranger", "rpart", "scales", "semTools",
  "testthat", "withr", "yaml", "zip")
if ("--survey" %in% args) deps = c(deps, "haven", "dplyr", "stringr", "readr", "tibble", "vctrs")
present = function(pkg, version = NULL) {
  v = tryCatch(packageVersion(pkg), error = function(e) NULL)
  !is.null(v) && (is.null(version) || v == version)
}
if (!check) {
  if (!file.exists(src)) stop("Keep the supplied source package beside the compendium directory.")
  if (!all(mapply(present, names(versions), versions)) || !all(vapply(deps, present, logical(1L)))) {
    if (!present("pak")) install.packages("pak")
    pak::pkg_install(c(paste0(names(versions), "@", versions), deps), upgrade = FALSE, ask = FALSE)
  }
  # Install only the source package supplied with the paper.
  status = system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", shQuote(src)))
  if (status != 0L) stop("Could not install the supplied mlr3autoiml package.")
}
versions = c(mlr3autoiml = "0.4.1", versions)
bad = names(versions)[!mapply(present, names(versions), versions)]
missing = deps[!vapply(deps, present, logical(1L))]
if (length(bad) || length(missing)) {
  stop("Missing or incompatible packages. Run setup.R without --check. Check ",
    paste(c(bad, missing), collapse = ", "))
}
if (packageVersion("ggplot2") < "4.0.0") stop("Install ggplot2 4.0.0 or newer.")
stopifnot(all(vapply(c("xplainfi", "mlr3autoiml", deps), requireNamespace, logical(1L), quietly = TRUE)),
  "as_csdg_importance" %in% getNamespaceExports("mlr3autoiml"))
print(versions)
message("Study dependencies verified.")
