#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L || !grepl("^--year=[0-9]{4}$", args)) {
    stop("Usage: Rscript scripts/run_season_results.R --year=2027", call. = FALSE)
}

script <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
project_root <- normalizePath(file.path(dirname(normalizePath(script)), ".."))
setwd(project_root)
pkgload::load_all(project_root, export_all = TRUE, helpers = FALSE, quiet = TRUE)
load_dotenv_file(".env", override = FALSE)

year <- as.integer(sub("^--year=", "", args))
config <- normalize_project_paths(load_project_config())
log_dir <- file.path(config$runtime$root, "selection-week", year)
initialize_logging(file.path(log_dir, "season-results.log"))
result <- run_season_results(year, config)
cat(sprintf("Season results %s [%s]\n", year, result$phase))
if (!is.null(result$bracket)) cat(result$bracket, "\n")
if (!is.null(result$report)) cat(result$report, "\n")
