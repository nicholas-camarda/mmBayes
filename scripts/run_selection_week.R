#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
year_arg <- grep("^--year=[0-9]{4}$", args, value = TRUE)
if (length(year_arg) != 1L || length(setdiff(args, c(year_arg, "--notify"))) > 0L) {
    stop("Usage: Rscript scripts/run_selection_week.R --year=2027 [--notify]", call. = FALSE)
}

script <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
project_root <- normalizePath(file.path(dirname(normalizePath(script)), ".."))
setwd(project_root)
pkgload::load_all(project_root, export_all = TRUE, helpers = FALSE, quiet = TRUE)
load_dotenv_file(".env", override = FALSE)

year <- as.integer(sub("^--year=", "", year_arg))
config <- normalize_project_paths(load_project_config())
log_dir <- file.path(config$runtime$root, "selection-week", year)
initialize_logging(file.path(log_dir, "selection-week.log"))
result <- run_selection_week(year, config, project_root)
cat(sprintf("Selection Week %s [%s]\n", year, result$phase))
if (!is.null(result$detail)) {
    cat(result$detail, "\n")
}
if (!is.null(result$bracket)) {
    cat(result$bracket, "\n")
}
if (!is.null(result$annual_tuning)) cat(result$annual_tuning, "\n")
if ("--notify" %in% args && Sys.which("osascript") != "") {
    alert <- if (result$phase %in% c("ready", "deadline_unconfirmed", "missed_deadline")) result$phase else NULL
    if (is.null(alert) && !is.null(result$deadline) && result$phase != "running" &&
        difftime(as.POSIXct(result$deadline, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
            Sys.time(), units = "hours") <= 2) {
        alert <- "deadline-at-risk"
    }
    if (!is.null(alert)) {
        marker <- file.path(log_dir, paste0("notified-", alert))
        if (!file.exists(marker)) {
            summary <- result$detail
            if (identical(alert, "deadline-at-risk")) summary <- paste("The entry deadline is approaching.", summary)
            if (identical(alert, "ready")) summary <- paste(summary, result$bracket)
            code <- c("on run argv", "display notification item 1 of argv with title \"mmBayes Selection Week\"", "end run")
            status <- system2("/usr/bin/osascript", c(unlist(lapply(code, function(line) c("-e", shQuote(line)))),
                shQuote(summary)))
            if (status == 0L) file.create(marker)
        }
    }
}
if (result$phase %in% c("deadline_unconfirmed", "missed_deadline", "needs_attention")) {
    quit(save = "no", status = 1L)
}
