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
notify_once <- function(alert, summary) {
    marker <- file.path(log_dir, paste0("notified-", alert))
    if (!"--notify" %in% args || !nzchar(Sys.which("osascript")) || file.exists(marker)) return(invisible())
    code <- c("on run argv", "display notification item 1 of argv with title \"mmBayes Selection Week\"", "end run")
    status <- system2("/usr/bin/osascript", c(unlist(lapply(code, function(line) c("-e", shQuote(line)))),
        shQuote(summary)))
    if (status == 0L) file.create(marker)
}
delivery <- deliver_selection_week(year, config, project_root, notify_once)
result <- delivery$official
cat(sprintf("Selection Week %s [%s]\n", year, result$phase))
for (line in c(result$detail, result$bracket, result$annual_tuning)) cat(line, "\n")
cat(sprintf("Pool strategies %s [%s]\n", year, delivery$pool$phase))
for (line in c(delivery$pool$detail, delivery$pool$bracket, delivery$pool$picks)) cat(line, "\n")
if (result$phase %in% c("deadline_unconfirmed", "missed_deadline")) {
        notify_once(result$phase, result$detail)
    } else if (result$phase == "ready") {
        notify_once("ready", paste(result$detail, result$bracket))
    } else if (near_lock) {
        notify_once("deadline-at-risk", paste("The entry deadline is approaching.", result$detail))
    }
    if (pool$phase == "ready") {
        notify_once("pool-ready", paste(pool$detail, pool$picks))
    } else if (near_lock && !pool$phase %in% c("inactive", "running")) {
        notify_once("pool-at-risk", paste("Pool strategies are not ready. Your official brackets are separate.", pool$detail))
    }
}
if (result$phase %in% c("deadline_unconfirmed", "missed_deadline", "needs_attention")) {
    quit(save = "no", status = 1L)
}
