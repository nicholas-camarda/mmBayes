#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
year_arg <- grep("^--year=[0-9]{4}$", args, value = TRUE)
if (length(year_arg) != 1L || length(setdiff(args, c(year_arg, "--dry-run", "--results"))) > 0L) {
    stop("Usage: Rscript scripts/install_selection_week.R --year=2027 [--dry-run] [--results]", call. = FALSE)
}

script <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
project_root <- normalizePath(file.path(dirname(normalizePath(script)), ".."))
setwd(project_root)
pkgload::load_all(project_root, export_all = TRUE, helpers = FALSE, quiet = TRUE)

year <- as.integer(sub("^--year=", "", year_arg))
config_file <- Sys.getenv("MMBAYES_CONFIG")
if (nzchar(config_file)) config_file <- normalizePath(path.expand(config_file))
config <- normalize_project_paths(load_project_config())
log_dir <- file.path(config$runtime$root, "selection-week", year)
job <- if ("--results" %in% args) "season-results" else "selection-week"
plist <- selection_week_launch_agent(year, project_root, log_dir, config_file, job)

if ("--dry-run" %in% args) {
    writeLines(plist)
    quit(save = "no")
}
if (!identical(unname(Sys.info()["sysname"]), "Darwin")) {
    stop("This installer requires macOS. Schedule the Selection Week runner with the host scheduler.", call. = FALSE)
}
if (Sys.which("launchctl") == "" || Sys.which("plutil") == "") {
    stop("The macOS scheduler commands are unavailable.", call. = FALSE)
}

label <- sprintf("org.mmbayes.%s.%s", job, year)
destination <- path.expand(file.path("~/Library/LaunchAgents", paste0(label, ".plist")))
domain <- paste0("gui/", system2("/usr/bin/id", "-u", stdout = TRUE))
dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)

if (file.exists(destination) && !identical(readLines(destination, warn = FALSE), plist)) {
    stop("A different schedule is already present. Inspect its plist before replacing it.", call. = FALSE)
}
if (!file.exists(destination)) {
    staged <- tempfile(".mmbayes-launch-agent-", dirname(destination), fileext = ".plist")
    writeLines(plist, staged)
    if (system2("/usr/bin/plutil", c("-lint", shQuote(staged))) != 0L || !file.rename(staged, destination)) {
        unlink(staged)
        stop("Could not install the Selection Week schedule.", call. = FALSE)
    }
}
loaded <- system2("/bin/launchctl", c("print", shQuote(paste(domain, label, sep = "/"))),
    stdout = FALSE, stderr = FALSE)
if (loaded != 0L && system2("/bin/launchctl", c("bootstrap", shQuote(domain), shQuote(destination))) != 0L) {
    stop("macOS could not load the Selection Week schedule.", call. = FALSE)
}
cat(sprintf("Installed %s\nStatus and logs: %s\n", label, log_dir))
