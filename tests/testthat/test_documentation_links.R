test_that("methods guide is linked from the root readme", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    methods_path <- file.path(repo_root, "docs", "methods-and-interpretation.md")
    expect_true(file.exists(methods_path))

    readme_text <- paste(readLines(file.path(repo_root, "README.md"), warn = FALSE), collapse = "\n")

    expect_match(readme_text, "methods-and-interpretation\\.md")
    expect_match(readme_text, "nicholas-camarda\\.github\\.io/mmBayes")
})

test_that("forecast goals link the accuracy metrics and running tournament workflow", {
    root <- normalizePath(testthat::test_path("..", ".."))
    lines <- readLines(file.path(root, "docs", "methods-and-interpretation.md"), warn = FALSE)
    section <- lines[seq(which(lines == "## Goals") + 1L, which(lines == "## Scope") - 1L)]
    expect_true(any(grepl("[Goals](#goals)", lines, fixed = TRUE)))
    expect_length(grep("^\\| G[1-4]\\.", section), 4L)
    expect_match(paste(section, collapse = "\n"), "realized points and correct picks", fixed = TRUE)
    for (runner in c("scripts/run_selection_week.R", "scripts/run_season_results.R")) {
        expect_true(file.exists(file.path(root, runner)))
        expect_true(any(grepl(runner, lines, fixed = TRUE)))
    }
})

test_that("README table of contents only points to live headings", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    readme_lines <- readLines(file.path(repo_root, "README.md"), warn = FALSE)
    readme_text <- paste(readme_lines, collapse = "\n")

    heading_text <- sub("^#+\\s+", "", grep("^#+\\s+", readme_lines, value = TRUE))
    heading_anchors <- tolower(heading_text)
    heading_anchors <- gsub("`", "", heading_anchors, fixed = TRUE)
    heading_anchors <- gsub("[^a-z0-9 -]", "", heading_anchors)
    heading_anchors <- gsub("\\s+", "-", heading_anchors)

    toc_links <- regmatches(readme_text, gregexpr("\\[[^]]+\\]\\(#[^)]+\\)", readme_text, perl = TRUE))[[1]]
    toc_anchors <- sub("^.*\\]\\(#", "", sub("\\)$", "", toc_links))

    expect_equal(setdiff(toc_anchors, heading_anchors), character())
    expect_no_match(readme_text, "Branch Notes")
})

test_that("GitHub Pages landing page redirects to the bracket builder", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    index_path <- file.path(repo_root, "index.html")
    expect_true(file.exists(index_path))
    expect_true(file.exists(file.path(repo_root, ".nojekyll")))

    index_text <- paste(readLines(index_path, warn = FALSE), collapse = "\n")
    expect_match(index_text, 'http-equiv="refresh" content="0; url=output/app/index\\.html"', fixed = FALSE)
    expect_no_match(index_text, "output/bracket_dashboard\\.html")
    expect_no_match(index_text, "output/technical_dashboard\\.html")
    expect_no_match(index_text, "Legacy HTML")
    expect_no_match(index_text, "backward compatibility")
    expect_no_match(index_text, "output/model_comparison_dashboard\\.html")
})

test_that("methods guide documents that betting work is parked off master", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    methods_text <- paste(readLines(file.path(repo_root, "docs", "methods-and-interpretation.md"), warn = FALSE), collapse = "\n")

    expect_match(methods_text, "Betting lines are not part of the winner model")
    expect_match(methods_text, "issues/25")
})

test_that("README documents the app, its commands and where outputs go", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    readme_text <- paste(readLines(file.path(repo_root, "README.md"), warn = FALSE), collapse = "\n")

    expect_match(readme_text, "nicholas-camarda\\.github\\.io/mmBayes/output/app/index\\.html")
    expect_match(readme_text, "open `output/app/index\\.html` in a browser")
    expect_match(readme_text, "scripts/run_simulation\\.R")
    expect_match(readme_text, "runtime/output/app/")
    expect_match(readme_text, "Selection Sunday runbook")
    expect_true(file.exists(file.path(repo_root, ".github/workflows/ci.yml")))
    expect_match(readme_text, "ci.yml/badge.svg?branch=master&event=push", fixed = TRUE)
    expect_match(readme_text, "npx playwright install chromium", fixed = TRUE)
    for (figure in regmatches(readme_text, gregexpr("docs/figures/[a-z-]+\\.png", readme_text))[[1]]) {
        expect_true(file.exists(file.path(repo_root, figure)), info = figure)
    }
    expect_no_match(readme_text, "ensemble")
    expect_no_match(readme_text, "bracket_dashboard\\.html")
    expect_no_match(readme_text, "technical_dashboard\\.html")
})

test_that("methods guide documents operational entrypoint roles", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    methods_text <- paste(readLines(file.path(repo_root, "docs", "methods-and-interpretation.md"), warn = FALSE), collapse = "\n")

    expect_match(methods_text, "Operational Entrypoints")
    expect_match(methods_text, "scripts/run_simulation\\.R")
    expect_match(methods_text, "React dashboard app to the configured runtime output directory")
    expect_match(methods_text, "scripts/run_bracket_candidates\\.R")
    expect_match(methods_text, "scripts/regenerate_and_sync_dashboards\\.R")
    expect_match(methods_text, "scripts/publish_github_pages\\.R")
    expect_match(methods_text, "publish_github_pages\\.R.*copies the rendered app")
})

test_that("publish_github_pages script syncs only the React app bundle", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    script_text <- paste(readLines(file.path(repo_root, "scripts", "publish_github_pages.R"), warn = FALSE), collapse = "\n")

    expect_match(script_text, "Internal helper")
    expect_match(script_text, "output/app")
    expect_no_match(script_text, "bracket_dashboard\\.html")
    expect_no_match(script_text, "technical_dashboard\\.html")
    expect_no_match(script_text, "which.max\\(bundle_mtime\\)")
    expect_no_match(script_text, "candidate_roots")
    expect_no_match(script_text, "workflow_redesign_preview")
    expect_match(script_text, "does not regenerate dashboards")
})

test_that("runtime and methods docs describe current artifact and model contracts", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    runtime_text <- paste(readLines(file.path(repo_root, "docs", "runtime-roots.md"), warn = FALSE), collapse = "\n")
    methods_text <- paste(readLines(file.path(repo_root, "docs", "methods-and-interpretation.md"), warn = FALSE), collapse = "\n")

    expect_match(runtime_text, "deliverables/")
    expect_match(runtime_text, "plain-text release manifest")
    expect_no_match(runtime_text, "data_snapshot/")
    expect_match(methods_text, "prior_type")
    expect_match(methods_text, "globalScale")
    expect_match(methods_text, "effective_historical_years")
    expect_match(methods_text, "coherent shared posterior draws")
    expect_match(methods_text, "One row per game, either side first")
})

test_that("seasonal documentation covers the official field and frozen release", {
    root <- normalizePath(testthat::test_path("..", ".."))
    read_doc <- function(path) paste(readLines(file.path(root, path), warn = FALSE), collapse = "\n")
    methods <- read_doc("docs/methods-and-interpretation.md")
    readme <- read_doc("README.md")
    runtime <- read_doc("docs/runtime-roots.md")
    seasonal <- read_doc("docs/selection-week.md")

    expect_match(readme, "[2027 automation runbook](docs/selection-week.md)", fixed = TRUE)
    expect_match(seasonal, "Rscript scripts/install_selection_week.R --year=2027 --results", fixed = TRUE)
    expect_match(methods, "From 2027, it uses the official NCAA advancement links", fixed = TRUE)
    expect_no_match(methods, "The Final Four is then paired as", fixed = TRUE)
    expect_match(methods, "individual scores for the predicted winner and runner-up", fixed = TRUE)
    expect_match(seasonal, "deliverables/app/index.html", fixed = TRUE)
    expect_match(runtime, "results/app/index.html", fixed = TRUE)
    expect_match(runtime, "results/season_results.md", fixed = TRUE)
})
