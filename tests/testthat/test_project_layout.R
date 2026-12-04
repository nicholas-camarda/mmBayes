#' Write the exact deliverables used by the publisher tests.
#' @param directory Temporary runtime output directory.
#' @param entries Number of generated entries.
#' @return Relative deliverable paths.
fixture_release_files <- function(directory, entries = 2L) {
    paths <- release_deliverable_manifest(entries = entries)
    for (path in paths) {
        target <- file.path(directory, path)
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        writeLines(sprintf("fixture:%s", path), target)
    }
    paths
}

test_that("publish copies the completed run and verifies each checksum", {
    output <- tempfile("mmBayes-runtime-")
    publish <- tempfile("mmBayes-publish-")
    paths <- fixture_release_files(output)
    writeLines("stale candidate", file.path(output, "bracket_candidate_3.csv"))
    writeLines("scratch", file.path(output, "tournament_sim.rds"))
    sha <- strrep("1", 40)
    record_completed_release(output, "tournament_sim", 2L, "fixture_run", sha, TRUE)
    config <- list(output = list(path = output))
    release <- publish_release_bundle(config, release_date = "2026-03-27", publish_root = publish)
    expect_setequal(list.files(release$deliverables_dir, recursive = TRUE), paths)
    expect_identical(release_checksums(release$deliverables_dir, paths), release_checksums(output, paths))
    manifest <- readLines(release$manifest_path)
    expect_true("run_id: fixture_run" %in% manifest)
    expect_true(sprintf("source_commit: %s", sha) %in% manifest)
    expect_false(any(grepl(output, manifest, fixed = TRUE)))
    expect_error(publish_release_bundle(config, "2026-03-27", publish), "Release folder already exists")
})

test_that("missing or changed files cannot leave partial dated releases", {
    output <- tempfile("mmBayes-runtime-")
    publish <- tempfile("mmBayes-publish-")
    date <- "2026-03-28"
    fixture_release_files(output)
    config <- list(output = list(path = output))
    release <- project_publish_release_root(date, publish)
    asset <- file.path(output, "app", "assets", "technical.js")
    saved <- readLines(asset)
    record_completed_release(output, "tournament_sim", 2L, "fixture_run", strrep("2", 40), TRUE)

    unlink(asset)
    expect_error(publish_release_bundle(config, date, publish), "Missing deliverable file: app/assets/technical.js", fixed = TRUE)
    expect_false(dir.exists(release))
    writeLines("changed since pipeline run", asset)
    expect_error(publish_release_bundle(config, date, publish), "do not match the recorded run")
    expect_false(dir.exists(release))
    writeLines(saved, asset)
    expect_no_error(publish_release_bundle(config, date, publish))
    expect_true(dir.exists(release))
})

test_that("publish rejects an absent or dirty run record", {
    output <- tempfile("mmBayes-runtime-")
    publish <- tempfile("mmBayes-publish-")
    date <- "2026-03-29"
    fixture_release_files(output)
    config <- list(output = list(path = output))
    expect_error(publish_release_bundle(config, date, publish), "No completed release run found")
    record_completed_release(output, "tournament_sim", 2L, "fixture_run", strrep("3", 40), FALSE)
    expect_error(publish_release_bundle(config, date, publish), "clean committed source checkout")
    expect_false(dir.exists(project_publish_release_root(date, publish)))
})

test_that("regenerate_dashboards_from_saved_results fails clearly when the saved results bundle is missing", {
    runtime_root <- tempfile(pattern = "mmBayes-runtime-")
    output_dir <- file.path(runtime_root, "output")
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

    config <- default_project_config()
    config$runtime$root <- runtime_root
    config$output$path <- output_dir
    config$output$prefix <- "fixture"
    config <- normalize_project_paths(config)

    expect_error(
        regenerate_dashboards_from_saved_results(
            config = config,
            repo_output_dir = tempfile(pattern = "mmBayes-repo-output-")
        ),
        regexp = "Saved results bundle not found: .*fixture\\.rds.*run_simulation\\.R"
    )
})

test_that("retired odds collector launchd template is absent", {
    repo_root <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
    expect_false(file.exists(file.path(repo_root, "launchd", "com.ncamarda.mmBayes.odds_collector.plist")))
})
