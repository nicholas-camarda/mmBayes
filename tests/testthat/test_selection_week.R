test_that("the ESPN deadline belongs to the requested men's challenge", {
    challenge_page <- function(year, deadline) {
        state <- list(page = list(content = list(challenge = list(
            key = sprintf("tournament-challenge-bracket-%s", year),
            propositionLockDate = deadline
        ))))
        paste0("<html><script>window['__CONFIG__']={};window['__project-chui__']=",
            jsonlite::toJSON(state, auto_unbox = TRUE, null = "null"), ";</script></html>")
    }
    scheduled <- as.POSIXct("2027-03-18 12:15:00", tz = "America/New_York")
    milliseconds <- as.numeric(scheduled) * 1000
    expect_identical(parse_espn_bracket_deadline(challenge_page(2027L, milliseconds), 2027L), scheduled)
    expect_null(parse_espn_bracket_deadline(challenge_page(2027L, milliseconds), 2026L))
    expect_null(parse_espn_bracket_deadline("<html><body>Bracket coming soon</body></html>", 2027L))
    expect_error(parse_espn_bracket_deadline(challenge_page(2027L, NULL), 2027L), "no valid bracket deadline")
    expect_error(parse_espn_bracket_deadline(challenge_page(2027L, 1773937440000), 2027L), "does not belong to 2027")
})
