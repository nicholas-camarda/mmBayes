#' Read ESPN's published entry deadline for the men's bracket
#'
#' @param year Tournament year.
#' @return The entry lock time, or `NULL` before this year's challenge is published.
#' @keywords internal
read_espn_bracket_deadline <- function(year) {
    url <- sprintf("https://fantasy.espn.com/games/tournament-challenge-bracket-%s/howtoplay", year)
    response <- httr::GET(url, httr::timeout(30))
    if (httr::status_code(response) == 404L) {
        return(NULL)
    }
    httr::stop_for_status(response, task = sprintf("read the %s ESPN bracket deadline", year))
    parse_espn_bracket_deadline(httr::content(response, as = "text", encoding = "UTF-8"), year)
}

#' Extract the deadline from the published ESPN challenge page
#'
#' @param html HTML from the public challenge page.
#' @param year Tournament year to accept.
#' @return The entry lock as a POSIXct time, or `NULL` when no challenge for
#'   the requested year is present.
#' @keywords internal
parse_espn_bracket_deadline <- function(html, year) {
    marker <- "window['__project-chui__']="
    page <- rvest::read_html(html)
    scripts <- rvest::html_text(rvest::html_elements(page, "script"))
    script <- scripts[grepl(marker, scripts, fixed = TRUE)]
    if (length(script) == 0L) {
        return(NULL)
    }
    if (length(script) != 1L) {
        stop_with_message("ESPN published multiple challenge records on the bracket page")
    }
    start <- regexpr(marker, script, fixed = TRUE)
    payload <- sub(";[[:space:]]*$", "", trimws(substring(script, start + nchar(marker))))
    challenge <- jsonlite::fromJSON(payload, simplifyVector = FALSE)$page$content$challenge
    expected_key <- sprintf("tournament-challenge-bracket-%s", year)
    if (!identical(challenge$key, expected_key)) {
        return(NULL)
    }
    milliseconds <- challenge$propositionLockDate
    if (!is.numeric(milliseconds) || length(milliseconds) != 1L || !is.finite(milliseconds)) {
        stop_with_message(sprintf("The %s ESPN men's challenge has no valid bracket deadline", year))
    }
    deadline <- as.POSIXct(milliseconds / 1000, origin = "1970-01-01", tz = "America/New_York")
    if (format(deadline, "%Y", tz = "America/New_York") != as.character(year)) {
        stop_with_message(sprintf("The ESPN bracket deadline does not belong to %s", year))
    }
    deadline
}
