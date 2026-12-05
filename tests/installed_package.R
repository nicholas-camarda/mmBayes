library(mmBayes)

api <- getNamespaceExports("mmBayes")
public <- c("load_project_config", "load_tournament_data", "run_tournament_simulation",
    "generate_pool_entries", "simulate_final_four", "score_bracket_against_results")
internal <- c("finish_selection_release", "prepare_annual_tuning", "final_four_pairings")
stopifnot(all(public %in% api), !any(internal %in% api))
stopifnot(all(vapply(api, function(name) length(utils::help(name, package = "mmBayes")) > 0L, logical(1))))

prediction <- data.frame(Year = "2027", region = "National", round = "Championship",
    matchup_number = 1L, winner = "Team A")
actual <- data.frame(Year = "2027", region = "National", round = "Championship",
    game_index = 1L, winner = "Team A")
score <- mmBayes::score_bracket_against_results(prediction, actual)$summary
stopifnot(score$bracket_score == 32, score$correct_picks == 1L, score$total_games == 1L)
