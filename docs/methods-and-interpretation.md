# Methods and Interpretation Guide

## Contents

- [Goals](#goals)
- [Scope](#scope)
- [Decisions](#decisions)
- [Operational Entrypoints](#operational-entrypoints)
- [End-to-End Pipeline](#end-to-end-pipeline)
- [Betting Status](#betting-status)
- [Source Data](#source-data)
- [Data Standardization and Validation](#data-standardization-and-validation)
- [Team-Level Features](#team-level-features)
- [Historical Training Rows](#historical-training-rows)
- [Matchup Feature Engineering](#matchup-feature-engineering)
- [Scaling](#scaling)
- [Winner Model](#winner-model)
- [Posterior Prediction for Winners](#posterior-prediction-for-winners)
- [Total-Points Model](#total-points-model)
- [Bracket Simulation](#bracket-simulation)
- [Pool Entries](#pool-entries)
- [Bracket Builder](#bracket-builder)
- [Model Views](#model-views)
- [Results View](#results-view)
- [Diagnostics Page](#diagnostics-page)
- [Mean Picked-Game Probability](#mean-picked-game-probability)
- [Decision Sheet Logic](#decision-sheet-logic)
- [Output Files and What They Mean](#output-files-and-what-they-mean)
- [Practical Reading Guide](#practical-reading-guide)
- [Known Modeling Boundaries](#known-modeling-boundaries)
- [Model Comparison and Verification](#model-comparison-and-verification)
- [Quick Glossary](#quick-glossary)
- [Best Current Reading Order](#best-current-reading-order)

## Goals

mmBayes forecasts the NCAA men's tournament and delivers brackets for manual entry in ESPN. Expected ESPN points guide pick selection. Historical tournament results let us measure both realized points and correct picks.

| Goal | Subgoal | Success measure |
|---|---|---|
| G1. Calibrated game probabilities | a. Cut off team ratings on Selection Sunday | The prediction for each season uses only results known at the applicable cutoff. [#10](https://github.com/nicholas-camarda/mmBayes/issues/10) |
| | b. Make game probabilities independent of team order | Reversing the two teams gives complementary win probabilities. [#11](https://github.com/nicholas-camarda/mmBayes/issues/11) |
| | c. Compare against simpler probability models | Report held-out log loss and calibration with the same games for each model. [#12](https://github.com/nicholas-camarda/mmBayes/issues/12) |
| G2. Accurate bracket picks | a. Choose complete entries by expected points | Produce two valid entries, report the expected-point cost of a distinct champion, and compare points and correct picks with the favorites baseline. [#13](https://github.com/nicholas-camarda/mmBayes/issues/13), [#71](https://github.com/nicholas-camarda/mmBayes/issues/71) |
| | b. Score the season | Compare frozen entries with completed games and publish the final results. [#70](https://github.com/nicholas-camarda/mmBayes/issues/70) |
| G3. Automated delivery and clear entry | a. Deliver before the ESPN lock | Read the official field, prepare the historical analysis, and deliver the complete release within one hour of the final required input. [#15](https://github.com/nicholas-camarda/mmBayes/issues/15), [#69](https://github.com/nicholas-camarda/mmBayes/issues/69) |
| | b. Make the picks easy to copy | Show every scoring pick and both championship tiebreaker fields in the entry-ready view. [#14](https://github.com/nicholas-camarda/mmBayes/issues/14), [#75](https://github.com/nicholas-camarda/mmBayes/issues/75) |
| G4. Reproducible software | a. Verify the checkout and source package | The synthetic workflow suite passes, the R source archive builds and checks cleanly, and the public R functions have help topics. [#16](https://github.com/nicholas-camarda/mmBayes/issues/16), [#63](https://github.com/nicholas-camarda/mmBayes/issues/63) |

## Scope

This document describes the active `mmBayes` runtime as implemented in:

- `R/data_refresh.R` and `R/team_ratings.R` (data refresh and Selection Sunday ratings)
- `R/data_loading.R` (training rows)
- `R/model_fitting.R` and `R/model_selection.R` (models and their evaluation)
- `R/simulation_functions.R` (bracket structure)
- `R/pool_entries.R` (expected-score entries)
- `R/bracket_builder.R` and `frontend/src/lib/bracketModel.ts` (the interactive bracket builder)
- `R/decision_sheet.R`, `R/outputs.R`, `R/model_quality.R`, `R/dashboard_payloads.R` (outputs and dashboard payloads)
- `R/betting_lines.R` (historical betting lines, used only in evaluation)

It is meant to answer five questions clearly:

1. where the data come from
2. how raw scraped data are turned into modeling tables
3. what the Bayesian models actually are, including priors and notation
4. how posterior draws become pool entries and exported files
5. how to read the bracket builder, its model views and results view, and the diagnostics page

## Decisions

The choices below were made on the linked issues, with the evidence recorded there.

| Area | Decision | Evidence | Issue |
|---|---|---|---|
| Team ratings | Rebuilt from ESPN box scores of games through Selection Sunday; the old ratings included tournament games | Same-source held-out log loss 0.505 with leakage, 0.547 without | [#10](https://github.com/nicholas-camarda/mmBayes/issues/10) |
| Training rows | One row per game with a fixed arbitrary side first; predictions made symmetric draw by draw | Previous mirrored rows doubled the likelihood and narrowed intervals | [#11](https://github.com/nicholas-camarda/mmBayes/issues/11) |
| Winner model | Bayesian logistic regression on the Barthag gap only, trained on every completed season since 2008 with equal weight | Held-out log loss over ten tournaments: 0.544 against 0.549 (BART) and 0.551 (full Stan); window and recency weighting changed nothing material | [#12](https://github.com/nicholas-camarda/mmBayes/issues/12) |
| Final Four | Archived semifinal pairings use the per-year table through 2026. The official NCAA advancement links supply later pairings | The fixed pairing was wrong in most years | [#23](https://github.com/nicholas-camarda/mmBayes/issues/23) |
| Live results | Each live game takes its bracket slot from seeds, the year's pairing and the play-in slots, not finish order | Every 2024-2026 main-bracket game lands in its canonical slot | [#26](https://github.com/nicholas-camarda/mmBayes/issues/26) |
| 2027 field | 76 teams and twelve Opening Round games from 2027, read from the official NCAA bracket | The official feed reproduces the archived 2026 field, and a 76-team fixture exercises the expanded format | [#15](https://github.com/nicholas-camarda/mmBayes/issues/15) |
| Pool entries | Choose distinct brackets together to maximize the expected best score. | The annual replay compares v1.0, pure expected points, and the favorite-in-every-game bracket. | [#13](https://github.com/nicholas-camarda/mmBayes/issues/13), [#71](https://github.com/nicholas-camarda/mmBayes/issues/71) |
| Dashboard | A bracket builder that opens filled with the model's picks and refills after any change, with model views and, once games are played, a results view; a separate diagnostics page holds the model comparison, calibration and backtest | Design chosen from three rendered options | [#14](https://github.com/nicholas-camarda/mmBayes/issues/14), [#18](https://github.com/nicholas-camarda/mmBayes/issues/18) |
| Tiebreaker | Keep the total-points model | Held-out error 13.1 points per game against 13.3 for a four-term baseline | [#15](https://github.com/nicholas-camarda/mmBayes/issues/15) |
| Betting lines | Not used: a first-game market adjustment added nothing measurable to Barthag | Held-out log loss change -0.0011 (SE 0.0032), better in 5 of 10 tournaments; the market alone matched Barthag on first-round games | [#25](https://github.com/nicholas-camarda/mmBayes/issues/25) |
| Ratings method | Unchanged: a preseason prior, recency weighting and a blowout cap were each tested and none met the adoption rule (better by more than 2 SE) | Best: prior weighted as 6 games, -0.0023 (SE 0.0040), better in 3 of 10. A later combined version improved late-season forecasts in all ten seasons, but its tournament gain, -0.0044 (95% interval -0.0137 to +0.0049), was not settled, so it was not adopted | [#24](https://github.com/nicholas-camarda/mmBayes/issues/24), [#116](https://github.com/nicholas-camarda/mmBayes/issues/116) |
| Pool strategies | Optional pairs for 10, 50 and 500 people, chosen for first place against simulated opponents. Best Score stays the default | Only the 500-person pair passed the agreed simulation rule | [#96](https://github.com/nicholas-camarda/mmBayes/issues/96), [#114](https://github.com/nicholas-camarda/mmBayes/issues/114) |

## Operational Entrypoints

The command-line entrypoints cover simulation, dashboard rendering and publication. The [Selection Week runbook](selection-week.md) covers the scheduled forecast and scoring jobs.

- `Rscript scripts/update_data.R` refreshes the tournament field, ratings and results.

- `Rscript scripts/run_selection_week.R --year=2027` advances the seasonal workflow. It prepares historical fits and the annual comparison, builds the preview, and freezes the bracket after all Opening Round winners are confirmed and before the published ESPN deadline.
- `Rscript scripts/run_season_results.R --year=2027` refreshes and scores completed games against the frozen picks. It maintains a separate results view and writes the final report after the title game.
- `Rscript scripts/run_simulation.R` is the authoritative full pipeline. It fits the models, runs the rolling backtest, simulates the bracket, generates candidates, and writes the full bundle and React dashboard app to the configured runtime output directory.
- `Rscript scripts/run_bracket_candidates.R` is a lighter rerun for bracket outputs when you do not want the full backtest, but it still reloads or refits models and regenerates bracket candidates. It is not a render-only command.
- `Rscript scripts/regenerate_and_sync_dashboards.R` is the preferred command for dashboard/UI iteration. It loads the saved full results bundle, regenerates dashboard payloads, and syncs the tracked repo `output/app/` copy without rerunning simulation.
- `Rscript scripts/publish_release.R` copies the verified bundle of deliverables to the dated Project Vault release.
- `Rscript scripts/publish_github_pages.R` copies the rendered app from the configured runtime directory into the tracked `output/app/` snapshot for GitHub Pages.

The full workflow requires `model.backtest: true` and at least two completed historical tournaments. Use the candidates-only command for a run without a fresh backtest.

Use the render-only path when the cached full results bundle is already valid and you only changed dashboard code or documentation-linked HTML output.

## End-to-End Pipeline

At a high level, the workflow is:

1. scrape season-level team data and tournament results
2. normalize team names and validate the tournament field
3. build historical matchup-level training rows
4. fit the Bayesian logistic winner model (Barthag difference; see [Winner Model](#winner-model))
5. run the rolling backtest of that model on completed tournaments
6. fit a Bayesian Gaussian model for total points
7. draw posterior predictions for each matchup in the current bracket
8. simulate the bracket forward round by round
9. choose and export pool entries plus review artifacts
10. attach completed current-year games to the dashboard for the [Results View](#results-view), without feeding them back into model fitting or bracket generation

The project is matchup-based. It does not fit a team-level "who wins the title?" target directly. Instead, it estimates game-level probabilities and then propagates them through the bracket.

The core winner model and championship total-points model do not use betting inputs.

The entry dashboard displays a score for each championship finalist. It splits the rounded median combined forecast using the median winning margin across earlier title games, with rounding that preserves the combined forecast and gives the picked champion the higher score. For example, a forecast of 149 points and a historical margin of nine gives a representative score of 79–70. The title-game prediction interval still describes the combined total.
Completed current-year games are kept apart from prediction-time inputs: only First Four results affect bracket-path resolution, while completed Round of 64+ games are used only to score entries and check this year's probabilities in the Results View.
Runtime artifacts that are not explicitly listed by `release_deliverable_manifest()` are scratch outputs rather than part of the release contract.

## Betting Status

Betting lines are not part of the winner model. Free historical lines cover every tournament from 2008 to 2026, and the agreed test on [#25](https://github.com/nicholas-camarda/mmBayes/issues/25) (each team adjusted by its first-game line, carried into later rounds) did not improve held-out log loss over Barthag alone. `scripts/evaluate_betting_lines.R` reruns the test; see [Model Comparison and Verification](#model-comparison-and-verification).

## Source Data

### Scraped sources

The canonical data refresh in `update_tournament_data()` pulls from these sources:

| Canonical output | Function | Source | URL pattern | Purpose |
| --- | --- | --- | --- | --- |
| `data/pre_tournament_team_features.xlsx` under the configured synced project home | `compute_season_team_ratings()` | ESPN team box scores and schedules published by sportsdataverse (GitHub release files) | `https://github.com/sportsdataverse/sportsdataverse-data/releases/download/espn_mens_college_basketball_team_boxscores/team_box_{year}.csv` and `.../espn_mens_college_basketball_schedules/mbb_schedule_{year}.csv` | Team ratings through Selection Sunday and conference labels |
| `data/pre_tournament_team_features.xlsx` under the configured synced project home | `scrape_tournament_roster()` | NCAA official bracket feed (2027 onward) and Sports-Reference (earlier seasons) | `https://sdataprod.ncaa.com/` and `https://www.sports-reference.com/cbb/postseason/men/{year}-ncaa.html` | Published field, seeds, regions, and national semifinal placement |
| `data/tournament_game_results.xlsx` under the configured synced project home | `scrape_tournament_results()` | Sports-Reference NCAA bracket page | `https://www.sports-reference.com/cbb/postseason/men/{year}-ncaa.html` | Historical completed tournament game results and scores |
| `data/tournament_game_results.xlsx` under the configured synced project home | `scrape_espn_tournament_results()` | ESPN scoreboard API | `https://site.api.espn.com/apis/site/v2/sports/basketball/mens-college-basketball/scoreboard?...` | Current-year completed-game fallback when Sports-Reference is incomplete |

Team ratings are computed in this repo from game-level box scores (see [Team ratings](#team-ratings)); raw downloads are kept under `data/raw/espn/` in the synced project home with a SHA-256 manifest. Ratings are not taken from Bart Torvik, whose date-filtered pages sit behind a browser-verification check. The NCAA official bracket feed supplies the field from 2027 onward. Each Opening Round contest links to a side of a first-round game, so both entrants are included before a winner is known. Each regional final links to a semifinal, and each semifinal links to a side of the championship. Sports-Reference supplies archived fields through 2026. From 2027 the field has 76 teams and twelve play-in games, stored under the round label "First Four". Completed current-year tournament outcomes are allowed in the canonical results workbook for live monitoring, but they are not fed back into the current bracket fit or the pre-tournament matchup features. Only current-year First Four results affect bracket-path resolution.

### What gets written to disk

The refresh writes exactly two canonical files:

- `data/pre_tournament_team_features.xlsx` under the configured synced project home
- `data/tournament_game_results.xlsx` under the configured synced project home

Those two files are the only data inputs used by the active modeling runtime.

## Data Standardization and Validation

### Team name reconciliation

Different sources do not always use the same display name for the same school. The pipeline standardizes names through:

- `raw_team_name_key()`
- `team_name_aliases()`
- `canonicalize_team_name()`
- `normalize_team_key()`

Examples include:

- `UConn` -> `Connecticut`
- `Saint John's` variants -> `Saint John's`
- `Ole Miss` -> `Mississippi`

This alias layer is important because every historical result row must join back to pre-tournament team features.

### Tournament roster checks

`validate_tournament_roster()` enforces structural assumptions about the field:

- the full field each year: 76 teams from 2027, 68 from 2011 through 2026, and 65 from 2008 through 2010
- each region contains 16 teams plus the play-in games assigned to it (in 2014 three of the four First Four games were in the Midwest)
- one duplicate seed slot per play-in game (twelve from 2027, four from 2011 through 2026, and one before 2011)
- duplicate seed slots must be pairs, not triples or other counts

### Canonical result checks

`validate_game_results()` enforces:

- `winner` must equal that row's `teamA` or `teamB`
- score columns must be both present or both missing
- `total_points` must equal `teamA_score + teamB_score` when scores exist
- the listed winner must match the higher score when scores exist
- tied scored rows are rejected as invalid canonical tournament inputs
- current-year completed rows are allowed in any round as long as they pass the same score-integrity and team-resolution checks

### Scoring guardrails

`score_bracket_against_results()` requires `Year` in actual results and uses `Year + region + round + game_index` as the game identity. This prevents multi-year or duplicate actual-result tables from silently inflating bracket scores.

### Leakage control

The model is intentionally restricted to pre-tournament information. `strip_leakage_columns()` removes post-tournament or obviously leakage-prone columns such as:

- `R64`
- `R32`
- `S16`
- `E8`
- `F4`
- `F2`
- `Champ`
- `Clutch_Index`
- `Conf_Strength`
- `historical_performance`

The goal is to model what could have been known before the bracket started.

Every team rating uses only games played on or before that year's Selection Sunday (`selection_sunday_dates()` in `R/data_refresh.R`), and each team-feature row records the date it used in `ratings_cutoff`. The canonical data-quality gate rejects any row whose `ratings_cutoff` is missing or differs from Selection Sunday, so a workbook built with a later window cannot reach the model.

Before November 2026 the ratings were requested with a May 1 end date, after the national championship, so teams that went deep in the tournament carried ratings inflated by those wins: exactly the outcomes the model is trying to predict. `scripts/validate_team_ratings.R` measures how much each feature moves between the Selection Sunday and May 1 windows for Final Four teams and first-round losers (`leak_summary.csv`).

## Team-Level Features

### Team ratings

`compute_team_ratings()` builds every team feature from Division I games on or before the cutoff date. Division I teams are those with at least 15 box-score rows in the season; games against other opponents are dropped.

Possessions for one team in one game are estimated as

$$
\text{poss} = \text{FGA} - \text{OREB} + \text{TO} + 0.475 \times \text{FTA},
$$

and the game's possessions are the average of the two teams' estimates.

**Adjusted efficiency.** For every team-game, points per 100 possessions is modelled as

$$
100 \times \frac{\text{points}_{ig}}{\text{poss}_g} = \mu + o_i + d_j + h \cdot \ell_{ig} + \varepsilon_{ig},
$$

where $o_i$ is team $i$'s offensive effect, $d_j$ is opponent $j$'s defensive effect (points it allows relative to average), $\ell_{ig}$ is +1 at home, -1 away and 0 at a neutral site, and $h$ is home-court advantage. The model is fit by least squares weighted by possessions, with the offensive and defensive effects each constrained to average zero. Then `AdjOE` $= \mu + o_i$ and `AdjDE` $= \mu + d_i$: the points per 100 possessions a team would score, or allow, against an average opponent on a neutral floor.

*How to read it.* If team A scored 80 points in 70 possessions (114.3 per 100) against a defense that allows 4 points per 100 fewer than average, the game is evidence that A's offense is about 8 points better than average, not 14. Averaged over a season of opponents, `AdjOE` removes most of the effect of schedule strength. The estimate is weaker when a team has played few games against connected opponents (early season, isolated conferences); in that case its effects absorb more noise.

**Barthag** $= \text{AdjOE}^{11.5} / (\text{AdjOE}^{11.5} + \text{AdjDE}^{11.5})$, the expected win probability against an average team on a neutral floor.

**Adjusted tempo** (`Adj T.`) comes from the same kind of model with one row per game: possessions $= \mu_t + t_i + t_j$, and `Adj T.` $= \mu_t + t_i$, the expected possessions against an average-tempo opponent.

**WAB** (wins above bubble) is, over the team's games, the sum of (win indicator) minus the probability that a bubble-level team would have won the same game at the same venue. The bubble team is the 45th-ranked team by Barthag. Its win probability uses the expected efficiencies of each side in that game and the same 11.5 exponent.

**Four factors and shooting** are raw season rates over Division I games: `TOR` and `TORD` are turnovers committed and forced per 100 possessions; `ORB` is the share of a team's missed shots it rebounds; `DRB` is the share of its opponents' missed shots they rebound (lower is better); `3P%` and `3P%D` are three-point percentages for and against.

*Agreement with Torvik.* `Rscript scripts/validate_team_ratings.R --torvik-reference=/absolute/path/to/archived-may-1-workbook.xlsx` computes these features through May 1 and compares the matched team-seasons with the independent Torvik workbook for the same window (`agreement_with_torvik_full_season.csv`: correlation, mean absolute difference and mean offset per feature). Expect near-identical four factors and shooting rates, high but not perfect agreement for the adjusted ratings, and small level offsets, because Torvik adds a preseason prior, recency weighting and blowout dampening that this version omits. Level offsets cancel in the matchup model, which uses differences between teams; a low correlation would mean the two ratings rank teams differently and needs investigating before use.

### Raw season features

The active allowed season features are:

- `Barthag`
- `AdjOE`
- `AdjDE`
- `WAB`
- `TOR`
- `TORD`
- `ORB`
- `DRB`
- `3P%`
- `3P%D`
- `Adj T.`

In the active runtime, the model actually uses `barthag_logit` rather than raw `Barthag`.

### Safe derived feature

`add_safe_pre_tournament_features()` creates:

$$
\text{barthagLogit} = \log\left(\frac{\text{Barthag}}{1-\text{Barthag}}\right)
$$

after clipping `Barthag` into the open interval `(10^{-9}, 1 - 10^{-9})` to avoid infinite values.

This is a standard logit transform. It converts a probability-like quantity into an unbounded real-valued predictor.

## Historical Training Rows

### One game becomes one matchup row

The winner model is trained on historical NCAA tournament games. For each completed game, the runtime:

1. joins team A to its pre-tournament features
2. joins team B to its pre-tournament features
3. computes matchup-level features such as `seed_diff` and `AdjOE_diff`
4. creates the binary outcome `actual_outcome`

The outcome is:

$$
y_i =
\begin{cases}
1 & \text{if team A won game } i \\
0 & \text{if team B won game } i
\end{cases}
$$

### One row per game, either side first

Each historical game is one training row, so each game enters the likelihood once. Which team is listed first is fixed by a hash of the game's identity (year, region, round, slot): reproducible, independent of the global random seed, and unrelated to seed or bracket position. About half the games are listed with the eventual loser first.

Predictions are made order-invariant (see [Posterior Prediction for Winners](#posterior-prediction-for-winners)): a game gets the same answer whichever team is listed first,

$$
p(\text{A beats B}) = 1 - p(\text{B beats A}).
$$

*How it could fail.* If training listed the better seed first in every row, a model with an intercept could learn "the first-listed team wins more often", which is a statement about row order, not about the teams. The hashed orientation and the no-intercept formula remove that path.

## Matchup Feature Engineering

### Winner-model predictors

The active required predictor set from `default_project_config()` is:

- `round`
- `same_conf`
- `seed_diff`
- `barthag_logit_diff`
- `AdjOE_diff`
- `AdjDE_diff`
- `WAB_diff`
- `TOR_diff`
- `TORD_diff`
- `ORB_diff`
- `DRB_diff`
- `3P%_diff`
- `3P%D_diff`
- `Adj T._diff`

These are built by `build_matchup_feature_row()`.

### Exact definitions

For a matchup between team A and team B:

| Predictor | Definition |
| --- | --- |
| `round` | Categorical round label |
| `same_conf` | `1` if `Conf_A == Conf_B`, else `0` |
| `seed_diff` | `Seed_A - Seed_B` |
| `barthag_logit_diff` | `barthag_logit_A - barthag_logit_B` |
| `AdjOE_diff` | `AdjOE_A - AdjOE_B` |
| `AdjDE_diff` | `AdjDE_A - AdjDE_B` |
| `WAB_diff` | `WAB_A - WAB_B` |
| `TOR_diff` | `TOR_A - TOR_B` |
| `TORD_diff` | `TORD_A - TORD_B` |
| `ORB_diff` | `ORB_A - ORB_B` |
| `DRB_diff` | `DRB_A - DRB_B` |
| `3P%_diff` | `3P%_A - 3P%_B` |
| `3P%D_diff` | `3P%D_A - 3P%D_B` |
| `Adj T._diff` | `Adj T._A - Adj T._B` |

### Sign interpretation

Most difference columns are intuitive:

- positive `AdjOE_diff` means team A had the stronger offense by this metric
- positive `WAB_diff` means team A had the better resume by this metric

`seed_diff` is the important exception:

$$
\text{seedDiff} = \text{Seed}_A - \text{Seed}_B
$$

Since lower numeric seeds are better, a negative `seed_diff` usually favors team A.

Example:

- team A is a `3` seed
- team B is a `10` seed
- `seed_diff = 3 - 10 = -7`

So a negative value here often means "team A is better seeded."

## Scaling

Continuous matchup-difference predictors are divided by their training-set root-mean-square, without centering:

$$
z_{ij} = \frac{x_{ij}}{\sqrt{\frac{1}{n}\sum_{i} x_{ij}^2}}
$$

A difference feature has a natural zero (two equal teams), and leaving it uncentered keeps a swapped game exactly the negation of the original after scaling. The scaling reference comes from the training data only and is reused at prediction time. `round` and `same_conf` are not scaled. A coefficient is the change in log-odds per one root-mean-square of the team-A minus team-B difference.

## Winner Model

### Model choice

The production winner model is a Bayesian logistic regression on one predictor, the difference in the two teams' Barthag on the logit scale, fit with `rstanarm::stan_glm(..., family = binomial(link = "logit"))` on every completed season since 2008 with equal weight (`config.yml`: `required_predictors: [barthag_logit_diff]`, `history_window: all`).

It was chosen by forward-in-time evaluation (`scripts/evaluate_model_selection.R`): for each holdout tournament, every candidate is refit on earlier seasons only and scored on that tournament's main-bracket games, and the model with the lowest mean held-out log loss is preferred, with the simplest model taken when candidates are within noise. Candidates include the same model on seed only, log5 on Barthag, a Stan GLM on twelve difference features with round interactions, and BART on the same twelve features. Held-out log loss is the selection metric because it rewards honest probabilities; mean bracket score over ten tournaments varies by roughly 8-12 points (of 192) from luck alone. The script's outputs record the current comparison; issue #12 records the 2026 decision.

### Likelihood

For game `i`:

$$
y_i \sim \text{Bernoulli}(p_i), \qquad \text{logit}(p_i) = \beta \cdot z(\text{barthagLogitDiff}_i)
$$

There is no intercept: two equal teams get probability 0.5, and the prediction depends only on the signed difference, so it is order-invariant by construction.

*How to read it.* `barthagLogitDiff` is the difference in each team's log-odds of beating an average team on a neutral floor. If the posterior mean of the rescaled slope corresponds to 0.9 on the raw logit difference, then a team whose Barthag implies 3:1 odds against an average team (logit 1.1) facing one at 1:1 (logit 0) is favoured with probability $\text{logit}^{-1}(0.9 \times 1.1) \approx 0.73$. A slope below 1 means tournament games are less predictable than the regular-season ratings imply, which is the usual finding.

### What `logit` means

The logit link is:

$$
\text{logit}(p) = \log\left(\frac{p}{1-p}\right)
$$

This is the same as log-odds.

Definitions:

- probability: `p`
- odds: `p / (1 - p)`
- log-odds: `log(p / (1 - p))`

Examples:

- if `p = 0.50`, odds are `1`, and log-odds are `0`
- if `p = 0.75`, odds are `3`, and log-odds are `log(3)`
- if `p = 0.25`, odds are `1/3`, and log-odds are `log(1/3)`

The inverse logit maps the linear predictor back to probability:

$$
p_i = \frac{1}{1 + e^{-\eta_i}}
$$

### Priors

The implemented priors from `configure_priors()` are:

$$
\beta_j \sim \mathcal{N}(0, 1.5^2)
$$

for all fixed-effect coefficients, and

$$
\alpha \sim \mathcal{N}(0, 2.5^2)
$$

for the intercept, passed to `rstanarm` with `autoscale = TRUE`.

In code, that is:

- `rstanarm::normal(0, 1.5, autoscale = FALSE)` for fixed effects
- `rstanarm::normal(0, 2.5, autoscale = TRUE)` for the intercept

### Regularized horseshoe prior (optional)

Setting `prior_type = "hs"` in the model configuration switches the fixed-effect prior to a regularized horseshoe:

$$
\beta_j \sim \text{Regularized Horseshoe}(\text{df}=1, \text{dfGlobal}=1, \text{globalScale}=0.01, \text{slabDf}=4, \text{slabScale}=2.5)
$$

The horseshoe is a heavy-tailed shrinkage prior.  Coefficients whose signal is weak are shrunk aggressively toward zero; large coefficients are left relatively unshrunk.  This is useful here because the 14-predictor design matrix contains several highly correlated efficiency metrics.  It helps the model focus on the few predictors with the clearest signal and may reduce overconfident probability estimates for hard-to-call games (e.g. mid-major upsets where seed differentials are deceptive).

To enable horseshoe priors, set the following in `config.yml`:

```yaml
model:
  prior_type: "hs"
```

### How to interpret the priors

These are weakly informative shrinkage priors.

- Centered at `0` means the prior does not assume an effect direction before seeing the data.
- A coefficient prior around `0` on the log-odds scale means "no effect" is the default.
- Standardized predictors make the coefficient scale more comparable across features.

For a one-standard-deviation increase in a predictor, a coefficient of `\beta` changes the odds by a multiplicative factor of:

$$
e^\beta
$$

So:

- `\beta = 0` means no odds change
- `\beta = 0.69` means about `2x` higher odds
- `\beta = -0.69` means about `0.5x` odds

Because the prior standard deviation is `1.5`, the model allows meaningful effects but still shrinks implausibly large coefficients back toward zero unless the data support them.

### Optional terms

The formula builder accepts more difference predictors (`required_predictors`) and interaction terms (`interaction_terms`, appended verbatim, for example `barthag_logit_diff:round`). The formula never includes an intercept or main effects for `round` or `same_conf`: those take the same value whichever team is listed first, so on their own they can only favour the first-listed team. `round` can enter through interactions with difference predictors. The production model uses none of these; the model-selection script evaluates them.

## Posterior Prediction for Winners

### How posterior draws work

The fitted model does not produce one fixed answer for a matchup. It produces a posterior distribution over the model parameters, and then the runtime propagates that uncertainty forward into matchup-specific quantities.

The figure below is an illustrative example, not an actual bracket matchup. Each dot is one posterior draw from a plausible version of the fitted model. The dark line is the mean, and the light bar is the 95% posterior interval.

![Illustrative posterior-draw example](figures/posterior-draws-example.png)

In practice, this works like running the same matchup through many slightly different versions of the fitted model:

1. fit the model once on the historical games
2. sample one plausible coefficient set from the posterior
3. plug the matchup features into that coefficient set
4. get one implied win probability for team A
5. repeat hundreds or thousands of times

If one draw says `0.68`, another says `0.74`, and another says `0.71`, the output is not trying to pick one of those as the "true" answer. It is summarizing the whole cloud of plausible answers. The mean is the center of that cloud, and the posterior interval shows how wide it is. On the left panel in the figure, draws clustered above `0.50` mean the model is leaning toward team A; on the right panel, the realized total points cluster around the center but still vary because game-to-game scoring noise remains.

### What is drawn

For new matchup rows, `predict_matchup_rows()` predicts each game from both sides in one call to `rstanarm::posterior_epred()` (so both sides use the same posterior draws) and returns, draw by draw,

$$
p = \text{logit}^{-1}\left(\frac{\text{logit}\, p_{AB} - \text{logit}\, p_{BA}}{2}
ight),
$$

which equals $1 - p$ for the swapped game exactly. For the production model this changes nothing (its formula is already odd in the features); it guarantees order invariance for any candidate model, including BART, whose trees are not symmetric.

This returns posterior draws of the expected win probability for team A:

$$
p_i^{(1)}, p_i^{(2)}, \ldots, p_i^{(S)}
$$

where each draw corresponds to one posterior draw of the fitted model parameters.

In other words, if the model is fit with `S` posterior draws, then draw `s` gives one plausible set of coefficients, one implied linear predictor $\eta_i^{(s)}$, and one implied win probability $p_i^{(s)}$. The collection $\{p_i^{(1)}, p_i^{(2)}, \ldots, p_i^{(S)}\}$ is the posterior for the win probability itself.

That is why the output can say something like "team A is 72% likely to win" while also showing a 95% posterior interval. The 72% is the center of the sampled probabilities, and the interval is the range most of those plausible model versions land in.

### What gets summarized

`calculate_win_probabilities()` reduces those draws to:

- `mean = mean(draws)`
- `ci_lower = 2.5%` posterior quantile
- `ci_upper = 97.5%` posterior quantile
- `sd =` posterior standard deviation

So if the output says:

- `win_prob_A = 0.72`
- `ci_lower = 0.61`
- `ci_upper = 0.82`

that means the posterior mean win probability for team A is `72%`, and the central `95%` posterior interval for that probability is about `61%` to `82%`.

## Total-Points Model

The project also fits a separate total-points model for tiebreaker support and matchup-level scoring summaries.

As with the winner model, the total-points model can be fit with:

- `stan_glm` (default): Bayesian linear regression via `rstanarm::stan_glm(family = gaussian())`.
- `bart`: Bayesian additive regression trees via `BART::wbart()`.

Both engines produce a **draw-by-game matrix** of predicted totals, which is what drives the championship tiebreaker distribution and matchup total summaries.

### Total-points predictors

The active predictors from `default_total_points_predictors()` are:

- `round`
- `same_conf`
- `seed_sum`
- `seed_gap`
- `barthag_logit_sum`
- `barthag_logit_gap`
- `AdjOE_sum`
- `AdjDE_sum`
- `WAB_sum`
- `TOR_sum`
- `TORD_sum`
- `ORB_sum`
- `DRB_sum`
- `3P%_sum`
- `3P%D_sum`
- `Adj T._mean`
- `Adj T._gap`

These are built by `build_total_points_feature_row()`.

### Exact definitions

For teams A and B:

- `seed_sum = Seed_A + Seed_B`
- `seed_gap = |Seed_A - Seed_B|`
- `feature_sum = feature_A + feature_B`
- `feature_gap = |feature_A - feature_B|`
- `Adj T._mean = (Adj T._A + Adj T._B) / 2`

### Likelihood and priors

`fit_total_points_model()` fits:

$$
T_i \sim \mathcal{N}(\mu_i, \sigma^2)
$$

with

$$
\begin{aligned}
\mu_i &= \alpha \\
&\quad + \gamma_{\text{round}}(r_i) \\
&\quad + \beta_1 \cdot \text{sameConf}_i \\
&\quad + \beta_2 \cdot z(\text{seedSum}_i) \\
&\quad + \beta_3 \cdot z(\text{seedGap}_i) \\
&\quad + \beta_4 \cdot z(\text{barthagLogitSum}_i) \\
&\quad + \beta_5 \cdot z(\text{barthagLogitGap}_i) \\
&\quad + \beta_6 \cdot z(\text{AdjOESum}_i) \\
&\quad + \beta_7 \cdot z(\text{AdjDESum}_i) \\
&\quad + \beta_8 \cdot z(\text{WABSum}_i) \\
&\quad + \beta_9 \cdot z(\text{TORSum}_i) \\
&\quad + \beta_{10} \cdot z(\text{TORDSum}_i) \\
&\quad + \beta_{11} \cdot z(\text{ORBSum}_i) \\
&\quad + \beta_{12} \cdot z(\text{DRBSum}_i) \\
&\quad + \beta_{13} \cdot z(\text{ThreePointPctSum}_i) \\
&\quad + \beta_{14} \cdot z(\text{ThreePointPctDefSum}_i) \\
&\quad + \beta_{15} \cdot z(\text{AdjTempoMean}_i) \\
&\quad + \beta_{16} \cdot z(\text{AdjTempoGap}_i)
\end{aligned}
$$

The implemented priors from `configure_total_points_priors()` are:

$$
\beta_j \sim \mathcal{N}(0, 3^2)
$$

and

$$
\alpha \sim \mathcal{N}(140, 30^2)
$$

In code, that is:

- `rstanarm::normal(0, 3, autoscale = FALSE)` for fixed effects
- `rstanarm::normal(140, 30, autoscale = FALSE)` for the intercept

The prior mean of `140` reflects a rough belief that combined scores in NCAA tournament games tend to land around that scale before looking at the matchup-specific predictors. In the current historical workbook, completed tournament games average about `141` total points, so `140` is a rounded prior center rather than a precise fitted estimate.

### Posterior prediction for totals

For totals, the runtime uses:

- `rstanarm::posterior_predict()`

This returns posterior predictive draws for realized total points, not just expected means. The difference from the winner model is important:

- `posterior_epred()` gives draws for the expected probability of team A winning
- `posterior_predict()` gives draws for the realized score total, including observation noise around the mean total

So for totals, each posterior draw first implies a mean total $\mu_i^{(s)}$, then the predictive step samples a realized game total around that mean. In practice, that means the model can say "the expected total is around 141" while still acknowledging that a particular game could land higher or lower because of game-to-game randomness. Negative draws are truncated to zero before export.

The summaries written out include:

- posterior mean
- posterior median
- posterior standard deviation
- `50%`, `80%`, and `95%` posterior intervals
- recommended combined tiebreaker as the rounded posterior median

The app uses the median winning margin in previous men’s finals to split the combined forecast into two whole-number scores, giving the higher score to the projected winner. For example, a total of 149 and a historical median margin of 7 give the two ESPN fields as 78 and 71. This split estimates the entry fields from the combined forecast.

## Bracket Simulation

### First Four handling

The bracket simulation handles duplicate seed slots first. From 2027, the twelve Opening Round games fill these slots. The preview can simulate unresolved slots. The entry-ready release requires all twelve official winners and a verified ESPN lock time.

For each play-in slot:

1. if an actual current-year First Four result exists, use that winner
2. otherwise, simulate the First Four matchup with the winner model
3. drop the losing team and keep the winner in that seed line

### Region ordering

After play-in resolution, teams are ordered by `standard_bracket_order()`:

- `1, 16, 8, 9, 5, 12, 4, 13, 6, 11, 3, 14, 7, 10, 2, 15`

Then each round is simulated in bracket order:

- `Round of 64`
- `Round of 32`
- `Sweet 16`
- `Elite 8`

The two semifinals follow that season’s bracket paths. Through 2026, `final_four_pairing()` reads the historical pairings by year. From 2027, it uses the official NCAA advancement links stored with the field. The two semifinal winners meet in the national championship.

### Deterministic resolution

The reference bracket picks team A if its posterior mean win probability is at least 0.5, otherwise team B, conditional on the path already created. Pool entries are simulated the same way with their picks forced (below).

## Pool Entries

### Reading a pool comparison

Imagine ten people entering two brackets each. In a simulated tournament, the highest score belongs to three brackets. If two are yours, the pair earns two thirds of first place. Average this credit over the simulations to get **first-place share**. The score objective instead averages the higher score of your two entries in each simulated tournament.

To test one change, score both versions against the same opponents in the same tournaments. Subtract the credit after restoring the Best Score pick from the credit with the pool pick. A positive difference favors keeping the pool pick. If a team eliminated on Thursday would have to win on Saturday, that comparison is impossible. Explain the linked games together and leave the isolated effect undefined.

A reversal that would make both entries identical also has no estimate. The dashboard uses simultaneous 95% empirical Bernstein bounds on paired differences. Within each pool size, each tail gets 0.05 divided by twice the number of changed slots, including linked slots. A range crossing zero leaves the direction unresolved. These ranges measure simulation precision for the assumed field. The Bayesian interval instead describes the middle 90% of the fitted model’s matchup probabilities. Neither captures every way that an actual pool can surprise us.


Entries are chosen to maximise the expected highest score in the set under the configured round points (`pool.round_points` in `config.yml`; 1-2-4-8-16-32 by default, 192 maximum).

### Round-by-round win probabilities

For every team and round, the pipeline computes the probability that the team wins its game in that round, exactly rather than by sampling brackets. Within one posterior draw, a team's chance of winning a bracket node is its chance of winning its own half of the node times the chance it beats whoever comes out of the other half:

$$
W_{\text{node}}(t) = W_{\text{half}}(t) \sum_{u \in \text{other half}} W_{\text{other}}(u)\, p(t \text{ beats } u)
$$

Every game uses the same set of coherent shared posterior draws, so draw $d$ means the same model parameters throughout the bracket, and the result is averaged over draws. A play-in slot that has already been played uses the actual winner.

### Expected score and the best bracket

A pick scores the round's points if the picked team wins that game, so a bracket's expected score is the sum over its picks of round points times that team's probability of winning the round. A dynamic program over the bracket tree finds, for every possible champion, the bracket with the highest expected score: at each game it adds the round's points for the chosen winner to the best value of the half that team came from and the best value of the other half.

Worked example: suppose team A has a 0.55 chance to win its semifinal and a 0.20 chance to win the title, and team C has 0.70 and 0.35. Picking A and C in the semifinals and C as champion is worth $16 \times 0.55 + 16 \times 0.70 + 32 \times 0.35 = 31.2$ expected points from those three games. Picking A as champion instead is worth $31.2 - 32 \times (0.35 - 0.20) = 26.4$. The method can go wrong if the win probabilities are miscalibrated: expected score is only as good as the probabilities it adds up.

### Historical v1.0 rule

- **Entry 1** takes the champion with the highest expected score. Contenders within `pool.champion_margin_points` (default 1 point) of the best are treated as tied. The rule chooses the one with the higher seed number. The annual report evaluates this rule against strict expected points.
- **Each later entry** takes the best bracket whose champion differs from every earlier entry, so one early upset does not end every entry. Its cost is reported as expected points below entry 1.

`Rscript scripts/backtest_pool_entries.R` refits the production model forward in time. Each tournament's ratings stop on Selection Sunday. The replay includes Opening Round winners that were known before the Round of 64 lock. The archived cutoff records use the first scheduled scoring tip-off as a conservative boundary and the ESPN scoreboard to verify that all Opening Round games were played the previous day. Later completed seasons use the verified entry-ready release. Missing evidence is recorded and the season is omitted from the comparison.

From 2016 through 2021, earlier tournaments decide whether the proposed rule advances for evaluation. It advances if Entry 1 earns more realized points on average. From 2022 forward, each later tournament is compared using a model trained on earlier seasons. These are retrospective comparisons. A rule fixed before the 2027 tournament can also be evaluated prospectively after the season. The first comparison holds the model fixed and compares the one-point near-tie rule with the bracket that strictly maximizes expected points. Both strategies use the same predicted probabilities, calibration, and log loss. Favorites provide an additional reference for realized scores. Each replay records paired point and correct-pick differences, plus how many expected points a distinct second champion costs relative to the best bracket.

The entry-ready release includes a plain-language tuning report, paired tournament rows, and calibration and provenance records. For example, an alternative that picks a different champion at a gain of 0.4 expected points may still lose points in an individual tournament. The report gives the range of paired historical differences and lists the pick changes on the announced field. Points use the project's normalized ESPN round weights, with one point for a first-round win.

### Historical two-entry experiment

`R/joint_entries.R` provides an alternative to the rule above for two entries. This experiment used the v1.0 pair as its baseline. Instead of choosing each entry by its own expected points, it chooses both together to maximize the expected value of the higher of their two scores, $E[\max(S_A, S_B)]$, where both entries are scored on the same tournament. It uses the same bracket tree as v1.0, so eligible teams, known Opening Round winners, seeds, bracket paths, round points and the distinct-champion rule are identical, and the game model is unchanged.

- **Shared simulated tournaments.** Each simulated tournament takes one posterior draw and plays every game with that draw's win probabilities. Scoring both entries on the same tournament matters: two entries that differ only in their champion add title points only in tournaments where the second champion wins, whereas scoring them on separate tournaments would overstate the gain.
- **Search.** Steepest ascent over single-entry moves. A move advances one eligible team to win one game, which also sets its earlier games and replaces the displaced team in later games. Each step applies the best improving move of either entry while the other is fixed. Starts are the v1.0 pair and the best expected-points brackets for pairs of the four leading champions. The selected pair scores at least as well as the v1.0 pair on the selection tournaments. A converged start has no improving single move. If the move limit interrupts a search, there may still be an improving move. Exhaustive checks on small brackets do not establish global optimality for 63 games.
- **Budget and evaluation.** 20,000 selection tournaments, up to 400 moves per start, and 20,000 independent evaluation tournaments with a separate posterior sampling seed. When the fit has fewer than the requested draws, both sets use the full available posterior. Differences are reported with a paired Monte Carlo standard error, which describes uncertainty under the model only, not across seasons.

`Rscript scripts/evaluate_joint_entries.R --bundle=PATH [--variant=CHAMPION:FINALIST]` runs the comparison on a saved forecast bundle. It first checks that the v1.0 entries reproduce the saved ones, then writes a report, the per-start search record and per-tournament better scores to `output/joint_entries/<year>/` under the runtime output root. On the 2026 entry-ready forecast, the joint pair kept Duke and Michigan as champions, shared 56 of 63 scored picks rather than 62, and raised the expected better score from 102.4 to 106.8 points while each entry lost about 2 to 4 expected points. 2026 informed the design, so it serves as a separate example.

### Any number of entries chosen together (default)

`R/entry_sets.R` and `frontend/src/lib/entrySets.ts` generalize the two-entry strategy (#100). The user's requested count `K` can be any positive whole number, including more than the number of possible champions. The default `pool.selection: best_of_set` applies to both the two official entries and the separate personal set. Explicit `expected_score` selects v1.0 and omits the entry-set payload.

- **Objective.** For `K = 1`, the bracket with the highest expected points, found exactly by the dynamic program. This drops the champion-margin and popularity tie-break that v1.0 applies to its entries (it can give up to the margin in expected points). For `K ≥ 2`, the set that maximizes the mean over simulated tournaments of the best score among the `K` entries, with every entry scored on the same tournaments.
- **Distinct picks.** Entries must differ in their scored picks (all 63 games after the Opening Round). Champions may repeat; the two-entry rule that champions differ no longer applies. A request for more brackets than exist is an error, never a shorter list.
- **Search.** Round-robin ascent: each entry in turn takes its best single move (as in the two-entry search) with the others fixed, until a full pass finds no improvement or `200 × K` moves are spent. Starts are the v1.0 entries followed by distinct fillers (the best-expected-points bracket one move from a member), and for two entries also the pairs of the four leading champions' brackets. Global optimality is not proven; the tests check every count exhaustively on four-team brackets and two entries on eight-team brackets.
- **One search, two places.** R chooses the configured count and writes the simulated tournaments it used (`pool.simulations`, default 4,000, one byte per game) and the default entries into the bracket payload (`builder.entry_sets`, optional, schema version unchanged). The dashboard runs the same search in the browser on those tournaments, so the number typed in the app drives generation without a config change or rerun. A parity test reproduces R's choice for counts 1 to 5 exactly. Entries the user has edited, submitted or received in a frozen delivery are held fixed, and the new brackets are chosen around them.
- **What the app shows.** For one personal bracket, its exact expected points. For the forecast's own default set, the independent estimate R wrote (evaluation tournaments separate from the selection tournaments). For any other generated set no independent estimate exists, so none is shown; the value on the selection tournaments is optimistic and is not displayed. A saved bracket keeps its picks when the forecast is refreshed, and the app says so. The two official delivered entries stay archived and are scored separately; they are not part of the personal count. Evidence for three or more entries is separate from the nine-season comparison in #95, which tested two.

### Historical comparison of two entries

Run `Rscript scripts/backtest_joint_entries.R` from a clean checkout. The [frozen comparison](https://github.com/nicholas-camarda/mmBayes/issues/95) uses 2016–19 and 2021–25. The 2008–15 tournaments provide training history before the first archived entry cutoff. The 2020 tournament was canceled. Each fit uses all completed earlier tournaments, Selection Sunday team ratings and the same v1.0 winner model. Both strategies know the Opening Round winners at entry time. The archived schedules supply timing evidence where exact completion times are missing.

The search uses 1,000 posterior draws, 20,000 selection tournaments (seed 9101) and 20,000 separate evaluation tournaments (seed 9102, posterior subsample seed 20270315). Each distinct start from v1.0 and the pairs of four leading champions gets at most 400 moves. Selection includes the full bracket every year. After selection, the unplayed 2021 game is removed from realized and simulated scoring, overlap and new-pick counts. A game advances the chosen winner along the forecast path even if it is later excluded from scoring.

For each tournament, subtract the better v1.0 score from the better joint score. If v1.0 scores 80 and 90 while the joint entries score 70 and 95, the gain is five points. Each tournament counts once. A paired 95% t interval uses the nine differences and eight degrees of freedom. It assumes independent season differences and is approximate with so few seasons and overlapping training histories. Simulation standard errors describe the precision of the expected gain for fixed entries and a fitted model.

Recommend the joint strategy only if the average gain is positive, remains at least zero after removing the largest gain, and the new picks win at least as often as the model's lower 2.5th percentile for the count. A new pick is a game and winner chosen by at least one joint entry and neither original entry. If both new entries pick the same upset, it counts once. Count successes on each shared simulated tournament to preserve dependencies between games. Combine the season count distributions independently by convolution. For example, if the lower bound is eight successes, seven fails and eight passes. This one-sided check can flag an unusually low hit count even when a few high-value games increase the score.

The run writes `replay.md`, `seasons.csv`, `picks.csv` and `evidence.rds` under the runtime output directory in `paired_replay/<run_id>/`. A directory ending in `.partial` is unfinished.

### First-place credit in simulated pools

`R/pool_credit.R` scores simulated pools for the pool-size study ([#96](https://github.com/nicholas-camarda/mmBayes/issues/96)). The same calculation chooses the [first-place pairs](#optional-first-place-pairs) in the app. The study's pools have 10, 50 and 500 people including us, and every person enters exactly two brackets, so 20, 100 and 1,000 brackets. In each simulated tournament one unit of first-place credit is split equally among all brackets tied for the highest score, with no tiebreaker. Our credit is the number of our brackets at the top score divided by the number of brackets at that score. A strategy's value is its mean credit over simulated tournaments. Points use the project's round weights. ESPN's points are ten times larger, which changes no ranking or tie.

*How to read it.* If our two brackets and one other bracket tie for first, our credit is 2/3. If our two tie alone, it is 1, and if one of ours is alone on top it is also 1, never 2. Identical brackets entered by different people are separate entries and each takes a share. Credits across all people sum to one in every tournament, so an even share is 1/10, 1/50 or 1/500. Our credit depends on the opponents only through their top score and the number of their brackets at it, so one summary of each simulated field serves every pair compared on that field. Opponent brackets are simulated; [#92](https://github.com/nicholas-camarda/mmBayes/issues/92) found no public pool records to check them against.

### Paired pool-size simulation

`R/pool_study.R` runs the #96 comparison on simulated opponents. The historical comparison uses ESPN team-by-round shares from a frozen snapshot. The opponents and tournament outcomes are simulated. The nine-season study repeats without 2024 and 2025 because exact capture times are unknown. The 2026 field is a separate example.

- **Opponents.** Each opponent's two brackets are drawn from team-by-round pick shares, so every bracket is legal and each team is picked to win each game at its share. In each game the second bracket reuses the first bracket's random draw with probability 0.5 (the owner's choice); 0, 0.8 and 1 are checks. Reuse is a chance of sharing a draw, not the share of matching picks, because two separate draws can pick the same team. The run reports, for each setting, how often a person's two brackets name the same champion and the share of games where they pick the same team.
- **Stress settings (approved; all hypothetical).** Each changes one thing from the main setting: reuse 0, 0.8 and 1; second brackets forced to a different champion; a pool-wide common draw, where a person's draw for a game is the pool's common draw with probability 0.3 or, separately, 0.6, so each bracket keeps the shares on average but people in one pool lean toward the same teams; and two person mixes without a common draw, half public and half model-based, and half public and half upset seekers. A person's type holds for both brackets. Model-based people use the forecast's advancement probabilities, fixed before any simulated tournament. Upset seekers use shares halfway between the public shares and those from a fair coin in every game; a team that must win d games to win a game gets 0.5^d from the coin, so the average stays a coherent set of shares.
- **Same draws.** Fields for 10, 50 and 500 people are nested: the 10-person pool uses the first 9 opponents of the 500-person pool. Each opponent slot holds a different simulated person in every tournament. Every strategy and pool size is scored on the same evaluation tournaments and fields.
- **Choosing and scoring.** The proposed pair for each pool size maximizes mean first-place credit on separate selection tournaments and a separate selection field, starting from every compared pair. The search moves one pick at a time and keeps our two brackets distinct; it can stop at a local best on the full bracket. Selection and evaluation tournaments come from `simulate_study_outcomes()`, which records each matrix's seed, posterior subsample seed, row count and fingerprint. The run refuses any repeated seed across the two tournament streams and the two opponent fields (1, 1L and 1.0 count as the same seed) and any seed that is not a whole number. Distinct matrices alone do not show independence. Tournaments without a valid record, for example after editing, extending or subsetting, can still run but get no verdict, and neither do selection and evaluation that share a posterior subsample seed. Chance repeats of individual tournament outcomes are allowed.
- **Reporting.** Mean credit with its simulation standard error, the even share 1/N, mean better score, the better bracket's percentile among opponents' brackets (ties count half) and the paired difference in credit against the current app pair. The normal-approximation 95% interval is descriptive only. Season-to-season variation must be shown separately from simulation precision. These are simulations and say nothing direct about real entrants.
- **Decision (owner-approved).** Only the proposed pair against the current app pair gets a verdict; other comparisons are descriptive. In each evaluation tournament the paired difference D in fractional first-place credit lies in [-1, 1]. With a fixed number n of independent evaluation tournaments, the decision interval is the two-sided empirical Bernstein bound of Maurer and Pontil (2009, Theorem 4): the mean of D plus or minus sqrt(2 V L / n) + 14 L / (3 (n - 1)), where V is the sample variance of D and L = ln(2 / δ), with endpoints clipped to [-1, 1]. The theorem gives sqrt(2 V L / n) + 7 L / (3 (n - 1)) for values in [0, 1]; rescaling to a width of 2 doubles the second term. δ = 0.05 / 6 per tail, a Bonferroni split of 5% over the three pool sizes and both tails, so the three intervals hold together with probability at least 95% within one run. That coverage does not extend across seasons or to other comparisons, and draws are not pooled across scenarios or sizes. No optional stopping: n is set before the run. At a pool size the proposed pair is promising when the interval's lower end is above zero in the main setting and the mean difference is nonnegative in all eight stress settings. For example, four favorable results among 20,000 otherwise tied tournaments no longer pass, though a normal interval would have.
- **What can receive a verdict.** A verdict needs one unaltered `run_public_pool_study()` result. The reader checks the approved snapshot, reconstructs the app pair and ESPN scoring, and checks both tournament streams against the forecast. The run must cover 10, 50 and 500 people, every approved setting at its approved values, the approved person types (`pool_person_types()`), realized draw sharing within five standard errors of each setting, the current app pair as baseline, and recorded, separate tournament streams. Otherwise `promising` is `NA` and `blocked` gives the reason. A results table on its own, or any partial or exploratory run, is summarized without a verdict. A setting repeated for one pool size and strategy, a repeated or misspelled scenario key, and a repeated scenario name are refused.

### Effective historical seasons

The configured `history_window` is the number of most recent completed tournaments to train on, or `all` for every completed tournament strictly before the bracket year in the canonical workbooks (2020 had none). The runtime records `effective_historical_years`, `historical_years` and skipped years in the saved result bundle and the dashboard model overview.

### Optional first-place pairs

Set `config$pool$public_snapshot` to the absolute path of the reviewed ESPN snapshot before calling `run_tournament_simulation(config)`. Leave it unset for normal score generation. The snapshot covers the studied seasons through 2026. An unapproved file, missing season, unresolved opening field or incompatible pool configuration stops the requested replay. For 2027 and later, Selection Week uses live ESPN percentages that pass the checks in the [runbook](selection-week.md#pool-strategies). The historical study keeps its pinned file. The dashboard receives the chosen pairs without the source file.

With standard scoring, two best-of-set entries and champion margin 1, the builder also prepares two personal brackets for each of 10, 50 and 500 people, including you. In **Strategy**, choose a pool size and **Show pool pair**. Edited or submitted personal entries block replacement. Official entries remain separate. Return to **Best score** to generate a different number of personal brackets.

For each size the search maximizes simulated first-place credit across 4,000 tournaments, splitting ties equally among top entries. It uses the study's main opponent setting with two entries per person and 50% reuse of random draws. The search can miss a global optimum. Only the 500-person setting cleared the nine-season simulation checks. Smaller sizes are experimental. A selected pair has no guaranteed advantage in a real pool.

### Two separate pools

The best pair for one pool is also exposed to the same upset in every pool. Entering a different pair in each pool spreads that risk.

An exploratory replay ([#116](https://github.com/nicholas-camarda/mmBayes/issues/116)) covered the ten tournaments from 2016 to 2026, each with two pools of 14 brackets, two of them ours. Opponents were simulated from public pick shares. An average person would win at least one of the two pools about 27% of the time.

| Entries | Won at least one, tournaments as played | Won at least one, simulated tournaments |
|---|---|---|
| Best Score in both pools | 48% | 59% |
| Best Score in one, 10-person pair in the other | 56% | 61% |

*How to read it.* Each tournament as played counts once, so one unusual year moves the average by several points. In 2022 the Best Score pair had almost no chance in either pool and the mixed plan had 70%. In 2025 the mixed plan was worse, 48% against 68%. The simulated column assumes the forecast is right.

## Bracket Builder

The bracket page of the dashboard (`output/app/index.html`; on GitHub Pages at `https://nicholas-camarda.github.io/mmBayes/output/app/index.html`) opens with every entry filled by the model's picks. The user changes only the picks they disagree with.

![Bracket builder, 2026](figures/dashboard-bracket.png)

### Entering and comparing picks

Select **Enter on ESPN** to read the active draft alongside ESPN. Choose the entry, follow the highlighted winners by region and round, and enter both championship scores on ESPN. **Differences only** shows the games where entries pick different winners. If the opponent changes but the winner stays the same, that game stays hidden. The guide leaves saved picks unchanged.

Submit each entry on ESPN, then return to **Bracket** and select **Record submitted picks** to keep a local copy. Later edits change the draft. Use **Download draft picks** for edits and **Download submitted picks** for the original submission. The submission score uses the recorded picks. If a save warning appears, download the CSV before closing the tab. Use the same browser for results. The final release and results share a record for the official deadline, separate from the preview.

![ESPN entry guide on a phone](figures/dashboard-phone.png)

### Why the browser can recompute the bracket

Each team's chance of winning each round is computed once in R (see [Round-by-round win probabilities](#round-by-round-win-probabilities)) and shipped with the bracket structure, every possible pairing's win chance and the predicted title-game total for every possible final. These chances describe the tournament, not anyone's bracket, so they do not change when a pick changes. A bracket's expected score is therefore the same sum as in R, and the browser finds the best bracket consistent with the user's picks with the same dynamic program, restricted so that every game the user has picked keeps that winner. The tests check that the browser reproduces the pipeline's entries and expected scores.

### What happens when a pick changes

The new pick is locked, and every game that does not involve the dropped team keeps its pick. Games that did involve it refill with the best remaining choice. Two kinds of earlier picks can no longer stand and are removed with a note: a later-round pick of a team that now loses, and an earlier pick on the newly picked team's path that had someone else winning.

Worked example (2026): the Elite 8 game between Florida and Houston is a coin flip (50%). Picking Houston instead of Florida costs 0.16 expected points and changes no other pick, because Florida was not picked to win the Final Four. If the user had first picked Florida to win its semifinal, picking Houston in the Elite 8 would remove that semifinal pick and refill it with the best remaining team.

![Bracket after changing the South Elite 8 pick](figures/dashboard-after-change.png)

### The decision panel

![Decision panel for the South Elite 8 game](figures/dashboard-decision-panel.png)

For the selected game the panel shows each team's win chance, with the range covering 90% of posterior draws when it is wider than 2 points; each team's chance of winning every later round; the gap in Barthag that the model uses; and context statistics (offense, defense, tempo, wins above bubble, shooting, turnovers, rebounding) that the model does not use. Each pick button shows the change in the bracket's expected points and how many later picks would change, before the user clicks.

When the model picks a slight underdog, the panel says why: a team can be the underdog in one game and still be the better pick if it is likelier to win the later, higher-value games. In 2026 the model takes Kansas (49%) over Saint John's in the Round of 32 because Kansas is slightly likelier to win its Sweet 16 game, which is worth twice as much.

### Decisions worth a look

With no game selected, the panel lists the games in the current bracket where the most expected points depend on a close call:

$$
\text{points at stake} = \Pr(\text{both teams reach the game}) \times \text{round points} \times \min(p, 1 - p)
$$

where $p$ is one team's chance of winning the game. Worked example: a Final Four game (16 points) between two teams that each reach it with probability 0.4, with $p = 0.6$, has $0.4 \times 0.4 \times 16 \times 0.4 = 1.0$ point at stake. A First Four game is worth no points and never appears. A large value means the pick is both close and consequential; it does not mean the pick is wrong.

### Entries

Each entry is a separate bracket with its own picks, saved in the browser. **Brackets to enter** sets the number of personal brackets. The two official brackets stay separate. Older dashboards with **Add entry** use the v1.0 champion rule. **Download picks** writes the entry as a CSV with the combined championship forecast and, when available, the individual scores for the predicted winner and runner-up.

## Model Views

The second tab of the bracket page explains where the probabilities come from.

![Model views, 2026](figures/dashboard-model-views.png)

### How a rating gap becomes a win chance

The curve is the fitted probability that the stronger team wins, as a function of the gap in Barthag on the logit scale, with the band covering 90% of posterior draws. The dots are past tournament games (2008 onward, before the bracket year) grouped into ten bins with equal numbers of games; each dot is the share of games the stronger team won, plotted at the bin's average gap. Ticks along the bottom mark this year's first-round games.

How to read it: if the dots scatter around the curve, the model's probabilities are honest. Worked example: in the bin around a gap of 1.5, the curve says about 75% and the stronger team won 76% of those past games. A run of dots consistently above the curve would mean the model understates favorites; dots below would mean it overstates them. With about 110 games per bin, a single dot off by 5 to 8 points is within chance.

### Where each team is likely to go

Each cell is a team's probability of winning that round's game, for the 24 teams most likely to reach the Sweet 16. Reading across a row shows where a team's chances fall off; reading down a column compares teams in the same round. Worked example (2026): Michigan and Florida, both 1 seeds, are 98% and 99% to win their first games, but 68% and 50% to win in the Sweet 16, because Florida's likely Sweet 16 opponents are stronger.

### Where the model disagrees with seeding

For each team, the bar is the model's chance to reach the Sweet 16 minus how often teams on that seed line reached it in past tournaments, in percentage points. Blue bars are teams the model rates above their seed; red, below. Worked example (2026): Tennessee, a 6 seed, has a 47% chance against 18% for a typical 6 seed, so the committee seeded it lower than its rating suggests. Large red bars on 11 seeds usually mean play-in teams, whose chances include the play-in game.

### How hard each contender's road is

For the four likeliest champions, the left panel shows the chance of winning each round given that the team reaches it, and the right panel shows the average Barthag of the opponent it would face, weighted by how likely each opponent is. Worked example (2026): Florida is a 1 seed with only 7% title odds because its likely opponents from the Sweet 16 on are the strongest of the four, so its round-by-round chances fall fastest.

### Expected score versus the favorite-in-every-game bracket

The favorite-in-every-game bracket takes the more likely winner in each game, conditional on the earlier picks, which approximates the most probable bracket. The entries instead maximize expected pool points, which weights later rounds more. The card lists the games where the two differ; in 2026 there were three, all close calls where the entry takes a slight underdog that is likelier to win later rounds. In the ten-year backtest the two approaches averaged 86.6 and 85.6 points; ten tournaments cannot separate them from luck.

## Results View

The scheduled scoring job reads completed games for the bracket year and writes a separate **Results** view in the dated Project Vault release. It keeps the original picks and files frozen. The final report compares both delivered entries and the favorites bracket after all 63 scoring games.

![Results view for the completed 2026 tournament](figures/dashboard-results.png)

### How the entries scored

Each entry is scored with the standard pool rule: a pick earns its round's points (1, 2, 4, 8, 16, 32) when that team wins that game, for 192 points at most. The table gives points, correct picks out of the games played, and, while the tournament is under way, the maximum still possible: the points won plus every remaining pick whose team has not lost. Worked example: an entry whose champion loses in the Round of 32 can no longer earn the 32 + 16 + 16 + 8 + 4 points that pick carried in later rounds, so its maximum drops by those points at once. The automatic scorecard uses the two delivered entries. Browser entries and any recorded ESPN submissions have their own scores in the results view.

### Were this year's probabilities honest?

For each played main-bracket game, the model's chance for the favorite in the matchup that actually happened is compared with whether the favorite won. Games are grouped by that chance (50-60%, 60-70%, and so on). For each group, the bar spans the favorite wins expected if the probabilities were right, as a 90% range: the sum of the favorites' chances plus or minus 1.645 times the square root of the sum of $p(1-p)$. The dot is the number of favorites that actually won. The card also reports this year's log loss and Brier score over the same games, the measures used to choose the model in #12.

How to read it: a dot inside its bar is consistent with honest probabilities. Worked example: 14 games at 50-60% with chances averaging 0.55 lead the model to expect about 7.7 favorite wins, with a range of roughly 4.6 to 10.8; 7 wins falls inside the bar. One tournament has few games per group, and with five groups, one dot outside its bar happens often by chance. A pattern across several tournaments is what would show miscalibration; the rolling backtest on the [diagnostics page](#diagnostics-page) holds that evidence.

### The bracket as played

The bracket shows the actual games with the model's chance for each matchup that happened. The winner is bold, green where the active entry picked it and red where it did not. Unplayed games are grey and show a projected winner: the entry's pick if that team is still in the game, otherwise the model's favorite.

## Diagnostics Page

The second page (`technical.html`) holds the evidence behind the winner model. It has three parts.

![Model diagnostics and rolling backtest](figures/dashboard-diagnostics.png)

### Which winner model

This table comes from the latest complete run of `scripts/evaluate_model_selection.R`, read from `runtime/output/model_selection/` together with the run record (`run_info.json`: date, commit, whether the working tree was clean, holdout years) that the script writes when both stages finish. The page shows that record under the table. Without a recorded run it says how to produce one. Each model is refit for every holdout tournament on earlier seasons only and scored on that tournament's main-bracket games. The rows are the three Bayesian candidates (the production Barthag-only Stan GLM, a Stan GLM on twelve rating features with round interactions, and BART on the same features) and two simple baselines (seed difference only, and log5 on Barthag with no fitting).

How to read it: compare log loss first, then the last column, which averages the per-tournament difference from the best model with its standard error. Worked example: a candidate that is +0.005 (SE 0.0035) and worse in 7 of 10 tournaments is slightly worse in most years, but the gap is under two standard errors, so ten tournaments cannot separate it from the best model; the simpler model is kept. A calibration slope below 1 means the model's probabilities are too extreme (favorites win less often than predicted); above 1, too timid.

### Are the probabilities honest?

All held-out games from the production model's rolling backtest are grouped into ten bins by the predicted chance for team A. Each dot is the share of games team A won, plotted at the bin's average predicted chance. Each bar spans the range where that share would fall 9 times in 10 if the predictions were exact: the average predicted chance $p$ plus or minus $1.645\sqrt{p(1-p)/n}$ for a bin of $n$ games. The table under the chart lists the same bins.

How to read it: dots inside their bars, scattered on both sides of the diagonal, are consistent with honest probabilities. Worked example: a bin of 110 games predicted at 35% has a bar from about 28% to 42%; an observed 37% is inside it. Dots that sit below the diagonal at high chances and above it at low chances, outside their bars, would mean the model is overconfident.

### Backtest by tournament and by round

The rolling backtest refits the production model for each past tournament on earlier seasons only and scores every game of that tournament, including the First Four, plus the bracket the model would have filled in (192 points at most). The first table has one row per tournament and the mean; the second pools the same games by round. These averages differ from the model comparison above, which uses the 2016 onward holdouts and main-bracket games only.

How to read it: look at the spread across years as much as the mean. One tournament's bracket score moves by about 20 points from luck alone, so a single bad year is not evidence that the model got worse.

## Mean Picked-Game Probability

For an entry, each picked game contributes the model's chance that the picked team wins that game:

$$
q_j =
\begin{cases}
\Pr(\text{team A wins}) & \text{if the picked winner is team A} \\
1 - \Pr(\text{team A wins}) & \text{if the picked winner is team B}
\end{cases}
$$

`bracket_candidates.txt` reports the mean of $q_j$ over an entry's picks. It describes how often and how strongly the entry backs favorites, not how many points it will score: an entry that takes a slight underdog likelier to win later rounds can have a lower mean and a higher expected score. Worked example: an entry whose 63 picks average 0.74 picks a team the model gives about a 74% chance in a typical game.

## Decision Sheet Logic

The decision sheet is built by `build_decision_sheet()` and `augment_matchup_decisions()` and written as `bracket_decision_sheet.csv`, one row per game of the entries. The dashboard does not use its review ranking: the bracket builder ranks games by expected points at stake (see [Decisions worth a look](#decisions-worth-a-look)).

### Favorite-side re-expression

The candidate CSV files report the team-A view:

- `win_prob_A`
- `ci_lower`
- `ci_upper`

The decision sheet converts each matchup into the favored-side view:

$$
\text{winProbFavorite} = \max(p_A, 1 - p_A)
$$

$$
\text{winProbUnderdog} = 1 - \text{winProbFavorite}
$$

If team A is favored:

- favorite-side interval is `[ci_lower, ci_upper]`

If team B is favored:

- favorite-side interval is `[1 - ci_upper,\ 1 - ci_lower]`

This is why the decision sheet reads more naturally than the raw candidate CSV when the favored team happens to be listed as team B.

### Confidence tiers

`classify_confidence_tier()` uses these rules:

- `Volatile` if `interval_width > 0.35`
- `Lock` if `favorite_prob >= 0.80` and `ci_lower >= 0.60`
- `Lean` if `favorite_prob >= 0.65` and `interval_width <= 0.30`
- otherwise `Toss-up`

These are heuristic review categories, not a separate statistical model.

### Decision score

Round weights are:

- `Round of 64 = 1`
- `Round of 32 = 2`
- `Sweet 16 = 4`
- `Elite 8 = 8`
- `Final Four = 16`
- `Championship = 32`

with `First Four = 0`.

The decision score is:

$$
\begin{aligned}
\text{decisionScore}
&= \text{roundWeight} \cdot \left(\text{winProbUnderdog} + \text{intervalWidth}\right)
\end{aligned}
$$

This is a review-priority heuristic. It intentionally pushes late-round uncertain games higher on the review list.

### Upset leverage

The upset leverage score is:

$$
\begin{aligned}
\text{upsetLeverage}
&= \text{roundWeight} \cdot \text{winProbUnderdog} \cdot \left(1 + \text{intervalWidth}\right)
\end{aligned}
$$

This is meant to answer:

"If I am going to take a calculated upset, where is it most worth considering under standard bracket scoring?"

## Output Files and What They Mean

### Entry files

Each runtime output file `bracket_candidate_{id}.csv` holds one pool entry, one row per game, with:

- the teams in that realized path
- posterior team-A win probability
- posterior interval for team A
- posterior standard deviation
- chosen winner
- upset flag

Release publishing discovers these entry CSVs dynamically from the runtime output directory, so the release bundle stays aligned with the entry files the run produced.

### Decision sheet

The configured runtime output file `bracket_decision_sheet.csv` re-expresses the same matchups in a review-friendly format:

- favored side
- underdog side
- favorite probability
- favorite-side credible interval
- confidence tier
- decision score
- upset leverage
- whether entry 2 differs from entry 1 in that slot

### Human-readable summary

The runtime output file `bracket_candidates.txt` summarizes each entry:

- champion
- Final Four
- expected score and how far it is below the best bracket
- mean picked-game probability
- championship matchup and recommended tiebreaker, with its 80% interval

## Practical Reading Guide

### What a posterior mean probability means

If a game is listed as `0.72`, the model is not saying the result is guaranteed. It is saying that under the posterior distribution, after learning from historical tournament games and the current predictor values, team A is expected to win about `72%` of the time in repeated hypothetical plays of that matchup.

### What a credible interval means here

The interval in these exports is a posterior interval for the win probability itself. It is not a confidence interval from repeated-sampling theory.

In plain English:

"Given this model, these priors, and these data, this is the posterior range of plausible values for the game win probability."

### What wide intervals usually mean

Wide intervals usually happen when:

- the teams are close on the active predictors
- the model signal is mixed across predictors
- the amount of historical information supporting that kind of matchup is limited
- the round context shifts the game into a more uncertain part of the bracket

## Known Modeling Boundaries

The current system does not do all possible things:

- it is not hierarchical by team, conference, or season
- it does not explicitly model dependence across games beyond bracket path conditioning
- it does not optimize against a specific pool's opponent behavior
- it does not use injuries or late-breaking news; market prices were tested and added nothing measurable (#25)
- it does not fit a joint winner-plus-score model

What it does do is keep the end-to-end chain auditable:

- identifiable scrape source
- explicit data normalization
- explicit feature construction
- explicit priors
- explicit posterior summaries
- explicit bracket-selection heuristics

## Model Comparison and Verification

Model changes are judged forward in time: for each holdout tournament, every candidate is refit on earlier seasons only and scored on that tournament's main-bracket games.

- `Rscript scripts/evaluate_model_selection.R` compares winner models. Stage 1 compares training windows and recency weighting for seed-only and Barthag-only logistic fits and the fixed log5 baseline; stage 2 compares the Bayesian candidates (Barthag-only Stan, full-feature Stan, BART). Outputs go to `runtime/output/model_selection/`, including paired per-year differences and the 2021-2026 subset; a complete run also writes `run_info.json`, and the [diagnostics page](#diagnostics-page) shows that run.
- `Rscript scripts/explore_new_features.R` tests single added features against the Barthag-only model.
- `Rscript scripts/evaluate_ratings_variants.R` tests changes to the team ratings (#24), one at a time, each against the current ratings. For every variant it recomputes all seasons' ratings through Selection Sunday, joins them to the tournament rosters and scores the Barthag-only model forward in time on the same holdouts as the model comparison. The prespecified values were: a recency half-life of 30 or 60 days (a game that many days before Selection Sunday counts half as much); a cap of 20 or 30 points per 100 possessions on a single game's margin, applied symmetrically around the game's average efficiency; and a preseason prior from last season's ratings regressed 40% toward the mean, added as pseudo-games against an average opponent and weighted as 3 or 6 games, so it fades as real games accumulate. A change would be adopted only if it beat the current ratings by more than two standard errors of the paired per-year difference. Overtime is not adjusted: efficiencies are per possession, so overtime affects only tempo, which the winner model does not use. None of the 2026 variants met the rule, so the ratings are unchanged; issue #24 records the numbers. Outputs go to `runtime/output/ratings_variants/` with a run record.
- `Rscript scripts/evaluate_betting_lines.R` tests betting lines as an input (#25). It matches three free line sources in the Project Vault (`data/raw/odds/`, with checksums) to every tournament game by final score and team names: the Sportsbook Reviews Online archive (2008-2022, opening and closing), ESPN's odds responses (2013 onward; the median over sportsbooks, with projection services such as numberfire excluded) and zachmayer/point_spreads (2011-2024, closing). Spreads are taken from team A's view; the archive is used first, then ESPN, then the GitHub set, and sources that disagree by more than 3 points are flagged. ESPN's 2013 lines usually come from one book and sometimes point the wrong way, which is why the archive comes first. The test gives each team half the logit gap between the market's and the Barthag-only chance in its first game, so a team the market rates above its rating carries that into later rounds, and fits P(A wins) = logistic(b1 × Barthag gap + b2 × (adjustment of A − adjustment of B)) forward in time, with the spread converted to a probability by a slope fit on training seasons. It reports paired held-out log loss against Barthag only on main-bracket games, first-round and later rounds separately, the market alone on first-round games, and a repeat with opening lines on the seasons where every first game has one. A team whose first game was not played (a no-contest) carries no adjustment. Outputs go to `runtime/output/betting_lines/` with a run record. The 2026 evaluation found no gain, so the production model does not use lines; issue #25 records the numbers.
- `Rscript scripts/backtest_pool_entries.R` scores the pool entries against actual results.

How to read them: prefer the model with the lower mean held-out log loss, look at the paired per-year differences and their standard error rather than the means alone, and take the simpler model when candidates are within noise. Bracket scores vary by about 20 points per tournament from luck, so they cannot separate similar models over ten tournaments.

## Quick Glossary

- `probability`: chance on the `0` to `1` scale
- `odds`: `p / (1 - p)`
- `log-odds`: `log(p / (1 - p))`
- `logit`: another name for log-odds
- `posterior`: the distribution after combining priors with data
- `credible interval`: an interval summarizing posterior uncertainty
- `posterior_epred`: posterior draws of expected outcome probabilities
- `posterior_predict`: posterior predictive draws of realized outcomes

## Best Current Reading Order

If you are trying to understand a run from raw data to final outputs, read in this order:

1. Source Data
2. Data Standardization and Validation
3. Matchup Feature Engineering
4. Winner Model
5. Posterior Prediction for Winners
6. Bracket Simulation
7. Pool Entries
8. Bracket Builder
9. Model Views
10. Results View
11. Diagnostics Page
12. Decision Sheet Logic
