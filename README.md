# mmBayes

Bayesian NCAA men's tournament predictions and a bracket builder for small office pools.

mmBayes rates every team from game results through Selection Sunday, turns the rating gap between two teams into a win probability with a Bayesian logistic model, and fills in the bracket with the highest expected pool score. For example, in 2026 it opened with Duke as champion at 95.5 expected points (of 192), and a second entry with Michigan for a second pool. You can click any game, see the evidence, change the pick, and the rest of the bracket refills around your choice.

**[Open the 2026 bracket builder](https://nicholas-camarda.github.io/mmBayes/output/app/index.html)** · [Model diagnostics](https://nicholas-camarda.github.io/mmBayes/output/app/technical.html)

![Bracket builder with the 2026 field](docs/figures/dashboard-bracket.png)

## Using the app

- **Open it** from the link above (GitHub Pages serves the latest committed run), or open `output/app/index.html` in a browser from a clone. It needs no server or login and works offline.
- **The bracket starts filled** with the model's picks. Bold is the pick; a percentage is that team's chance to win the game; an amber dot marks a close call (45–55%).
- **Click a game** to see both teams' win chances with their uncertainty, each team's chances in later rounds, the rating gap the model uses, and context statistics. Each pick button shows what choosing it does to the bracket's expected points before you click.
- **Change a pick** and only the games that depended on it refill with the best remaining choices; your changes are marked in purple. If a change makes an earlier pick of yours impossible, a note says which one was replaced. Undo and Reset are in the header.
- **Add entry** creates another bracket whose champion no other entry uses, for another pool. Entries and changes are saved in your browser.
- **Download picks** writes the current entry as a CSV. When the app has individual championship scores, it includes both finalists and their scores for ESPN.
- **How the model sees it** shows the rating-to-probability curve against past tournaments, each team's chance of reaching each round, where the model disagrees with seeding, how hard each contender's road is, and how the entries differ from picking the favorite in every game.
- **Results** appears once games are played: each entry's points, correct picks and maximum still possible, whether this year's probabilities held up against the outcomes, and the bracket as played, marked against your picks.
- **Diagnostics** (second page) holds the evidence behind the model: the comparison with other winner models, calibration of past predictions, and the backtest by tournament and by round.

| Evidence for a game | After changing a pick | On a phone |
|---|---|---|
| ![Decision panel](docs/figures/dashboard-decision-panel.png) | ![Bracket after a change](docs/figures/dashboard-after-change.png) | ![Phone layout](docs/figures/dashboard-phone.png) |

![Model views](docs/figures/dashboard-model-views.png)

| Results after the tournament | Diagnostics page |
|---|---|
| ![Results view, 2026](docs/figures/dashboard-results.png) | ![Diagnostics page](docs/figures/dashboard-diagnostics.png) |

## How it works

1. **Ratings through Selection Sunday.** Offense, defense, tempo, Barthag and wins above bubble are rebuilt from ESPN box scores of games played on or before Selection Sunday, so no tournament game leaks into a team's rating.
2. **One game, one row.** Each eligible game from completed prior tournaments since 2008 is one training row with a fixed, arbitrary side first; predictions are made symmetric, so swapping the teams gives the complementary probability.
3. **Winner model.** A Bayesian logistic regression on the Barthag gap alone. It beat a full twelve-feature model, BART and seed-only baselines on held-out log loss over ten past tournaments.
4. **Pool entries.** Each team's chance of winning each round is computed exactly from the posterior draws. A bracket's expected score is the sum of round points times the picked team's chance of winning that round; a dynamic program finds the best bracket for each champion. Entry 1 takes the best champion (a less common seed breaks near-ties); each later entry takes the best bracket with a different champion.
5. **Tiebreaker.** A separate Bayesian model predicts the championship game's total points. The app splits the total into two finalist scores using the historical median championship margin.

The [methods guide](docs/methods-and-interpretation.md) has the details, the evidence for each choice, and how to read every chart.

## Requirements and first run

R with the packages in `DESCRIPTION` (including `rstanarm`, `dplyr`, `logger` and `withr`), and Node.js (CI uses version 24) to build the dashboard.

```sh
git clone https://github.com/nicholas-camarda/mmBayes.git
cd mmBayes
Rscript -e 'install.packages("pak"); pak::local_install_deps(dependencies = TRUE)'
```

```sh
cd frontend && npm ci && npm run build && cd ..
```

The full run needs the pre-tournament ratings and tournament results workbooks. If you have those inputs, copy `config.yml` outside the repository, set `data.team_features_path`, `data.game_results_path`, and the runtime paths for your machine, and point the command at that copy:

```sh
MMBAYES_CONFIG=/absolute/path/to/mmbayes.yml Rscript scripts/run_simulation.R
```

For a checkout without the canonical workbooks, verify the pipeline on the committed synthetic fixtures with `Rscript tests/testthat.R`. The dashboard build uses the Node version specified in CI. The generated bracket app is in the `app/` folder of the configured output directory (default `runtime/output/app/`).


## Selection Sunday runbook

On macOS, install the seasonal schedule from the main checkout after building the frontend and configuring the workbooks.

```sh
Rscript scripts/install_selection_week.R --year=2027
Rscript scripts/install_selection_week.R --year=2027 --results
```

The 2027 forecast job runs every ten minutes from March 7 through March 19 while the Mac is awake, online, and logged in. It prepares the historical fits, builds a preview from the official 76-team field, then waits for the twelve Opening Round results and a verified ESPN entry deadline. It sends a local notification when the final bracket is ready or the deadline is at risk.

The status is saved at `runtime/selection-week/2027/status.json`. When it says `ready`, open `deliverables/app/index.html` in the dated Project Vault release. It has two 63-pick entries. Copy the picks and the displayed championship score for each finalist into ESPN by hand.

The ready status also links to `annual_tuning.md`. It explains which strategy was tested on past tournaments, which settings the delivered entries use, and which picks the alternative would change. The comparison CSV and calibration evidence are in the same release.

The 2027 results job checks for completed games every 30 minutes from March 18 through April 15, and stops refreshing once the final report is complete. The `results-status.json` file beside the Selection Week status links to the updated results view and, once all 63 scoring games are complete, the final report. Both are in the dated Vault release's `results/` folder. The original deliverables keep the picks and scoring rules used before the entry deadline.

To run the same scheduled command on demand or from a different host scheduler, use:

```sh
Rscript scripts/run_selection_week.R --year=2027
Rscript scripts/run_season_results.R --year=2027
```

For a manual data check, `Rscript scripts/update_data.R` reads the official NCAA field, downloads ESPN box scores, and rebuilds ratings through Selection Sunday. The forecast reads the semifinal pairings directly from the NCAA release. For optional public publication, run `Rscript scripts/publish_github_pages.R` after reviewing the results and commit the updated `output/app/` snapshot.

## Commands

| Command | Purpose |
|---|---|
| `Rscript scripts/update_data.R` | Refresh ratings, the tournament field and results |
| `Rscript scripts/run_simulation.R` | Full pipeline: fit, backtest, choose entries, and write the runtime app |
| `Rscript scripts/regenerate_and_sync_dashboards.R` | Rebuild the app and sync the Pages snapshot from the saved run |
| `Rscript scripts/run_bracket_candidates.R` | Refit and choose entries without the full backtest |
| `Rscript scripts/evaluate_model_selection.R` | Forward-in-time comparison of winner models (shown on the diagnostics page) |
| `Rscript scripts/evaluate_betting_lines.R` | Test historical betting lines against Barthag (#25) |
| `Rscript scripts/evaluate_ratings_variants.R` | Test ratings changes against the current ratings (#24) |
| `Rscript scripts/backtest_pool_entries.R --year=2027` | Rebuild the historical part of the annual tuning report |
| `Rscript scripts/publish_release.R` | Copy deliverables to a dated release folder |

Outputs in `runtime/output/` include `bracket_candidate_{id}.csv` (one per entry), `bracket_decision_sheet.csv`, the championship tiebreaker summaries, and the evaluation folders `model_selection/`, `pool_entries_backtest/`, `betting_lines/` and `ratings_variants/`. The model-selection, betting-line and ratings evaluations each write a `run_info.json` recording when and from which commit they ran.

## Limits

The model sees only team-strength ratings through Selection Sunday: injuries, suspensions and late news are not in it. Betting lines added nothing measurable in a ten-tournament test. Expected ESPN points guide the picks, and the annual comparison measures realized points and correct picks across tournaments. [Betting-line evaluation](https://github.com/nicholas-camarda/mmBayes/issues/25)

## Development

The installed R package exposes the documented forecast, data refresh, scoring and model functions. Open the package index with `library(help = "mmBayes")` and start with `help("run_tournament_simulation", package = "mmBayes")`.

```sh
Rscript tests/testthat.R
```

```sh
cd frontend && npm test && npm run lint && npm run typecheck
```

```sh
npm test
```

The R and frontend suites run on synthetic fixtures in GitHub Actions. The last command runs the Playwright interaction tests. The source package includes a separate test of the installed R interface. See the [frontend architecture note](docs/dashboard-frontend-architecture.md) and [runtime roots](docs/runtime-roots.md).

## License

[MIT license](LICENSE.md). Report problems in [GitHub Issues](https://github.com/nicholas-camarda/mmBayes/issues).
