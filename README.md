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
- **Download picks** writes the current entry as a CSV, with the recommended championship tiebreaker.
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
2. **One game, one row.** Each past tournament game (2008–2025, no 2020) is one training row with a fixed, arbitrary side first; predictions are made symmetric, so swapping the teams gives the complementary probability.
3. **Winner model.** A Bayesian logistic regression on the Barthag gap alone. It beat a full twelve-feature model, BART and seed-only baselines on held-out log loss over ten past tournaments.
4. **Pool entries.** Each team's chance of winning each round is computed exactly from the posterior draws. A bracket's expected score is the sum of round points times the picked team's chance of winning that round; a dynamic program finds the best bracket for each champion. Entry 1 takes the best champion (a less common seed breaks near-ties); each later entry takes the best bracket with a different champion.
5. **Tiebreaker.** A separate Bayesian model predicts the championship game's total points.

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

Check each pool’s deadline before you enter. In 2027 the field has 76 teams, with twelve Opening Round games on March 16 and 17 feeding the 64-team scoring bracket. A replay of steps 3 and 4 for 2026 took under 2 minutes once the ESPN files were downloaded.

1. **Before Selection Sunday.** Confirm the year's date is in `selection_sunday_dates()` in `R/data_refresh.R` (2027: March 14).
2. **When the bracket is announced.** Add and commit the year’s Final Four semifinal pairing in `final_four_pairings()` in `R/simulation_functions.R`. Use the region matchups on the official NCAA bracket.
3. **Once Sports-Reference posts the bracket** (`https://www.sports-reference.com/cbb/postseason/men/{year}-ncaa.html`), refresh the data. This downloads the season's ESPN box scores, rebuilds ratings through Selection Sunday and reads the field:

    ```sh
    Rscript scripts/update_data.R
    ```

    The refresh stops if the field does not have the year's size (76 from 2027) or a rating is missing.
4. **Run the pipeline** and open the app:

    ```sh
    Rscript scripts/run_simulation.R
    ```

    Confirm the reported bracket year matches the official field before using the outputs.

5. **After the Opening Round**, rerun steps 3 and 4 and verify that all twelve slots have winners. Run `Rscript scripts/publish_release.R` to save the checked release in the Project Vault.
6. **Publish to GitHub Pages.** Run `Rscript scripts/publish_github_pages.R`, then review and commit the updated `output/app/` snapshot to `master`.
7. **Submit and record.** Enter the brackets and select **Record submitted picks**. Download each entry’s CSV and save it in the dated release folder in the Project Vault.

During the tournament, `Rscript scripts/update_data.R` adds completed games from the ESPN scoreboard; each game keeps its bracket slot however the feed is ordered.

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
| `Rscript scripts/backtest_pool_entries.R` | Score past entries against actual results |
| `Rscript scripts/publish_release.R` | Copy deliverables to a dated release folder |

Outputs in `runtime/output/` include `bracket_candidate_{id}.csv` (one per entry), `bracket_decision_sheet.csv`, the championship tiebreaker summaries, and the evaluation folders `model_selection/`, `pool_entries_backtest/`, `betting_lines/` and `ratings_variants/`. The model-selection, betting-line and ratings evaluations each write a `run_info.json` recording when and from which commit they ran.

## Limits

The model sees only team-strength ratings through Selection Sunday: injuries, suspensions and late news are not in it. Betting lines, which would carry some of that, added nothing measurable in a ten-tournament test ([#25](https://github.com/nicholas-camarda/mmBayes/issues/25)). Expected score is the right target for small pools; for large pools where only first place pays, the target would be the chance of winning the pool, which is not modeled. One tournament's bracket score varies by about 20 points from luck alone, so a single year says little about the method.

## Development

```sh
Rscript tests/testthat.R
```

```sh
cd frontend && npm test && npm run lint && npm run typecheck
```

```sh
npm test
```

The R and frontend suites run on synthetic fixtures in GitHub Actions; the last command runs the Playwright interaction tests. See the [frontend architecture note](docs/dashboard-frontend-architecture.md) and [runtime roots](docs/runtime-roots.md).

## License

MIT. Questions and issues: [GitHub issues](https://github.com/nicholas-camarda/mmBayes/issues).
