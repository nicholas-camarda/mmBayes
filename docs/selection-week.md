# 2027 Selection Week runbook

## Install the Mac jobs

Build the frontend and configure the workbooks from the main checkout using the [setup instructions](../README.md#run-with-tournament-data). Install both jobs from that checkout. If you use a separate configuration file, set `MMBAYES_CONFIG` to its absolute path for each command.

```sh
Rscript scripts/install_selection_week.R --year=2027
Rscript scripts/install_selection_week.R --year=2027 --results
```

After updating the scheduled checkout, rebuild there with `(cd frontend && npm ci && npm run build)` before the next forecast. The job copies the prebuilt dashboard. A missing or mismatched entry-set build stamp stops joint delivery. If you use a separate configuration, check `pool.selection`. An explicit `expected_score` retains v1.0. Use `best_of_set` for joint selection and keep `pool.entries` at 2 for the official pair.

## Forecast and entry

The 2027 forecast job runs every ten minutes from March 7 through March 19 while the Mac is awake, online, and logged in. It prepares the historical fits, builds a preview from the official 76-team field, then waits for the twelve Opening Round results and a verified ESPN entry deadline. It sends a local notification when the final bracket is ready or the deadline is at risk.

The status is saved at `runtime/selection-week/2027/status.json`. When it says `ready`, open `deliverables/app/index.html` in the dated Project Vault release. It has two official 63-pick entries. **Brackets to enter** sets the personal count separately. Select **Enter on ESPN** and copy each entry and both finalist scores into ESPN by hand. Use **Differences only** to compare winners across entries. After submitting on ESPN, return to **Bracket**, select **Record submitted picks** and download the CSV for each entry.

The ready status also links to `annual_tuning.md`. It explains which strategy was tested on past tournaments, which settings the delivered entries use, and which picks the alternative would change. The comparison CSV and calibration evidence are in the same release.

## Pool strategies

The same job adds the 10-, 50- and 500-person strategies in a separate step after the official work. It cannot delay or change the official brackets.

1. Once the field and deadline are known, it reads ESPN's public pick percentages about once an hour. It keeps a copy only if all six rounds are complete, every game adds up, the rounds agree within a tenth of a point, the regions, seeds and team names match the official field and the lock time matches. The last good copy stays in use if ESPN later fails.
2. After the official brackets are `ready`, it builds the pool pairs from that copy and saves them in the dated release's `pool/app/` folder. It tries again every ten minutes until entries lock. A delivered pool version is final.
3. It writes `picks.html` in the dated release folder. This plain page opens on a phone and lists every pick and championship score, starting with the official brackets.

Progress is in `runtime/selection-week/2027/pool-status.json`. `collecting` means good percentages are saved, `ready` means the pool version is delivered, and `missed` means entries locked first. `no_picks` and `needs_attention` give the reason. A notification appears when the pool version is ready, if it fails after the official brackets are ready, or within two hours of lock.

**In two separate pools,** enter the two Best Score brackets in one and the two 10-person brackets in the other. Different pairs keep one upset from ending both. [The evidence is exploratory.](methods-and-interpretation.md#two-separate-pools)

The Mac must be awake, online and logged in. Entries on ESPN stay manual. The 10- and 50-person strategies are experimental, and the percentages describe ESPN's public brackets, not your pool.

## Results

The 2027 results job checks for completed games every 30 minutes from March 18 through April 15, and stops refreshing once the final report is complete. The `results-status.json` file beside the Selection Week status links to the updated results view and, once all 63 scoring games are complete, the final report. Both are in the dated Vault release's `results/` folder. The original deliverables keep the picks and scoring rules used before the entry deadline.

## Manual runs and public snapshots

To run the same scheduled command on demand or from a different host scheduler, use:

```sh
Rscript scripts/run_selection_week.R --year=2027
Rscript scripts/run_season_results.R --year=2027
```

For a manual data check, `Rscript scripts/update_data.R` reads the official NCAA field, downloads ESPN box scores, and rebuilds ratings through Selection Sunday. The forecast reads the semifinal pairings directly from the NCAA release. For optional public publication, run `Rscript scripts/publish_github_pages.R` after reviewing the results and commit the updated `output/app/` snapshot.
