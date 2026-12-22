# Team rating experiment (#94)

Run from the repository root with the package development dependencies, canonical workbooks and cached ESPN team boxes and schedules. Each replay seed needs a fresh output directory. The scripts write only to the configured runtime validation folder.

```sh
Rscript scripts/rating94/input.R
Rscript scripts/rating94/run.R 9402
Rscript scripts/rating94/report.R 9402
```

## Question and design

Does allowing team strengths to vary improve pre-tournament probabilities and the realized better of two entries? The first eight tournaments (2008 through 2015) initialize training. Each later forecast uses only earlier completed tournaments for the winner model. Evaluate 2016 through 2019 and 2021 through 2025 with equal tournament weight. Keep the previously inspected 2026 season separate. Rebuild regular-season ratings through Selection Sunday, verify against the workbook, then condition bracket slots on verified opening winners. Exclude the unplayed 2021 game from evaluation after selection.

## Ratings

Use both scores from each eligible game once. Let efficiency equal points per 100 possessions. Model the average efficiency as a baseline plus the two teams' style effects and the half-difference as their strength difference plus signed home advantage. Independent Gaussian errors in these two equations allow correlated scores within a game. Weight each by possessions divided by that season's average possessions. Ignore games outside the existing 40 to 110 possession bounds.

Within each equation the baseline or home term has a flat prior. The residual variance has inverse-scale prior density proportional to its reciprocal. Team effects have independent zero-centered normal priors conditional on that variance with half the residual standard deviation, a working regularization assumption equivalent to four average game weights. Draw the variance and regression coefficients from their conjugate posterior. Center team effects, preserving fitted means. At an average neutral opponent, adjusted offense and defense equal average efficiency plus and minus strength. Use 11.5 times the log of their ratio. The schedule connects opponents through the design matrix. Reject disconnected schedules. Conference labels describe schedule links only. A common shift for two teams cancels in their strength difference but matters against another conference. Uneven coverage and historical conference metadata limit interpretation.

## Four comparisons

- Fixed uses archived ratings.
- Mean uses posterior mean logit ratings to isolate the effect of changing the point estimate.
- Independent randomly permutes each team's samples separately.
- Joint keeps each draw intact across teams and rounds.

Use a zero-intercept logistic model with a normal slope prior of standard deviation 1.5 on the root-mean-square scaled rating gap. Use posterior mean gaps for the training scale. Integrate the product of played main-bracket win probabilities over the season's shared draws before multiplying across seasons. Evaluate the slope on a grid from -0.2 to 3.2 by 0.02 and check endpoint masses. Even the fixed arm uses this numerical fit, so it is a controlled benchmark rather than a byte reproduction of the Stan run. Each tournament gets one slope and one set of ratings. Fresh game randomness enters only in simulating outcomes. Compute advancement probabilities by summing over possible opponents within each draw. Use 4,000 shared tournaments per arm and the existing two-entry search with identical random seeds across arms. Simulation noise can change discrete picks.

## Interpretation

Average squared error over eligible teams within each round, then equally over six rounds. Lower is better. Check played-game log loss, observed advancement frequencies by probability band, and realized higher score under 1/2/4/8/16/32 scoring. A change of -0.001 in Brier score means average squared error fell by one thousandth. Report paired seasonal means and approximate 95% t intervals. Nine seasons give limited precision, rolling fits share training data, and multiple comparisons are exploratory. These intervals concern historical variation across tournaments. The example matchup intervals describe posterior uncertainty in a conditional win probability. No promotion or first-place inference is automated.

## Sensitivity and promotion checks

Use a fresh run name in place of sensitivity01 for another run. Install Rcpp and a C++ toolchain for the research scripts. The original run-9403 history is the 4,000-draw comparator for the last command. Use the corresponding original run name if reproducing with a different seed.

```sh
Rscript scripts/rating94/sensitivity.R sensitivity01
Rscript scripts/rating94/select.R sensitivity01
Rscript scripts/rating94/check_inputs.R sensitivity01
Rscript scripts/rating94/summarize.R sensitivity01 run-9403
```

The team effects have prior precision equivalent to 1, 4 or 16 games at average possession count. Larger values shrink ratings more toward the field. Vary that weight in the joint model while keeping the original four comparisons at weight 4. Use 40,000 draws for integration and advancement. The slope grid extends to 5 for stronger shrinkage. Compare the expected slope with the original fit. At each rolling slope mode, record the effective sample size for each training season by dividing squared total likelihood weight by the sum of squared weights. Low values signal that a few strength draws dominate. This diagnostic alone cannot establish convergence.

Each search resamples 4,000 whole tournament strength vectors and uses fresh outcome uniforms. Use paired seeds within each tournament across models. Check the integer move calculation against the original R search for the first seed in all 2016 arms and the 2021 joint arm. Average 20 searches before pairing seasons. The primary test requires a lower round-balanced Brier score with a paired 95% interval excluding zero and no evidence of worse game forecasts. Inspect game log loss and calibration before any promotion. The previously inspected seasons provide retrospective evidence. A future untouched season offers a stronger test.

Check raw keys before deduplication and compare cached file hashes. The upstream field screen requires at least 15 games at cutoff. Unknown conference labels affect schedule summaries. Compare the observed spread of margins, home advantage, extreme margins and total score dispersion with 200 replicated schedules per year at the original prior weight. Replicate paired scores conditional on the observed possession counts, matchups and venues. These checks can reveal mismatches in the Gaussian assumptions but cannot verify the coverage of the latent matchup interval.

The approach draws on [Lopez and Matthews on possession-based NCAA prediction](https://doi.org/10.1515/jqas-2014-0058), [Gneiting and Raftery on proper scoring rules](https://doi.org/10.1198/016214506000001437) and [Stan's predictive checks](https://mc-stan.org/docs/stan-users-guide/ppcs.html). The specific prior weights and promotion rule are project decisions.

## Data coverage audit

Use Python 3.10 or newer. Stage the four men's CSVs named in coverage.sha256 in directories named for the corresponding Git commits under a private input root. The sources are public mirrors of the same competition data. The [complete copy](https://github.com/LegUpPicks/MARCH_MADNESS_2026/tree/ce1c4fa360d16d8e914498451b98cdd2082613f9/data_2026) supplies the candidate. The [earlier copy](https://github.com/alexmueller07/MarchMadness2026-Agent/tree/6471d601d5c7ab261bb32a8634361db6a14a2e87/march_madness/data/raw/kaggle) checks overlap. Neither proves that corrected statistics were available at bracket lock. Keep raw files and derived game rows local.

```sh
python3 -B scripts/rating94/test_coverage.py
python3 scripts/rating94/coverage.py "$INPUT_ROOT" "$ESPN_RAW_DIR" "$NEW_AUDIT_DIR"
Rscript scripts/rating94/plot_coverage.R "$NEW_AUDIT_DIR"
```

The R check requires the original season caches. Compare the same 18 seasons and verify day 132 against Selection Sunday. Infer a separate one-to-one mapping each year using dates with a unique final score pairing in the schedule. Require three supporting games, 75% agreement and three exact schedule results after mapping both teams. Keep competing votes in mapping.csv. Compare games on team IDs, winner and score within one day to accommodate calendar differences. For consecutive identical results, require exact dates. Reject reuse. A missing nearby match can reflect a date or identity error. Games outside the comparison have at least one participant absent from that season's detailed-results field. Archive membership is a proxy for official division status.

Recompute possessions from attempts, offensive rebounds and turnovers using the same 0.475 free throw weight. Keep overtime and source disagreement flags in games.csv. The common 40 to 110 screen is applied only in the eligible count. The unmatched existing boxes are in unpaired.csv. The audit does not pool sources or alter the production workbook.

## Fixed-rating archive comparison

Run after the coverage and sensitivity steps with the same season caches. Supply the coverage folder name, verified fixed benchmark folder name and a new run name.

```sh
Rscript scripts/rating94/archive_replay.R audit07 sensitivity01 archive01
Rscript scripts/rating94/archive_report.R archive01
```

The archive supplies both sides of each game, using winner-relative home signs and identical possession weights for the two teams. Fit the existing adjusted efficiencies on games within the original possession bounds. Use the same tournament field and train a separate logistic slope on earlier tournaments for each source. Verify the recomputed ESPN predictors against all stored draws before reusing the fixed search results. Compare the same played slots, scoring rules and optimizer seeds. Each seasonal score is the mean of 20 better-entry scores. The comparison is paired by season, with 2026 shown separately. Source differences include revised statistics, venue coding and game coverage. The comparison cannot isolate the contribution from added games alone.

## Longer history and overtime comparison

Test whether tournaments from 2003 through 2007 help fit the winner model, and whether pace should be screened per 40 minutes. The overtime screen changes only which games are eligible. Complete overtime totals still enter the ratings. The earlier seasons are for training only, so the nine evaluation seasons and the separate 2026 replay are unchanged. The control arm repeats the original archive model and must match its stored results before any comparison is written.

ARCHIVE is the commit-named folder holding the complete archive copy, inside the coverage folder. Use new run names.

```sh
Rscript scripts/rating94/archive_joint.R audit07 archiveJoint01
Rscript scripts/rating94/select.R archiveJoint01 joint
Rscript scripts/rating94/history.R "$ARCHIVE" history94a audit07
Rscript scripts/rating94/select.R history94a control overtime history both
Rscript scripts/rating94/history_report.R history94a archiveJoint01 archive01
```

Apply the promotion rule above to each arm against ESPN. Five archive arms share the same nine tournaments and were chosen after seeing earlier results, so the unadjusted intervals are exploratory.

## What the comparisons support

No alternative met the promotion rule. That is a lack of demonstrated improvement. It does not show the alternatives are equivalent. With nine tournaments, the smallest Brier improvement detectable with 80% power is about 0.0003 for the archive, 0.0004 with the overtime screen, 0.0007 to 0.0008 with longer history, and 0.0025 to 0.0027 for the arms using posterior strengths at the original prior weight.

- The archive came closest. Its error was lower in seven of nine tournaments, by 0.00021 on average (approximate paired 95% interval -0.00045 to +0.00003). The t-test gives p = 0.08 and an exact sign-flip test gives p = 0.02, before any allowance for about ten comparisons.
- The overtime screen adds three games in the evaluation seasons. One 2021 game accounts for almost all of its difference from the archive, so it is not nine seasons of evidence.
- Varying strengths jointly, compared with using their posterior means, changed the error by +0.00009 (-0.00008 to +0.00027). Most of the joint arm's deficit against fixed ratings comes from the shrunken point estimates.
- Compare the archive joint arm with the archive control, which shares its games and training seasons. Its error was higher by 0.00078 (-0.00084 to +0.00241). The comparison with ESPN mixes the source and model changes.
- The Gaussian score model understates blowouts in all 18 seasons and overstates the spread of total scores in 17. Treat its matchup intervals with caution.

## Source discrepancies and annual inputs

Classify the score conflicts and suspended games without reference to model performance. The output file must not exist.

```sh
python3 -B scripts/rating94/reconcile.py "$AUDIT_DIR" "$ESPN_RAW_DIR" "$NEW_CSV"
python3 -B scripts/rating94/test_annual.py
python3 -B scripts/rating94/annual_check.py "$RELEASE_DIR" 2026 2026-03-15 68
```

All 30 score conflicts keep the same winner, and the ESPN schedule agrees with the ESPN box score in each. Two suspended games are matched by their documented dates. The other 339 archive games have no ESPN box score match and remain unexplained. The annual check requires a game on the cutoff date, matching games and results in both result files, known teams and the expected number of seeds. A game missing from both files would pass, so compare the reported game count with an independent source. It reads dates in the 2026 release format and rejects other formats.
