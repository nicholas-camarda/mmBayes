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
