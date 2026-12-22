# mmBayes

[![Launch Bracket Builder](docs/figures/launch-bracket.svg)](https://nicholas-camarda.github.io/mmBayes/)

[![CI on master](https://github.com/nicholas-camarda/mmBayes/actions/workflows/ci.yml/badge.svg?branch=master&event=push)](https://github.com/nicholas-camarda/mmBayes/actions/workflows/ci.yml)

mmBayes uses Selection Sunday team ratings to predict NCAA men's tournament games and build two brackets for ESPN scoring. In the 2026 demo, the two entries pick Duke and Michigan as champions.

**[2026 historical replay](https://nicholas-camarda.github.io/mmBayes/output/app/index.html)** · **[2027 automation runbook](docs/selection-week.md)** · [Model diagnostics](https://nicholas-camarda.github.io/mmBayes/output/app/technical.html)

Under **Strategy**, choose 10, 50 or 500 people and click **Show pool pair**. Green marks show which picks changed from Best Score. Each person enters two brackets. The replay uses near-lock public picks. The 10- and 50-person strategies are experimental.

[![The bracket builder with the 2026 field](docs/figures/dashboard-bracket.png)](https://nicholas-camarda.github.io/mmBayes/)

## Try the bracket

Open the demo above, or open `output/app/index.html` in a browser from a clone. Click a game to see each team's win chance and how changing the pick would affect the bracket. Select **Download picks** to export the current entry. The [dashboard walkthrough](docs/methods-and-interpretation.md#bracket-builder) covers edits, model diagnostics, and results.

## Requirements and first run

The demo works in a browser. For development, install R and use Node.js 24, the version used in CI. A fresh checkout can run the synthetic R tests without the tournament workbooks.

```sh
git clone https://github.com/nicholas-camarda/mmBayes.git
cd mmBayes
Rscript -e 'if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak", repos = "https://cloud.r-project.org"); pak::local_install_deps(dependencies = TRUE, upgrade = FALSE)'
Rscript tests/testthat.R
```

### Run with tournament data

Build the frontend, then copy `config.yml` to a file outside the checkout. Set `data.team_features_path` and `data.game_results_path` to the ratings and results workbooks from the private data folder. Set the runtime paths for your machine.

```sh
(cd frontend && npm ci && npm run build)
MMBAYES_CONFIG=/absolute/path/to/mmbayes.yml Rscript scripts/run_simulation.R
```

The generated bracket opens at `runtime/output/app/index.html` under the default settings. See the [runtime and publishing paths](docs/runtime-roots.md) and [pipeline commands](docs/methods-and-interpretation.md#operational-entrypoints).

## How picks are chosen

The winner model uses team ratings through Selection Sunday. The bracket optimizer weights correct picks by ESPN round scoring. The optimizer chooses the two official brackets together to maximize the expected higher score. **Brackets to enter** generates a separate personal set of the requested size using the same rule. Picks must differ, but champions can repeat. The annual tuning report labels the historical v1.0 comparison separately. [Methods and validation](docs/methods-and-interpretation.md#pool-entries)

### The math behind a pick

**How strong are these teams?** Games through Selection Sunday give each team a rating. A separate question is how much a difference in ratings matters in March. Past tournaments teach us that relationship.

**What makes it Bayesian?** Imagine several curves that turn a rating gap into a win chance. A steep curve strongly favors the better team. A flatter one leaves more room for upsets. The *prior* describes which curves are plausible before seeing tournament results. Each observed result gives more weight to curves that assigned it a higher probability. The updated weights form the *posterior*. We average win chances across draws from that distribution.

**Can we be confident about a coin flip?** Yes. If nearly every plausible curve gives a matchup a 49–51% chance, we have a precise estimate of a very unpredictable game. The spread of those estimates holds the team ratings fixed.

**Why can a favorite be a risky bracket pick?** Suppose a team has a 60% chance to reach a game and a 55% chance to win once there. Its chance to advance through that game is only $0.60 \times 0.55 = 0.33$. If half the pool picks it to advance, a win also helps many rivals. The pool strategy evaluates both brackets together against simulated opponents.

[See the equation and a worked odds example](docs/methods-and-interpretation.md#likelihood) · [How to interpret the simulation](docs/methods-and-interpretation.md#reading-a-pool-comparison)

## Selection Sunday runbook

The 2027 Mac jobs deliver two entry-ready brackets and the tuning report in the dated release folder. Open `deliverables/app/index.html` when the forecast is ready and copy the picks and both championship scores into ESPN by hand. The pool strategies follow in `pool/app/`, and `picks.html` lists every bracket on a page that opens on a phone. The [runbook](docs/selection-week.md) covers scheduling, the preview, and automatic scoring.

## Limits

The model uses team-strength ratings through Selection Sunday. Injuries, suspensions, and late news are outside those inputs. [Modeling boundaries](docs/methods-and-interpretation.md#known-modeling-boundaries)

## Frontend checks

Run from the repository root. The frontend build produces the app that the browser tests use.

```sh
(cd frontend && npm ci && npm run lint && npm run typecheck && npm test && npm run build)
npm ci
npx playwright install chromium
npx playwright test e2e/frontend_app.spec.cjs
```

On Linux, add `--with-deps` to the browser install command if Chromium's system libraries are missing. [Frontend architecture](docs/dashboard-frontend-architecture.md)

## License and contact

[MIT license](LICENSE.md) · [Report a problem](https://github.com/nicholas-camarda/mmBayes/issues)
