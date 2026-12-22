# Dashboard Frontend Architecture

The mmBayes dashboard surface is the static React app under `output/app/`.
R owns model fitting, simulation, decision artifacts, payload construction, and
schema validation. React owns browser rendering for both dashboard entry points:

- `output/app/index.html` - bracket builder: entries filled by the model, a decision panel per game, and model views
- `output/app/technical.html` - technical diagnostics workspace

## Data Contract

The R pipeline writes three dashboard payload artifacts into the configured
runtime output directory:

- `bracket_dashboard_payload.json`
- `technical_dashboard_payload.json`
- `dashboard_payloads.js`

The JSON payloads validate against the schemas in `inst/schemas/`. The
`dashboard_payloads.js` shim exposes the same payloads as a window global so the
static app works over `file://` and GitHub Pages without a server.

The bracket payload's `builder` block (from `build_bracket_builder()` in
`R/bracket_builder.R`) carries everything the bracket builder needs to recompute
entries in the browser: the bracket slots, team statistics, each team's chance of
winning each round, every possible pairing's win chance, the predicted total for
every possible final, the entries' champions, and the model-view data. The
browser logic lives in `frontend/src/lib/bracketModel.ts` and is tested against
the pipeline's own entries and scores. Entries and picks are saved in the
browser's local storage per bracket year. Frozen entries and their results use the year and entry deadline together, keeping preview edits separate. This tab stages each pending change in session storage so a reload can finish the save. A Web Lock serializes writes, and stale tabs show a download warning. The entry-ready payload also records the two frozen entries and their two championship scores. The season results job reads those entries and writes its updated payload to `results/app/` beside the original `deliverables/app/`.

When `pool.selection` is `best_of_set` (the default, #100), `builder.entry_sets` also carries the simulated tournaments the entries were chosen on and the default entries' picks. `frontend/src/lib/entrySets.ts` runs the same search in the browser, so the number typed in the "Brackets to enter" field generates that many brackets with distinct picks (champions may repeat), with no configuration change or R run. Generation is asynchronous and cancelable, and nothing is replaced until it finishes. The count is the user's own: entries the user has edited or recorded as submitted are kept as they are and the new brackets are chosen around them, while the two frozen official entries are archived and scored separately and never count toward it. Edits are held while brackets are being chosen. Each generated entry is saved with its complete starting picks (`startPicks`) so editing, reloading and exporting keep the picks that distinguish it from another entry with the same champion. Payloads without `entry_sets` keep the one-entry-at-a-time champion rule.

`entry_sets.pool_pairs` and `entry_sets.pool_evidence` come from ESPN's public pick shares. From 2027, the Selection Week job reads live shares and adds both to a copy of the official dashboard. For studied seasons through 2026, a run can supply the approved `pool.public_snapshot` instead. The first 4,000 tournaments select pairs. A separate 5,000 tournaments estimate their first-place shares and compare legal single-pick reversals against the same opponents. The matchup histogram summarizes posterior draws with ratings fixed. Its middle 90% interval and the simulation precision bounds answer different questions.

Changes are keyed by pool size, starting pair position and scored game ID. The interface uses the corresponding personal entry ID for display, including when two official entries are frozen. Reversals that break the advancement path or duplicate the other entry have no effect estimate. The loader checks the evidence against the year's starting picks before displaying it. Runs with neither source keep score-based selection.

Each page builds its own stylesheet (`assets/index.css`, `assets/technical.css`),
because both builds write to the same `dist/` folder.

## Publishing on GitHub Pages

[Launch Bracket Builder](https://nicholas-camarda.github.io/mmBayes/). The site root redirects to the existing `output/app/index.html` URL. Every push to master builds the current frontend. GitHub Actions deploys only after both CI jobs pass. Pull requests exercise the same staged site without deploying.

The reviewed 2026 demo data stays fixed across interface updates. The build takes only the root redirect, the checked `output/app/dashboard_payloads.js` and the two freshly built pages with their scripts and styles. Asset URLs change when their contents change. The tracked app is a local snapshot.

For a new public replay, inspect the proposed data locally before committing anything. Review all fields for privacy, update the approved SHA-256 in `scripts/build-pages.mjs`, and update the replay label and checks together. From a clean checkout with dependencies, Chromium and the built frontend installed, run `node scripts/build-pages.mjs` and `node scripts/check-pages.mjs`. The first command needs a fresh `_site` directory path. A changed forecast or private run alone never updates the public data.

## Runtime And Publication Flow

`write_dashboard_outputs()` writes validated payload artifacts only. It removes
retired root dashboard HTML files from the runtime output directory when they
exist.

`sync_frontend_app()` copies `frontend/dist/` plus the runtime
`dashboard_payloads.js` shim into:

- `{runtime output}/app/`
- `output/app/` in the repository when a repo output directory is supplied

Dashboard publication requires a built frontend. If `frontend/dist/` is missing,
publication fails with an actionable error. For joint selection, the full pipeline checks the SHA-256 of `assets/index.js` against `frontend/dist/.entry-sets.sha256` written at the end of the build. This rejects pre-rollout builds and replaced bundles. Rebuild after source changes.

## Release Contract

`release_deliverable_manifest()` publishes `app/` as the only dashboard
deliverable. The app directory must contain:

- `index.html`
- `technical.html`
- `dashboard_payloads.js`

CSV, TXT, cache, log, and RDS artifacts remain governed by the runtime and
release artifact boundaries documented in the README and `docs/runtime-roots.md`.
