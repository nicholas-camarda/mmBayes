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

Each page builds its own stylesheet (`assets/index.css`, `assets/technical.css`),
because both builds write to the same `dist/` folder.

## Publishing on GitHub Pages

GitHub Pages serves the repository's `master` branch from the root, so the
committed `output/app/` folder is the public app:
`https://nicholas-camarda.github.io/mmBayes/output/app/index.html`.
After a complete runtime build, `scripts/publish_github_pages.R` copies the reviewed app into `output/app/`. Committing that folder to `master` publishes it.

## Runtime And Publication Flow

`write_dashboard_outputs()` writes validated payload artifacts only. It removes
retired root dashboard HTML files from the runtime output directory when they
exist.

`sync_frontend_app()` copies `frontend/dist/` plus the runtime
`dashboard_payloads.js` shim into:

- `{runtime output}/app/`
- `output/app/` in the repository when a repo output directory is supplied

Dashboard publication requires a built frontend. If `frontend/dist/` is missing,
publication fails with an actionable error.

## Release Contract

`release_deliverable_manifest()` publishes `app/` as the only dashboard
deliverable. The app directory must contain:

- `index.html`
- `technical.html`
- `dashboard_payloads.js`

CSV, TXT, cache, log, and RDS artifacts remain governed by the runtime and
release artifact boundaries documented in the README and `docs/runtime-roots.md`.
