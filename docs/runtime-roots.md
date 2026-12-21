# Runtime Roots

`mmBayes` uses a local source checkout, a configured runtime root, and a configured synced project home so the canonical data and published release bundles do not overlap with the code tree.

## Roots

| Role | Path |
|------|------|
| Code | local source checkout |
| Runtime root | configured runtime root |
| Runtime output | configured runtime output directory (`output/` under the runtime root) |
| Synced project home | configured synced project home |
| Synced data | `data/` under the synced project home |
| Synced outputs | `output/` under the synced project home |
| Published releases | `releases/<YYYY-MM-DD>/` under the synced project home |

## Runtime Policy

- Active runs use the configured runtime root for scratch artifacts.
- The repository checkout is a local non-synced working tree.
- The configured synced project home holds the canonical input data and published release bundles.
- By default, canonical input workbooks live at `data/pre_tournament_team_features.xlsx` and `data/tournament_game_results.xlsx` under the synced project home.
- Live generated outputs belong in the configured runtime output directory during active runs.
- Release drops must be append-only and contain only approved human-facing deliverables plus a manifest.

## Publish Layout

Each dated release folder should contain:

- `deliverables/` for human-facing outputs such as dashboards, CSV summaries, and text summaries.
- a plain-text release manifest with the release date, run ID, source commit, and SHA-256 for each deliverable.

The entry-ready release also includes `deliverables/annual_tuning.md` and its comparison and evidence files. The season results job writes `results/app/index.html` as games finish and adds `results/season_results.md` after the title game. The manifest still verifies the original files in `deliverables/`.

Run `Rscript scripts/run_simulation.R` from a clean checkout after building the frontend. This writes a completed run record to the runtime output directory. The publish command, `Rscript scripts/publish_release.R`, checks each deliverable against that record, verifies the staged copy, then moves the complete bundle into its dated release folder. A failed attempt leaves the date available for retry. Files from another run and existing successful releases are protected by the manifest and the dated destination check.

Full simulation runs write to runtime. GitHub Actions rebuilds the public interface on master using the [reviewed demo data](dashboard-frontend-architecture.md#publishing-on-github-pages). The local snapshot helper does not deploy.
