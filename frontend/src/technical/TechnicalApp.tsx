import { Hint } from "../components/Hint";
import { Fragment } from "react";
import { RangeBar } from "../components/RangeBar";
import type {
  BacktestPayload,
  CalibrationRow,
  ComparisonRow,
  ModelComparisonPayload,
  ModelOverviewPayload,
  TechnicalPayload,
} from "../types/payload";
import { pct } from "../components/builder/format";
import "../styles/builder.css";

/** Plain names for the models compared in #12. */
const MODEL_LABELS: Record<string, string> = {
  stan_barthag: "Barthag gap only, Bayesian (production)",
  stan_full: "Twelve rating features with round interactions, Bayesian",
  bart: "Twelve rating features, BART",
  barthag: "Barthag gap only, fitted logistic",
  seed: "Seed difference only, fitted logistic",
  log5: "log5 on Barthag (no fitting)",
};
const label = (model: string) => MODEL_LABELS[model] ?? model;
const num = (x: number | undefined, digits = 3) => (x === undefined ? "–" : x.toFixed(digits));

export function TechnicalApp({ payload }: { payload: TechnicalPayload }) {
  return (
    <div className="bb-root">
      <header className="bb-header bb-header--simple">
        <div className="bb-title">
          <h1>{payload.bracket_year} model evidence</h1>
          <Hint term="Bayesian model">
            We start with a range of plausible ways a rating gap could affect winning. Past
            tournament results give more weight to the explanations that predicted those results
            well.
          </Hint>
          <nav className="bb-viewtabs" aria-label="Pages">
            <a href="index.html">Bracket</a>
            <span aria-current="page" className="bb-current">
              Diagnostics
            </span>
          </nav>
        </div>
        <details>
          <summary>Model &amp; training details</summary>
          <ProductionModel overview={payload.model_overview} />
        </details>
        {payload.backtest && (
          <nav className="jump">
            <a href="#comparison">Comparison</a>
            <a href="#calibration">Calibration</a>
            <a href="#yearly">By season</a>
            <a href="#rounds">By round</a>
          </nav>
        )}
      </header>
      <div className="bb-views">
        <Comparison comparison={payload.model_comparison} />
        {payload.backtest ? (
          <>
            <Calibration backtest={payload.backtest} />
            <YearlyTable
              backtest={payload.backtest}
              comparisonYears={payload.model_comparison?.run_info.holdout_years}
            />
            <RoundTable backtest={payload.backtest} />
          </>
        ) : (
          <section className="bb-card bb-wide">
            <h2>Rolling backtest</h2>
            <p className="bb-note">
              This run has no backtest. Set <code>model.backtest: true</code> in config.yml and
              rerun the pipeline.
            </p>
          </section>
        )}
      </div>
    </div>
  );
}

function ProductionModel({ overview }: { overview?: ModelOverviewPayload }) {
  if (!overview) return null;
  const predictors = overview.predictor_columns ?? [];
  return (
    <p className="bb-note bb-model-line">
      Production winner model: {overview.engine_label ?? overview.engine} on{" "}
      {predictors.length === 1 && predictors[0] === "barthag_logit_diff"
        ? "the Barthag gap (logit scale)"
        : predictors.join(", ")}
      , {overview.prior_type ?? "normal"} prior, trained on {overview.effective_historical_years}{" "}
      seasons.
    </p>
  );
}

function Comparison({ comparison }: { comparison?: ModelComparisonPayload }) {
  if (!comparison?.candidates.length) {
    return (
      <section className="bb-card bb-wide" aria-labelledby="comparison">
        <h2 id="comparison">Which winner model</h2>
        <p className="bb-note">
          No recorded model comparison. Run <code>Rscript scripts/evaluate_model_selection.R</code>,
          then rerun the pipeline.
        </p>
      </section>
    );
  }
  const { run_info, candidates, paired_differences, baselines } = comparison;
  const years = run_info.holdout_years;
  const best = candidates[0];
  const gapLimit =
    1000 *
    Math.max(
      ...paired_differences.map((d) => Math.abs(d.mean_log_loss_difference) + 2 * d.se_difference),
    );
  const paired = Object.fromEntries(paired_differences.map((d) => [d.model, d]));
  const rows: (ComparisonRow & { group: string })[] = [
    ...candidates.map((row) => ({ ...row, group: "Bayesian candidates" })),
    ...baselines
      .filter((row) => row.model !== "barthag")
      .map((row) => ({ ...row, group: "Simple baselines" })),
  ];
  return (
    <section className="bb-card bb-wide" aria-labelledby="comparison">
      <h2 id="comparison">Which winner model</h2>
      <p>
        <strong>{label(best.model)}</strong> has the lowest average error (log loss).
        <Hint term="How the comparison works">
          {`Each model learns from earlier seasons only, then predicts the next tournament (${years.length} tournaments, ${years[0]}-${years[years.length - 1]}). Log loss punishes confident misses, so lower is better. A calibration slope near 1 means the confidence is about right.`}
        </Hint>
      </p>
      {paired_differences.length > 0 && (
        <div className="versus-best">
          <div className="ends">
            <span>← Better</span>
            <span>Worse →</span>
          </div>
          {paired_differences.map((d) => (
            <Fragment key={d.model}>
              <span>{label(d.model)}</span>
              <RangeBar
                value={1000 * d.mean_log_loss_difference}
                lo={1000 * (d.mean_log_loss_difference - 2 * d.se_difference)}
                hi={1000 * (d.mean_log_loss_difference + 2 * d.se_difference)}
                limit={gapLimit}
                digits={1}
                labels
              />
            </Fragment>
          ))}
          <p className="caption ends">
            Extra log loss x 1,000, with two standard errors either way
          </p>
        </div>
      )}
      <div className="bb-scroll">
        <table className="bb-results bb-table">
          <thead>
            <tr>
              <th scope="col">Model</th>
              <th scope="col">Log loss (SE)</th>
              <th scope="col">Brier</th>
              <th scope="col">Accuracy</th>
              <th scope="col">Bracket points</th>
              <th scope="col">Calibration slope</th>
              <th scope="col">Versus best, per tournament</th>
            </tr>
          </thead>
          <tbody>
            {rows.map((row, i) => (
              <tr
                key={row.model}
                className={`${row.model === best.model ? "is-active" : ""}${
                  i > 0 && rows[i - 1].group !== row.group ? " bb-group-start" : ""
                }`}
              >
                <th scope="row">{label(row.model)}</th>
                <td>
                  {num(row.mean_log_loss)} ({num(row.se_log_loss)})
                </td>
                <td>{num(row.mean_brier)}</td>
                <td>{pct(row.mean_accuracy)}</td>
                <td>
                  {row.mean_bracket_score === undefined ? "–" : row.mean_bracket_score.toFixed(1)}
                </td>
                <td>{num(row.calibration_slope, 2)}</td>
                <td>
                  {row.model === best.model
                    ? "best"
                    : paired[row.model]
                      ? `${paired[row.model].mean_log_loss_difference < 0 ? "" : "+"}${paired[row.model].mean_log_loss_difference.toFixed(4)} (SE ${paired[
                          row.model
                        ].se_difference.toFixed(
                          4,
                        )}); worse in ${paired[row.model].years_worse} of ${
                          paired[row.model].years
                        }`
                      : "–"}
                </td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <p className="bb-provenance">
        From <code>scripts/evaluate_model_selection.R</code>, run {run_info.run_at.slice(0, 10)} at
        commit {run_info.commit.slice(0, 7)}
        {run_info.working_tree_clean ? "" : " with uncommitted changes"}. Bracket points are the
        mean pool score (of 192) of the bracket each model would have filled in.
      </p>
    </section>
  );
}

/** 90% range of the observed win rate in a bin if the predicted chances were right. */
const calibratedRange = (row: CalibrationRow) => {
  const sd = Math.sqrt((row.mean_predicted * (1 - row.mean_predicted)) / row.n_games);
  return [
    Math.max(0, row.mean_predicted - 1.645 * sd),
    Math.min(1, row.mean_predicted + 1.645 * sd),
  ];
};

function Calibration({ backtest }: { backtest: BacktestPayload }) {
  const rows = backtest.calibration.filter((row) => row.n_games > 0);
  const W = 520,
    H = 360,
    L = 52,
    R = 16,
    T = 12,
    B = 46;
  const xs = (p: number) => L + (W - L - R) * p;
  const ys = (p: number) => T + (H - T - B) * (1 - p);
  const ticks = [0, 0.2, 0.4, 0.6, 0.8, 1];
  return (
    <section className="bb-card" aria-labelledby="calibration">
      <h2 id="calibration">Are the probabilities honest?</h2>
      <Hint term="Calibration">
        Take 100 games where a team had a 70% chance. You would expect about 70 wins. Each bar shows
        where the result should land 9 times in 10 if the chances are right.
      </Hint>
      <p className="bb-note">
        Dots inside their bars mean the model's confidence matched what happened.
      </p>
      <svg viewBox={`0 0 ${W} ${H}`} role="img" aria-label="Predicted against observed win rate">
        {ticks.map((t) => (
          <g key={t}>
            <line x1={xs(t)} x2={xs(t)} y1={T} y2={H - B} className="bb-grid" />
            <line x1={L} x2={W - R} y1={ys(t)} y2={ys(t)} className="bb-grid" />
            <text x={xs(t)} y={H - B + 16} textAnchor="middle">
              {pct(t)}
            </text>
            <text x={L - 6} y={ys(t) + 4} textAnchor="end">
              {pct(t)}
            </text>
          </g>
        ))}
        <text x={(L + W - R) / 2} y={H - 8} textAnchor="middle">
          Model's chance for team A
        </text>
        <text transform={`translate(14,${(T + H - B) / 2}) rotate(-90)`} textAnchor="middle">
          Share team A won
        </text>
        <line x1={xs(0)} y1={ys(0)} x2={xs(1)} y2={ys(1)} className="bb-axis" />
        {rows.map((row) => {
          const [lo, hi] = calibratedRange(row);
          return (
            <g key={row.bin}>
              <rect
                x={xs(row.mean_predicted) - 5}
                y={ys(hi)}
                width={10}
                height={Math.max(2, ys(lo) - ys(hi))}
                className="bb-range"
              />
              <circle
                cx={xs(row.mean_predicted)}
                cy={ys(row.empirical_rate)}
                r={5}
                className="bb-dot"
              >
                <title>{`${row.n_games} games, model ${pct(row.mean_predicted)}: team A won ${pct(row.empirical_rate)} (90% range if honest ${pct(lo)}-${pct(hi)})`}</title>
              </circle>
            </g>
          );
        })}
      </svg>
      <details>
        <summary>Show the numbers</summary>
        <table className="bb-results bb-table bb-compact">
          <thead>
            <tr>
              <th scope="col">Model's chance</th>
              <th scope="col">Games</th>
              <th scope="col">Predicted</th>
              <th scope="col">Observed</th>
            </tr>
          </thead>
          <tbody>
            {rows.map((row) => (
              <tr key={row.bin}>
                <th scope="row">{row.bin}</th>
                <td>{row.n_games}</td>
                <td>{pct(row.mean_predicted)}</td>
                <td>{pct(row.empirical_rate)}</td>
              </tr>
            ))}
          </tbody>
        </table>
      </details>
    </section>
  );
}

function YearlyTable({
  backtest,
  comparisonYears,
}: {
  backtest: BacktestPayload;
  comparisonYears?: number[];
}) {
  const { summary, yearly } = backtest;
  return (
    <section className="bb-card" aria-labelledby="yearly">
      <h2 id="yearly">Backtest by tournament</h2>
      <Hint term="Backtest">
        {`Each season is predicted using earlier tournaments only.${
          comparisonYears?.length
            ? ` The model comparison above covers ${comparisonYears[0]}-${comparisonYears[comparisonYears.length - 1]} and main-bracket games only, so its averages differ.`
            : ""
        }`}
      </Hint>
      <YearChart yearly={yearly ?? []} mean={summary.mean_bracket_score} />
      <details>
        <summary>Show the numbers</summary>
        <div className="bb-scroll">
          <table className="bb-results bb-table">
            <thead>
              <tr>
                <th scope="col">Year</th>
                <th scope="col">Log loss</th>
                <th scope="col">Brier</th>
                <th scope="col">Accuracy</th>
                <th scope="col">Bracket points</th>
              </tr>
            </thead>
            <tbody>
              {(yearly ?? []).map((row) => (
                <tr key={row.year}>
                  <th scope="row">{row.year}</th>
                  <td>{num(row.log_loss)}</td>
                  <td>{num(row.brier)}</td>
                  <td>{pct(row.accuracy)}</td>
                  <td>{row.bracket_score ?? "–"}</td>
                </tr>
              ))}
            </tbody>
            <tfoot>
              <tr>
                <th scope="row">Mean</th>
                <td>{num(summary.mean_log_loss)}</td>
                <td>{num(summary.mean_brier)}</td>
                <td>{pct(summary.mean_accuracy)}</td>
                <td>
                  {summary.mean_bracket_score === undefined
                    ? "–"
                    : summary.mean_bracket_score.toFixed(1)}
                </td>
              </tr>
            </tfoot>
          </table>
        </div>
      </details>
    </section>
  );
}

/** Bracket points by tournament against their average. */
function YearChart({
  yearly,
  mean,
}: {
  yearly: NonNullable<BacktestPayload["yearly"]>;
  mean?: number;
}) {
  const rows = yearly.filter((row) => row.bracket_score !== undefined);
  if (!rows.length || mean === undefined) return null;
  const W = 520,
    H = 250,
    L = 34,
    R = 62,
    T = 14,
    B = 26;
  const top = 50 * Math.ceil(Math.max(...rows.map((row) => row.bracket_score!)) / 50);
  const slot = (W - L - R) / rows.length;
  const ys = (v: number) => T + (H - T - B) * (1 - v / top);
  return (
    <>
      <p className="bb-note">Bracket points out of 192, each year predicted from earlier ones.</p>
      <svg viewBox={`0 0 ${W} ${H}`} role="img" aria-label="Bracket points by tournament">
        {Array.from({ length: top / 50 + 1 }, (_, i) => 50 * i).map((v) => (
          <g key={v}>
            <line x1={L} x2={W - R} y1={ys(v)} y2={ys(v)} className="bb-grid" />
            <text x={L - 6} y={ys(v) + 4} textAnchor="end">
              {v}
            </text>
          </g>
        ))}
        {rows.map((row, i) => (
          <g key={row.year}>
            <rect
              x={L + slot * (i + 0.5) - Math.min(20, slot - 4) / 2}
              y={ys(row.bracket_score!)}
              width={Math.min(20, slot - 4)}
              height={ys(0) - ys(row.bracket_score!)}
              rx={3}
              className="bb-year-bar"
            >
              <title>{`${row.year}: ${row.bracket_score} points`}</title>
            </rect>
            <text x={L + slot * (i + 0.5)} y={H - 8} textAnchor="middle">
              {"\u2019" + String(row.year).slice(2)}
            </text>
          </g>
        ))}
        <line x1={L} x2={W - R} y1={ys(mean)} y2={ys(mean)} className="bb-mean-line" />
        <text x={W - R + 6} y={ys(mean) + 4}>
          Mean {mean.toFixed(1)}
        </text>
      </svg>
    </>
  );
}

function RoundTable({ backtest }: { backtest: BacktestPayload }) {
  if (!backtest.round_performance?.length) return null;
  return (
    <section className="bb-card bb-wide" aria-labelledby="rounds">
      <h2 id="rounds">Backtest by round</h2>
      <p className="bb-note">Later rounds have few games, so their numbers jump around.</p>
      <div className="bb-scroll">
        <table className="bb-results bb-table">
          <thead>
            <tr>
              <th scope="col">Round</th>
              <th scope="col">Games</th>
              <th scope="col">Log loss</th>
              <th scope="col">Brier</th>
              <th scope="col">Accuracy</th>
            </tr>
          </thead>
          <tbody>
            {backtest.round_performance.map((row) => (
              <tr key={row.round}>
                <th scope="row">{row.round}</th>
                <td>{row.games}</td>
                <td>{num(row.log_loss)}</td>
                <td>{num(row.brier)}</td>
                <td>{pct(row.accuracy)}</td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
    </section>
  );
}
