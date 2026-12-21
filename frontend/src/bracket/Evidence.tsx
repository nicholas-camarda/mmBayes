import { useRef, useState } from "react";
import { Hint } from "../components/Hint";
import type { PoolSize } from "../components/builder/StrategyChanges";

type Effect = {
  keep: number;
  revert: number;
  gain: number;
  lo: number;
  hi: number;
  better: number;
  worse: number;
  equal: number;
  mean: number;
  interval: number[];
  bins: { counts: number[]; breaks: number[] };
};
export type Change = {
  size: PoolSize;
  entry: number;
  id: string;
  pick: string;
  back: string;
  other: string;
  model: number[];
  public: number[];
  linked: string[];
  duplicate?: boolean;
  effect?: Effect;
};
const pct = (v: number, n = 1) => (100 * v).toFixed(n) + "%";
const points = (v: number) =>
  Math.abs(v) < 0.00005 ? "≈0" : (v > 0 ? "+" : "") + (100 * v).toFixed(2);
const place = (id: string) => id.split("|").slice(0, 2).join(" · ");
function range(e: Effect, limit: number) {
  const left = (x: number) => 50 + (50 * x) / limit;
  return (
    <span className="range-line" aria-hidden="true">
      <i style={{ left: left(e.lo) + "%", width: left(e.hi) - left(e.lo) + "%" }} />
      <b style={{ left: left(e.gain) + "%" }} />
    </span>
  );
}
function Matchup({ row, e }: { row: Change; e: Effect }) {
  const { counts, breaks } = e.bins;
  return (
    <section>
      <h3>Bayesian forecast · What if they meet?</h3>
      <p>
        <strong>Who wins?</strong> {row.pick} {pct(e.mean, 2)} · {row.back} {pct(1 - e.mean, 2)}
      </p>
      <p>
        <strong>How certain are the odds?</strong> Team ratings stay fixed. We vary how much the
        rating gap matters, drawing on past tournaments. The bars show how closely those estimates
        agree.
      </p>
      <div
        className="histogram"
        role="img"
        aria-label={"Distribution of estimated win chances for " + row.pick}
      >
        {counts.map((n, i) => (
          <i key={i} style={{ height: (100 * n) / Math.max(...counts) + "%" }} />
        ))}
      </div>
      <div className="ends">
        <span>{pct(breaks[0], 2)}</span>
        <span>{pct(breaks[breaks.length - 1], 2)}</span>
      </div>
      <p>
        Middle 90% of Bayesian estimates: {pct(e.interval[0], 2)} to {pct(e.interval[1], 2)}.
        <Hint term="Posterior">
          The middle 90% leaves out the lowest and highest 5% of estimates. It excludes uncertainty
          in the team ratings themselves.
        </Hint>
      </p>
      <p>
        Each bar counts how many of {counts.reduce((a, b) => a + b, 0).toLocaleString("en-US")}{" "}
        estimates fall in that slice. The chart zooms in on the odds.
      </p>
      <p>
        Think of a fair coin. You know the odds exactly and still can’t predict the next flip. Even
        a tight cluster around 50% leaves either team about equally likely to win.
      </p>
    </section>
  );
}
function Explanation({ ids, row, rows }: { ids: number[]; row: Change; rows: Change[] }) {
  const e = row.effect;
  const other = rows.filter(
    (r) => r.entry === row.entry && r.id !== row.id && (r.pick === row.pick || r.back === row.back),
  );
  const limit = Math.max(...rows.map((r) => (r.effect ? Math.max(-r.effect.lo, r.effect.hi) : 0)));
  return (
    <>
      <small>
        Entry {ids[row.entry - 1]} · {place(row.id)}
      </small>
      <h2>
        {row.back} → {row.pick}
      </h2>
      <section>
        {e ? (
          <>
            <h3>
              {e.lo > 0
                ? "Keeping this pick helped in the simulation"
                : e.hi < 0
                  ? "Switching back helped in the simulation"
                  : "Too close to call"}
            </h3>
            <p>
              Your pair’s first-place share averaged <b>{pct(e.keep, 2)}</b> keeping {row.pick} and{" "}
              <b>{pct(e.revert, 2)}</b> switching back to {row.back}. The other picks and opposing
              brackets stayed the same in each comparison.
            </p>
            <div className="ends">
              <span>← Switch back</span>
              <span>0</span>
              <span>Keep →</span>
            </div>
            {range(e, limit)}
            <p>
              Difference of {points(e.gain)} percentage points. The 95% simulation range for that
              difference runs from {points(e.lo)} to {points(e.hi)}.
              <Hint term="Simulation range">
                If the line crosses zero, either choice could be better. This range measures how
                precise the simulation is under its assumptions. Real opponents may play
                differently.
              </Hint>
            </p>
            <p>
              Keeping {row.pick} helped in {e.better} tournaments, hurt in {e.worse} and left your
              share unchanged in {e.equal.toLocaleString("en-US")}. Tied winners split the credit.
            </p>
          </>
        ) : row.duplicate ? (
          <>
            <h3>Keep the entries distinct</h3>
            <p>
              Switching back would make both brackets identical. This strategy requires two
              different entries, so there is no separate estimate for this switch.
            </p>
          </>
        ) : (
          <>
            <h3>Why these picks are linked</h3>
            <p>
              {row.linked.includes(row.id) ? (
                <>
                  Your bracket already eliminated {row.back} before this game. To restore that pick,
                  you would first have to advance {row.back} through an earlier round.
                </>
              ) : (
                <>
                  You also picked {row.pick} to win in the {place(row.linked[0])}. Switching back
                  here would eliminate {row.pick} before that game.
                </>
              )}
            </p>
            <p>
              Changing this pick alone would create an impossible bracket, so it has no separate
              first-place estimate.
            </p>
            {other.map((r) => (
              <p key={r.id}>
                {place(r.id)} · {r.back} → {r.pick}
              </p>
            ))}
          </>
        )}
        <p>
          {row.other === row.back ? (
            <>
              Your other entry keeps {row.back}. The pair covers both possible winners if they meet.
            </>
          ) : row.other === row.pick ? (
            <>Both entries back {row.pick}. If that team loses, both miss these points.</>
          ) : (
            <>Your other entry backs {row.other} in this slot, giving you two different paths.</>
          )}
        </p>
      </section>
      <section>
        <h3>Who advances through this round?</h3>
        <p>
          The model includes the chance of getting here. Public picks show how many ESPN brackets
          advanced each team through this round near the deadline.
        </p>
        {[1, 0].map((i) => (
          <div key={i}>
            <b>{i ? row.pick : row.back}</b>
            {[row.model[i], row.public[i]].map((v, j) => (
              <div className="pair-bar" key={j}>
                <span>{j ? "Public" : "Model"}</span>
                <span>
                  <i style={{ width: pct(v) }} />
                </span>
                {pct(v)}
              </div>
            ))}
          </div>
        ))}
        <p>
          {row.public[1] === row.public[0] ? (
            "Both teams were equally popular."
          ) : row.public[1] < row.public[0] ? (
            <>
              Fewer ESPN brackets picked {row.pick} than {row.back}. If {row.pick} advances, fewer
              rivals may share those points.
            </>
          ) : (
            <>
              More ESPN brackets backed {row.pick} than {row.back}. Picking {row.pick} here follows
              the crowd.
            </>
          )}{" "}
          The optimizer chose two complete brackets together.
        </p>
      </section>
      {e && <Matchup row={row} e={e} />}
    </>
  );
}
export function Evidence({
  ids,
  changes,
  size,
  entry,
  game,
}: {
  ids: number[];
  changes: Change[];
  size: PoolSize;
  entry?: number;
  game?: string;
}) {
  const dialog = useRef<HTMLDialogElement>(null);
  const [selected, select] = useState<Change>();
  const rows = changes.filter((r) => r.size === size);
  const start = game ? rows.find((r) => r.entry === entry && r.id === game) : rows[0];
  if (!start) return null;
  const limit = Math.max(...rows.map((r) => (r.effect ? Math.max(-r.effect.lo, r.effect.hi) : 0)));
  function choose(r: Change) {
    select(r);
    dialog.current?.scrollTo?.(0, 0);
  }
  return (
    <>
      <button
        className="why"
        type="button"
        onClick={() => {
          choose(start);
          dialog.current?.showModal();
        }}
      >
        {game ? "Why this pick?" : "Explore all " + rows.length + " changes"} ↗
      </button>
      <dialog
        ref={dialog}
        className="evidence"
        aria-label="Starting pair evidence"
        onClose={() => select(undefined)}
      >
        {selected && (
          <>
            <div className="ends">
              <button type="button" onClick={() => dialog.current?.close()}>
                ← Return to bracket
              </button>
              <small>{size} people · Starting pair</small>
            </div>
            <select
              aria-label="Inspect change"
              value={rows.indexOf(selected)}
              onChange={(e) => choose(rows[+e.target.value])}
            >
              {rows.map((r, i) => (
                <option key={i} value={i}>
                  Entry {ids[r.entry - 1]} · {r.pick} · {place(r.id)}
                </option>
              ))}
            </select>
            <Explanation ids={ids} row={selected} rows={rows} />
            <section>
              <h3>Compare the changes</h3>
              <p>
                Each dot shows the change in first-place share in percentage points. Lines show 95%
                ranges on the same scale. Each test starts with the original pair. These effects do
                not add up.
              </p>
              <div className="ends">
                <span>← Switch back</span>
                <span>0</span>
                <span>Keep →</span>
              </div>
              {rows.map((r, i) => (
                <button
                  className="compare-effect"
                  key={i}
                  type="button"
                  aria-pressed={r === selected}
                  onClick={() => {
                    choose(r);
                    dialog.current?.querySelector("select")?.focus();
                  }}
                >
                  Entry {ids[r.entry - 1]} · {place(r.id)}
                  <br />
                  {r.back} → {r.pick}{" "}
                  {r.effect ? (
                    <>
                      {points(r.effect.gain)} [{points(r.effect.lo)}, {points(r.effect.hi)}]
                      {range(r.effect, limit)}
                    </>
                  ) : r.duplicate ? (
                    " · Identical entries"
                  ) : (
                    " · Linked picks"
                  )}
                </button>
              ))}
              <details>
                <summary>How the uncertainty works</summary>Each switch uses the same simulated
                tournaments and opponents as the original pair. Empirical Bernstein bounds divide
                the 5% error allowance across both tails of all {rows.length} changes in this pool
                size, including slots that could not be switched alone. These ranges describe
                simulation precision. The Bayesian chart describes uncertainty about a matchup.
              </details>
            </section>
          </>
        )}
      </dialog>
    </>
  );
}
