import { useRef, useState } from "react";
import { RangeBar } from "../components/RangeBar";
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
const place = (id: string) => id.split("|").slice(0, 2).join(" · ");
const limitOf = (rows: Change[]) =>
  100 * Math.max(...rows.map((r) => (r.effect ? Math.max(-r.effect.lo, r.effect.hi) : 0)));

/** Whether the pick helped the pair finish first, and how often it mattered at all. */
function Impact({ row, e, limit }: { row: Change; e: Effect; limit: number }) {
  const most = Math.max(e.better, e.worse, 1);
  return (
    <section>
      <h3>
        {e.lo > 0 ? "This pick helped" : e.hi < 0 ? "Switching back helped" : "Too close to call"}
      </h3>
      <div className="ends">
        <span>← {row.back} better</span>
        <span>{row.pick} better →</span>
      </div>
      <RangeBar value={100 * e.gain} lo={100 * e.lo} hi={100 * e.hi} limit={limit} labels />
      <p className="caption">
        Change in your chance of finishing first, percentage points, with 95% range
      </p>
      <div className="tally">
        <span>Hurt {e.worse}</span>
        <span className="tally-bar" aria-hidden="true">
          <i style={{ width: (50 * e.worse) / most + "%" }} />
          <b style={{ width: (50 * e.better) / most + "%" }} />
        </span>
        <span>Helped {e.better}</span>
      </div>
      <p className="caption">
        Made no difference in {e.equal.toLocaleString("en-US")} of{" "}
        {(e.equal + e.better + e.worse).toLocaleString("en-US")} simulated tournaments
      </p>
    </section>
  );
}

/** Picks that cannot be switched alone have no separate estimate. */
function NoEstimate({
  row,
  rows,
  choose,
}: {
  row: Change;
  rows: Change[];
  choose: (r: Change) => void;
}) {
  const related = rows.filter(
    (r) => r.entry === row.entry && r.id !== row.id && (r.pick === row.pick || r.back === row.back),
  );
  return (
    <section>
      <h3>{row.duplicate ? "Keeps your entries different" : "Can’t be switched alone"}</h3>
      <p>
        {row.duplicate
          ? "Switching back would make both brackets identical."
          : row.linked.includes(row.id)
            ? `${row.back} is already out by this round in your bracket.`
            : `You also have ${row.pick} winning in ${place(row.linked[0])}.`}
      </p>
      {!row.duplicate && related.length > 0 && (
        <div className="chips" aria-label="Linked changes">
          {related.map((r) => (
            <button key={r.id} type="button" onClick={() => choose(r)}>
              {place(r.id)}: {r.pick}
            </button>
          ))}
        </div>
      )}
    </section>
  );
}

function Pair({ ids, row }: { ids: number[]; row: Change }) {
  return (
    <section className="pair">
      {[
        [ids[row.entry - 1], row.pick],
        [ids[2 - row.entry], row.other],
      ].map(([id, team]) => (
        <div key={id}>
          <small>Entry {id}</small>
          <strong>{team}</strong>
        </div>
      ))}
      <span>
        {row.other === row.back
          ? "Both teams covered"
          : row.other === row.pick
            ? "Same pick twice"
            : "Two different paths"}
      </span>
    </section>
  );
}

function Popularity({ row }: { row: Change }) {
  const top = Math.ceil(10 * Math.max(...row.model, ...row.public)) / 10;
  const at = (v: number) => (100 * v) / top + "%";
  return (
    <section>
      <h3>
        {row.public[1] === row.public[0]
          ? "Equally popular on ESPN"
          : `${row.public[1] < row.public[0] ? "Fewer" : "More"} ESPN brackets have ${row.pick}`}
      </h3>
      <div className="dumbbells">
        <span />
        <span />
        <small>
          <i className="key-model" /> Model
        </small>
        <small>
          <i className="key-public" /> Public
        </small>
        {[1, 0].map((i) => (
          <div key={i}>
            <strong>{i ? row.pick : row.back}</strong>
            <span className="dumbbell" aria-hidden="true">
              <i
                style={{
                  left: at(Math.min(row.model[i], row.public[i])),
                  width: at(Math.abs(row.model[i] - row.public[i])),
                }}
              />
              <b className="key-public" style={{ left: at(row.public[i]) }} />
              <b className="key-model" style={{ left: at(row.model[i]) }} />
            </span>
            <span>{pct(row.model[i])}</span>
            <span>{pct(row.public[i])}</span>
          </div>
        ))}
      </div>
      <p className="caption">
        Winning this round, including getting there. Public is the share of ESPN brackets.
      </p>
    </section>
  );
}

/** The win chance on a full scale, then the spread of its estimates magnified. */
function Matchup({ row, e }: { row: Change; e: Effect }) {
  const { counts, breaks } = e.bins;
  const from = 100 * breaks[0],
    to = 100 * breaks[breaks.length - 1];
  const inside = (i: number) => {
    const mid = (breaks[i] + breaks[i + 1]) / 2;
    return mid >= e.interval[0] && mid <= e.interval[1];
  };
  return (
    <section>
      <h3>If they meet</h3>
      <div className="ends is-large">
        <span>
          <strong>{pct(e.mean)}</strong> {row.pick}
        </span>
        <span>
          {row.back} <strong>{pct(1 - e.mean)}</strong>
        </span>
      </div>
      <div className="split-bar" aria-hidden="true">
        <i style={{ width: 100 * e.mean + "%" }} />
      </div>
      <svg className="zoom" viewBox="0 0 100 10" preserveAspectRatio="none" aria-hidden="true">
        <polygon points={`${from},0 ${to},0 100,10 0,10`} />
      </svg>
      <div
        className="histogram"
        role="img"
        aria-label={`Spread of estimated win chances for ${row.pick}. 90% fall between ${pct(e.interval[0], 2)} and ${pct(e.interval[1], 2)}.`}
      >
        {counts.map((n, i) => (
          <i
            key={i}
            className={inside(i) ? undefined : "is-tail"}
            style={{ height: (100 * n) / Math.max(...counts) + "%" }}
          />
        ))}
      </div>
      <div className="ends">
        <span>{pct(breaks[0], 2)}</span>
        <span>
          90% of estimates: {pct(e.interval[0], 2)} to {pct(e.interval[1], 2)}
        </span>
        <span>{pct(breaks[breaks.length - 1], 2)}</span>
      </div>
      <p className="caption">
        Magnified: how sure the model is of the odds, with team ratings held fixed
      </p>
    </section>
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
  const limit = limitOf(rows);
  function choose(r: Change) {
    select(r);
    dialog.current?.scrollTo?.(0, 0);
    dialog.current?.querySelector("select")?.focus();
  }
  return (
    <>
      <button
        className="why"
        type="button"
        onClick={() => {
          select(start);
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
            <h2>
              {selected.back} → {selected.pick}
            </h2>
            {selected.effect ? (
              <Impact row={selected} e={selected.effect} limit={limit} />
            ) : (
              <NoEstimate row={selected} rows={rows} choose={choose} />
            )}
            <Pair ids={ids} row={selected} />
            <Popularity row={selected} />
            {selected.effect && <Matchup row={selected} e={selected.effect} />}
            <section>
              <h3>All {rows.length} changes</h3>
              <div className="ends compare-ends">
                <span>← Switch back</span>
                <span>Keep →</span>
              </div>
              {rows.map((r, i) => (
                <button
                  className="compare-effect"
                  key={i}
                  type="button"
                  aria-pressed={r === selected}
                  onClick={() => choose(r)}
                >
                  <span>
                    {r.back} → <strong>{r.pick}</strong>
                    <small>
                      Entry {ids[r.entry - 1]} · {place(r.id)}
                    </small>
                  </span>
                  {r.effect ? (
                    <RangeBar
                      value={100 * r.effect.gain}
                      lo={100 * r.effect.lo}
                      hi={100 * r.effect.hi}
                      limit={limit}
                    />
                  ) : (
                    <small>{r.duplicate ? "Would match the other entry" : "Linked pick"}</small>
                  )}
                </button>
              ))}
              <p className="caption">Same scale throughout. Effects do not add up.</p>
              <details>
                <summary>How we tested this</summary>
                Each switch replays the same simulated tournaments and opponents as the original
                pair. The 95% ranges cover all {rows.length} changes together and show only how
                precise the simulation is. Real opponents may pick differently. Tied winners split
                first place.
              </details>
            </section>
          </>
        )}
      </dialog>
    </>
  );
}
