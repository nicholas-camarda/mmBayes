import { Evidence, type Change } from "./Evidence";
import { Hint } from "../components/Hint";
import { RangeBar } from "../components/RangeBar";
import type { PoolSize } from "../components/builder/StrategyChanges";

type Estimate = {
  baseline: number;
  pool: number;
  lower: number;
  upper: number;
  trials: number;
  score: number;
  best: number;
};
export type PoolEvidence = {
  year: number;
  captured_at?: string;
  estimates: Record<PoolSize, Estimate>;
  changes: Change[];
};

function Versus({
  title,
  before,
  after,
  show,
}: {
  title: string;
  before: number;
  after: number;
  show: (v: number) => string;
}) {
  return (
    <figure className="versus">
      <figcaption>{title}</figcaption>
      {(
        [
          ["Best Score", before],
          ["Pool pair", after],
        ] as const
      ).map(([name, v]) => (
        <div key={name}>
          <span>{name}</span>
          <span className="versus-track" aria-hidden="true">
            <i style={{ width: (100 * v) / Math.max(before, after) + "%" }} />
          </span>
          <b>{show(v)}</b>
        </div>
      ))}
    </figure>
  );
}

export function Replay({
  ids,
  size,
  year,
  source,
}: {
  ids: number[];
  size: PoolSize;
  year: number;
  source?: PoolEvidence;
}) {
  const result = source?.year === year ? source.estimates[size] : undefined;
  if (!result || !source) return null;
  const { baseline, pool, lower, upper, trials, score, best } = result;
  return (
    <details className="replay" open={innerWidth > 800}>
      <summary>
        {lower > 0
          ? "Pool pair ahead in this replay"
          : upper < 0
            ? "Best Score ahead in this replay"
            : "Too close to call"}
      </summary>
      <div className="replay-charts">
        <Versus
          title="Chance of finishing first"
          before={baseline}
          after={pool}
          show={(v) => (100 * v).toFixed(2) + "%"}
        />
        <figure>
          <figcaption>Difference, percentage points (95% range)</figcaption>
          <RangeBar
            value={100 * (pool - baseline)}
            lo={100 * lower}
            hi={100 * upper}
            limit={100 * Math.max(Math.abs(lower), Math.abs(upper))}
            labels
          />
        </figure>
        <Versus
          title="Average score, better bracket"
          before={best}
          after={score}
          show={(v) => v.toFixed(1)}
        />
      </div>
      <Evidence ids={ids} changes={source.changes} size={size} />
      <Hint term="How we tested this">
        {`${trials.toLocaleString("en-US")} simulated tournaments, ${size} people with two entries each. Tied winners split first place. Opponents are simulated and manual edits are not counted.`}
      </Hint>
    </details>
  );
}
