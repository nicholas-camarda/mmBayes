import { Evidence, type Change } from "./Evidence";
import { Hint } from "../components/Hint";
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
  estimates: Record<PoolSize, Estimate>;
  changes: Change[];
};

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
  const points = (v: number) => (v > 0 ? "+" : "") + (100 * v).toFixed(2);
  const verdict =
    lower > 0
      ? "Pool pair ahead in this replay"
      : upper < 0
        ? "Best Score ahead in this replay"
        : "Too close to call";
  return (
    <details className="replay" key={size}>
      <summary>{verdict} · Strategy summary</summary>
      <p>
        Starting pair only · {trials.toLocaleString("en-US")} simulated tournaments · {size} people,
        two entries each. Tied winners split first place equally.
      </p>
      <h3>
        First-place share
        <Hint term="Sharing first place">
          If three brackets tie for first and two are yours, your pair gets two thirds of a win.
          Average that credit across all simulations.
        </Hint>
      </h3>
      <div className="share">
        <span>
          Best Score<b>{(baseline * 100).toFixed(2)}%</b>
        </span>
        <span>→</span>
        <span>
          Pool pair<b>{(pool * 100).toFixed(2)}%</b>
        </span>
      </div>
      <p>
        Change of {points(pool - baseline)} percentage points. The 95% simulation range runs from{" "}
        {points(lower)} to {points(upper)} points.
      </p>
      <p>
        Average score of your better bracket went from {best.toFixed(2)} to {score.toFixed(2)}.
        These estimates describe the original pair under one simulated opponent mix. Manual edits
        and actual pool results are excluded.
      </p>
      <Evidence ids={ids} changes={source.changes} size={size} />
    </details>
  );
}
