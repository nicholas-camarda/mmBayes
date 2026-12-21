import { useRef, useState } from "react";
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
declare global {
  interface Window {
    replayPreview?: { year: number; estimates: Record<PoolSize, Estimate>; changes: string[] };
  }
}

export function Replay({ size, year }: { size: PoolSize; year: number }) {
  const source = window.replayPreview;
  const result = source?.year === year ? source.estimates[size] : undefined;
  if (!result) return null;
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
      <h3>First-place share</h3>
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
      {size === 10 ? (
        <Evidence />
      ) : (
        <p>Individual switch estimates are available for the 10-person replay only.</p>
      )}
    </details>
  );
}

export function Evidence({ game }: { game?: string }) {
  const dialog = useRef<HTMLDialogElement>(null);
  const [loaded, setLoaded] = useState(false);
  const index = game ? (window.replayPreview?.changes.indexOf(game) ?? -1) : 0;
  if (index < 0) return null;
  return (
    <>
      <button
        className="why"
        type="button"
        onClick={() => {
          setLoaded(true);
          dialog.current?.showModal();
        }}
      >
        {game ? "Why this pick?" : "Explore all six picks"} ↗
      </button>
      <dialog
        ref={dialog}
        className="evidence"
        aria-label="Starting pair evidence"
        onClose={() => setLoaded(false)}
      >
        <button type="button" onClick={() => dialog.current?.close()}>
          ← Return to bracket
        </button>
        {loaded && <iframe title="Why this pick?" src={"./evidence.html#" + index} />}
      </dialog>
    </>
  );
}
