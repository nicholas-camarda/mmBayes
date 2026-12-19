import { useId, useState } from "react";
import type { CountResult, Progress } from "./useEntries";

/** Chooses how many brackets to enter; the brackets are chosen together for the best score. */
export function CountControl({
  count,
  generating,
  score,
  onSet,
  onCancel,
}: {
  count: number;
  generating: Progress | null;
  score: { kind: "exact" | "independent"; value: number; v1?: number } | null;
  onSet: (requested: number) => Promise<CountResult>;
  onCancel: () => void;
}) {
  // null follows the count shown, so removing an entry or loading a save updates the field.
  const [typed, setDraft] = useState<string | null>(null);
  const draft = typed ?? String(count);
  const [result, setResult] = useState<CountResult | null>(null);
  const inputId = useId();
  const messageId = useId();

  const submit = async (event: React.FormEvent) => {
    event.preventDefault();
    const text = draft.trim();
    const requested = /^\d+$/.test(text) ? Number(text) : NaN;
    const outcome = await onSet(requested);
    setResult(outcome);
    if (outcome.ok) setDraft(null);
  };

  return (
    <form className="bb-count" onSubmit={submit} noValidate>
      <label htmlFor={inputId}>Brackets to enter</label>
      <input
        id={inputId}
        type="text"
        inputMode="numeric"
        value={draft}
        aria-describedby={messageId}
        aria-invalid={result?.ok === false}
        onChange={(event) => setDraft(event.target.value)}
      />
      <button type="submit" disabled={!!generating}>
        {generating ? "Choosing…" : `Show ${draft.trim() || "…"}`}
      </button>
      {generating && (
        <button type="button" onClick={onCancel}>
          Cancel
        </button>
      )}
      <span
        id={messageId}
        className={result?.ok === false ? "bb-count-error" : "bb-count-note"}
        role={result?.ok === false ? "alert" : "status"}
      >
        {generating
          ? `Choosing brackets together (${generating.moves} improvements so far). Your entries stay as they are until this finishes.`
          : (result?.message ?? "Any whole number. Picks must differ; champions may repeat.")}
      </span>
      {score && !generating && (
        <span className="bb-count-note">
          {score.kind === "exact"
            ? `Expected score of this bracket: ${score.value.toFixed(1)} pts.`
            : `Independent estimate of the best score among these: ${score.value.toFixed(1)} pts` +
              (score.v1 !== undefined ? ` (one per champion: ${score.v1.toFixed(1)}).` : ".")}
        </span>
      )}
    </form>
  );
}
