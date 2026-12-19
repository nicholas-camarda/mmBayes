import { useId, useState } from "react";
import type { CountResult, Progress } from "./useEntries";

/** Chooses how many brackets to enter; the brackets are chosen together for the best score. */
export function CountControl({
  count,
  generating,
  score,
  personalLabel,
  onSet,
  onCancel,
}: {
  count: number;
  generating: Progress | null;
  /** Names the user's own brackets when official deliveries share the tabs. */
  personalLabel?: string;
  score: { kind: "exact" | "independent"; value: number; v1?: number } | null;
  onSet: (requested: number) => Promise<CountResult>;
  onCancel: () => void;
}) {
  // null follows the count shown, so removing an entry or loading a save updates the field.
  const [typed, setDraft] = useState<string | null>(null);
  // No count is offered until the user has chosen one: a delivery starts with none of their own.
  const draft = typed ?? (count > 0 ? String(count) : "");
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
        placeholder="1"
        value={draft}
        aria-describedby={messageId}
        aria-invalid={result?.ok === false}
        onChange={(event) => setDraft(event.target.value)}
      />
      <button type="submit" disabled={!!generating}>
        {generating
          ? "Choosing…"
          : draft.trim()
            ? `Show ${draft.trim()} ${draft.trim() === "1" ? "bracket" : "brackets"}`
            : "Show brackets"}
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
            ? `${personalLabel ? `Your ${personalLabel} bracket's expected score` : "Expected score of this bracket"}: ${score.value.toFixed(1)} pts.`
            : `Independent estimate of the best score among these: ${score.value.toFixed(1)} pts` +
              (score.v1 !== undefined ? ` (one per champion: ${score.v1.toFixed(1)}).` : ".")}
        </span>
      )}
    </form>
  );
}
