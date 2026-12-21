import { useEffect, useMemo, useState } from "react";
import type { BracketPayload } from "../types/payload";
import { buildBracketModel, matchup, solve } from "../lib/bracketModel";
import { BracketBoard } from "../components/builder/BracketBoard";
import { EntryGuide } from "../components/builder/EntryGuide";
import { DecisionPanel } from "../components/builder/DecisionPanel";
import { ModelViews } from "../components/builder/ModelViews";
import { ResultsView } from "../components/builder/ResultsView";
import { hasResults } from "../lib/results";
import { startingBracket, useEntries } from "../components/builder/useEntries";
import { signed } from "../components/builder/format";
import { CountControl } from "../components/builder/CountControl";
import "../styles/builder.css";

export function BracketApp({ payload }: { payload: BracketPayload }) {
  const builder = payload.builder;
  const model = useMemo(() => buildBracketModel(builder), [builder]);
  const teams = useMemo(() => Object.fromEntries(builder.teams.map((t) => [t.team, t])), [builder]);
  const best = useMemo(() => solve(model, {})!, [model]);
  const {
    entries,
    active,
    setActiveId,
    pick,
    undo,
    reset,
    addEntry,
    setCount,
    cancelGeneration,
    previewLocks,
    generating,
    score: countScore,
    personalCount,
    isBenchmark,
    removeEntry,
    saveState,
    restoreSharedCopy,
    recoveryError,
    recordSubmission,
    notice,
  } = useEntries(builder, model);
  const [selected, setSelected] = useState<string | null>(null);
  /** Brackets can share a champion; say how a later one differs from the first. */
  const sameChampionNote = (entry: (typeof entries)[number]) => {
    const first = entries.find((other) => other.solution.champion === entry.solution.champion);
    if (!first || first.id === entry.id) return undefined;
    const differing = model.games.filter(
      (game) =>
        game.round !== "First Four" &&
        first.solution.picks[game.id] !== entry.solution.picks[game.id],
    ).length;
    return `Same champion as entry ${first.id}; ${differing} game${differing === 1 ? "" : "s"} picked differently.`;
  };
  const showResults = useMemo(() => hasResults(builder), [builder]);
  const [view, setView] = useState<"bracket" | "entry" | "model" | "results">(
    builder.season_scores && showResults ? "results" : "bracket",
  );
  const [panelOpen, setPanelOpen] = useState(false);

  const startPicks = useMemo(
    () => startingBracket(builder, model, active).picks,
    [builder, model, active],
  );
  const [finalA, finalB] = matchup(model.root, active.solution.picks);
  const recommended = builder.entries.find((record) => record.id === active.id);
  const frozen =
    !active.ownPicks && active.solution.champion === recommended?.champion
      ? builder.frozen_entries?.entries.find((record) => record.id === active.id)
      : undefined;
  const prediction =
    frozen ??
    builder.title_tiebreakers.find(
      (t) => (t.a === finalA && t.b === finalB) || (t.a === finalB && t.b === finalA),
    );
  const tiebreaker = prediction?.tiebreaker;
  const finalScore =
    prediction?.winner_score != null && prediction.runner_up_score != null
      ? {
          champion: active.solution.champion,
          runnerUp: active.solution.champion === finalA ? finalB : finalA,
          winnerScore: prediction.winner_score,
          runnerUpScore: prediction.runner_up_score,
        }
      : undefined;
  const savedScore = active.submittedPicks ? active.submittedFinalScore : finalScore;

  // Escape closes the phone drawer and returns focus to the game it was opened from.
  useEffect(() => {
    if (!panelOpen) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== "Escape") return;
      setPanelOpen(false);
      if (selected) document.querySelector<HTMLElement>(`[data-game="${selected}"]`)?.focus();
    };
    window.addEventListener("keydown", onKey);
    return () => window.removeEventListener("keydown", onKey);
  }, [panelOpen, selected]);

  const select = (gameId: string | null) => {
    setSelected(gameId);
    setPanelOpen(gameId !== null);
  };

  const downloadPicks = (submitted: boolean) => {
    const csvScore = submitted ? savedScore : finalScore;
    const picks = submitted ? active.submittedPicks! : active.solution.picks;
    const csvTiebreaker = submitted ? active.submittedTiebreaker : tiebreaker;
    const rows = model.games
      .filter((g) => g.round !== "First Four")
      .map((g) => [g.round, g.region, g.index, ...matchup(g, picks), picks[g.id]]);
    if (csvScore) {
      rows.push(
        ["championship_winner_score", "", "", csvScore.champion, "", String(csvScore.winnerScore)],
        [
          "championship_runner_up_score",
          "",
          "",
          csvScore.runnerUp,
          "",
          String(csvScore.runnerUpScore),
        ],
      );
    }
    const csv = [["round", "region", "game", "team_a", "team_b", "pick"], ...rows]
      .map((row) => row.map((v) => `"${String(v).replace(/"/g, '""')}"`).join(","))
      .concat(`"tiebreaker","","","","","${csvTiebreaker ?? ""}"`)
      .join("\n");
    const url = URL.createObjectURL(new Blob([csv], { type: "text/csv" }));
    const link = document.createElement("a");
    link.href = url;
    link.download = `mmbayes_${payload.bracket_year}_entry_${active.id}${submitted ? "_submitted" : ""}.csv`;
    link.click();
    URL.revokeObjectURL(url);
  };

  return (
    <div className="bb-root">
      <header className={view === "entry" ? "bb-header bb-copy" : "bb-header"}>
        <div className="bb-title">
          <h1>{payload.bracket_year} bracket</h1>
          <nav className="bb-viewtabs" aria-label="View">
            <button
              type="button"
              aria-pressed={view === "bracket"}
              onClick={() => setView("bracket")}
            >
              Bracket
            </button>
            <button
              type="button"
              aria-pressed={view === "entry"}
              onClick={() => {
                setPanelOpen(false);
                setView("entry");
              }}
            >
              Enter on ESPN
            </button>
            <button type="button" aria-pressed={view === "model"} onClick={() => setView("model")}>
              How the model sees it
            </button>
            {showResults && (
              <button
                type="button"
                aria-pressed={view === "results"}
                onClick={() => setView("results")}
              >
                Results
              </button>
            )}
            <a href="technical.html">Diagnostics</a>
          </nav>
        </div>
        <div className="bb-entries" role="tablist" aria-label="Entries">
          {entries.map((entry) => (
            <span
              key={entry.id}
              className={`bb-entrytab${entry.id === active.id ? " is-active" : ""}`}
            >
              <button
                type="button"
                role="tab"
                aria-selected={entry.id === active.id}
                title={sameChampionNote(entry)}
                onClick={() => setActiveId(entry.id)}
              >
                {isBenchmark(entry) ? "Official" : builder.frozen_entries ? "Personal" : "Entry"}{" "}
                {entry.id}
                {isBenchmark(entry) && (entry.submittedPicks || entry.ownPicks > 0)
                  ? entry.submittedPicks
                    ? " (submitted)"
                    : " (edited)"
                  : ""}
                : {entry.solution.champion}
              </button>
              {view !== "entry" &&
                entries.length > 1 &&
                !entry.submittedPicks &&
                !builder.frozen_entries?.entries.some((e) => e.id === entry.id) && (
                  <button
                    type="button"
                    className="bb-remove"
                    disabled={!!generating}
                    aria-label={`Remove entry ${entry.id}`}
                    onClick={() => removeEntry(entry.id)}
                  >
                    ×
                  </button>
                )}
            </span>
          ))}
          {view !== "entry" && !builder.entry_sets && (
            <button type="button" className="bb-add" onClick={addEntry} disabled={!!generating}>
              + Add entry
            </button>
          )}
        </div>
        {view !== "entry" && builder.entry_sets && (
          <CountControl
            count={personalCount}
            poolOptions={!!builder.entry_sets.pool_pairs}
            generating={generating}
            score={countScore}
            personalLabel={builder.frozen_entries ? "personal" : undefined}
            onSet={setCount}
            onCancel={cancelGeneration}
          />
        )}
        {view !== "entry" && (
          <>
            <div className="bb-kpis bb-headkpis">
              <div>
                <strong>{active.solution.score.toFixed(1)}</strong>
                <span>{active.submittedPicks ? "Draft expected pts" : "expected pts"}</span>
              </div>
              <div>
                <strong>{signed(active.solution.score - best.score)}</strong>
                <span>vs best possible</span>
              </div>
              <div>
                <strong>{active.ownPicks}</strong>
                <span>your changes</span>
              </div>
              {savedScore ? (
                <div
                  role="group"
                  aria-label="ESPN championship tiebreaker"
                  className="bb-final-scores"
                >
                  <span>
                    {active.submittedPicks ? "Submitted score" : "ESPN championship tiebreaker"}
                  </span>
                  <strong>
                    {savedScore.champion} {savedScore.winnerScore}
                  </strong>
                  <strong>
                    {savedScore.runnerUp} {savedScore.runnerUpScore}
                  </strong>
                </div>
              ) : (
                <div>
                  <strong>
                    {(active.submittedPicks ? active.submittedTiebreaker : tiebreaker) ?? "–"}
                  </strong>
                  <span>{active.submittedPicks ? "Submitted tiebreaker" : "tiebreaker"}</span>
                </div>
              )}
            </div>
            <div className="bb-actions">
              <button
                type="button"
                onClick={undo}
                disabled={!active.history.length || !!generating}
              >
                Undo
              </button>
              <button type="button" onClick={reset} disabled={!active.ownPicks || !!generating}>
                Reset entry
              </button>
              <button type="button" onClick={() => downloadPicks(!!active.submittedPicks)}>
                {active.submittedPicks ? "Download submitted picks" : "Download picks"}
              </button>
              {active.submittedPicks && (
                <button type="button" onClick={() => downloadPicks(false)}>
                  Download draft picks
                </button>
              )}
              <button
                type="button"
                onClick={() => recordSubmission(tiebreaker, finalScore)}
                disabled={!!active.submittedPicks || !!generating}
              >
                {active.submittedPicks
                  ? saveState === "pending"
                    ? "Saving…"
                    : saveState === "failed"
                      ? "Save unconfirmed"
                      : "Submitted picks recorded"
                  : "Record submitted picks"}
              </button>
            </div>
          </>
        )}
        {saveState === "failed" && (
          <div className="bb-notice bb-entry-notice" role="alert">
            {recoveryError ?? "Changes not saved. Storage is unavailable or has changed."} Download
            your picks from Bracket before closing this tab.
            {restoreSharedCopy && (
              <button type="button" disabled={!!generating} onClick={restoreSharedCopy}>
                Use saved brackets
              </button>
            )}
          </div>
        )}
        {notice && !panelOpen && (
          <div className="bb-notice bb-entry-notice" role="status">
            {notice}
          </div>
        )}
      </header>

      {view === "entry" ? (
        <EntryGuide
          year={payload.bracket_year}
          model={model}
          entries={entries}
          active={active}
          score={finalScore}
          total={tiebreaker}
        />
      ) : view === "bracket" ? (
        <div className="bb-layout">
          <main>
            <p className="bb-intro">
              The bracket is filled with the model's picks. Click any game to see the evidence and
              change the pick; games that depended on it refill with the best remaining choices.
              Bold is the pick; purple marks your changes; an amber dot marks a close call.
            </p>
            <BracketBoard
              model={model}
              picks={active.solution.picks}
              locks={active.locks}
              startPicks={startPicks}
              selected={selected}
              onSelect={select}
            />
          </main>
          <div className={panelOpen ? "bb-panel-wrap is-open" : "bb-panel-wrap"}>
            <DecisionPanel
              model={model}
              teams={teams}
              picks={active.solution.picks}
              locks={previewLocks}
              score={active.solution.score}
              bestPick={startPicks}
              selected={selected}
              notice={panelOpen ? notice : null}
              onSelect={select}
              onPick={pick}
              onClose={() => setPanelOpen(false)}
            />
          </div>
        </div>
      ) : view === "model" ? (
        <ModelViews builder={builder} model={model} teams={teams} />
      ) : (
        <ResultsView
          builder={builder}
          model={model}
          entries={entries.map((entry) => ({
            ...entry,
            official: isBenchmark(entry),
            edited: entry.ownPicks > 0,
          }))}
          activeId={active.id}
        />
      )}
    </div>
  );
}
