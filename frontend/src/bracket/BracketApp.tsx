import { Hint } from "../components/Hint";
import { Replay } from "./Replay";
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
import { comparePool, StrategyChanges, type PoolSize } from "../components/builder/StrategyChanges";
import { CountControl } from "../components/builder/CountControl";
import "../styles/builder.css";

export function BracketApp({ payload }: { payload: BracketPayload }) {
  const builder = payload.builder;
  const evidence = builder.entry_sets?.pool_evidence;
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

  const [configuring, configure] = useState(false);
  const [applied, setApplied] = useState<PoolSize>();
  const [highlight, setHighlight] = useState(true);
  const [changes, setChanges] = useState(true);
  const comparison = comparePool(
    builder.entry_sets,
    model,
    entries.filter((e) => !isBenchmark(e)),
    applied,
  );
  const current = comparison?.groups.find((g) => g.id === active.id);
  const showList = () => {
    setSelected(null);
    setChanges(true);
    setPanelOpen(true);
    document.getElementById("decisions-heading")?.focus();
  };
  useEffect(() => {
    if (panelOpen && !selected && changes) document.getElementById("decisions-heading")?.focus();
  }, [panelOpen, selected, changes]);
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
      if (document.querySelector("dialog[open]") || event.key !== "Escape") return;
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
          <Hint term="Two ways to choose">
            Best Score tries to get one of your brackets as many points as possible. Pool mode asks
            how often your pair finishes first against other entries.
          </Hint>
          {evidence && (
            <small>
              {evidence.captured_at
                ? "ESPN picks as of " +
                  new Date(evidence.captured_at).toLocaleString("en-US", {
                    weekday: "short",
                    hour: "numeric",
                    minute: "2-digit",
                    timeZone: "America/New_York",
                  }) +
                  " ET"
                : "Public pick simulation"}
            </small>
          )}
          {!builder.entry_sets?.pool_pairs && builder.frozen_entries && (
            <small>Pool strategies come in a separate copy</small>
          )}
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
            <button
              aria-label="How the model sees it"
              type="button"
              aria-pressed={view === "model"}
              onClick={() => setView("model")}
            >
              <span className="long">How the model sees it</span>
              <span className="short" aria-hidden="true">
                Model
              </span>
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
                {view === "bracket" && comparison && !isBenchmark(entry) && (
                  <small>
                    {" "}
                    · {comparison.groups.find((g) => g.id === entry.id)?.changes.length} changed
                  </small>
                )}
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
          <div className="strategy-control">
            {comparison && (
              <button
                type="button"
                aria-expanded={configuring}
                onClick={() => configure(!configuring)}
              >
                Strategy ·{" "}
                {comparison.size
                  ? comparison.size + " people" + (comparison.size === 500 ? "" : " · experimental")
                  : "Pool pair"}{" "}
                · 2 each {configuring ? "▴" : "▾"}
              </button>
            )}
            <div hidden={!!comparison && !configuring && !generating}>
              <CountControl
                count={personalCount}
                poolOptions={!!builder.entry_sets.pool_pairs}
                generating={generating}
                score={countScore}
                personalLabel={builder.frozen_entries ? "personal" : undefined}
                initialSize={comparison?.size}
                onSet={async (count, size) => {
                  const result = await setCount(count, size);
                  if (result.ok) {
                    setApplied(size);
                    configure(false);
                    setSelected(null);
                    setPanelOpen(false);
                    setChanges(true);
                    setHighlight(true);
                  }
                  return result;
                }}
                onCancel={cancelGeneration}
              />
            </div>
          </div>
        )}
        {view !== "entry" && (
          <>
            <details
              className="entry-tools"
              key={comparison ? "pool" : "score"}
              open={
                !comparison || !!generating || saveState === "failed" || saveState === "pending"
              }
            >
              <summary>
                Entry tools · {active.solution.score.toFixed(1)} expected pts · Score &amp;
                tiebreaker
              </summary>
              <Hint term="Expected points">
                Imagine scoring this entry in thousands of possible tournaments. This is its average
                score. A riskier pick can lower that average and still help you finish first.
              </Hint>
              <div className="bb-kpis bb-headkpis">
                <div>
                  <strong>{active.solution.score.toFixed(1)}</strong>
                  <span>{active.submittedPicks ? "Draft expected pts" : "expected pts"}</span>
                </div>
                <div>
                  <strong>{signed(active.solution.score - best.score)}</strong>
                  <span>vs highest expected single score</span>
                </div>
                <div>
                  <strong>{active.ownPicks}</strong>
                  <span>{builder.entry_sets?.pool_pairs ? "Manual edits" : "your changes"}</span>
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
            </details>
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
            {comparison ? (
              <div className="bb-compare">
                <div aria-live="polite">
                  <small>
                    {comparison.size
                      ? `${comparison.size} people · `
                      : `Matches pools of ${comparison.matches.join(" and ")} · `}
                    Starting pair vs Best Score
                  </small>
                  <div>
                    <strong>
                      {comparison.total} of {comparison.slots} picks changed
                    </strong>
                    {comparison.same ? " · Both champions stayed the same" : ""}
                  </div>
                  {comparison.edited > 0 && (
                    <div>
                      Your draft changed {comparison.edited} of these picks. Green marks only those
                      still in place.
                    </div>
                  )}
                </div>
                <label>
                  <input
                    type="checkbox"
                    checked={highlight}
                    onChange={(e) => setHighlight(e.target.checked)}
                  />{" "}
                  Highlight changes
                </label>
                <button type="button" onClick={showList}>
                  View changes
                </button>
                {comparison.size && (
                  <Replay
                    ids={comparison.groups.map((g) => g.id)}
                    source={evidence}
                    size={comparison.size}
                    year={payload.bracket_year}
                  />
                )}
              </div>
            ) : (
              <details className="bb-intro">
                <summary>How to read and edit your bracket</summary>
                Click any game to see why or change the pick. Later games refill to match. Bold is
                the pick, purple is your change and an amber dot is a close call.
              </details>
            )}
            <BracketBoard
              poolChanges={
                highlight && current
                  ? new Map(current.changes.map((c) => [c.id, c.before]))
                  : undefined
              }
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
              showChanges={changes}
              comparison={
                comparison && (
                  <>
                    <div className="bb-panel-nav">
                      <button type="button" onClick={() => setChanges(!changes)}>
                        {changes ? "Close calls" : "Strategy changes"}
                      </button>
                      <button
                        type="button"
                        className="bb-close"
                        onClick={() => setPanelOpen(false)}
                      >
                        Close
                      </button>
                    </div>
                    {changes && (
                      <StrategyChanges
                        evidence={evidence}
                        comparison={comparison}
                        jump={(entry, id) => {
                          setActiveId(entry);
                          select(id);
                          requestAnimationFrame(() =>
                            document
                              .querySelector<HTMLElement>(`[data-game="${id}"]`)
                              ?.scrollIntoView?.({ block: "center", inline: "nearest" }),
                          );
                        }}
                      />
                    )}
                  </>
                )
              }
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
