import { useState } from "react";
import { favoriteBracket, matchup, ROUNDS, type BracketModel } from "../../lib/bracketModel";
import type { EntryView, FinalScore } from "./useEntries";
import { signed } from "./format";

interface Props {
  visible: boolean;
  model: BracketModel;
  active: EntryView;
  entries: EntryView[];
  score?: FinalScore;
  total?: number;
}

/** Progress lives only in this tab. Changing a matchup invalidates its check. */
export function EntryGuide({ visible, model, active, entries, score, total }: Props) {
  const [compare, setCompare] = useState(false);
  const [checked, setChecked] = useState<Record<string, string>>({});
  if (!visible) return null;
  const picks = active.solution.picks;
  const games = ROUNDS.slice(1).flatMap((round) => model.games.filter((g) => g.round === round));
  const key = (id: string) => active.id + "|" + id;
  const signature = (g: (typeof games)[number]) =>
    JSON.stringify([...matchup(g, picks), picks[g.id]]);
  const done = (g: (typeof games)[number]) => checked[key(g.id)] === signature(g);
  const favorites = favoriteBracket(model);
  const others = entries.filter((e) => e.id !== active.id);
  const differences = games.filter(
    (g) =>
      others.some((e) => e.solution.picks[g.id] !== picks[g.id]) ||
      favorites.picks[g.id] !== picks[g.id],
  );
  return (
    <main className="bb-guide">
      <div className="bb-guide-title">
        <h2>
          Entry {active.id} · {active.submittedPicks ? "Editable draft" : "Your picks"}
        </h2>
        <button type="button" onClick={() => setCompare(!compare)}>
          {compare ? "Back to checklist" : "Compare entries"}
        </button>
      </div>
      {compare ? (
        <>
          <p>
            Drafts compared with picking the favorite in every game. Differences are in expected
            points relative to Entry {active.id}.
          </p>
          <div className="bb-summary">
            {entries.map((e) => (
              <div key={e.id}>
                Entry {e.id} · {e.solution.champion}
                <strong>
                  {e.solution.score.toFixed(1)} ({signed(e.solution.score - active.solution.score)})
                </strong>
              </div>
            ))}
            <div>
              Favorites
              <strong>
                {favorites.score.toFixed(1)} ({signed(favorites.score - active.solution.score)})
              </strong>
            </div>
          </div>
          <h3>
            {differences.length} {differences.length === 1 ? "game" : "games"} with different picks
          </h3>
          {differences.map((g) => (
            <section key={g.id} className="bb-diff">
              <small>
                {g.round} · {g.region} · Game {g.index}
              </small>
              {entries.map((e) => (
                <div key={e.id}>
                  Entry {e.id}
                  <strong>{e.solution.picks[g.id]}</strong>
                </div>
              ))}
              <div>
                Favorites<strong>{favorites.picks[g.id]}</strong>
              </div>
            </section>
          ))}
        </>
      ) : (
        <>
          <p>
            Copy picks into ESPN manually. Checks clear on reload. Record your submission here only
            after entering it on ESPN.
          </p>
          <div className="bb-guide-score">
            <strong>{active.submittedPicks ? "Draft" : "Championship"} score</strong>
            {score ? (
              <span>
                {score.champion} {score.winnerScore} – {score.runnerUp} {score.runnerUpScore}
              </span>
            ) : (
              <span>Total {total ?? "unavailable"}</span>
            )}
          </div>
          <h3>
            {games.filter(done).length} of {games.length} copied
          </h3>
          {ROUNDS.slice(1).map((round) => {
            const rows = games.filter((g) => g.round === round);
            return (
              <details key={round} open={round === "Round of 64"}>
                <summary>
                  {round}{" "}
                  <span>
                    {rows.filter(done).length} / {rows.length}
                  </span>
                </summary>
                {rows.map((g, i) => {
                  const winner = picks[g.id];
                  const [a, b] = matchup(g, picks);
                  return (
                    <div key={g.id}>
                      {rows[i - 1]?.region !== g.region && <h4>{g.region}</h4>}
                      <label>
                        <input
                          type="checkbox"
                          checked={done(g)}
                          onChange={(event) =>
                            setChecked({
                              ...checked,
                              [key(g.id)]: event.target.checked ? signature(g) : "",
                            })
                          }
                        />
                        <strong>{winner}</strong>
                        <span>vs {winner === a ? b : a}</span>
                      </label>
                    </div>
                  );
                })}
              </details>
            );
          })}
        </>
      )}
    </main>
  );
}
