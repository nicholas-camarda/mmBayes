import { Hint } from "../Hint";
import { useMemo } from "react";
import type { BuilderPayload } from "../../types/payload";
import type { BracketModel, Picks } from "../../lib/bracketModel";
import {
  MAIN_BRACKET_GAMES,
  playOut,
  scoreEntry,
  yearCalibration,
  type YearCalibration,
} from "../../lib/results";
import { BracketBoard } from "./BracketBoard";
import { pct } from "./format";

interface Entry {
  id: number;
  solution: { picks: Picks; champion: string };
  submittedPicks?: Picks;
  /** One of the two archived official entries; scored above from the delivery. */
  official?: boolean;
  /** The user has changed this entry's picks from its starting bracket. */
  edited?: boolean;
}

interface Props {
  builder: BuilderPayload;
  model: BracketModel;
  entries: Entry[];
  activeId: number;
}

const MAX_POINTS = (points: Record<string, number>) =>
  (points["Round of 64"] ?? 0) * 32 +
  (points["Round of 32"] ?? 0) * 16 +
  (points["Sweet 16"] ?? 0) * 8 +
  (points["Elite 8"] ?? 0) * 4 +
  (points["Final Four"] ?? 0) * 2 +
  (points["Championship"] ?? 0);

export function ResultsView({ builder, model, entries, activeId }: Props) {
  const active = entries.find((entry) => entry.id === activeId) ?? entries[0];
  const played = useMemo(
    () => playOut(model, builder.results, active.solution.picks),
    [model, builder.results, active.solution.picks],
  );
  const scoredPicks = active.submittedPicks ?? active.solution.picks;
  const scores = entries.map((entry) => {
    const picks = entry.submittedPicks ?? entry.solution.picks;
    return { entry, champion: picks[model.root.id], ...scoreEntry(model, played, picks) };
  });
  const calibration = useMemo(() => yearCalibration(model, played), [model, played]);
  const complete = played.played === MAIN_BRACKET_GAMES;
  const outcome = (gameId: string) =>
    played.winners[gameId] === undefined
      ? ("pending" as const)
      : played.winners[gameId] === scoredPicks[gameId]
        ? ("hit" as const)
        : ("miss" as const);

  return (
    <div className="bb-views">
      {builder.season_scores && <DeliveredScores scores={builder.season_scores} />}
      <section className="bb-card bb-wide" aria-labelledby="results-scores">
        <h2 id="results-scores">
          {builder.season_scores
            ? "Your draft and recorded submission scores"
            : "How the entries scored"}
        </h2>
        <Hint term="Scoring">
          Correct picks earn more in later rounds. A championship pick can outweigh several correct
          early picks. A recorded entry keeps the picks you marked as submitted.
        </Hint>
        <p className="bb-note">
          {complete
            ? `All ${MAIN_BRACKET_GAMES} main-bracket games are played.`
            : `${played.played} of ${MAIN_BRACKET_GAMES} main-bracket games are played.`}{" "}
          Recorded submissions use the saved picks. Draft scores follow the editable bracket. Each
          pick earns its round's points when that team wins the game ({MAX_POINTS(model.points)}{" "}
          points in all).
          {complete ? "" : " Max possible adds every remaining pick whose team is still in."}
        </p>
        <table className="bb-results">
          <thead>
            <tr>
              <th scope="col">Entry</th>
              <th scope="col">Champion pick</th>
              <th scope="col">Points</th>
              <th scope="col">Correct picks</th>
              {!complete && <th scope="col">Max possible</th>}
            </tr>
          </thead>
          <tbody>
            {scores.map(({ entry, champion, points, correct, maxPossible, championAlive }) => (
              <tr key={entry.id} className={entry.id === active.id ? "is-active" : undefined}>
                <th scope="row">
                  {entry.official ? "Official" : builder.frozen_entries ? "Personal" : "Entry"}{" "}
                  {entry.id}{" "}
                  <span className="bb-note">
                    {entry.submittedPicks
                      ? "Submitted"
                      : entry.official && !entry.edited
                        ? "Archived"
                        : "Draft"}
                  </span>
                </th>
                <td>
                  {champion}{" "}
                  <span className={championAlive ? "bb-hit" : "bb-miss"}>
                    {complete ? (championAlive ? "won" : "lost") : championAlive ? "alive" : "out"}
                  </span>
                </td>
                <td>{points}</td>
                <td>
                  {correct} of {played.played}
                </td>
                {!complete && <td>{maxPossible}</td>}
              </tr>
            ))}
          </tbody>
        </table>
      </section>

      {calibration && <CalibrationCard calibration={calibration} />}

      <section className="bb-wide" aria-labelledby="results-bracket">
        <h2 id="results-bracket" className="bb-section-title">
          The bracket as played, scored for entry {active.id}
        </h2>
        <p className="bb-note">
          Bold is the team that won. Green means entry {active.id} picked it, red means it did not
          {complete ? "" : ", and grey games are not played yet (shown with a projected winner)"}.
          Percentages are the model's chances for the matchup that happened.
        </p>
        <BracketBoard
          model={model}
          picks={played.picks}
          locks={{}}
          startPicks={played.picks}
          selected={null}
          onSelect={() => undefined}
          outcome={outcome}
        />
      </section>
    </div>
  );
}

function DeliveredScores({ scores }: { scores: NonNullable<BuilderPayload["season_scores"]> }) {
  return (
    <section className="bb-card bb-wide" aria-labelledby="delivered-scores">
      <h2 id="delivered-scores">How the delivered brackets scored</h2>
      <p className="bb-note">
        {scores.played} of {MAIN_BRACKET_GAMES} games complete. The favorites bracket picks the
        model favorite in each matchup and was saved with the entries.
      </p>
      <table className="bb-results">
        <thead>
          <tr>
            <th scope="col">Bracket</th>
            <th scope="col">Champion pick</th>
            <th scope="col">Points (vs. favorites)</th>
            <th scope="col">Correct picks</th>
          </tr>
        </thead>
        <tbody>
          {scores.entries.map((entry) => (
            <tr key={entry.id}>
              <th scope="row">Entry {entry.id}</th>
              <td>{entry.champion}</td>
              <td>
                {entry.points}{" "}
                <span className="bb-note">
                  ({entry.points_vs_favorites > 0 ? "+" : ""}
                  {entry.points_vs_favorites})
                </span>
              </td>
              <td>
                {entry.correct} of {scores.played}
              </td>
            </tr>
          ))}
          <tr>
            <th scope="row">Favorites baseline</th>
            <td>{scores.favorites.champion}</td>
            <td>{scores.favorites.points}</td>
            <td>
              {scores.favorites.correct} of {scores.played}
            </td>
          </tr>
        </tbody>
      </table>
      {scores.complete && (
        <p>
          <a href="../season_results.md">Download final results report</a>
        </p>
      )}
    </section>
  );
}

function CalibrationCard({ calibration }: { calibration: YearCalibration }) {
  const { bins } = calibration;
  const W = 560,
    rowH = 34,
    L = 92,
    R = 52,
    T = 8,
    B = 34;
  const H = T + B + rowH * bins.length;
  const maxGames = Math.max(...bins.map((bin) => bin.games));
  const xs = (n: number) => L + ((W - L - R) * n) / maxGames;
  const step = maxGames > 20 ? 10 : maxGames > 8 ? 5 : 2;
  const ticks = Array.from({ length: Math.floor(maxGames / step) + 1 }, (_, i) => i * step);
  return (
    <section className="bb-card bb-wide" aria-labelledby="results-calibration">
      <h2 id="results-calibration">Were this year's probabilities honest?</h2>
      <p className="bb-note">
        Each row groups the {calibration.games} main-bracket games played by the favorite's chance
        in the matchup that happened. The bar is the range of favorite wins the model expected and
        the dot is how many favorites actually won; if the model's chances were right, each dot
        would land inside its bar 9 times in 10. Favorites won {pct(calibration.favoriteWinRate)} of
        these games; log loss {calibration.logLoss.toFixed(3)}, Brier score{" "}
        {calibration.brier.toFixed(3)} (lower is better for both).
      </p>
      <svg
        viewBox={`0 0 ${W} ${H}`}
        role="img"
        aria-label="Expected and actual favorite wins by chance"
      >
        {ticks.map((n) => (
          <g key={n}>
            <line x1={xs(n)} x2={xs(n)} y1={T} y2={H - B} className="bb-grid" />
            <text x={xs(n)} y={H - B + 14} textAnchor="middle">
              {n}
            </text>
          </g>
        ))}
        <text x={(L + W - R) / 2} y={H - 4} textAnchor="middle">
          Games the favorite won
        </text>
        {bins.map((bin, i) => {
          const y = T + rowH * i + rowH / 2;
          return (
            <g key={bin.label}>
              <text x={L - 8} y={y + 4} textAnchor="end" className="bb-label">
                {bin.label}
              </text>
              <line x1={xs(0)} x2={xs(bin.games)} y1={y} y2={y} className="bb-axis" />
              <rect
                x={xs(bin.low)}
                y={y - 7}
                width={Math.max(2, xs(bin.high) - xs(bin.low))}
                height={14}
                className="bb-range"
              >
                <title>{`${bin.games} games at ${bin.label}: expected ${bin.expected.toFixed(1)} favorite wins (90% range ${bin.low.toFixed(1)}-${bin.high.toFixed(1)})`}</title>
              </rect>
              <circle cx={xs(bin.actual)} cy={y} r={6} className="bb-dot">
                <title>{`${bin.actual} of ${bin.games} favorites won`}</title>
              </circle>
              <text x={xs(bin.games) + 10} y={y + 4}>
                {bin.actual}/{bin.games}
              </text>
            </g>
          );
        })}
      </svg>
    </section>
  );
}
