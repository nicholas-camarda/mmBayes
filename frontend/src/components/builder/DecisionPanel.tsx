import { Hint } from "../Hint";
import { useEffect, useRef } from "react";
import type { BuilderTeam } from "../../types/payload";
import {
  lockPick,
  matchup,
  pointsAtStake,
  ROUNDS,
  SHORT_ROUND,
  solve,
  winChance,
  type BracketModel,
  type Locks,
  type Picks,
  type Round,
} from "../../lib/bracketModel";
import { pct, roundPlace, signed } from "./format";

interface Props {
  showChanges?: boolean;
  comparison?: React.ReactNode;
  model: BracketModel;
  teams: Record<string, BuilderTeam>;
  picks: Picks;
  locks: Locks;
  score: number;
  bestPick: Picks;
  selected: string | null;
  notice: string | null;
  onSelect: (gameId: string | null) => void;
  onPick: (gameId: string, team: string) => void;
  onClose: () => void;
}

const STATS: { label: string; key: keyof BuilderTeam; digits: number; higherIsBetter: boolean }[] =
  [
    { label: "Adjusted offense (pts per 100)", key: "adj_oe", digits: 1, higherIsBetter: true },
    {
      label: "Adjusted defense (pts allowed per 100)",
      key: "adj_de",
      digits: 1,
      higherIsBetter: false,
    },
    { label: "Tempo (possessions per 40 min)", key: "tempo", digits: 1, higherIsBetter: true },
    { label: "Wins above bubble", key: "wab", digits: 1, higherIsBetter: true },
    { label: "3-point %", key: "three_pct", digits: 1, higherIsBetter: true },
    { label: "Turnover rate %", key: "turnover_rate", digits: 1, higherIsBetter: false },
    { label: "Offensive rebound %", key: "off_rebound", digits: 1, higherIsBetter: true },
  ];

export function DecisionPanel(props: Props) {
  return (
    <aside className={`bb-panel${props.selected ? " is-open" : ""}`} aria-label="Decision panel">
      {props.notice && (
        <div className="bb-notice" role="status">
          {props.notice}
        </div>
      )}
      {!props.selected && props.comparison}
      {props.selected ? (
        <Evidence {...props} gameId={props.selected} />
      ) : !props.comparison || !props.showChanges ? (
        <DecisionList {...props} />
      ) : null}
    </aside>
  );
}

function DecisionList({ model, picks, onSelect }: Props) {
  const top = model.games
    .filter((game) => game.round !== "First Four")
    .map((game) => ({ game, stake: pointsAtStake(model, game, picks) }))
    .sort((a, b) => b.stake - a.stake)
    .slice(0, 8);
  return (
    <>
      <h2 id="decisions-heading" tabIndex={-1}>
        Decisions worth a look
      </h2>
      <p className="bb-note">
        Close calls in this bracket where the most expected points ride on the outcome: the chance
        both teams get there, times the round's points, times the chance of the less likely winner.
        Click a game in the bracket or below to see the evidence and change the pick.
      </p>
      <ol className="bb-list">
        {top.map(({ game, stake }) => {
          const [a, b] = matchup(game, picks);
          const winner = picks[game.id];
          const loser = winner === a ? b : a;
          const p = model.pairing(winner, loser).p;
          return (
            <li key={game.id}>
              <button type="button" onClick={() => onSelect(game.id)}>
                <span>
                  <strong>{winner}</strong> over {loser}
                  <span className="bb-note">{roundPlace(game.round!, game.region)}</span>
                </span>
                <span className="bb-list-figs">
                  <span>{pct(p)}</span>
                  <span className="bb-note">{stake.toFixed(1)} pts at stake</span>
                </span>
              </button>
            </li>
          );
        })}
      </ol>
    </>
  );
}

function Evidence({
  model,
  teams,
  picks,
  locks,
  score,
  bestPick,
  gameId,
  onSelect,
  onPick,
  onClose,
}: Props & { gameId: string }) {
  const heading = useRef<HTMLHeadingElement>(null);
  // Keyboard users land on the evidence for the game they opened, not back on the board.
  useEffect(() => heading.current?.focus({ preventScroll: true }), [gameId]);
  const game = model.nodes[gameId];
  const round = game.round as Round;
  const [a, b] = matchup(game, picks);
  const pairing = model.pairing(a, b);
  const winner = picks[gameId];
  const laterRounds = ROUNDS.slice(ROUNDS.indexOf(round));
  const option = (team: string) => {
    if (team === winner) return { delta: 0, changes: 0 };
    const next = solve(model, lockPick(model, locks, gameId, team).locks);
    if (!next) return { delta: Number.NaN, changes: 0 };
    const changes = Object.keys(next.picks).filter(
      (id) => id !== gameId && next.picks[id] !== picks[id],
    ).length;
    return { delta: next.score - score, changes };
  };
  const decided = round === "First Four" ? model.playInWinner(a) : undefined;
  const narrow = pairing.hi - pairing.lo < 0.02;
  const modelTakesUnderdog =
    (bestPick[gameId] === a && pairing.p < 0.5) || (bestPick[gameId] === b && pairing.p > 0.5);
  const card = (team: string, chance: number, tone: "a" | "b") => {
    const info = teams[team];
    const { delta, changes } = decided ? { delta: 0, changes: 0 } : option(team);
    return (
      <div className={`bb-side bb-side--${tone}`}>
        <div className="bb-note">
          {info.seed} seed · {info.conf}
          {bestPick[gameId] === team ? " · model pick" : ""}
        </div>
        <h3>{team}</h3>
        <div className="bb-big">{pct(chance)}</div>
        <div className="bb-note bb-path">
          {laterRounds
            .map((r) => `${SHORT_ROUND[r]} ${pct(winChance(model, team, r))}`)
            .join(" · ")}
        </div>
        <button
          type="button"
          className={`bb-pick${team === winner ? " is-current" : ""}`}
          onClick={() => onPick(gameId, team)}
          aria-pressed={team === winner}
          disabled={Boolean(decided)}
        >
          {decided
            ? decided === team
              ? "Won"
              : "Lost"
            : team === winner
              ? "Picked"
              : `Pick ${team}`}
        </button>
        <div className="bb-note bb-delta">
          {decided
            ? "Already played"
            : team === winner
              ? "Your current pick"
              : `${signed(delta, 2)} expected pts · ${changes} later pick${changes === 1 ? "" : "s"} change`}
        </div>
      </div>
    );
  };
  const strongest = pairing.gap >= 0 ? a : b;
  return (
    <>
      <div className="bb-panel-nav">
        <button
          type="button"
          onClick={() => {
            onSelect(null);
            // Keep keyboard focus in the panel once the list replaces the evidence.
            requestAnimationFrame(() => document.getElementById("decisions-heading")?.focus());
          }}
        >
          ← All decisions
        </button>
        <button type="button" className="bb-close" onClick={onClose}>
          Close
        </button>
      </div>
      <h2 ref={heading} tabIndex={-1}>
        {roundPlace(round, game.region)}
      </h2>
      <div className="bb-split" aria-hidden="true">
        <i style={{ width: `${pairing.p * 100}%` }} />
        <i />
      </div>
      <p className="bb-note">
        {narrow
          ? "The model's uncertainty about this estimate is under 2 points."
          : `90% of posterior draws put ${a} between ${pct(pairing.lo)} and ${pct(pairing.hi)}.`}
        {pairing.p > 0.45 && pairing.p < 0.55 ? " Close call: either pick costs little." : ""}
      </p>
      {modelTakesUnderdog && (
        <p className="bb-note">
          The model picks <strong>{bestPick[gameId]}</strong> even though it is the slight underdog
          here, because it is more likely to win the later rounds, which are worth more points.
        </p>
      )}
      <div className="bb-vs">
        {card(a, pairing.p, "a")}
        {card(b, 1 - pairing.p, "b")}
      </div>
      <h3 className="bb-subhead">Why</h3>
      <p className="bb-note">
        The model uses one number: the gap in Barthag, an overall strength rating. Here the gap is{" "}
        <strong>{Math.abs(pairing.gap).toFixed(2)}</strong> on the logit scale in {strongest}'s
        favor. The rows below are context; the model does not use them.
      </p>
      <table className="bb-stats">
        <thead>
          <tr>
            <th scope="col" />
            <th scope="col">{a}</th>
            <th scope="col">{b}</th>
          </tr>
        </thead>
        <tbody>
          <tr>
            <th scope="row">
              Barthag (used by the model)
              <Hint term="Barthag">
                A rating that estimates how often this team would beat an average Division I
                opponent. Against another strong team, its chances can be much lower.
              </Hint>
            </th>
            <StatCells a={teams[a].barthag} b={teams[b].barthag} digits={3} higherIsBetter />
          </tr>
          {STATS.map((stat) => (
            <tr key={stat.key}>
              <th scope="row">{stat.label}</th>
              <StatCells
                a={teams[a][stat.key] as number}
                b={teams[b][stat.key] as number}
                digits={stat.digits}
                higherIsBetter={stat.higherIsBetter}
              />
            </tr>
          ))}
        </tbody>
      </table>
    </>
  );
}

function StatCells({
  a,
  b,
  digits,
  higherIsBetter,
}: {
  a: number;
  b: number;
  digits: number;
  higherIsBetter: boolean;
}) {
  const aBetter = higherIsBetter ? a > b : a < b;
  const bBetter = higherIsBetter ? b > a : b < a;
  return (
    <>
      <td className={aBetter ? "is-better" : undefined}>{a.toFixed(digits)}</td>
      <td className={bBetter ? "is-better" : undefined}>{b.toFixed(digits)}</td>
    </>
  );
}
