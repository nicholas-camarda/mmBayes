import {
  matchup,
  REGIONAL_ROUNDS,
  SHORT_ROUND,
  type BracketModel,
  type BracketNode,
  type Locks,
  type Picks,
} from "../../lib/bracketModel";
import { pct } from "./format";

interface Props {
  model: BracketModel;
  picks: Picks;
  locks: Locks;
  startPicks: Picks;
  poolChanges?: Map<string, string>;
  selected: string | null;
  onSelect: (gameId: string) => void;
  /**
   * Results mode: `picks` are the played-out bracket, and this says for each
   * game whether the entry picked its winner ("hit"), did not ("miss"), or the
   * game is not played yet ("pending").
   */
  outcome?: (gameId: string) => "hit" | "miss" | "pending";
}

export function GameCard({
  model,
  picks,
  startPicks,
  poolChanges,
  selected,
  onSelect,
  outcome,
  node,
}: Props & { node: BracketNode }) {
  const [a, b] = matchup(node, picks);
  const { p } = model.pairing(a, b);
  const winner = picks[node.id];
  const result = outcome?.(node.id);
  const changed = !result && startPicks[node.id] !== winner;
  const previous = !changed && !result ? poolChanges?.get(node.id) : undefined;
  const close = !result && p > 0.45 && p < 0.55;
  const resultClass =
    result === "hit" ? " is-hit" : result === "miss" ? " is-miss" : result ? " is-pending" : "";
  const row = (team: string, chance: number) => (
    <span
      className={`bb-team${winner === team && previous ? " is-strategy" : ""}${winner === team ? ` is-pick${resultClass}` : ""}${winner === team && changed ? " is-yours" : ""}`}
    >
      <span className="bb-name">
        {winner === team && previous && <span aria-hidden="true">↗ </span>}
        <span className="bb-seed">{model.seed(team)}</span>
        {team}
      </span>
      <span className="bb-prob">{pct(chance)}</span>
    </span>
  );
  const label = result
    ? `${node.round}: ${a} vs ${b}. ${
        result === "pending"
          ? `Not played; projected ${winner}`
          : `Won by ${winner}; ${result === "hit" ? "your entry picked it" : "your entry missed it"}`
      }`
    : `${node.round}: ${a} vs ${b}. Pick: ${winner}${changed ? " (your pick)" : ""}`;
  if (result) {
    // The played-out bracket is read-only: a labelled group, not a control.
    return (
      <div className="bb-game is-static" role="group" aria-label={label} data-game={node.id}>
        {row(a, p)}
        {row(b, 1 - p)}
      </div>
    );
  }
  return (
    <button
      type="button"
      className={`bb-game${selected === node.id ? " is-selected" : ""}${close ? " is-close" : ""}`}
      onClick={() => onSelect(node.id)}
      title={previous ? `Best Score picked ${previous}` : undefined}
      aria-label={previous ? label + `. Pool pick instead of ${previous}` : label}
      data-game={node.id}
    >
      {row(a, p)}
      {row(b, 1 - p)}
    </button>
  );
}

export function BracketBoard(props: Props) {
  const { model } = props;
  const regions = model.root.kids!.flatMap((semi) => semi.kids!.map((kid) => kid.region));
  const gamesIn = (region: string, round: string) =>
    model.games
      .filter((g) => g.region === region && g.round === round)
      .sort((x, y) => x.index - y.index);
  const playIns = model.games.filter((g) => g.round === "First Four");
  return (
    <div className="bb-board">
      {regions.map((region) => (
        <section key={region} className="bb-region" aria-label={`${region} region`}>
          <h2>{region}</h2>
          <div className="bb-rounds">
            {REGIONAL_ROUNDS.map((round) => (
              <div key={round} className="bb-col">
                <div className="bb-col-label">{SHORT_ROUND[round]}</div>
                <div className="bb-col-games">
                  {gamesIn(region, round).map((node) => (
                    <GameCard key={node.id} {...props} node={node} />
                  ))}
                </div>
              </div>
            ))}
          </div>
        </section>
      ))}
      <section className="bb-national" aria-label="Final Four and championship">
        {model.root.kids!.map((semi) => (
          <div key={semi.id} className="bb-national-game">
            <div className="bb-col-label">Final Four</div>
            <GameCard {...props} node={semi} />
          </div>
        ))}
        <div className="bb-national-game">
          <div className="bb-col-label">Championship</div>
          <GameCard {...props} node={model.root} />
        </div>
        <div className="bb-champion">
          <div className="bb-col-label">Champion</div>
          <strong>{props.picks[model.root.id]}</strong>
        </div>
      </section>
      {playIns.length > 0 && (
        <section className="bb-playins" aria-label="Play-in games">
          <h2>Play-in games</h2>
          <div className="bb-playin-list">
            {playIns.map((node) => (
              <GameCard key={node.id} {...props} node={node} />
            ))}
          </div>
        </section>
      )}
    </div>
  );
}
