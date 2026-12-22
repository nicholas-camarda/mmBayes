import { Hint } from "../Hint";
import { useState } from "react";
import {
  matchup,
  REGIONAL_ROUNDS,
  type BracketModel,
  type BracketNode,
} from "../../lib/bracketModel";
import type { EntryView, FinalScore } from "./useEntries";

interface Props {
  model: BracketModel;
  year: number;
  active: EntryView;
  entries: EntryView[];
  score?: FinalScore;
  total?: number;
}

export function EntryGuide({ model, year, active, entries, score, total }: Props) {
  const [compare, setCompare] = useState(false);
  const picks = active.solution.picks;
  const others = entries.filter((e) => e.id !== active.id);
  // ESPN displays the 2026 West above Midwest. Never reorder the actual semifinal slots.
  const regions = model.root.kids!.flatMap((semi) => semi.kids!.map((node) => node.region));
  if (year === 2026 && regions.join("|") === "East|South|Midwest|West") {
    regions.splice(2, 2, "West", "Midwest");
  }

  const otherWinners = (id: string) => others.filter((e) => e.solution.picks[id] !== picks[id]);

  function gameCard(game: BracketNode) {
    const winner = picks[game.id];
    return (
      <div key={game.id} className="bb-guide-game" data-game={game.id}>
        {compare && (
          <small>
            {game.region} · {game.round} · Game {game.index}
          </small>
        )}
        {matchup(game, picks).map((team) => (
          <div key={team} className={team === winner ? "bb-team is-pick" : "bb-team"}>
            <span className="bb-seed">{model.seed(team)}</span>
            <span className="bb-name">{team}</span>
            {team === winner && (
              <span className="bb-guide-mark" role="img" aria-label="Pick">
                ✓
              </span>
            )}
          </div>
        ))}
        {otherWinners(game.id).map((entry) => (
          <div className="bb-guide-other" key={entry.id}>
            Entry {entry.id} picks {entry.solution.picks[game.id]}
          </div>
        ))}
      </div>
    );
  }
  const sections = [...regions, "National"].map((region) => ({
    region,
    rounds: (region === "National" ? ["Final Four", "Championship"] : REGIONAL_ROUNDS).map(
      (round) => ({
        round,
        games: model.games.filter((game) => game.region === region && game.round === round),
      }),
    ),
  }));
  const differences = sections
    .flatMap((section) => section.rounds.flatMap((r) => r.games))
    .filter((game) => otherWinners(game.id).length > 0);
  return (
    <main className="bb-guide">
      <div className="bb-guide-title">
        <div className="bb-guide-score">
          <strong>
            Entry {active.id} ·{" "}
            {active.submittedPicks ? "Draft championship score" : "Championship score"}
          </strong>
          {score ? (
            <span>
              {score.champion} {score.winnerScore} – {score.runnerUp} {score.runnerUpScore}
            </span>
          ) : (
            <span>Total {total ?? "unavailable"}</span>
          )}
        </div>
        {others.length > 0 && (
          <button type="button" aria-pressed={compare} onClick={() => setCompare(!compare)}>
            Differences only
          </button>
        )}
      </div>
      <p>
        Enter the highlighted winners on ESPN. Return to Bracket to record your submission.
        <Hint term="Recording picks">
          This keeps a copy for scoring. You still enter and submit your picks on ESPN yourself.
        </Hint>
      </p>
      {compare ? (
        differences.length ? (
          <div className="bb-guide-diffs">{differences.map(gameCard)}</div>
        ) : (
          <p role="status">All entries pick the same winners.</p>
        )
      ) : (
        <>
          <nav aria-label="Jump to region">
            {sections.map(({ region }) => (
              <a key={region} href={"#guide-" + region}>
                {region === "National" ? "Final Four" : region}
              </a>
            ))}
          </nav>
          <div className="bb-guide-bracket">
            {sections.map(({ region, rounds }) => (
              <section key={region} id={"guide-" + region}>
                <h2>{region === "National" ? "National finals" : region}</h2>
                <div className="bb-rounds">
                  {rounds.map(({ round, games }) => (
                    <div className="bb-col" key={round}>
                      <h3 className="bb-col-label">{round}</h3>
                      <div className="bb-col-games">{games.map(gameCard)}</div>
                    </div>
                  ))}
                </div>
              </section>
            ))}
          </div>
        </>
      )}
    </main>
  );
}
