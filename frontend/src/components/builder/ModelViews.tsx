import type { BuilderPayload, BuilderTeam } from "../../types/payload";
import {
  matchup,
  pathDifficulty,
  ROUNDS,
  SHORT_ROUND,
  solve,
  winChance,
  type BracketModel,
  type Picks,
  type Round,
} from "../../lib/bracketModel";
import { pct } from "./format";

interface Props {
  builder: BuilderPayload;
  model: BracketModel;
  teams: Record<string, BuilderTeam>;
}

const MAIN_ROUNDS = ROUNDS.slice(1) as Round[];
const SERIES = [
  "var(--bb-series-1)",
  "var(--bb-series-2)",
  "var(--bb-series-3)",
  "var(--bb-series-4)",
];

export function ModelViews({ builder, model, teams }: Props) {
  return (
    <div className="bb-views">
      <GapCurve builder={builder} />
      <PathHeatmap model={model} />
      <SeedComparison builder={builder} model={model} />
      <RoadDifficulty model={model} teams={teams} />
      <MostLikely model={model} />
    </div>
  );
}

function GapCurve({ builder }: { builder: BuilderPayload }) {
  const { curve, calibration, history_years } = builder.model_views;
  const W = 560,
    H = 280,
    L = 46,
    R = 16,
    T = 14,
    B = 42;
  const xs = (g: number) => L + ((W - L - R) * g) / 4;
  const ys = (p: number) => T + (H - T - B) * (1 - (p - 0.5) / 0.5);
  const firstRound = builder.pairings.filter((q) => q.round === "Round of 64");
  const band = `M${curve.map((d) => `${xs(d.gap)},${ys(d.hi)}`).join("L")}L${[...curve]
    .reverse()
    .map((d) => `${xs(d.gap)},${ys(d.lo)}`)
    .join("L")}Z`;
  return (
    <section className="bb-card bb-wide" aria-labelledby="gap-curve">
      <h2 id="gap-curve">How a rating gap becomes a win chance</h2>
      <p className="bb-note">
        The winner model has one input: the gap in Barthag between the two teams. The line is the
        fitted chance that the stronger team wins, and the band holds 90% of posterior draws. Dots
        are past tournament games ({history_years} tournaments) in ten equal-size groups by gap:
        when they sit on the line, the probabilities are honest. Ticks along the bottom are this
        year's first-round games.
      </p>
      <svg
        viewBox={`0 0 ${W} ${H}`}
        role="img"
        aria-label="Win chance by rating gap, with past results"
      >
        {[0.5, 0.6, 0.7, 0.8, 0.9, 1].map((p) => (
          <g key={p}>
            <line x1={L} x2={W - R} y1={ys(p)} y2={ys(p)} className="bb-grid" />
            <text x={L - 6} y={ys(p) + 4} textAnchor="end">
              {pct(p)}
            </text>
          </g>
        ))}
        {[0, 1, 2, 3, 4].map((g) => (
          <text key={g} x={xs(g)} y={H - B + 16} textAnchor="middle">
            {g}
          </text>
        ))}
        <text x={(L + W - R) / 2} y={H - 6} textAnchor="middle">
          Rating gap (Barthag, logit scale)
        </text>
        <path d={band} className="bb-band" />
        <path d={`M${curve.map((d) => `${xs(d.gap)},${ys(d.p)}`).join("L")}`} className="bb-line" />
        {calibration.map((c) => (
          <circle
            key={c.bin}
            cx={xs(Math.min(c.gap, 4))}
            cy={ys(c.win_rate)}
            r={5}
            className="bb-dot"
          >
            <title>{`Gap about ${c.gap.toFixed(2)}: stronger team won ${pct(c.win_rate)} of ${c.games} games`}</title>
          </circle>
        ))}
        {firstRound.map((q) => (
          <line
            key={`${q.a}-${q.b}`}
            x1={xs(Math.min(Math.abs(q.gap), 4))}
            x2={xs(Math.min(Math.abs(q.gap), 4))}
            y1={H - B}
            y2={H - B - 8}
            className="bb-tick"
          >
            <title>{`${q.gap >= 0 ? q.a : q.b} vs ${q.gap >= 0 ? q.b : q.a}: ${pct(Math.max(q.p, 1 - q.p))}`}</title>
          </line>
        ))}
        <g transform={`translate(${xs(2.5)},${ys(0.62)})`}>
          <line x1={0} x2={22} y1={0} y2={0} className="bb-line" />
          <text x={28} y={4} className="bb-label">
            model, 90% band
          </text>
          <circle cx={11} cy={18} r={5} className="bb-dot" />
          <text x={28} y={22} className="bb-label">
            past games
          </text>
        </g>
      </svg>
    </section>
  );
}

function PathHeatmap({ model }: { model: BracketModel }) {
  const teams = model.root.teams
    .filter((t) => winChance(model, t, "Round of 64") > 0)
    .sort((a, b) => winChance(model, b, "Sweet 16") - winChance(model, a, "Sweet 16"))
    .slice(0, 24);
  const steps = [
    "#f0efec",
    "#cde2fb",
    "#9ec5f4",
    "#6da7ec",
    "#3987e5",
    "#256abf",
    "#184f95",
    "#0d366b",
  ];
  const fill = (p: number) => steps[Math.min(7, Math.floor(p * 8))];
  return (
    <section className="bb-card" aria-labelledby="heatmap">
      <h2 id="heatmap">Where each team is likely to go</h2>
      <p className="bb-note">
        Chance to win each round. The 24 teams most likely to reach the Sweet 16.
      </p>
      <table className="bb-heat">
        <thead>
          <tr>
            <th scope="col">Team</th>
            {MAIN_ROUNDS.map((r) => (
              <th key={r} scope="col">
                {SHORT_ROUND[r]}
              </th>
            ))}
          </tr>
        </thead>
        <tbody>
          {teams.map((team) => (
            <tr key={team}>
              <th scope="row">
                <span className="bb-seed">{model.seed(team)}</span>
                {team}
              </th>
              {MAIN_ROUNDS.map((r) => {
                const p = winChance(model, team, r);
                return (
                  <td
                    key={r}
                    style={{ background: fill(p), color: p > 0.5 ? "#fff" : undefined }}
                    title={`${team}, ${r}: ${(p * 100).toFixed(1)}%`}
                  >
                    {pct(p)}
                  </td>
                );
              })}
            </tr>
          ))}
        </tbody>
      </table>
    </section>
  );
}

function SeedComparison({ builder, model }: { builder: BuilderPayload; model: BracketModel }) {
  const rate = (seed: number) =>
    builder.model_views.seed_rates.find((r) => r.seed === seed && r.round === "Round of 32")
      ?.rate ?? 0;
  const rows = model.root.teams
    .filter((t) => winChance(model, t, "Round of 64") > 0)
    .map((team) => {
      const p = winChance(model, team, "Round of 32");
      return {
        team,
        seed: model.seed(team),
        p,
        base: rate(model.seed(team)),
        diff: p - rate(model.seed(team)),
      };
    })
    .sort((a, b) => b.diff - a.diff);
  const shown = [...rows.slice(0, 7), ...rows.slice(-7)];
  const ext = Math.max(0.2, ...shown.map((r) => Math.abs(r.diff))) * 1.05;
  const W = 600,
    rowH = 22,
    L = 130,
    R = 96,
    H = shown.length * rowH + 28;
  // Room left of the bars for the values of below-seed teams.
  const left = L + 78;
  const xs = (d: number) => left + ((W - left - R) * (d + ext)) / (2 * ext);
  return (
    <section className="bb-card" aria-labelledby="seed-vs-model">
      <h2 id="seed-vs-model">Where the model disagrees with seeding</h2>
      <p className="bb-note">
        Model chance to reach the Sweet 16 minus how often that seed line got there in past
        tournaments, in percentage points. Blue: rated above its seed. Red: below.
      </p>
      <svg
        viewBox={`0 0 ${W} ${H}`}
        role="img"
        aria-label="Model Sweet 16 chance versus seed history"
      >
        <line x1={xs(0)} x2={xs(0)} y1={4} y2={H - 22} className="bb-axis" />
        {shown.map((r, i) => {
          const y = 8 + i * rowH;
          const x0 = xs(0),
            x1 = xs(r.diff);
          return (
            <g key={r.team}>
              <text
                x={L - 8}
                y={y + 12}
                textAnchor="end"
                className="bb-label"
              >{`${r.seed} ${r.team}`}</text>
              <rect
                x={Math.min(x0, x1)}
                y={y + 3}
                width={Math.max(2, Math.abs(x1 - x0))}
                height={12}
                rx={3}
                className={r.diff >= 0 ? "bb-pos" : "bb-neg"}
              >
                <title>{`${r.team}: model ${pct(r.p)} to reach the Sweet 16; ${r.seed}-seeds historically ${pct(r.base)}`}</title>
              </rect>
              <text
                x={r.diff >= 0 ? x1 + 4 : x1 - 4}
                y={y + 12}
                textAnchor={r.diff >= 0 ? "start" : "end"}
              >{`${pct(r.p)} vs ${pct(r.base)}`}</text>
            </g>
          );
        })}
      </svg>
    </section>
  );
}

function RoadDifficulty({
  model,
  teams,
}: {
  model: BracketModel;
  teams: Record<string, BuilderTeam>;
}) {
  const contenders = [...model.root.teams]
    .sort((a, b) => winChance(model, b, "Championship") - winChance(model, a, "Championship"))
    .slice(0, 4);
  const paths = contenders.map((team) => ({
    team,
    rows: pathDifficulty(model, team, (t) => teams[t].barthag),
  }));
  const panel = (
    key: "winIfReached" | "opponentStrength",
    lo: number,
    hi: number,
    fmt: (v: number) => string,
    title: string,
    from: number,
  ) => {
    const W = 300,
      H = 220,
      L = 38,
      R = 84,
      T = 10,
      B = 24;
    const rounds = MAIN_ROUNDS.slice(from);
    const xs = (i: number) => L + ((W - L - R) * i) / (rounds.length - 1);
    const ys = (v: number) => T + (H - T - B) * (1 - (v - lo) / (hi - lo));
    const ends = paths
      .map((p) => ({ team: p.team, y: ys(p.rows[p.rows.length - 1][key]) }))
      .sort((a, b) => a.y - b.y);
    // Spread end labels at least 13px apart, then keep them inside the plot.
    for (let i = 1; i < ends.length; i++)
      if (ends[i].y - ends[i - 1].y < 13) ends[i].y = ends[i - 1].y + 13;
    const overflow = ends[ends.length - 1].y - (H - B);
    if (overflow > 0) for (const e of ends) e.y -= overflow;
    const labelY = Object.fromEntries(ends.map((e) => [e.team, e.y]));
    return (
      <figure className="bb-mini">
        <figcaption className="bb-note">{title}</figcaption>
        <svg viewBox={`0 0 ${W} ${H}`} role="img" aria-label={title}>
          {[lo, (lo + hi) / 2, hi].map((v) => (
            <g key={v}>
              <line x1={L} x2={W - R} y1={ys(v)} y2={ys(v)} className="bb-grid" />
              <text x={L - 4} y={ys(v) + 4} textAnchor="end">
                {fmt(v)}
              </text>
            </g>
          ))}
          {rounds.map((r, i) => (
            <text key={r} x={xs(i)} y={H - 6} textAnchor="middle">
              {SHORT_ROUND[r]}
            </text>
          ))}
          {paths.map((p, j) => {
            const pts = p.rows.slice(from).map((row, i) => [xs(i), ys(row[key]), row] as const);
            return (
              <g key={p.team}>
                <path
                  d={`M${pts.map(([x, y]) => `${x},${y}`).join("L")}`}
                  fill="none"
                  stroke={SERIES[j]}
                  strokeWidth={2}
                />
                {pts.map(([x, y, row]) => (
                  <circle key={row.round} cx={x} cy={y} r={4} fill={SERIES[j]} className="bb-ring">
                    <title>{`${p.team}, ${row.round}: ${fmt(row[key])}`}</title>
                  </circle>
                ))}
                {(() => {
                  const [lastX, lastY] = pts[pts.length - 1];
                  const ly = labelY[p.team];
                  return (
                    <g>
                      {/* A thin grey leader (not a data line) when the label had to move. */}
                      {Math.abs(ly - lastY) > 2 && (
                        <polyline
                          points={`${lastX + 6},${lastY} ${lastX + 9},${lastY} ${lastX + 12},${ly}`}
                          fill="none"
                          className="bb-leader"
                        />
                      )}
                      <circle cx={lastX + 17} cy={ly} r={3.5} fill={SERIES[j]} />
                      <text x={lastX + 24} y={ly + 4} className="bb-label">
                        {p.team}
                      </text>
                    </g>
                  );
                })()}
              </g>
            );
          })}
        </svg>
      </figure>
    );
  };
  return (
    <section className="bb-card" aria-labelledby="road">
      <h2 id="road">How hard each contender's road is</h2>
      <p className="bb-note">
        For the four title favorites: the chance of winning each round if they get there, and the
        average Barthag of the opponent they would face, weighted by how likely each opponent is
        (from the Round of 32, since every first-round opponent is a low seed).
      </p>
      <div className="bb-two">
        {panel("winIfReached", 0.4, 1, pct, "Chance to win the round, if they reach it", 0)}
        {panel(
          "opponentStrength",
          0.85,
          1,
          (v) => v.toFixed(2),
          "Expected opponent strength (Barthag)",
          1,
        )}
      </div>
      <ul className="bb-legend" aria-label="Teams in both charts">
        {contenders.map((team, j) => (
          <li key={team}>
            <svg width="26" height="12" aria-hidden="true">
              <line x1="1" x2="25" y1="6" y2="6" stroke={SERIES[j]} strokeWidth="2" />
              <circle cx="13" cy="6" r="4" fill={SERIES[j]} className="bb-ring" />
            </svg>
            {team}{" "}
            <span className="bb-legend-meta">
              {teams[team].seed} seed, {teams[team].region} ·{" "}
              {pct(winChance(model, team, "Championship"))} title
            </span>
          </li>
        ))}
      </ul>
    </section>
  );
}

/** The bracket that takes the favorite in every game, against the expected-score bracket. */
function MostLikely({ model }: { model: BracketModel }) {
  const best = solve(model, {})!;
  const favorite: Picks = {};
  const fill = (node: typeof model.root): string => {
    if (!node.kids) {
      if (node.teams.length === 1) return node.teams[0];
      const known = model.playInWinner(node.teams[0]);
      const winner =
        known ??
        (model.pairing(node.teams[0], node.teams[1]).p >= 0.5 ? node.teams[0] : node.teams[1]);
      favorite[node.id] = winner;
      return winner;
    }
    const a = fill(node.kids[0]);
    const b = fill(node.kids[1]);
    const winner = model.pairing(a, b).p >= 0.5 ? a : b;
    favorite[node.id] = winner;
    return winner;
  };
  fill(model.root);
  const score = Object.entries(favorite).reduce(
    (total, [id, team]) =>
      total +
      (model.points[model.nodes[id].round!] ?? 0) * winChance(model, team, model.nodes[id].round!),
    0,
  );
  const differing = model.games.filter(
    (g) => g.round !== "First Four" && favorite[g.id] !== best.picks[g.id],
  );
  return (
    <section className="bb-card bb-wide" aria-labelledby="most-likely">
      <h2 id="most-likely">Expected score versus the favorite-in-every-game bracket</h2>
      <p className="bb-note">
        Taking the more likely winner in every game gives the most probable bracket path. The
        entries instead maximize expected pool points, which weights later rounds more. They usually
        differ only where a slight underdog is likelier to win later, higher-value games.
      </p>
      <div className="bb-kpis">
        <div>
          <strong>{best.score.toFixed(1)}</strong>
          <span>expected pts, best entry</span>
        </div>
        <div>
          <strong>{score.toFixed(1)}</strong>
          <span>expected pts, favorite every game</span>
        </div>
        <div>
          <strong>{differing.length}</strong>
          <span>games picked differently</span>
        </div>
      </div>
      {differing.length > 0 && (
        <ul className="bb-diffs">
          {differing.map((g) => {
            const [a, b] = matchup(g, best.picks);
            return (
              <li key={g.id}>
                {g.round}
                {g.region !== "National" ? `, ${g.region}` : ""}: best entry takes{" "}
                <strong>{best.picks[g.id]}</strong>, favorite bracket takes {favorite[g.id]} ({a} vs{" "}
                {b} in the best entry)
              </li>
            );
          })}
        </ul>
      )}
    </section>
  );
}
