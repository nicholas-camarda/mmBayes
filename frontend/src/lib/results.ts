// Results view (#14): score entries against the played tournament and check
// this year's game probabilities against what happened.

import type { BuilderPayload } from "../types/payload";
import { matchup, ROUNDS, type BracketModel, type BracketNode, type Picks } from "./bracketModel";

export interface PlayedOut {
  /** Actual winner of each played game, keyed by game id. */
  winners: Picks;
  /** Every game filled: actual winners where played, otherwise a projection. */
  picks: Picks;
  /** Main-bracket games played. */
  played: number;
  /** Teams that have lost a game. */
  eliminated: Set<string>;
}

/** Place results from the two actual participants, even if a feeder result is missing. */
export function playOut(
  model: BracketModel,
  results: BuilderPayload["results"],
  projectFrom: Picks,
): PlayedOut {
  const winners: Picks = {};
  const inferred: Picks = {};
  const eliminated = new Set<string>();
  let played = 0;

  const trace = (node: BracketNode, team: string) => {
    const child = node.kids?.find((side) => side.teams.includes(team));
    if (!child?.round) return;
    inferred[child.id] = team;
    trace(child, team);
  };

  for (const row of results ?? []) {
    const game = model.games.find((node) => {
      if (node.round !== row.round) return false;
      if (!node.kids) return node.teams.includes(row.teamA) && node.teams.includes(row.teamB);
      const sideA = node.kids.findIndex((child) => child.teams.includes(row.teamA));
      const sideB = node.kids.findIndex((child) => child.teams.includes(row.teamB));
      return sideA !== -1 && sideB !== -1 && sideA !== sideB;
    });
    if (!game || winners[game.id]) continue;
    winners[game.id] = row.winner;
    eliminated.add(row.winner === row.teamA ? row.teamB : row.teamA);
    trace(game, row.teamA);
    trace(game, row.teamB);
    if (game.round !== "First Four") played += 1;
  }

  const picks: Picks = {};
  const fill = (node: BracketNode) => {
    node.kids?.forEach(fill);
    if (!node.round) return;
    const [a, b] = matchup(node, picks);
    const known = winners[node.id] ?? inferred[node.id];
    if (known) {
      picks[node.id] = known;
    } else if (projectFrom[node.id] === a || projectFrom[node.id] === b) {
      picks[node.id] = projectFrom[node.id];
    } else {
      picks[node.id] = model.pairing(a, b).p >= 0.5 ? a : b;
    }
  };
  fill(model.root);
  return { winners, picks, played, eliminated };
}

export interface EntryResult {
  points: number;
  correct: number;
  /** Points already won plus every remaining pick whose team is still alive. */
  maxPossible: number;
  championAlive: boolean;
}

/** Standard pool scoring: a pick earns its round's points if that team won that game. */
export function scoreEntry(model: BracketModel, played: PlayedOut, picks: Picks): EntryResult {
  let points = 0;
  let correct = 0;
  let open = 0;
  for (const game of model.games) {
    if (game.round === "First Four") continue;
    const value = model.points[game.round!] ?? 0;
    const actual = played.winners[game.id];
    if (actual !== undefined) {
      if (actual === picks[game.id]) {
        points += value;
        correct += 1;
      }
    } else if (!played.eliminated.has(picks[game.id])) {
      open += value;
    }
  }
  const champion = picks[model.root.id];
  const championAlive =
    played.winners[model.root.id] !== undefined
      ? played.winners[model.root.id] === champion
      : !played.eliminated.has(champion);
  return { points, correct, maxPossible: points + open, championAlive };
}

export interface CalibrationBin {
  label: string;
  games: number;
  /** Favorite wins the model expected (sum of the favorites' probabilities). */
  expected: number;
  /** 90% range of favorite wins if the probabilities were right (normal approximation). */
  low: number;
  high: number;
  actual: number;
}

export interface YearCalibration {
  games: number;
  logLoss: number;
  brier: number;
  /** Share of games the favorite won. */
  favoriteWinRate: number;
  bins: CalibrationBin[];
}

const BIN_EDGES = [0.5, 0.6, 0.7, 0.8, 0.9, 1.0001];

/**
 * Game-level check of this year's probabilities on main-bracket games: for each
 * played game, the model's chance for the favorite in the matchup that actually
 * happened, against whether the favorite won.
 */
export function yearCalibration(model: BracketModel, played: PlayedOut): YearCalibration | null {
  const rows: { p: number; won: boolean }[] = [];
  for (const game of model.games) {
    if (game.round === "First Four") continue;
    const actual = played.winners[game.id];
    if (actual === undefined) continue;
    const [a, b] = matchup(game, played.picks);
    const pA = model.pairing(a, b).p;
    const favorite = pA >= 0.5 ? a : b;
    rows.push({ p: Math.max(pA, 1 - pA), won: actual === favorite });
  }
  if (!rows.length) return null;
  const clip = (p: number) => Math.min(Math.max(p, 1e-6), 1 - 1e-6);
  const logLoss =
    -rows.reduce((s, r) => s + Math.log(clip(r.won ? r.p : 1 - r.p)), 0) / rows.length;
  const brier = rows.reduce((s, r) => s + (r.p - (r.won ? 1 : 0)) ** 2, 0) / rows.length;
  const bins = BIN_EDGES.slice(0, -1)
    .map((lo, i) => {
      const hi = BIN_EDGES[i + 1];
      const inBin = rows.filter((r) => r.p >= lo && r.p < hi);
      const expected = inBin.reduce((s, r) => s + r.p, 0);
      const sd = Math.sqrt(inBin.reduce((s, r) => s + r.p * (1 - r.p), 0));
      return {
        label: `${Math.round(lo * 100)}-${Math.min(100, Math.round(hi * 100))}%`,
        games: inBin.length,
        expected,
        low: Math.max(0, expected - 1.645 * sd),
        high: Math.min(inBin.length, expected + 1.645 * sd),
        actual: inBin.filter((r) => r.won).length,
      };
    })
    .filter((bin) => bin.games > 0);
  return {
    games: rows.length,
    logLoss,
    brier,
    favoriteWinRate: rows.filter((r) => r.won).length / rows.length,
    bins,
  };
}

export const MAIN_BRACKET_GAMES = 63;
export const hasResults = (builder: BuilderPayload) =>
  (builder.results ?? []).some((row) => row.round !== ROUNDS[0]);
