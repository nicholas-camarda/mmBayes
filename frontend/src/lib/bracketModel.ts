// Bracket builder model: expected-score picks that respect the user's own picks.
//
// Each team's chance of winning each round does not depend on anyone's picks,
// so a bracket's expected pool score is the sum over its picks of the round's
// points times the picked team's chance of winning that round. The best bracket
// consistent with the user's locked picks is found exactly by dynamic
// programming over the bracket tree, the same method the R pipeline uses.

import type { BuilderPayload } from "../types/payload";

export const ROUNDS = [
  "First Four",
  "Round of 64",
  "Round of 32",
  "Sweet 16",
  "Elite 8",
  "Final Four",
  "Championship",
] as const;
export type Round = (typeof ROUNDS)[number];
export const REGIONAL_ROUNDS: Round[] = ["Round of 64", "Round of 32", "Sweet 16", "Elite 8"];
export const SHORT_ROUND: Record<Round, string> = {
  "First Four": "Play-in",
  "Round of 64": "R64",
  "Round of 32": "R32",
  "Sweet 16": "S16",
  "Elite 8": "E8",
  "Final Four": "F4",
  Championship: "Title",
};

export interface BracketNode {
  id: string;
  round: Round | null;
  region: string;
  index: number;
  teams: string[];
  kids: [BracketNode, BracketNode] | null;
  parent: BracketNode | null;
}

export type Locks = Record<string, string>;
export type Picks = Record<string, string>;

export interface Pairing {
  p: number;
  lo: number;
  hi: number;
  gap: number;
}

export interface BracketModel {
  root: BracketNode;
  nodes: Record<string, BracketNode>;
  games: BracketNode[];
  points: Record<string, number>;
  advancement: Record<string, Partial<Record<Round, number>>>;
  pairing: (a: string, b: string) => Pairing;
  playInWinner: (team: string) => string | undefined;
  seed: (team: string) => number;
  championMargin: number;
}

export function buildBracketModel(builder: BuilderPayload): BracketModel {
  const nodes: Record<string, BracketNode> = {};
  const add = (node: BracketNode) => {
    nodes[node.id] = node;
    if (node.kids) {
      node.kids[0].parent = node;
      node.kids[1].parent = node;
    }
    return node;
  };
  const regionTree = (region: string): BracketNode => {
    let level: BracketNode[] = builder.regions[region].map((slot, i) => {
      const teams = ([] as string[]).concat(slot);
      return add({
        id: `${region}|slot|${i + 1}`,
        round: teams.length === 2 ? "First Four" : null,
        region,
        index: i + 1,
        teams,
        kids: null,
        parent: null,
      });
    });
    for (const round of REGIONAL_ROUNDS) {
      const next: BracketNode[] = [];
      for (let i = 0; i < level.length; i += 2) {
        next.push(
          add({
            id: `${region}|${round}|${next.length + 1}`,
            round,
            region,
            index: next.length + 1,
            teams: [...level[i].teams, ...level[i + 1].teams],
            kids: [level[i], level[i + 1]],
            parent: null,
          }),
        );
      }
      level = next;
    }
    return level[0];
  };
  const semis = builder.final_four_pairing.map((pair, i) => {
    const left = regionTree(pair[0]);
    const right = regionTree(pair[1]);
    return add({
      id: `National|Final Four|${i + 1}`,
      round: "Final Four",
      region: "National",
      index: i + 1,
      teams: [...left.teams, ...right.teams],
      kids: [left, right],
      parent: null,
    });
  });
  const root = add({
    id: "National|Championship|1",
    round: "Championship",
    region: "National",
    index: 1,
    teams: [...semis[0].teams, ...semis[1].teams],
    kids: [semis[0], semis[1]],
    parent: null,
  });

  const advancement: BracketModel["advancement"] = {};
  for (const row of builder.advancement) {
    (advancement[row.Team] ??= {})[row.round as Round] = row.win_prob;
  }
  const pairings = new Map<string, Pairing>();
  for (const row of builder.pairings) {
    pairings.set(`${row.a}|${row.b}`, { p: row.p, lo: row.lo, hi: row.hi, gap: row.gap });
    pairings.set(`${row.b}|${row.a}`, {
      p: 1 - row.p,
      lo: 1 - row.hi,
      hi: 1 - row.lo,
      gap: -row.gap,
    });
  }
  const playIn = new Map<string, string>();
  for (const row of builder.play_in_winners ?? []) {
    playIn.set(row.teamA, row.winner);
    playIn.set(row.teamB, row.winner);
  }
  const seeds = new Map(builder.teams.map((team) => [team.team, team.seed]));

  return {
    root,
    nodes,
    games: Object.values(nodes).filter((node) => node.round !== null),
    points: builder.round_points,
    advancement,
    pairing: (a, b) => {
      const found = pairings.get(`${a}|${b}`);
      if (!found) throw new Error(`No pairing for ${a} vs ${b}`);
      return found;
    },
    playInWinner: (team) => playIn.get(team),
    seed: (team) => seeds.get(team) ?? 99,
    championMargin: builder.champion_margin_points ?? 1,
  };
}

export const winChance = (model: BracketModel, team: string, round: Round) =>
  model.advancement[team]?.[round] ?? (round === "First Four" ? 1 : 0);

/** Chance a team is playing in a given round's game (won every earlier round). */
export function reachChance(model: BracketModel, team: string, round: Round) {
  const i = ROUNDS.indexOf(round);
  return i <= 1 ? winChance(model, team, "First Four") : winChance(model, team, ROUNDS[i - 1]);
}

export interface Solution {
  picks: Picks;
  score: number;
  champion: string;
  championValues: Record<string, number>;
}

/** Best expected-score bracket consistent with `locks`; null if the locks conflict. */
export function solve(model: BracketModel, locks: Locks, champion?: string): Solution | null {
  const memo = new Map<string, Record<string, number>>();
  const values = (node: BracketNode): Record<string, number> => {
    const cached = memo.get(node.id);
    if (cached) return cached;
    const out: Record<string, number> = {};
    if (!node.kids) {
      const known = node.teams.length === 2 ? model.playInWinner(node.teams[0]) : undefined;
      const weight = node.round ? (model.points[node.round] ?? 0) : 0;
      for (const team of node.teams) {
        if (known && known !== team) continue;
        if (locks[node.id] && locks[node.id] !== team) continue;
        out[team] = node.round ? weight * winChance(model, team, "First Four") : 0;
      }
    } else {
      const [left, right] = node.kids.map(values);
      const bestLeft = maxOf(left);
      const bestRight = maxOf(right);
      if (!Number.isFinite(bestLeft) || !Number.isFinite(bestRight)) return out;
      const weight = model.points[node.round!] ?? 0;
      for (const [team, value] of Object.entries(left)) {
        if (locks[node.id] && locks[node.id] !== team) continue;
        out[team] = weight * winChance(model, team, node.round!) + value + bestRight;
      }
      for (const [team, value] of Object.entries(right)) {
        if (locks[node.id] && locks[node.id] !== team) continue;
        out[team] = weight * winChance(model, team, node.round!) + value + bestLeft;
      }
    }
    memo.set(node.id, out);
    return out;
  };
  const rootValues = values(model.root);
  const candidates = champion ? { [champion]: rootValues[champion] } : rootValues;
  if (!Object.keys(candidates).length || Object.values(candidates).some((v) => v === undefined)) {
    return null;
  }
  const best = argMax(candidates);
  const picks: Picks = {};
  const fill = (node: BracketNode, winner: string) => {
    if (node.round) picks[node.id] = winner;
    if (!node.kids) return;
    const inLeft = winner in values(node.kids[0]);
    fill(node.kids[inLeft ? 0 : 1], winner);
    const other = node.kids[inLeft ? 1 : 0];
    fill(other, argMax(values(other)));
  };
  fill(model.root, best);
  return { picks, score: rootValues[best], champion: best, championValues: rootValues };
}

/** The pair of teams meeting in a game under a set of picks. */
export function matchup(node: BracketNode, picks: Picks): [string, string] {
  if (!node.kids) return [node.teams[0], node.teams[1]];
  const side = (child: BracketNode) => (child.round ? picks[child.id] : child.teams[0]);
  return [side(node.kids[0]), side(node.kids[1])];
}

const isAncestor = (ancestor: BracketNode, node: BracketNode) => {
  for (let p = node.parent; p; p = p.parent) if (p === ancestor) return true;
  return false;
};

/**
 * Lock `team` to win `gameId`, dropping earlier locks it contradicts: a later
 * game cannot keep a team that now loses here, and an earlier game on the
 * picked team's path must have it winning.
 */
export function lockPick(model: BracketModel, locks: Locks, gameId: string, team: string) {
  const node = model.nodes[gameId];
  const next: Locks = { ...locks, [gameId]: team };
  const dropped: { gameId: string; team: string }[] = [];
  for (const [id, locked] of Object.entries(locks)) {
    if (id === gameId) continue;
    const other = model.nodes[id];
    const laterLoser = isAncestor(other, node) && node.teams.includes(locked) && locked !== team;
    const earlierConflict =
      isAncestor(node, other) && other.teams.includes(team) && locked !== team;
    if (laterLoser || earlierConflict) {
      delete next[id];
      dropped.push({ gameId: id, team: locked });
    }
  }
  return { locks: next, dropped };
}

/**
 * Champion for a new entry: the best champion not used by `taken`, preferring a
 * higher seed number (a less common public pick) among contenders within the
 * configured margin of expected points.
 */
export function nextEntryChampion(model: BracketModel, taken: string[]): string | null {
  const values = solve(model, {})?.championValues ?? {};
  const remaining = Object.entries(values).filter(([team]) => !taken.includes(team));
  if (!remaining.length) return null;
  const best = Math.max(...remaining.map(([, v]) => v));
  const contenders = remaining.filter(([, v]) => v >= best - model.championMargin);
  contenders.sort((a, b) => model.seed(b[0]) - model.seed(a[0]) || b[1] - a[1]);
  return contenders[0][0];
}

/** Expected points at stake in a game of a bracket. */
export function pointsAtStake(model: BracketModel, node: BracketNode, picks: Picks) {
  if (!node.round || node.round === "First Four") return 0;
  const [a, b] = matchup(node, picks);
  const p = model.pairing(a, b).p;
  return (
    reachChance(model, a, node.round) *
    reachChance(model, b, node.round) *
    (model.points[node.round] ?? 0) *
    Math.min(p, 1 - p)
  );
}

/** For a team, the likely opponents' strength and its chance to win each round it reaches. */
export function pathDifficulty(model: BracketModel, team: string, strength: (t: string) => number) {
  const rows: { round: Round; winIfReached: number; opponentStrength: number }[] = [];
  let node: BracketNode | null = model.root;
  const path: BracketNode[] = [];
  while (node && node.kids) {
    path.unshift(node);
    node = node.kids.find((kid) => kid.teams.includes(team)) ?? null;
  }
  for (const game of path) {
    const other = game.kids!.find((kid) => !kid.teams.includes(team))!;
    const weights = other.teams.map((t) => winChance(model, t, other.round ?? "First Four"));
    const total = weights.reduce((a, b) => a + b, 0);
    const reach = reachChance(model, team, game.round!);
    rows.push({
      round: game.round!,
      winIfReached: reach > 0 ? winChance(model, team, game.round!) / reach : 0,
      opponentStrength:
        other.teams.reduce((acc, t, i) => acc + strength(t) * weights[i], 0) / total,
    });
  }
  return rows;
}

const maxOf = (values: Record<string, number>) => Math.max(...Object.values(values));
const argMax = (values: Record<string, number>) =>
  Object.entries(values).reduce((a, b) => (b[1] > a[1] ? b : a))[0];

/** Choose each matchup favorite, respecting confirmed Opening Round winners. */
export function favoriteBracket(model: BracketModel) {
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
  return { picks: favorite, score };
}

/** Whether `picks` names an eligible winner, arriving from a child game, for every game. */
export function isLegalPicks(model: BracketModel, picks: Picks): boolean {
  if (!picks || typeof picks !== "object" || Array.isArray(picks)) return false;
  for (const game of model.games) {
    const [a, b] = matchup(game, picks);
    const winner = picks[game.id];
    if (!winner || (winner !== a && winner !== b)) return false;
    if (game.round === "First Four") {
      const confirmed = model.playInWinner(a);
      if (confirmed && confirmed !== winner) return false;
    }
  }
  return true;
}

/** Expected points of a complete bracket, by the same sum the solver maximizes. */
export function expectedPoints(model: BracketModel, picks: Picks): number {
  let total = 0;
  for (const game of model.games) {
    const round = game.round!;
    total += (model.points[round] ?? 0) * winChance(model, picks[game.id], round);
  }
  return total;
}

/** Identifies a bracket by its picks after the Opening Round. */
export function picksKey(model: BracketModel, picks: Picks): string {
  return model.games
    .filter((game) => game.round !== "First Four")
    .map((game) => picks[game.id])
    .join("|");
}

/**
 * Picks from a prepared entry: winners aligned with the scored game ids. Each
 * Opening Round game takes the team its next game picks, or the confirmed winner.
 * Returns null when the picks do not form a legal bracket for this field.
 */
export function picksFromSet(
  model: BracketModel,
  gameIds: string[],
  winners: string[],
): Picks | null {
  if (gameIds.length !== winners.length) return null;
  const picks: Picks = {};
  gameIds.forEach((id, i) => (picks[id] = winners[i]));
  for (const game of model.games) {
    if (game.round !== "First Four") continue;
    const next = game.parent ? picks[game.parent.id] : undefined;
    picks[game.id] =
      model.playInWinner(game.teams[0]) ??
      (next !== undefined && game.teams.includes(next) ? next : game.teams[0]);
  }
  return isLegalPicks(model, picks) && Object.keys(picks).length === model.games.length
    ? picks
    : null;
}

/**
 * Reset only the unscored Opening Round placeholders of a bracket: a confirmed winner,
 * else the team the next game picks, else the existing placeholder. Scored picks are never touched.
 */
export function reconcilePlayIn(model: BracketModel, picks: Picks): Picks {
  if (!picks || typeof picks !== "object" || Array.isArray(picks)) return picks;
  const next: Picks = { ...picks };
  for (const game of model.games) {
    if (game.round !== "First Four") continue;
    const later = game.parent ? next[game.parent.id] : undefined;
    const kept = next[game.id];
    next[game.id] =
      model.playInWinner(game.teams[0]) ??
      (later !== undefined && game.teams.includes(later)
        ? later
        : kept !== undefined && game.teams.includes(kept)
          ? kept
          : game.teams[0]);
  }
  return next;
}
