// Chooses any number of brackets together for the best score (#100).
//
// The R pipeline writes the simulated tournaments it chose its entries on. This
// module runs the same search on them, so the number typed in the app drives
// the generation: each entry takes its best single move while the others stay
// fixed, until no move helps, maximizing the mean best score across the
// simulated tournaments. Entries differ in their scored picks; champions may
// repeat. R/entry_sets.R is the reference implementation.

import type { BuilderPayload } from "../types/payload";
import {
  nextEntryChampion,
  picksFromSet,
  solve,
  winChance,
  type BracketModel,
  type Picks,
  type Round,
} from "./bracketModel";

export type EntrySetsPayload = NonNullable<BuilderPayload["entry_sets"]>;

interface Side {
  game: number;
  teams: number[];
}

/** The bracket and simulated tournaments in array form. */
export interface Tournament {
  ids: string[];
  teams: string[];
  weight: Float64Array;
  eligible: number[][];
  sides: [Side, Side][];
  parent: Int32Array;
  leafGame: Int32Array;
  expected: Map<number, number>[];
  n: number;
  winners: Uint8Array;
}

/** Identifies the forecast an entry was generated from: a hash of every simulated outcome. */
export const forecastSignature = (sets: EntrySetsPayload | undefined) => {
  if (!sets) return undefined;
  let hash = 0x811c9dc5;
  const text = `${sets.simulations.n}|${sets.teams.join(",")}|${sets.games.join(",")}|${sets.simulations.winners}`;
  for (let i = 0; i < text.length; i++) {
    hash ^= text.charCodeAt(i);
    hash = Math.imul(hash, 0x01000193);
  }
  return `${sets.simulations.n}:${(hash >>> 0).toString(16)}`;
};

export class EntryCountError extends Error {}

export function compileTournament(model: BracketModel, sets: EntrySetsPayload): Tournament {
  const ids = sets.games;
  const teams = sets.teams;
  const teamIndex = new Map(teams.map((team, i) => [team, i]));
  const index = new Map(ids.map((id, i) => [id, i]));
  const G = ids.length;
  const team = (name: string) => {
    const found = teamIndex.get(name);
    if (found === undefined) throw new Error(`The simulated tournaments do not include ${name}`);
    return found;
  };
  const weight = new Float64Array(G);
  const sides: [Side, Side][] = [];
  const eligible: number[][] = [];
  const parent = new Int32Array(G).fill(-1);
  const leafGame = new Int32Array(teams.length).fill(-1);
  const expected: Map<number, number>[] = [];
  ids.forEach((id, g) => {
    const node = model.nodes[id];
    if (!node?.kids) throw new Error(`Game ${id} is not in this bracket`);
    weight[g] = model.points[node.round!] ?? 0;
    const made = node.kids.map((kid): Side => {
      if (kid.round && kid.round !== "First Four") {
        const child = index.get(kid.id);
        if (child === undefined) throw new Error(`Game ${kid.id} is missing from the simulations`);
        parent[child] = g;
        return { game: child, teams: [] };
      }
      const known = kid.teams.length === 2 ? model.playInWinner(kid.teams[0]) : undefined;
      const names = kid.teams.filter((name) => !known || name === known);
      for (const name of names) leafGame[team(name)] = g;
      return { game: -1, teams: names.map(team) };
    }) as [Side, Side];
    sides.push(made);
    eligible.push(made.flatMap((side) => (side.game >= 0 ? eligible[side.game] : side.teams)));
    expected.push(
      new Map(
        eligible[g].map((t) => [t, weight[g] * winChance(model, teams[t], node.round as Round)]),
      ),
    );
  });
  const bytes = Uint8Array.from(atob(sets.simulations.winners), (c) => c.charCodeAt(0));
  const n = sets.simulations.n;
  if (bytes.length !== n * G) throw new Error("The simulated tournaments have the wrong size");
  // Stored 1-based by tournament; hold 0-based by game for fast scans.
  const winners = new Uint8Array(bytes.length);
  for (let i = 0; i < bytes.length; i++) winners[i] = bytes[i] - 1;
  return { ids, teams, weight, eligible, sides, parent, leafGame, expected, n, winners };
}

type Pick = Int16Array;

const keyOf = (pick: Pick) => pick.join(",");

/** Number of distinct brackets by scored picks. */
export function countDistinctBrackets(t: Tournament): number {
  const ways: Map<number, number>[] = [];
  const side = (s: Side) =>
    s.game >= 0 ? ways[s.game] : new Map(s.teams.map((team) => [team, 1] as [number, number]));
  t.sides.forEach(([left, right], g) => {
    const l = side(left);
    const r = side(right);
    const sum = (m: Map<number, number>) => [...m.values()].reduce((a, b) => a + b, 0);
    const out = new Map<number, number>();
    for (const [team, w] of l) out.set(team, w * sum(r));
    for (const [team, w] of r) out.set(team, w * sum(l));
    ways[g] = out;
  });
  return [...ways[ways.length - 1].values()].reduce((a, b) => a + b, 0);
}

function advance(t: Tournament, pick: Pick, g: number, team: number): Pick {
  const next = pick.slice();
  const previous = pick[g];
  let node = t.leafGame[team];
  for (;;) {
    next[node] = team;
    if (node === g) break;
    node = t.parent[node];
    if (node < 0) throw new Error("The team cannot reach that game");
  }
  node = t.parent[g];
  while (node >= 0 && next[node] === previous) {
    next[node] = team;
    node = t.parent[node];
  }
  return next;
}

const expectedPointsOf = (t: Tournament, pick: Pick) => {
  let total = 0;
  for (let g = 0; g < pick.length; g++) total += t.expected[g].get(pick[g]) ?? 0;
  return total;
};

function toPick(t: Tournament, picks: Picks): Pick {
  const out = new Int16Array(t.ids.length);
  t.ids.forEach((id, g) => {
    const index = t.teams.indexOf(picks[id]);
    if (index < 0) throw new Error(`Pick ${picks[id]} is not in the simulated tournaments`);
    out[g] = index;
  });
  return out;
}

class Hits {
  private cache = new Map<number, Uint8Array>();
  constructor(private t: Tournament) {}
  get(g: number, team: number) {
    const key = g * 1000 + team;
    let found = this.cache.get(key);
    if (!found) {
      const { n, winners, ids } = this.t;
      found = new Uint8Array(n);
      for (let s = 0; s < n; s++) found[s] = winners[s * ids.length + g] === team ? 1 : 0;
      this.cache.set(key, found);
    }
    return found;
  }
}

function scoreOf(t: Tournament, hits: Hits, pick: Pick) {
  const score = new Float64Array(t.n);
  for (let g = 0; g < pick.length; g++) {
    if (t.weight[g] === 0) continue;
    const hit = hits.get(g, pick[g]);
    for (let s = 0; s < t.n; s++) score[s] += t.weight[g] * hit[s];
  }
  return score;
}

const meanMax = (a: Float64Array, b: Float64Array) => {
  let total = 0;
  for (let s = 0; s < a.length; s++) total += a[s] > b[s] ? a[s] : b[s];
  return total / a.length;
};

function bestMove(
  t: Tournament,
  hits: Hits,
  pick: Pick,
  score: Float64Array,
  othersMax: Float64Array,
) {
  const current = meanMax(score, othersMax);
  let best: { gain: number; pick: Pick; score: Float64Array } | null = null;
  let bestGain = 0;
  const scratch = new Float64Array(t.n);
  for (let g = 0; g < pick.length; g++) {
    for (const team of t.eligible[g]) {
      if (team === pick[g]) continue;
      const candidate = advance(t, pick, g, team);
      scratch.set(score);
      let changed = false;
      for (let k = 0; k < pick.length; k++) {
        if (candidate[k] === pick[k] || t.weight[k] === 0) continue;
        changed = true;
        const gained = hits.get(k, candidate[k]);
        const lost = hits.get(k, pick[k]);
        const w = t.weight[k];
        for (let s = 0; s < t.n; s++) scratch[s] += w * (gained[s] - lost[s]);
      }
      if (!changed) continue;
      const gain = meanMax(scratch, othersMax) - current;
      if (gain > bestGain + 1e-12) {
        bestGain = gain;
        best = { gain, pick: candidate, score: scratch.slice() };
      }
    }
  }
  return best;
}

/** Add the most valuable distinct brackets one move from a member. */
function extend(t: Tournament, set: Pick[], total: number, fixed: Pick[]): Pick[] {
  const out = [...set];
  const taken = new Set([...fixed, ...out].map(keyOf));
  while (out.length < total) {
    let best: Pick | null = null;
    let bestValue = -Infinity;
    for (const pick of out) {
      for (let g = 0; g < pick.length; g++) {
        for (const team of t.eligible[g]) {
          if (team === pick[g]) continue;
          const candidate = advance(t, pick, g, team);
          if (taken.has(keyOf(candidate))) continue;
          const value = expectedPointsOf(t, candidate);
          if (value > bestValue) {
            best = candidate;
            bestValue = value;
          }
        }
      }
    }
    if (!best) throw new EntryCountError(`Only ${out.length} distinct brackets could be built.`);
    out.push(best);
    taken.add(keyOf(best));
  }
  return out;
}

const canonical = (set: Pick[]) =>
  [...set].sort((a, b) => {
    for (let g = a.length - 1; g >= 0; g--) if (a[g] !== b[g]) return a[g] - b[g];
    return 0;
  });

export interface Progress {
  moves: number;
  budget: number;
}

const tick = () => new Promise<void>((resolve) => setTimeout(resolve, 0));

interface Search {
  t: Tournament;
  hits: Hits;
  fixedScores: Float64Array[];
  signal?: AbortSignal;
  onProgress?: (progress: Progress) => void;
  movesPerEntry: number;
}

async function searchSet(search: Search, start: Pick[]) {
  const { t, hits, fixedScores } = search;
  let set = canonical(start);
  const scores: Float64Array[] = set.map((pick) => scoreOf(t, hits, pick));
  const budget = search.movesPerEntry * set.length;
  let moves = 0;
  const zero = new Float64Array(t.n);
  const bestOf = (skip: number) => {
    const out = new Float64Array(t.n);
    const all = [...fixedScores, ...scores.filter((_, i) => i !== skip)];
    for (const score of all) for (let s = 0; s < t.n; s++) if (score[s] > out[s]) out[s] = score[s];
    return all.length ? out : zero;
  };
  for (;;) {
    let improved = false;
    let exhausted = false;
    for (let i = 0; i < set.length; i++) {
      if (search.signal?.aborted) throw new DOMException("Canceled", "AbortError");
      await tick();
      const step = bestMove(t, hits, set[i], scores[i], bestOf(i));
      if (!step || step.gain < 1e-9) continue;
      if (moves >= budget) {
        exhausted = true;
        break;
      }
      set[i] = step.pick;
      scores[i] = step.score;
      moves++;
      improved = true;
      search.onProgress?.({ moves, budget });
    }
    if (exhausted || !improved) break;
  }
  const all = [...fixedScores, ...scores];
  let total = 0;
  for (let s = 0; s < t.n; s++) total += Math.max(...all.map((score) => score[s]));
  set = canonical(set);
  return { set, value: total / t.n };
}

export interface Generated {
  picks: Picks[];
  /** Mean best score of the whole set (including fixed entries) on the shared tournaments. */
  value: number;
}

/**
 * Choose `count` brackets together, `fixed` of which are brackets that must stay
 * as they are (the user's own work). Returns only the new brackets, best first.
 */
export async function generateEntries(
  model: BracketModel,
  sets: EntrySetsPayload,
  count: number,
  options: {
    fixed?: Picks[];
    signal?: AbortSignal;
    onProgress?: (progress: Progress) => void;
    movesPerEntry?: number;
  } = {},
): Promise<Generated> {
  if (!Number.isSafeInteger(count) || count < 1) {
    throw new EntryCountError("Enter a whole number of brackets, 1 or more.");
  }
  const t = compileTournament(model, sets);
  const fixed = (options.fixed ?? []).map((picks) => toPick(t, picks));
  const fixedKeys = fixed.map(keyOf);
  const possible = countDistinctBrackets(t);
  if (count > possible) {
    throw new EntryCountError(
      `${count} brackets were requested, but only ${possible.toLocaleString("en-US")} distinct brackets exist.`,
    );
  }
  const free = count - fixed.length;
  if (free < 0) throw new EntryCountError("More brackets are kept than were requested.");
  const hits = new Hits(t);
  const search: Search = {
    t,
    hits,
    fixedScores: fixed.map((pick) => scoreOf(t, hits, pick)),
    signal: options.signal,
    onProgress: options.onProgress,
    movesPerEntry: options.movesPerEntry ?? 200,
  };
  const toPicks = (set: Pick[]) =>
    set.map((pick) => {
      const full = picksFromSet(
        model,
        t.ids,
        Array.from(pick, (team) => t.teams[team]),
      );
      if (!full) throw new Error("A generated bracket does not fit this field.");
      return full;
    });
  if (free === 0) return { picks: [], value: meanBest(t, search.fixedScores) };

  const best = (champion?: string) => {
    const solved = solve(model, {}, champion)!;
    return toPick(t, solved.picks);
  };
  // v1.0 entries in champion order, as many as there are free entries.
  const taken: string[] = [];
  const baseline: Pick[] = [];
  while (baseline.filter((pick) => !fixedKeys.includes(keyOf(pick))).length < free) {
    const champion = nextEntryChampion(model, taken);
    if (!champion) break;
    taken.push(champion);
    baseline.push(best(champion));
  }
  let value: number;
  let chosen: Pick[];
  if (count === 1) {
    // One entry: the bracket with the highest expected points.
    chosen = [best()];
    value = meanBest(t, [scoreOf(t, hits, chosen[0])]);
  } else {
    const usable = baseline.filter((pick) => !fixedKeys.includes(keyOf(pick)));
    const starts = [extend(t, usable.slice(0, free), free, fixed)];
    if (count === 2 && free === 2 && usable.length >= 2) {
      const values = solve(model, {})!.championValues;
      const leaders = Object.entries(values)
        .sort((a, b) => b[1] - a[1])
        .slice(0, 4)
        .map(([champion]) => best(champion));
      starts.push(usable.slice(0, 2));
      for (let i = 0; i < leaders.length; i++)
        for (let j = i + 1; j < leaders.length; j++) starts.push([leaders[i], leaders[j]]);
    }
    const seen = new Set<string>();
    const distinct = starts.filter((start) => {
      const key = start.map(keyOf).sort().join("|");
      if (seen.has(key)) return false;
      seen.add(key);
      return true;
    });
    let winner: { set: Pick[]; value: number } | null = null;
    for (const start of distinct) {
      const found = await searchSet(search, start);
      if (!winner || found.value > winner.value) winner = found;
    }
    chosen = winner!.set;
    value = winner!.value;
  }
  if (
    new Set([...chosen, ...fixed].map(keyOf)).size !== chosen.length + fixed.length ||
    chosen.length !== free
  ) {
    throw new Error("The search returned fewer distinct brackets than requested.");
  }
  if (options.signal?.aborted) throw new DOMException("Canceled", "AbortError");
  const ordered = chosen
    .map((pick) => ({ pick, points: expectedPointsOf(t, pick) }))
    .sort((a, b) => b.points - a.points)
    .map((item) => item.pick);
  return { picks: toPicks(ordered), value };
}

function meanBest(t: Tournament, scores: Float64Array[]) {
  let total = 0;
  for (let s = 0; s < t.n; s++) total += Math.max(...scores.map((score) => score[s]));
  return total / t.n;
}
