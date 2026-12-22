import type { BracketPayload } from "../types/payload";
import { POOL_SIZES } from "./poolSizes";

// Refuse stale or misaligned evidence before either the summary or individual picks render.
export function checkEvidence(payload: BracketPayload) {
  const sets = payload.builder?.entry_sets;
  const source = sets?.pool_evidence;
  if (!sets || !source) return;
  const check = (ok: boolean) => {
    if (!ok) throw new Error("Pool evidence does not match the starting brackets.");
  };
  const probability = (x: number) => Number.isFinite(x) && x >= 0 && x <= 1;
  check(source.year === payload.bracket_year && !!sets.pool_pairs && sets.entries.length === 2);
  let expected = 0;
  for (const size of POOL_SIZES) {
    const pair = sets.pool_pairs![size];
    const stats = source.estimates[size];
    check(
      Number.isInteger(stats.trials) &&
        stats.trials > 1 &&
        probability(stats.pool) &&
        probability(stats.baseline) &&
        stats.lower <= stats.upper,
    );
    for (const [i, picks] of pair.entries()) {
      check(pair.length === 2 && picks.length === sets.games.length);
      picks.forEach((pick, j) => {
        const back = sets.entries[i].picks[j];
        if (pick === back) return;
        expected++;
        const matches = source.changes.filter(
          (r) => r.size === size && r.entry === i + 1 && r.id === sets.games[j],
        );
        check(matches.length === 1);
        const r = matches[0],
          e = r.effect;
        check(
          r.pick === pick &&
            r.back === back &&
            r.other === pair[1 - i][j] &&
            Array.isArray(r.linked) &&
            r.linked.every((id) => sets.games.includes(id)) &&
            !!r.duplicate ===
              picks.every((name, k) => (j === k ? back : name) === pair[1 - i][k]) &&
            !!e === (!r.duplicate && r.linked.length === 0),
        );
        check([r.model, r.public].every((v) => v.length === 2 && v.every(probability)));
        if (e) {
          check(
            e.keep === stats.pool &&
              probability(e.revert) &&
              Math.abs(e.keep - e.revert - e.gain) < 0.000002 &&
              e.lo <= e.gain &&
              e.gain <= e.hi,
          );
          check(
            [e.equal, e.better, e.worse].every((n) => Number.isInteger(n) && n >= 0) &&
              e.equal + e.better + e.worse === stats.trials,
          );
          check(
            probability(e.mean) &&
              e.interval.length === 2 &&
              e.interval.every(probability) &&
              e.interval[0] <= e.interval[1] &&
              e.bins.breaks.length === e.bins.counts.length + 1 &&
              Math.max(...e.bins.counts) > 0,
          );
        }
      });
    }
  }
  check(expected === source.changes.length);
}
