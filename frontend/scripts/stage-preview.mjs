// After npm run build, supply the local replay evidence and main study results JSON.
// Only the reviewed comparison fields are copied into the offline preview.
import { readFileSync, writeFileSync } from "node:fs";
import assert from "node:assert/strict";
const read = (path) => readFileSync(path, "utf8");
const raw = read("../output/app/dashboard_payloads.js");
const { bracket } = JSON.parse(raw.split(" = ")[1].trim().replace(/;$/, ""));
const sets = bracket.builder.entry_sets;
const changes = JSON.parse(read(process.argv[2]));
const results = JSON.parse(read(process.argv[3]));
const estimates = {};
assert.equal(bracket.bracket_year, 2026);
for (const size of [10, 50, 500]) {
  const [base, pair] = ["current_app", "proposed"].map((strategy) => {
    const rows = results.filter(
      (row) => row.people === size && row.strategy === strategy && row.scenario === "main",
    );
    assert.equal(rows.length, 1);
    return rows[0];
  });
  estimates[size] = {
    baseline: base.credit,
    pool: pair.credit,
    lower: pair.bound_lower,
    upper: pair.bound_upper,
    trials: pair.tournaments,
    best: base.best_score,
    score: pair.best_score,
  };
  const expected = [];
  sets.pool_pairs[size].forEach((p, i) =>
    sets.games.forEach((game, k) => {
      const back = sets.entries[i].picks[k];
      if (p[k] !== back) expected.push([i + 1, game, back, p[k], sets.pool_pairs[size][1 - i][k]]);
    }),
  );
  const rows = changes.filter((r) => r.size === size);
  assert.deepEqual(
    rows.map((r) => [r.entry, r.id, r.back, r.pick, r.other]).sort(),
    expected.sort(),
  );
  for (const row of rows) {
    assert.equal(Boolean(row.effect), row.linked.length === 0);
    if (row.effect) {
      const e = row.effect;
      assert(Math.abs(pair.credit - e.keep) < 1e-10);
      assert(Math.abs(e.keep - e.revert - e.gain) < 1e-10);
      assert.equal(e.better + e.worse + e.equal, pair.tournaments);
      assert.equal(
        e.bins.counts.reduce((a, b) => a + b),
        1000,
      );
      assert(e.lo <= e.gain && e.gain <= e.hi);
    }
  }
}
writeFileSync(
  "dist/dashboard_payloads.js",
  raw +
    "\n;window.replayPreview=" +
    JSON.stringify({ year: bracket.bracket_year, estimates, changes }) +
    ";",
);
