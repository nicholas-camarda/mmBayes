import { it, expect } from "vitest";
import type { BracketPayload } from "../types/payload";
import { checkEvidence } from "./checkEvidence";
it("refuses stale, mismatched, repeated or missing explanations", () => {
  const pair = [["C"], ["B"]];
  const estimate = {
    baseline: 0.3,
    pool: 0.4,
    lower: -0.1,
    upper: 0.3,
    trials: 10,
    best: 11,
    score: 10,
  };
  const changes = [10, 13, 50, 500].map((size) => ({
    size,
    entry: 1,
    id: "game",
    pick: "C",
    other: "B",
    back: "A",
    linked: [] as string[],
    public: [0.4, 0.6],
    model: [0.5, 0.5],
    effect: {
      equal: 9,
      better: 1,
      worse: 0,
      keep: 0.4,
      revert: 0.3,
      gain: 0.1,
      lo: -0.2,
      hi: 0.4,
      mean: 0.5,
      interval: [0.4, 0.6],
      bins: { counts: [1, 1], breaks: [0.4, 0.5, 0.6] },
    },
  }));
  const evidence = {
    year: 2026,
    estimates: { 10: estimate, 13: estimate, 50: estimate, 500: estimate },
    changes,
  };
  const p = {
    bracket_year: 2026,
    builder: {
      entry_sets: {
        entries: [{ picks: ["A"] }, { picks: ["B"] }],
        games: ["game"],
        pool_pairs: { 10: pair, 13: pair, 50: pair, 500: pair },
        pool_evidence: evidence,
      },
    },
  } as unknown as BracketPayload;
  expect(() => checkEvidence(p)).not.toThrow();
  for (const prop of [
    { entry: 2 },
    { size: 10 },
    { pick: "A" },
    { other: "D" },
    { linked: ["game"] },
    { effect: { ...changes[1].effect, keep: 0.7 } },
  ]) {
    evidence.changes = changes.map((r, i) => (i === 1 ? { ...r, ...prop } : r));
    expect(() => checkEvidence(p)).toThrow();
  }
  evidence.changes = [...changes, changes[1]];
  expect(() => checkEvidence(p)).toThrow();
  evidence.changes = changes.slice(1);
  expect(() => checkEvidence(p)).toThrow();
  evidence.changes = changes;
  evidence.year = 2025;
  expect(() => checkEvidence(p)).toThrow();
});
