import { describe, expect, it } from "vitest";
import bracketFixture from "../../../tests/fixtures/dashboard_payload_bracket.json";
import type { BracketPayload } from "../types/payload";
import {
  buildBracketModel,
  lockPick,
  matchup,
  nextEntryChampion,
  pathDifficulty,
  pointsAtStake,
  solve,
  winChance,
} from "./bracketModel";

const payload = bracketFixture as unknown as BracketPayload;
const model = buildBracketModel(payload.builder);

const expectedScore = (picks: Record<string, string>) =>
  Object.entries(picks).reduce((total, [id, team]) => {
    const round = model.nodes[id].round!;
    return total + (model.points[round] ?? 0) * winChance(model, team, round);
  }, 0);

describe("bracket model", () => {
  it("builds a 63-game bracket plus play-in slots", () => {
    const main = model.games.filter((g) => g.round !== "First Four");
    expect(main).toHaveLength(63);
    expect(model.root.teams).toHaveLength(68);
  });

  it("reproduces the pipeline's entries and expected scores", () => {
    const first = nextEntryChampion(model, []);
    expect(first).toBe(payload.builder.entries[0].champion);
    const second = nextEntryChampion(model, [first!]);
    expect(second).toBe(payload.builder.entries[1].champion);
    for (const entry of payload.builder.entries) {
      const solution = solve(model, {}, entry.champion)!;
      expect(solution.score).toBeCloseTo(entry.expected_score, 3);
    }
  });

  it("reports a score equal to the sum of points times win chances of its picks", () => {
    const solution = solve(model, {})!;
    expect(Object.keys(solution.picks).length).toBeGreaterThanOrEqual(63);
    expect(solution.score).toBeCloseTo(expectedScore(solution.picks), 9);
  });

  it("keeps a forced upset and only changes picks that depended on the loser", () => {
    const best = solve(model, {})!;
    const game = model.games.find((g) => g.round === "Round of 64")!;
    const [a, b] = matchup(game, best.picks);
    const underdog = best.picks[game.id] === a ? b : a;
    const forced = solve(model, lockPick(model, {}, game.id, underdog).locks)!;
    expect(forced.picks[game.id]).toBe(underdog);
    expect(forced.score).toBeLessThanOrEqual(best.score + 1e-9);
    for (const [id, team] of Object.entries(best.picks)) {
      if (!model.nodes[id].teams.includes(underdog)) expect(forced.picks[id]).toBe(team);
    }
  });

  it("drops an earlier pick that a new pick contradicts", () => {
    const best = solve(model, {})!;
    const champ = best.champion;
    let locks = lockPick(model, {}, model.root.id, champ).locks;
    const opener = model.games.find((g) => g.round === "Round of 64" && g.teams.includes(champ))!;
    const opponent = matchup(opener, best.picks).find((t) => t !== champ)!;
    const result = lockPick(model, locks, opener.id, opponent);
    locks = result.locks;
    expect(result.dropped).toEqual([{ gameId: model.root.id, team: champ }]);
    const after = solve(model, locks)!;
    expect(after.champion).not.toBe(champ);
    expect(after.picks[opener.id]).toBe(opponent);
  });

  it("gives each new entry a champion no earlier entry uses", () => {
    const taken: string[] = [];
    for (let i = 0; i < 6; i++) {
      const next = nextEntryChampion(model, taken)!;
      expect(taken).not.toContain(next);
      taken.push(next);
    }
  });

  it("ranks points at stake and path difficulty in sensible ranges", () => {
    const best = solve(model, {})!;
    for (const game of model.games) {
      const stake = pointsAtStake(model, game, best.picks);
      expect(stake).toBeGreaterThanOrEqual(0);
      if (game.round) expect(stake).toBeLessThanOrEqual((model.points[game.round] ?? 0) / 2);
    }
    const path = pathDifficulty(model, best.champion, () => 1);
    expect(path.map((r) => r.round)).toEqual([
      "Round of 64",
      "Round of 32",
      "Sweet 16",
      "Elite 8",
      "Final Four",
      "Championship",
    ]);
    for (const row of path) expect(row.winIfReached).toBeGreaterThan(0);
  });
});
