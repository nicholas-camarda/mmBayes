import { describe, expect, it } from "vitest";
import bracketFixture from "../../../tests/fixtures/dashboard_payload_bracket.json";
import type { BracketPayload, BuilderPayload } from "../types/payload";
import { buildBracketModel, matchup, solve, type Picks } from "./bracketModel";
import { hasResults, playOut, scoreEntry, yearCalibration } from "./results";

const payload = bracketFixture as unknown as BracketPayload;
const model = buildBracketModel(payload.builder);
const best = solve(model, {})!;

/** Results rows for a tournament in which `picks` all came true, limited to `rounds`. */
const resultsFrom = (picks: Picks, rounds?: string[]): NonNullable<BuilderPayload["results"]> =>
  model.games
    .filter((g) => !rounds || rounds.includes(g.round!))
    .map((g) => {
      const [teamA, teamB] = matchup(g, picks);
      return { round: g.round!, teamA, teamB, winner: picks[g.id] };
    });

describe("results view", () => {
  it("gives a bracket that came true every point and every pick", () => {
    const played = playOut(model, resultsFrom(best.picks), best.picks);
    expect(played.played).toBe(63);
    const score = scoreEntry(model, played, best.picks);
    expect(score.points).toBe(192);
    expect(score.correct).toBe(63);
    expect(score.maxPossible).toBe(192);
    expect(score.championAlive).toBe(true);
  });

  it("scores a different-champion entry only on the games it got right", () => {
    const actual = best.picks;
    const other = solve(
      model,
      {},
      Object.keys(best.championValues).find((t) => t !== best.champion),
    )!;
    const played = playOut(model, resultsFrom(actual), other.picks);
    const score = scoreEntry(model, played, other.picks);
    const expected = model.games
      .filter((g) => g.round !== "First Four" && other.picks[g.id] === actual[g.id])
      .reduce((total, g) => total + model.points[g.round!], 0);
    expect(score.points).toBe(expected);
    expect(score.points).toBeLessThanOrEqual(192 - 32);
    expect(score.championAlive).toBe(false);
  });

  it("counts remaining points only for picks still alive after the first round", () => {
    const actual = best.picks;
    const played = playOut(model, resultsFrom(actual, ["First Four", "Round of 64"]), best.picks);
    expect(played.played).toBe(32);
    const score = scoreEntry(model, played, best.picks);
    expect(score.points).toBe(32);
    expect(score.maxPossible).toBe(192);
    // Flip one first-round result: that team's later picks can no longer score.
    const game = model.games.find((g) => g.round === "Round of 64" && g.parent?.round)!;
    const [a, b] = matchup(game, actual);
    const upset = { ...actual, [game.id]: actual[game.id] === a ? b : a };
    const flipped = playOut(model, resultsFrom(upset, ["First Four", "Round of 64"]), best.picks);
    const hurt = scoreEntry(model, flipped, best.picks);
    const lostLater = model.games
      .filter((g) => g.round !== "Round of 64" && g.round !== "First Four")
      .filter((g) => best.picks[g.id] === actual[game.id])
      .reduce((total, g) => total + model.points[g.round!], 0);
    expect(hurt.points).toBe(31);
    expect(hurt.maxPossible).toBe(192 - 1 - lostLater);
    // The unplayed games are projected without breaking the bracket.
    expect(flipped.picks[game.parent!.id]).not.toBe(actual[game.id]);
  });

  it("scores a completed game even when an earlier result is missing", () => {
    const game = model.games.find((node) => node.round === "Round of 32")!;
    const [teamA, teamB] = matchup(game, best.picks);
    const winner = best.picks[game.id];
    const otherTeam = game.kids![0].teams.find((team) => team !== teamA)!;
    const draft = { ...best.picks, [game.kids![0].id]: otherTeam };
    const played = playOut(model, [{ round: game.round!, teamA, teamB, winner }], draft);
    expect(played.played).toBe(1);
    expect(played.winners[game.id]).toBe(winner);
    expect(matchup(game, played.picks)).toEqual([teamA, teamB]);
    expect(scoreEntry(model, played, best.picks).points).toBe(2);
    expect(yearCalibration(model, played)?.games).toBe(1);
  });

  it("computes this year's log loss and Brier score from the matchups that happened", () => {
    const played = playOut(model, resultsFrom(best.picks), best.picks);
    const calibration = yearCalibration(model, played)!;
    const favorites = model.games
      .filter((g) => g.round !== "First Four")
      .map((g) => {
        const [a, b] = matchup(g, best.picks);
        const p = model.pairing(a, b).p;
        return { p: Math.max(p, 1 - p), won: (p >= 0.5 ? a : b) === best.picks[g.id] };
      });
    const logLoss =
      -favorites.reduce((s, f) => s + Math.log(f.won ? f.p : 1 - f.p), 0) / favorites.length;
    expect(calibration.games).toBe(63);
    expect(calibration.logLoss).toBeCloseTo(logLoss, 9);
    expect(calibration.bins.reduce((s, bin) => s + bin.games, 0)).toBe(63);
    for (const bin of calibration.bins) {
      expect(bin.low).toBeLessThanOrEqual(bin.expected);
      expect(bin.high).toBeGreaterThanOrEqual(bin.expected);
      expect(bin.actual).toBeLessThanOrEqual(bin.games);
    }
  });

  it("shows the results tab only once main-bracket games are played", () => {
    expect(hasResults({ ...payload.builder, results: undefined })).toBe(false);
    expect(
      hasResults({ ...payload.builder, results: resultsFrom(best.picks, ["First Four"]) }),
    ).toBe(false);
    expect(hasResults({ ...payload.builder, results: resultsFrom(best.picks) })).toBe(true);
  });
});
