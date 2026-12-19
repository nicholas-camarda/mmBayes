import { describe, expect, it } from "vitest";
import bracketFixture from "../../../tests/fixtures/dashboard_payload_bracket.json";
import setsFixture from "../../../tests/fixtures/entry_sets.json";
import type { BracketPayload } from "../types/payload";
import {
  buildBracketModel,
  expectedPoints,
  isLegalPicks,
  nextEntryChampion,
  picksFromSet,
  picksKey,
  solve,
} from "./bracketModel";
import {
  EntryCountError,
  compileTournament,
  countDistinctBrackets,
  generateEntries,
  type EntrySetsPayload,
  type Tournament,
} from "./entrySets";

const base = bracketFixture as unknown as BracketPayload;
const sets = setsFixture.entry_sets as unknown as EntrySetsPayload;
const reference = setsFixture.reference as {
  count: number;
  selection_value: number;
  entries: string[][];
}[];
const builder = { ...base.builder, entry_sets: sets };
const model = buildBracketModel(builder);
const keys = (picks: Record<string, string>[]) => picks.map((p) => picksKey(model, p));

describe("generating any number of brackets", () => {
  it("reproduces the R search on the same simulated tournaments for counts 1 to 5", async () => {
    for (const ref of reference) {
      const made = await generateEntries(model, sets, ref.count);
      const expected = ref.entries.map((winners) => picksFromSet(model, sets.games, winners)!);
      expect(keys(made.picks).sort(), `count ${ref.count}`).toEqual(keys(expected).sort());
      expect(made.value).toBeCloseTo(ref.selection_value, 8);
    }
  });

  it("returns exactly the requested distinct legal brackets, repeatably, for unprepared counts", async () => {
    for (const count of [3, 7, 12]) {
      const first = await generateEntries(model, sets, count);
      const again = await generateEntries(model, sets, count);
      expect(first.picks).toHaveLength(count);
      expect(new Set(keys(first.picks)).size).toBe(count);
      expect(first.picks.every((picks) => isLegalPicks(model, picks))).toBe(true);
      expect(keys(again.picks)).toEqual(keys(first.picks));
      const points = first.picks.map((picks) => expectedPoints(model, picks));
      expect(points).toEqual([...points].sort((a, b) => b - a));
    }
  });

  it("chooses the highest expected-points bracket for one entry, without the champion margin", async () => {
    const [only] = (await generateEntries(model, sets, 1)).picks;
    expect(expectedPoints(model, only)).toBeCloseTo(solve(model, {})!.score, 8);
  });

  it("takes the highest expected points for one entry even when the margin rule would not", async () => {
    // A margin of 200 points makes every champion a contender, so v1.0 prefers the least popular one.
    const wide = buildBracketModel({
      ...builder,
      champion_margin_points: 200,
    });
    const v1 = solve(wide, {}, nextEntryChampion(wide, [])!)!;
    expect(v1.score).toBeLessThan(solve(wide, {})!.score - 1);
    const [only] = (await generateEntries(wide, sets, 1)).picks;
    expect(expectedPoints(wide, only)).toBeCloseTo(solve(wide, {})!.score, 8);
    expect(only[wide.root.id]).toBe(solve(wide, {})!.champion);
  });

  it("gives more brackets than champions by repeating champions, never picks", async () => {
    const champions = new Set(
      solve(model, {})!.championValues && Object.keys(solve(model, {})!.championValues),
    );
    const count = champions.size + 2;
    const made = await generateEntries(model, sets, count, { movesPerEntry: 0 });
    expect(made.picks).toHaveLength(count);
    expect(new Set(keys(made.picks)).size).toBe(count);
    expect(new Set(made.picks.map((picks) => picks[model.root.id])).size).toBeLessThan(count);
    expect(made.picks.every((picks) => isLegalPicks(model, picks))).toBe(true);
  }, 120_000);

  it("keeps fixed brackets and chooses the rest around them", async () => {
    const own = solve(model, { "National|Championship|1": solve(model, {})!.champion })!.picks;
    const made = await generateEntries(model, sets, 4, { fixed: [own] });
    expect(made.picks).toHaveLength(3);
    expect(keys(made.picks)).not.toContain(picksKey(model, own));
    expect(new Set(keys([...made.picks, own])).size).toBe(4);
  });

  it("explains requests that cannot be met and never returns fewer", async () => {
    await expect(generateEntries(model, sets, 0)).rejects.toThrow("whole number");
    await expect(generateEntries(model, sets, 2.5)).rejects.toThrow(EntryCountError);
    await expect(generateEntries(model, sets, Number.MAX_SAFE_INTEGER + 2)).rejects.toThrow(
      EntryCountError,
    );
    expect(countDistinctBrackets(compileTournament(model, sets))).toBeGreaterThan(1e15);
    // Four teams: two semifinals and a final allow eight distinct brackets.
    const tiny = {
      sides: [
        [
          { game: -1, teams: [0] },
          { game: -1, teams: [1] },
        ],
        [
          { game: -1, teams: [2] },
          { game: -1, teams: [3] },
        ],
        [
          { game: 0, teams: [] },
          { game: 1, teams: [] },
        ],
      ],
    } as unknown as Tournament;
    expect(countDistinctBrackets(tiny)).toBe(8);
  });

  it("can be canceled without returning a partial set", async () => {
    const controller = new AbortController();
    const running = generateEntries(model, sets, 6, { signal: controller.signal });
    controller.abort();
    await expect(running).rejects.toMatchObject({ name: "AbortError" });
  });

  it("is canceled during the final await when no move can help", async () => {
    // Every simulated tournament equals bracket X, so X is perfect and nothing improves it.
    const x = sets.entries[0].picks;
    const row = Uint8Array.from(x, (team) => sets.teams.indexOf(team) + 1);
    const all = new Uint8Array(row.length * sets.simulations.n);
    for (let i = 0; i < sets.simulations.n; i++) all.set(row, i * row.length);
    let bin = "";
    for (let i = 0; i < all.length; i += 8192)
      bin += String.fromCharCode(...all.subarray(i, i + 8192));
    const perfect = { ...sets, simulations: { ...sets.simulations, winners: btoa(bin) } };
    const fixed = picksFromSet(model, sets.games, x)!;
    const controller = new AbortController();
    const running = generateEntries(model, perfect, 2, {
      fixed: [fixed],
      signal: controller.signal,
    });
    controller.abort();
    await expect(running).rejects.toMatchObject({ name: "AbortError" });
  });

  it("does not return a result once canceled, even when no move helps", async () => {
    const controller = new AbortController();
    controller.abort();
    await expect(
      generateEntries(model, sets, 1, { signal: controller.signal }),
    ).rejects.toMatchObject({
      name: "AbortError",
    });
  });
});
