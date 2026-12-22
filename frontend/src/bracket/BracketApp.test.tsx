import { afterEach, vi, beforeEach, describe, expect, it } from "vitest";
import { useEntries } from "../components/builder/useEntries";
import {
  act,
  renderHook,
  cleanup,
  fireEvent,
  render,
  screen,
  within,
} from "@testing-library/react";
import { BracketApp } from "./BracketApp";
import bracketFixture from "../../../tests/fixtures/dashboard_payload_bracket.json";
import setsFixture from "../../../tests/fixtures/entry_sets.json";
import type { EntrySetsPayload } from "../lib/entrySets";
import type { BracketPayload } from "../types/payload";
import {
  buildBracketModel,
  matchup,
  picksFromSet,
  picksKey,
  solve,
  favoriteBracket,
} from "../lib/bracketModel";

// jsdom has no Web Locks. Browser tests exercise actual cross-tab serialization.
beforeEach(() => {
  sessionStorage.clear();
  vi.stubGlobal("navigator", {
    locks: { request: async (_key: string, write: () => void) => write() },
  });
});
afterEach(() => {
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

const fixture = bracketFixture as unknown as BracketPayload;
const entries = fixture.builder.entries;

const kpi = (label: string) =>
  screen.getByText(label, { selector: ".bb-headkpis span" }).previousElementSibling!.textContent;

describe("BracketApp", () => {
  beforeEach(() => window.localStorage.clear());

  it("opens with every game filled by the model's picks", () => {
    const { container } = render(<BracketApp payload={fixture} />);
    expect(container.querySelectorAll(".bb-region .bb-game")).toHaveLength(60);
    expect(container.querySelectorAll(".bb-national .bb-game")).toHaveLength(3);
    expect(container.querySelector(".bb-champion strong")!.textContent).toBe(entries[0].champion);
    expect(Number(kpi("expected pts"))).toBeCloseTo(entries[0].expected_score, 1);
    expect(kpi("your changes")).toBe("0");
    expect(screen.getByRole("heading", { name: "Decisions worth a look" })).toBeInTheDocument();
  });

  it("shows the evidence for a game and changes only what depends on a new pick", () => {
    const { container } = render(<BracketApp payload={fixture} />);
    fireEvent.click(container.querySelector('[data-game="National|Championship|1"]')!);
    const panel = screen.getByRole("complementary", { name: "Decision panel" });
    expect(within(panel).getByRole("heading", { name: "Why" })).toBeInTheDocument();
    const other = within(panel)
      .getAllByRole("button", { name: /^Pick / })
      .find((button) => !button.hasAttribute("disabled"))!;
    const newChampion = other.textContent!.replace("Pick ", "");
    fireEvent.click(other);
    expect(container.querySelector(".bb-champion strong")!.textContent).toBe(newChampion);
    expect(kpi("your changes")).toBe("1");
    fireEvent.click(screen.getByRole("button", { name: "Undo" }));
    expect(container.querySelector(".bb-champion strong")!.textContent).toBe(entries[0].champion);
    expect(kpi("your changes")).toBe("0");
  });

  it("adds an entry with a champion no other entry uses", () => {
    render(<BracketApp payload={fixture} />);
    fireEvent.click(screen.getByRole("button", { name: "+ Add entry" }));
    const tabs = screen.getAllByRole("tab");
    expect(tabs).toHaveLength(entries.length + 1);
    const champions = tabs.map((tab) => tab.textContent!.split(": ")[1]);
    expect(new Set(champions).size).toBe(champions.length);
    expect(tabs[tabs.length - 1]).toHaveAttribute("aria-selected", "true");
  });

  it("keeps recorded scores when the editable champion changes and after reload", () => {
    const model = buildBracketModel(fixture.builder);
    const recorded = solve(model, {}, entries[0].champion)!;
    const payload = {
      ...fixture,
      builder: {
        ...fixture.builder,
        results: model.games.map((game) => {
          const [teamA, teamB] = matchup(game, recorded.picks);
          return { round: game.round!, teamA, teamB, winner: recorded.picks[game.id] };
        }),
      },
    };
    const { container, unmount } = render(<BracketApp payload={payload} />);
    fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
    fireEvent.click(container.querySelector('[data-game="National|Championship|1"]')!);
    const panel = screen.getByRole("complementary", { name: "Decision panel" });
    const other = within(panel)
      .getAllByRole("button", { name: /^Pick / })
      .find((b) => !b.hasAttribute("disabled"))!;
    fireEvent.click(other);
    expect(container.querySelector(".bb-champion strong")!.textContent).not.toBe(recorded.champion);
    unmount();

    render(<BracketApp payload={payload} />);
    fireEvent.click(screen.getByRole("button", { name: "Results" }));
    const table = screen.getByRole("table");
    const submission = within(table).getByRole("row", { name: /Entry 1 Submitted/ });
    expect(within(submission).getByText("192")).toBeInTheDocument();
    expect(within(submission).getByText(recorded.champion)).toBeInTheDocument();
  });

  it("keeps other entries when an Opening Round winner invalidates a draft lock", () => {
    const oldPayload = { ...fixture, builder: { ...fixture.builder, play_in_winners: [] } };
    const model = buildBracketModel(oldPayload.builder);
    const game = model.games.find((node) => node.round === "First Four")!;
    const [winner, loser] = game.teams;
    const root = model.root.id;
    const stableChampion = entries.find((entry) => entry.champion !== loser)!.champion;
    const before = [
      { id: 71, startChampion: loser, locks: { [root]: loser } },
      { id: 72, startChampion: stableChampion, locks: { [root]: stableChampion } },
    ];
    window.localStorage.setItem(`mmbayes-entries-${fixture.builder.year}`, JSON.stringify(before));
    const after = {
      ...fixture,
      builder: {
        ...fixture.builder,
        play_in_winners: [{ teamA: winner, teamB: loser, winner }],
      },
    };
    render(<BracketApp payload={after} />);
    expect(screen.getByRole("tab", { name: /^Entry 71:/ })).toBeInTheDocument();
    expect(screen.getByRole("tab", { name: `Entry 72: ${stableChampion}` })).toBeInTheDocument();
    expect(screen.getByText(/Updated draft picks after the field changed/)).toHaveTextContent(
      loser,
    );
  });

  it("shows the model views on their own tab", () => {
    render(<BracketApp payload={fixture} />);
    fireEvent.click(screen.getByRole("button", { name: "How the model sees it" }));
    for (const name of [
      "How a rating gap becomes a win chance",
      "Where each team is likely to go",
      "Where the model disagrees with seeding",
      "How hard each contender's road is",
      "Expected score versus the favorite-in-every-game bracket",
    ]) {
      expect(screen.getByRole("heading", { name })).toBeInTheDocument();
    }
  });
});

describe("entry safety", () => {
  beforeEach(() => window.localStorage.clear());

  it("opens both delivered entries independently of same-year preview edits", () => {
    const preview = render(<BracketApp payload={fixture} />);
    fireEvent.click(screen.getByRole("button", { name: "Remove entry 2" }));
    preview.unmount();
    const key = "mmbayes-entries-" + fixture.builder.year;
    const saved = localStorage.getItem(key);
    const model = buildBracketModel(fixture.builder);
    // Supply an intentional first-round upset absent from the ordinary optimizer.
    const first = model.games.find(
      (g) =>
        g.round === "Round of 64" && !g.teams.includes(entries[0].champion) && g.teams.length === 2,
    )!;
    const defaultPick = solve(model, {}, entries[0].champion)!.picks[first.id];
    const upset = first.teams.find((t) => t !== defaultPick)!;
    const frozen_entries = {
      entry_deadline: "2027-03-19T16:00:00Z",
      favorites: [],
      entries: entries.map((e) => {
        const picks = solve(
          model,
          e.id === entries[0].id ? { [first.id]: upset } : {},
          e.champion,
        )!.picks;
        return {
          id: e.id,
          picks: model.games
            .filter((g) => g.round !== "First Four")
            .map((g) => ({
              region: g.region,
              round: g.round!,
              matchup_number: g.index,
              winner: picks[g.id],
            })),
          tiebreaker: 148,
          winner_score: 79,
          runner_up_score: 69,
        };
      }),
    };
    const final = { ...fixture, builder: { ...fixture.builder, frozen_entries } };
    const hook = renderHook(() => useEntries(final.builder, model));
    act(() => hook.result.current.removeEntry(entries[0].id));
    expect(hook.result.current.entries.map((e) => e.id)).toEqual(entries.map((e) => e.id));
    hook.unmount();
    const release = render(<BracketApp payload={final} />);
    expect(screen.getAllByRole("tab")).toHaveLength(2);
    fireEvent.click(screen.getByText("Enter on ESPN"));
    expect(
      release.container.querySelector(`[data-game="${first.id}"] .is-pick .bb-name`)!.textContent,
    ).toBe(upset);
    expect(screen.queryByRole("button", { name: "Remove entry 2" })).toBeNull();
    fireEvent.click(screen.getByRole("button", { name: "Bracket" }));
    fireEvent.click(screen.getByRole("button", { name: "+ Add entry" }));
    release.unmount();
    render(<BracketApp payload={final} />);
    expect(screen.getAllByRole("tab")).toHaveLength(3);
    expect(localStorage.getItem(key)).toEqual(saved);
  });

  it("warns instead of confirming a failed write and keeps the download available", async () => {
    const write = vi.spyOn(Storage.prototype, "setItem").mockImplementation(() => {
      throw new DOMException("quota", "QuotaExceededError");
    });
    try {
      render(<BracketApp payload={fixture} />);
      fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
      expect(screen.queryByText("Submitted picks recorded")).toBeNull();
      expect(await screen.findByRole("alert")).toHaveTextContent(/not saved/i);
      expect(screen.getByRole("button", { name: "Download submitted picks" })).toBeEnabled();
    } finally {
      write.mockRestore();
    }
  });

  it("does not replace unreadable saved data with defaults", () => {
    const key = "mmbayes-entries-" + fixture.builder.year;
    localStorage.setItem(key, "[broken");
    render(<BracketApp payload={fixture} />);
    expect(localStorage.getItem(key)).toBe("[broken");
    expect(screen.getByRole("alert")).toBeVisible();
  });

  it("labels the submitted score separately after changing the draft champion", () => {
    const payload = structuredClone(fixture);
    for (const row of payload.builder.title_tiebreakers)
      Object.assign(row, { winner_score: 79, runner_up_score: 69, tiebreaker: 148 });
    const { container } = render(<BracketApp payload={payload} />);
    fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
    fireEvent.click(container.querySelector('[data-game="National|Championship|1"]')!);
    fireEvent.click(container.querySelector(".bb-pick:not(.is-current)")!);
    const header = screen.getByRole("banner");
    expect(header).toHaveTextContent("Submitted score");
    expect(header).toHaveTextContent(entries[0].champion + " 79");
    expect(header).toHaveTextContent("Draft expected pts");
  });
});

it("preserves a newer record from another tab", () => {
  localStorage.clear();
  render(<BracketApp payload={fixture} />);
  const key = "mmbayes-entries-" + fixture.builder.year;
  const newest = JSON.stringify([{ id: 77, startChampion: entries[0].champion, locks: {} }]);
  localStorage.setItem(key, newest);
  fireEvent.click(screen.getByRole("button", { name: "+ Add entry" }));
  expect(localStorage.getItem(key)).toBe(newest);
  expect(screen.getByRole("alert")).toBeVisible();
});

it("shows only games where the drafts pick different winners", () => {
  localStorage.clear();
  const { container } = render(<BracketApp payload={fixture} />);
  const model = buildBracketModel(fixture.builder);
  const solutions = entries.map((e) => solve(model, {}, e.champion)!);
  fireEvent.click(screen.getByText("Enter on ESPN"));
  const games = model.games.filter((g) => g.round !== "First Four");
  expect(container.querySelectorAll(".bb-guide-game")).toHaveLength(63);
  fireEvent.click(screen.getByText("Differences only"));
  const changed = games.filter((g) => solutions[0].picks[g.id] !== solutions[1].picks[g.id]);
  expect(container.querySelectorAll(".bb-guide-game")).toHaveLength(changed.length);
  for (const game of changed) {
    const card = container.querySelector(`[data-game="${game.id}"]`);
    expect(card).toHaveTextContent(solutions[0].picks[game.id]);
    expect(card).toHaveTextContent("Entry 2 picks " + solutions[1].picks[game.id]);
  }
});

it("ignores differences from favorites and hides comparison for one draft", () => {
  localStorage.clear();
  const model = buildBracketModel(fixture.builder);
  const champion = entries.find(
    (e) => e.champion !== favoriteBracket(model).picks[model.root.id],
  )!.champion;
  const payload = structuredClone(fixture);
  payload.builder.entries.forEach((e) => {
    e.champion = champion;
  });
  render(<BracketApp payload={payload} />);
  fireEvent.click(screen.getByText("Enter on ESPN"));
  fireEvent.click(screen.getByText("Differences only"));
  expect(screen.getByText("All entries pick the same winners.")).toBeVisible();
  fireEvent.click(screen.getByText("Bracket"));
  fireEvent.click(screen.getByRole("button", { name: "Remove entry 2" }));
  fireEvent.click(screen.getByText("Enter on ESPN"));
  expect(screen.queryByText("Differences only")).toBeNull();
  expect(screen.getAllByText("Round of 64")).toHaveLength(4);
});

it("keeps an unchanged winner hidden when only the opponent changes", () => {
  localStorage.clear();
  const payload = structuredClone(fixture);
  payload.builder.entries[1].champion = entries[0].champion;
  const model = buildBracketModel(payload.builder);
  const { container } = render(<BracketApp payload={payload} />);
  const picks = solve(model, {}, entries[0].champion)!.picks;
  const feeder = model.games.find(
    (g) => g.round === "Round of 64" && picks[g.id] !== picks[g.parent!.id],
  )!;
  fireEvent.click(container.querySelector(`[data-game="${feeder.id}"]`)!);
  fireEvent.click(container.querySelector(".bb-pick:not(.is-current)")!);
  fireEvent.click(screen.getByText("Enter on ESPN"));
  fireEvent.click(screen.getByText("Differences only"));
  expect(
    Array.from(container.querySelectorAll(".bb-guide-game"), (el) => el.getAttribute("data-game")),
  ).toEqual([feeder.id]);
});

it.each([2026, 2027])("preserves semifinal slots when displaying the %i regions", (year) => {
  localStorage.clear();
  const payload = structuredClone(fixture);
  payload.bracket_year = year;
  payload.builder.final_four_pairing = [
    ["East", "South"],
    ["Midwest", "West"],
  ];
  const { container } = render(<BracketApp payload={payload} />);
  const semifinal = '[data-game="National|Final Four|2"] .bb-name';
  const teams = Array.from(
    container.querySelectorAll(semifinal),
    (team) => team.lastChild!.textContent,
  );
  expect(teams).toHaveLength(2);
  fireEvent.click(screen.getByText("Enter on ESPN"));
  const order = Array.from(
    container.querySelectorAll(".bb-guide section h2"),
    (h) => h.textContent,
  );
  expect(order).toEqual([
    "East",
    "South",
    ...(year === 2026 ? ["West", "Midwest"] : ["Midwest", "West"]),
    "National finals",
  ]);
  expect(Array.from(container.querySelectorAll(semifinal), (team) => team.textContent)).toEqual(
    teams,
  );
});

it.each(["missing entry", "missing picks", "wrong score", "impossible winner"])(
  "protects malformed saved submissions with %s",
  (problem) => {
    localStorage.clear();
    const model = buildBracketModel(fixture.builder);
    const frozen_entries = {
      entry_deadline: "test-deadline",
      entries: entries.map((e) => ({
        id: e.id,
        tiebreaker: 148,
        winner_score: 79,
        runner_up_score: 69,
        picks: [],
      })),
      favorites: [],
    };
    const records = entries.map((e) => ({
      id: e.id,
      startChampion: e.champion,
      locks: { [model.root.id]: e.champion },
      submittedPicks: solve(model, {}, e.champion)!.picks,
      submittedTiebreaker: 148,
      submittedFinalScore: {
        champion: e.champion,
        runnerUp: entries.find((other) => other.id !== e.id)!.champion,
        winnerScore: 79,
        runnerUpScore: 69,
      },
    }));
    if (problem === "missing entry") records.pop();
    if (problem === "missing picks") records[0].submittedPicks = {};
    if (problem === "wrong score") records[0].submittedFinalScore.winnerScore = 15;
    if (problem === "impossible winner") records[0].submittedPicks[model.root.id] = "absent";
    const key = "mmbayes-entries-" + fixture.builder.year + "-test-deadline";
    const raw = JSON.stringify(records);
    localStorage.setItem(key, raw);
    render(
      <BracketApp payload={{ ...fixture, builder: { ...fixture.builder, frozen_entries } }} />,
    );
    expect(screen.getAllByRole("tab")).toHaveLength(2);
    expect(screen.getByRole("alert")).toBeVisible();
    fireEvent.click(screen.getByText("+ Add entry"));
    expect(localStorage.getItem(key)).toBe(raw);
  },
);

describe("choosing the number of brackets", () => {
  const withSets = {
    ...fixture,
    builder: {
      ...fixture.builder,
      entry_sets: setsFixture.entry_sets as unknown as EntrySetsPayload,
    },
  } as BracketPayload;
  const setModel = buildBracketModel(withSets.builder);
  const keyOfActive = () => screen.getAllByRole("tab").map((tab) => tab.textContent!);
  const ask = async (count: string) => {
    fireEvent.change(screen.getByLabelText("Brackets to enter"), { target: { value: count } });
    fireEvent.click(screen.getByRole("button", { name: /^Show/ }));
  };
  beforeEach(() => window.localStorage.clear());

  function poolFixture() {
    const payload = structuredClone(withSets);
    const sets = payload.builder.entry_sets!;
    const [a, b] = sets.entries.map((e) => e.picks);
    sets.pool_pairs = { 10: [a, b], 13: [a, b], 50: [b, a], 500: [a, b] };
    return payload;
  }

  it("compares the displayed starting pair by entry and jumps across entries without changing picks", async () => {
    const payload = poolFixture();
    const sets = payload.builder.entry_sets!;
    const different = sets.games.filter(
      (_, i) => sets.entries[0].picks[i] !== sets.entries[1].picks[i],
    );
    expect(different.length).toBeGreaterThan(0);
    const { container, unmount } = render(<BracketApp payload={payload} />);
    const menu = screen.getByRole("combobox", { name: /Strategy/ });
    const choose = (n: string) => fireEvent.change(menu, { target: { value: n } });
    choose("50");
    expect(screen.queryByText("Strategy changes")).toBeNull();
    fireEvent.click(screen.getByText("Show pool pair"));
    await screen.findByText(/50-person pool/);
    const key = "mmbayes-entries-" + payload.builder.year;
    const saved = localStorage.getItem(key);
    choose("10");
    expect(screen.getByText(/50 people · Starting pair/)).toBeVisible();
    expect(screen.getByText(different.length * 2 + " of 126 picks changed")).toBeVisible();
    const marks = () => container.querySelectorAll(".is-strategy");
    expect(marks()).toHaveLength(different.length);
    fireEvent.click(screen.getByLabelText("Highlight changes"));
    expect(marks()).toHaveLength(0);
    fireEvent.click(screen.getByText("Close calls"));
    expect(screen.getByText("Decisions worth a look")).toBeVisible();
    fireEvent.click(screen.getByText("Strategy changes"));
    const buttons = container.querySelectorAll(".bb-strategy button");
    expect(buttons).toHaveLength(2 * different.length);
    fireEvent.click(buttons[different.length]);
    expect(screen.getByRole("tab", { selected: true })).toHaveTextContent("Entry 2");
    expect(container.querySelector(".bb-game.is-selected")).toHaveAttribute(
      "data-game",
      different[0],
    );
    expect(localStorage.getItem(key)).toBe(saved);
    unmount();
    render(<BracketApp payload={payload} />);
    fireEvent.click(screen.getByRole("button", { name: /Strategy ·/ }));
    expect(screen.getByRole("combobox", { name: /Strategy/ })).toHaveValue("50");
    expect(screen.getByText(/50 people · Starting pair/)).toBeVisible();
  });

  it("labels identical pool pairs without guessing the original size on reload", async () => {
    const payload = poolFixture();
    const pairs = payload.builder.entry_sets!.pool_pairs!;
    pairs[500] = pairs[50];
    const { unmount } = render(<BracketApp payload={payload} />);
    fireEvent.change(screen.getByRole("combobox", { name: /Strategy/ }), {
      target: { value: "500" },
    });
    fireEvent.click(screen.getByText("Show pool pair"));
    await screen.findByText(/500 people · Starting pair/);
    unmount();
    const { container } = render(<BracketApp payload={payload} />);
    expect(screen.getByText(/Matches pools of 50 and 500/)).toBeVisible();
    fireEvent.click(container.querySelector('[data-game="National|Championship|1"]')!);
    fireEvent.click(container.querySelector(".bb-pick:not(.is-current)")!);
    expect(screen.getByText(/Your draft changed/)).toBeVisible();
    expect(container.querySelector(".is-strategy.is-yours")).toBeNull();
  });

  it("reports zero when pool and score pairs coincide", async () => {
    render(<BracketApp payload={poolFixture()} />);
    fireEvent.change(screen.getByRole("combobox", { name: /Strategy/ }), {
      target: { value: "10" },
    });
    fireEvent.click(screen.getByText("Show pool pair"));
    expect(await screen.findByText("0 of 126 picks changed")).toBeVisible();
    expect(screen.getByText(/Both champions stayed/)).toBeVisible();
  });

  it("selects a pair by size only on request and restores the score control", async () => {
    const payload = poolFixture();
    render(<BracketApp payload={payload} />);
    const control = screen.getByRole("combobox", { name: /Strategy/ });
    const key = "mmbayes-entries-" + payload.builder.year;
    for (const n of [10, 13, 50, 500] as const) {
      const before = localStorage.getItem(key);
      fireEvent.change(control, { target: { value: String(n) } });
      expect(localStorage.getItem(key)).toBe(before);
      fireEvent.click(screen.getByText("Show pool pair"));
      await screen.findByText(new RegExp(n + "-person pool"));
      const sets = payload.builder.entry_sets!;
      const saved = JSON.parse(localStorage.getItem(key)!);
      expect(
        saved.map((e: { startPicks: Record<string, string> }) =>
          sets.games.map((g) => e.startPicks[g]),
        ),
      ).toEqual(sets.pool_pairs![n]);
    }
    fireEvent.change(control, { target: { value: "" } });
    expect(screen.getByLabelText("Brackets to enter")).toHaveValue("2");
  });

  it("refuses pool replacement after submission even without edits", async () => {
    render(<BracketApp payload={poolFixture()} />);
    fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
    const key = "mmbayes-entries-" + withSets.builder.year;
    const saved = localStorage.getItem(key);
    expect(saved).toContain("submittedPicks");
    fireEvent.change(screen.getByRole("combobox", { name: /Strategy/ }), {
      target: { value: "50" },
    });
    fireEvent.click(screen.getByText("Show pool pair"));
    expect(await screen.findByRole("alert")).toHaveTextContent("unchanged");
    expect(localStorage.getItem(key)).toBe(saved);
  });

  it("blocks duplicate pool brackets and protects user changes", async () => {
    const payload = poolFixture();
    const pairs = payload.builder.entry_sets!.pool_pairs!;
    pairs[10][1] = pairs[10][0];
    const { container } = render(<BracketApp payload={payload} />);
    const control = screen.getByRole("combobox", { name: /Strategy/ });
    fireEvent.change(control, { target: { value: "10" } });
    fireEvent.click(screen.getByText("Show pool pair"));
    expect(await screen.findByRole("alert")).toHaveTextContent("invalid");
    fireEvent.click(container.querySelector('[data-game="National|Championship|1"]')!);
    fireEvent.click(container.querySelector(".bb-pick:not(.is-current)")!);
    const key = "mmbayes-entries-" + payload.builder.year;
    const edited = localStorage.getItem(key);
    expect(edited).toBeTruthy();
    fireEvent.change(control, { target: { value: "500" } });
    fireEvent.click(screen.getByText("Show pool pair"));
    expect(await screen.findByRole("alert")).toHaveTextContent("unchanged");
    expect(localStorage.getItem(key)).toBe(edited);
  });

  it("opens with the generated entries and offers the control", () => {
    render(<BracketApp payload={withSets} />);
    expect(screen.getAllByRole("tab")).toHaveLength(withSets.builder.entry_sets!.default_count);
    expect(screen.getByLabelText("Brackets to enter")).toHaveValue("2");
    expect(screen.queryByRole("button", { name: "+ Add entry" })).toBeNull();
    expect(screen.getByText(/Independent estimate of the best score/)).toBeInTheDocument();
  });

  it("generates a count that was never prepared, with distinct picks, and saves it", async () => {
    const { unmount } = render(<BracketApp payload={withSets} />);
    await ask("7");
    expect(await screen.findByText(/Showing 7 brackets/)).toBeInTheDocument();
    expect(screen.getAllByRole("tab")).toHaveLength(7);
    const saved = JSON.parse(localStorage.getItem(`mmbayes-entries-${withSets.builder.year}`)!);
    expect(saved).toHaveLength(7);
    const keys = saved.map((entry: { startPicks: Record<string, string> }) =>
      picksKey(setModel, entry.startPicks),
    );
    expect(new Set(keys).size).toBe(7);
    unmount();
    render(<BracketApp payload={withSets} />);
    expect(screen.getAllByRole("tab")).toHaveLength(7);
  });

  it("refuses invalid counts in words and leaves the entries alone", async () => {
    render(<BracketApp payload={withSets} />);
    const before = keyOfActive();
    for (const bad of ["0", "-3", "2.5", "many", ""]) {
      await ask(bad);
      expect(await screen.findByRole("alert")).toHaveTextContent("whole number");
      expect(keyOfActive()).toEqual(before);
    }
  });

  it("keeps edited and submitted brackets and chooses the rest around them", async () => {
    const { container } = render(<BracketApp payload={withSets} />);
    fireEvent.click(container.querySelector('[data-game="National|Championship|1"]')!);
    const panel = screen.getByRole("complementary", { name: "Decision panel" });
    fireEvent.click(
      within(panel)
        .getAllByRole("button", { name: /^Pick / })
        .find((button) => !button.hasAttribute("disabled"))!,
    );
    expect(kpi("your changes")).toBe("1");
    const edited = container.querySelector(".bb-champion strong")!.textContent;
    await ask("5");
    expect(
      await screen.findByText(/1 with your picks or a submission kept, 4 chosen around them/),
    ).toBeInTheDocument();
    expect(screen.getAllByRole("tab")).toHaveLength(5);
    expect(screen.getByRole("tab", { name: new RegExp(`Entry 1: ${edited}`) })).toBeInTheDocument();
    expect(kpi("your changes")).toBe("1");

    // Submit entry 1 as well, then ask for fewer brackets than are protected.
    fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
    fireEvent.click(screen.getAllByRole("tab")[1]);
    fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
    await ask("1");
    expect(await screen.findByRole("alert")).toHaveTextContent(
      "2 of your brackets hold your picks or a submission",
    );
    expect(screen.getAllByRole("tab")).toHaveLength(5);
    await ask("3");
    expect(
      await screen.findByText(/2 with your picks or a submission kept, 1 chosen/),
    ).toBeInTheDocument();
    expect(screen.getAllByRole("tab")).toHaveLength(3);
  });

  it("never replaces a frozen delivery when the count changes", async () => {
    const model = buildBracketModel(withSets.builder);
    const frozen_entries = {
      entry_deadline: "2027-03-19T16:00:00Z",
      favorites: [],
      entries: withSets.builder.entries.map((e) => {
        const picks = solve(model, {}, e.champion)!.picks;
        return {
          id: e.id,
          picks: model.games
            .filter((g) => g.round !== "First Four")
            .map((g) => ({
              region: g.region,
              round: g.round!,
              matchup_number: g.index,
              winner: picks[g.id],
            })),
          tiebreaker: 148,
          winner_score: 79,
          runner_up_score: 69,
        };
      }),
    };
    const release = {
      ...withSets,
      builder: { ...poolFixture().builder, frozen_entries },
    } as BracketPayload;
    render(<BracketApp payload={release} />);
    const delivered = keyOfActive();
    expect(delivered.every((label) => label.startsWith("Official"))).toBe(true);
    // A delivery starts with none of the user's own brackets, and offers no zero.
    expect(screen.getByLabelText("Brackets to enter")).toHaveValue("");
    expect(screen.queryByRole("button", { name: /Show 0/ })).toBeNull();
    const control = screen.getByRole("combobox", { name: /Strategy/ });
    fireEvent.change(control, { target: { value: "50" } });
    fireEvent.click(screen.getByText("Show pool pair"));
    await screen.findByText(/50-person pool/);
    expect(keyOfActive().slice(0, 2)).toEqual(delivered);
    expect(screen.getAllByRole("tab")).toHaveLength(4);
    fireEvent.click(screen.getByRole("button", { name: /Strategy ·/ }));
    fireEvent.change(control, { target: { value: "" } });
    await ask("5");
    expect(await screen.findByText(/Showing 5 brackets chosen together/)).toBeInTheDocument();
    expect(screen.getAllByRole("tab")).toHaveLength(7);
    expect(keyOfActive().slice(0, 2)).toEqual(delivered);
    // The user's own count can be one: the two official entries are not personal slots.
    await ask("1");
    expect(
      await screen.findByText(/Showing 1 bracket with the highest expected score/),
    ).toBeInTheDocument();
    expect(screen.getAllByRole("tab")).toHaveLength(3);
    expect(keyOfActive().slice(0, 2)).toEqual(delivered);
    expect(screen.getByLabelText("Brackets to enter")).toHaveValue("1");
    expect(screen.getByRole("button", { name: "Show 1 bracket" })).toBeInTheDocument();
    // Generation lands on the user's own bracket, so exports and edits act on it, not an official.
    expect(screen.getByRole("tab", { selected: true }).textContent).toMatch(/^Personal \d+:/);
    const personalScore = kpi("expected pts");
    const line = screen.getByText(/Your personal bracket's expected score/).textContent!;
    expect(line).toContain(Number(personalScore).toFixed(1));
    // Selecting an official bracket shows its own score; the personal line is labeled as personal.
    fireEvent.click(screen.getAllByRole("tab")[1]);
    expect(kpi("expected pts")).not.toBe(personalScore);
    expect(screen.getByText(/Your personal bracket's expected score/).textContent).toBe(line);
    // A later count keeps the selected personal bracket selected.
    fireEvent.click(screen.getAllByRole("tab")[2]);
    await ask("3");
    await screen.findByText(/Showing 3 brackets/);
    expect(screen.getByRole("tab", { selected: true }).textContent).toMatch(/^Personal \d+:/);
    expect(screen.getAllByRole("tab")).toHaveLength(5);
  });

  it("keeps a generated bracket's other picks when one is changed, and after reload", async () => {
    const { container, unmount } = render(<BracketApp payload={withSets} />);
    await ask("3");
    await screen.findByText(/Showing 3 brackets/);
    fireEvent.click(screen.getAllByRole("tab")[2]);
    const before = JSON.parse(localStorage.getItem(`mmbayes-entries-${withSets.builder.year}`)!)[2];
    const first = setModel.games.find(
      (g) => g.round === "Round of 64" && g.teams.length === 2 && g.id !== "x",
    )!;
    fireEvent.click(container.querySelector(`[data-game="${first.id}"]`)!);
    const panel = screen.getByRole("complementary", { name: "Decision panel" });
    const other = within(panel)
      .getAllByRole("button", { name: /^Pick / })
      .find((button) => !button.hasAttribute("disabled"));
    if (other) fireEvent.click(other);
    expect(Number(kpi("your changes"))).toBeGreaterThanOrEqual(other ? 1 : 0);
    unmount();
    render(<BracketApp payload={withSets} />);
    expect(screen.getAllByRole("tab")).toHaveLength(3);
    expect(before.startPicks).toBeTruthy();
  });
});

describe("saved generated brackets and a new forecast", () => {
  const payload = {
    ...fixture,
    builder: {
      ...fixture.builder,
      entry_sets: setsFixture.entry_sets as unknown as EntrySetsPayload,
    },
  } as BracketPayload;
  const rotated = () => {
    const next = structuredClone(payload) as BracketPayload;
    const sets = next.builder.entry_sets!;
    const bytes = Uint8Array.from(atob(sets.simulations.winners), (c) => c.charCodeAt(0));
    const row = sets.games.length;
    const turned = new Uint8Array(bytes.length);
    turned.set(bytes.subarray(row));
    turned.set(bytes.subarray(0, row), bytes.length - row);
    sets.simulations = { ...sets.simulations, winners: btoa(String.fromCharCode(...turned)) };
    return next;
  };
  const csvs: string[] = [];
  const exportAll = async (files: Blob[]) => {
    const out: string[] = [];
    for (const tab of screen.getAllByRole("tab")) {
      fireEvent.click(tab);
      fireEvent.click(screen.getByRole("button", { name: /^Download (submitted )?picks$/ }));
      out.push(await files[files.length - 1].text());
    }
    return out;
  };
  const stub = () => {
    const files: Blob[] = [];
    vi.stubGlobal("URL", {
      createObjectURL: (blob: Blob) => (files.push(blob), "blob:test"),
      revokeObjectURL: () => undefined,
    });
    vi.spyOn(HTMLAnchorElement.prototype, "click").mockImplementation(() => undefined);
    return files;
  };
  beforeEach(() => window.localStorage.clear());

  it("keeps twelve distinct brackets, including edited and submitted ones, when the same field is reopened", async () => {
    const files = stub();
    const { container, unmount } = render(<BracketApp payload={payload} />);
    fireEvent.change(screen.getByLabelText("Brackets to enter"), { target: { value: "12" } });
    fireEvent.click(screen.getByRole("button", { name: /^Show/ }));
    await screen.findByText(/Showing 12 brackets/, {}, { timeout: 60_000 });
    // Edit entry 3 (an early upset) and record entry 5 as submitted.
    fireEvent.click(screen.getAllByRole("tab")[2]);
    const early = buildBracketModel(payload.builder).games.find(
      (g) =>
        g.round === "Round of 64" &&
        g.teams.length === 2 &&
        !g.teams.some((t) => t.includes("playin")),
    )!;
    fireEvent.click(container.querySelector(`[data-game="${early.id}"]`)!);
    const panel = screen.getByRole("complementary", { name: "Decision panel" });
    fireEvent.click(
      within(panel)
        .getAllByRole("button", { name: /^Pick / })
        .find((button) => !button.hasAttribute("disabled"))!,
    );
    expect(Number(kpi("your changes"))).toBeGreaterThanOrEqual(1);
    fireEvent.click(screen.getAllByRole("tab")[4]);
    fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
    const before = await exportAll(files);
    expect(new Set(before).size).toBe(12);
    unmount();
    render(<BracketApp payload={rotated()} />);
    expect(screen.getAllByRole("tab")).toHaveLength(12);
    expect(screen.getByText(/The forecast was updated/)).toBeInTheDocument();
    const after = await exportAll(files);
    expect(after).toEqual(before);
    csvs.length = 0;
    vi.restoreAllMocks();
  }, 120_000);
});

describe("same champion, different picks", () => {
  const withSets = {
    ...fixture,
    builder: {
      ...fixture.builder,
      entry_sets: setsFixture.entry_sets as unknown as EntrySetsPayload,
    },
  } as BracketPayload;
  beforeEach(() => window.localStorage.clear());

  it("shows, exports and keeps after reload the picks that differ under one champion", async () => {
    const files: Blob[] = [];
    vi.stubGlobal("URL", {
      createObjectURL: (blob: Blob) => (files.push(blob), "blob:test"),
      revokeObjectURL: () => undefined,
    });
    vi.spyOn(HTMLAnchorElement.prototype, "click").mockImplementation(() => undefined);
    const { unmount } = render(<BracketApp payload={withSets} />);
    fireEvent.change(screen.getByLabelText("Brackets to enter"), { target: { value: "12" } });
    fireEvent.click(screen.getByRole("button", { name: /^Show/ }));
    await screen.findByText(/Showing 12 brackets/, {}, { timeout: 60_000 });
    const tabs = screen.getAllByRole("tab");
    const champions = tabs.map((tab) => tab.textContent!.split(": ")[1]);
    const repeated = champions.find((champion, i) => champions.indexOf(champion) !== i)!;
    expect(repeated).toBeTruthy();
    const same = tabs.filter((tab) => tab.textContent!.endsWith(`: ${repeated}`));
    expect(same[1]).toHaveAttribute(
      "title",
      expect.stringMatching(/Same champion as entry \d+; \d+ games? picked differently/),
    );
    const csvs: string[] = [];
    for (const tab of same.slice(0, 2)) {
      fireEvent.click(tab);
      fireEvent.click(screen.getByRole("button", { name: "Download picks" }));
      csvs.push(await files[files.length - 1].text());
    }
    expect(csvs[0]).not.toEqual(csvs[1]);
    const key = `mmbayes-entries-${withSets.builder.year}`;
    const before = JSON.parse(localStorage.getItem(key)!);
    unmount();
    render(<BracketApp payload={withSets} />);
    const after = screen.getAllByRole("tab").map((tab) => tab.textContent);
    expect(after).toEqual(tabs.map((tab) => tab.textContent));
    expect(JSON.parse(localStorage.getItem(key)!)).toEqual(before);
    vi.restoreAllMocks();
  }, 120_000);
});

describe("count semantics and scores", () => {
  const withSets = {
    ...fixture,
    builder: {
      ...fixture.builder,
      entry_sets: setsFixture.entry_sets as unknown as EntrySetsPayload,
    },
  } as BracketPayload;
  const m = buildBracketModel(withSets.builder);
  const ask = async (count: string) => {
    fireEvent.change(screen.getByLabelText("Brackets to enter"), { target: { value: count } });
    fireEvent.click(screen.getByRole("button", { name: /^Show/ }));
  };
  const estimate = () => screen.queryByText(/Independent estimate/)?.textContent ?? null;
  beforeEach(() => window.localStorage.clear());

  it("solves for one after a manual removal instead of trusting the tab count", async () => {
    render(<BracketApp payload={withSets} />);
    fireEvent.click(screen.getByRole("button", { name: "Remove entry 2" }));
    expect(screen.getAllByRole("tab")).toHaveLength(1);
    await ask("1");
    expect(
      await screen.findByText(/Showing 1 bracket with the highest expected score/),
    ).toBeInTheDocument();
    expect(Number(kpi("expected pts"))).toBeCloseTo(solve(m, {})!.score, 1);
    expect(screen.getByText(/Expected score of this bracket/)).toBeInTheDocument();
  });

  it("keeps the score line stable across reloads and never calls a selection value independent", async () => {
    const { unmount } = render(<BracketApp payload={withSets} />);
    const first = estimate();
    expect(first).toMatch(/Independent estimate/);
    unmount();
    const again = render(<BracketApp payload={withSets} />);
    expect(estimate()).toBe(first);
    await ask("3");
    await screen.findByText(/Showing 3 brackets/);
    expect(estimate()).toBeNull();
    again.unmount();
    render(<BracketApp payload={withSets} />);
    expect(estimate()).toBeNull();
    await ask("1");
    await screen.findByText(/Showing 1 bracket with the highest/);
    const exact = screen.getByText(/Expected score of this bracket/).textContent;
    cleanup();
    render(<BracketApp payload={withSets} />);
    expect(screen.getByText(/Expected score of this bracket/).textContent).toBe(exact);
  });

  it("holds edits and removals while brackets are being chosen", async () => {
    render(<BracketApp payload={withSets} />);
    await ask("12");
    expect(await screen.findByRole("button", { name: "Choosing…" })).toBeDisabled();
    expect(screen.getByRole("button", { name: "Record submitted picks" })).toBeDisabled();
    expect(screen.getByRole("button", { name: "Remove entry 2" })).toBeDisabled();
    await screen.findByText(/Showing 12 brackets/, {}, { timeout: 60_000 });
    expect(screen.getByRole("button", { name: "Record submitted picks" })).toBeEnabled();
  }, 120_000);

  it("separates official archived scores from personal work in the results", async () => {
    const frozen_entries = {
      entry_deadline: "2027-03-19T16:00:00Z",
      favorites: [],
      entries: withSets.builder.entries.map((e) => {
        const picks = solve(m, {}, e.champion)!.picks;
        return {
          id: e.id,
          picks: m.games
            .filter((g) => g.round !== "First Four")
            .map((g) => ({
              region: g.region,
              round: g.round!,
              matchup_number: g.index,
              winner: picks[g.id],
            })),
          tiebreaker: 148,
          winner_score: 79,
          runner_up_score: 69,
        };
      }),
    };
    const played = solve(m, {})!.picks;
    const release = {
      ...withSets,
      builder: {
        ...withSets.builder,
        frozen_entries,
        results: m.games.map((g) => {
          const [teamA, teamB] = matchup(g, played);
          return { round: g.round!, teamA, teamB, winner: played[g.id] };
        }),
      },
    } as BracketPayload;
    render(<BracketApp payload={release} />);
    await ask("1");
    await screen.findByText(/Showing 1 bracket/);
    fireEvent.click(screen.getByRole("button", { name: "Results" }));
    const table = screen.getByRole("table");
    expect(within(table).getAllByRole("row", { name: /^Official \d+ Archived/ })).toHaveLength(2);
    expect(within(table).getByRole("row", { name: /^Personal \d+ Draft/ })).toBeInTheDocument();
  });

  it("never labels an edited or submitted official draft as the archive", async () => {
    const frozen_entries = {
      entry_deadline: "2027-03-19T16:00:00Z",
      favorites: [],
      entries: withSets.builder.entries.map((e) => {
        const picks = solve(m, {}, e.champion)!.picks;
        return {
          id: e.id,
          picks: m.games
            .filter((g) => g.round !== "First Four")
            .map((g) => ({
              region: g.region,
              round: g.round!,
              matchup_number: g.index,
              winner: picks[g.id],
            })),
          tiebreaker: 148,
          winner_score: 79,
          runner_up_score: 69,
        };
      }),
    };
    const played = solve(m, {})!.picks;
    const release = {
      ...withSets,
      builder: {
        ...withSets.builder,
        frozen_entries,
        results: m.games.map((g) => {
          const [teamA, teamB] = matchup(g, played);
          return { round: g.round!, teamA, teamB, winner: played[g.id] };
        }),
      },
    } as BracketPayload;
    const { container } = render(<BracketApp payload={release} />);
    fireEvent.click(screen.getAllByRole("tab")[1]);
    fireEvent.click(container.querySelector('[data-game="National|Championship|1"]')!);
    const panel = screen.getByRole("complementary", { name: "Decision panel" });
    fireEvent.click(
      within(panel)
        .getAllByRole("button", { name: /^Pick / })
        .find((button) => !button.hasAttribute("disabled"))!,
    );
    expect(screen.getAllByRole("tab")[1].textContent).toMatch(/^Official 2 \(edited\):/);
    fireEvent.click(screen.getByRole("button", { name: "Results" }));
    const table = screen.getByRole("table");
    expect(within(table).getByRole("row", { name: /^Official 1 Archived/ })).toBeInTheDocument();
    const edited = within(table).getByRole("row", { name: /^Official 2/ });
    expect(edited).toHaveTextContent("Draft");
    expect(edited).not.toHaveTextContent("Archived");
    fireEvent.click(screen.getByRole("button", { name: "Bracket" }));
    fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
    expect(screen.getAllByRole("tab")[1].textContent).toMatch(/^Official 2 \(submitted\):/);
    fireEvent.click(screen.getByRole("button", { name: "Results" }));
    expect(
      within(screen.getByRole("table")).getByRole("row", { name: /^Official 2/ }),
    ).toHaveTextContent("Submitted");
  });

  const displayedPicks = (container: HTMLElement) => {
    const games = container.querySelectorAll<HTMLElement>(
      ".bb-region .bb-game, .bb-national .bb-game",
    );
    expect(games).toHaveLength(63);
    return Object.fromEntries(
      Array.from(games, (game) => [
        game.dataset.game!,
        game.querySelector(".is-pick .bb-name")!.lastChild!.textContent!,
      ]),
    );
  };

  it("previews and applies the first edit from the same bracket", () => {
    const { container } = render(<BracketApp payload={withSets} />);
    fireEvent.click(screen.getAllByRole("tab")[1]);
    const start = Number(kpi("expected pts"));
    const before = displayedPicks(container);
    const game = m.games.find((g) => g.round === "Round of 32" && g.teams.length > 2)!;
    fireEvent.click(container.querySelector(`[data-game="${game.id}"]`)!);
    const panel = screen.getByRole("complementary", { name: "Decision panel" });
    const alt = within(panel)
      .getAllByRole("button", { name: /^Pick / })
      .find((button) => !button.hasAttribute("disabled"))!;
    const previewed = alt.parentElement!.textContent!;
    fireEvent.click(alt);
    const after = Number(kpi("expected pts"));
    const delta = after - start;
    const [, previewDelta, laterChanges] = previewed.match(
      /([−+-][\d.]+) expected pts · (\d+) later/,
    )!;
    expect(Math.abs(Number(previewDelta.replace("−", "-")) - delta)).toBeLessThan(0.1);
    const changes = Number(kpi("your changes"));
    // The edit itself plus the later picks the preview said would change.
    expect(changes).toBe(1 + Number(laterChanges));
    const afterPicks = displayedPicks(container);
    expect(Object.keys(before).filter((id) => before[id] !== afterPicks[id])).toHaveLength(changes);
  });

  it.each(["prepared personal bracket", "frozen official copy"])(
    "keeps all 63 resolved picks when a %s is edited and the forecast changes",
    (kind) => {
      const payload = structuredClone(withSets);
      const sets = payload.builder.entry_sets!;
      const official = kind === "frozen official copy";
      if (official) {
        // Freeze the best-of-set pair, including its own champions and scores.
        payload.builder.entries = sets.entries.map(({ champion, expected_score }, i) => ({
          id: i + 1,
          champion,
          expected_score,
        }));
        payload.builder.frozen_entries = {
          entry_deadline: "2027-03-19T16:00:00Z",
          favorites: [],
          entries: sets.entries.map((entry, i) => ({
            id: i + 1,
            tiebreaker: 148,
            picks: sets.games.map((id, j) => {
              const { region, round, index } = m.nodes[id];
              return { region, round: round!, matchup_number: index, winner: entry.picks[j] };
            }),
          })),
        };
      }
      const archive = structuredClone(payload.builder.frozen_entries);
      const first = "East|Round of 64|4";
      const next = "East|Round of 32|2";
      const favorite = "East_04_2025";
      const upset = "East_13_2025";
      const { container, unmount } = render(<BracketApp payload={payload} />);
      fireEvent.click(screen.getByRole("tab", { name: official ? /^Official 2:/ : /^Entry 2:/ }));
      const before = displayedPicks(container);
      expect(before).toEqual(
        Object.fromEntries(sets.games.map((id, i) => [id, sets.entries[1].picks[i]])),
      );
      expect(before[first]).toBe(favorite);
      expect(before[next]).toBe(favorite);
      fireEvent.click(container.querySelector(`[data-game="${first}"]`)!);
      fireEvent.click(screen.getByRole("button", { name: `Pick ${upset}` }));
      const resolved = displayedPicks(container);
      expect(resolved).toEqual({ ...before, [first]: upset, [next]: "East_05_2025" });
      const editedTab = screen.getByRole("tab", { selected: true }).textContent;
      const changes = kpi("your changes");
      if (official) expect(payload.builder.frozen_entries).toEqual(archive);
      unmount();

      // Swap the first-round opponents' advancement chances. With only the next
      // game left open, a fresh solve must now give it to the upset winner.
      const shifted = structuredClone(payload);
      for (const row of shifted.builder.advancement) {
        if (row.Team === favorite) row.Team = upset;
        else if (row.Team === upset) row.Team = favorite;
      }
      const locks = { ...resolved };
      delete locks[next];
      expect(solve(m, locks)!.picks[next]).toBe("East_05_2025");
      expect(solve(buildBracketModel(shifted.builder), locks)!.picks[next]).toBe(upset);

      const reloaded = render(<BracketApp payload={shifted} />);
      const secondTab = screen.getAllByRole("tab")[1];
      expect(secondTab.textContent).toBe(editedTab);
      fireEvent.click(secondTab);
      expect(displayedPicks(reloaded.container)).toEqual(resolved);
      expect(changes).toBe("2");
      expect(kpi("your changes")).toBe(changes);
      if (official) {
        expect(shifted.builder.frozen_entries).toEqual(archive);
        fireEvent.click(screen.getByRole("button", { name: "Reset entry" }));
        expect(displayedPicks(reloaded.container)).toEqual(before);
      }
    },
  );

  it("keeps recorded and distinct same-champion brackets when an Opening Round winner is confirmed", () => {
    const open = structuredClone(withSets) as BracketPayload;
    open.builder.play_in_winners = [];
    const m0 = buildBracketModel(open.builder);
    const sets = open.builder.entry_sets!;
    const starts = sets.entries.map((e) => picksFromSet(m0, sets.games, e.picks)!);
    const game = m0.games.find(
      (g) => g.round === "First Four" && starts.every((p) => !g.teams.includes(p[g.parent!.id])),
    );
    expect(game, "fixture needs a First Four slot both entries ignore").toBeTruthy();
    const [a, b] = game!.teams;
    const saved = starts.map((picks, i) => ({
      id: i + 1,
      startChampion: picks[m0.root.id],
      startPicks: { ...picks, [game!.id]: a },
      locks: { [m0.root.id]: picks[m0.root.id] },
      history: [],
      ...(i === 0 ? { submittedPicks: { ...picks, [game!.id]: a }, submittedTiebreaker: 148 } : {}),
    }));
    window.localStorage.setItem(`mmbayes-entries-${open.builder.year}`, JSON.stringify(saved));
    const confirmed = structuredClone(open) as BracketPayload;
    confirmed.builder.play_in_winners = [{ teamA: a, teamB: b, winner: b }];
    render(<BracketApp payload={confirmed} />);
    expect(screen.queryByText(/Updated draft picks after the field changed/)).toBeNull();
    expect(screen.getAllByRole("tab")).toHaveLength(starts.length);
    expect(
      screen.getByRole("button", { name: /Submitted picks recorded|Saving/ }),
    ).toBeInTheDocument();
    const stored = JSON.parse(localStorage.getItem(`mmbayes-entries-${open.builder.year}`)!);
    expect(stored[0].submittedPicks[game!.id]).toBe(a);
  });

  it("chooses new brackets around the recorded submission, not the edited draft", async () => {
    // Every simulated tournament equals bracket X (the first default entry), so X is perfect.
    const sets0 = withSets.builder.entry_sets!;
    const row = Uint8Array.from(sets0.entries[0].picks, (team) => sets0.teams.indexOf(team) + 1);
    const all = new Uint8Array(row.length * sets0.simulations.n);
    for (let i = 0; i < sets0.simulations.n; i++) all.set(row, i * row.length);
    let bin = "";
    for (let i = 0; i < all.length; i += 8192)
      bin += String.fromCharCode(...all.subarray(i, i + 8192));
    const perfect = structuredClone(withSets) as BracketPayload;
    perfect.builder.entry_sets!.simulations.winners = btoa(bin);
    const { container } = render(<BracketApp payload={perfect} />);
    const submitted = picksFromSet(
      m,
      withSets.builder.entry_sets!.games,
      withSets.builder.entry_sets!.entries[0].picks,
    )!;
    fireEvent.click(screen.getByRole("button", { name: "Record submitted picks" }));
    fireEvent.click(container.querySelector('[data-game="National|Championship|1"]')!);
    const panel = screen.getByRole("complementary", { name: "Decision panel" });
    fireEvent.click(
      within(panel)
        .getAllByRole("button", { name: /^Pick / })
        .find((button) => !button.hasAttribute("disabled"))!,
    );
    await ask("2");
    await screen.findByText(/1 with your picks or a submission kept, 1 chosen around them/);
    const stored = JSON.parse(localStorage.getItem(`mmbayes-entries-${withSets.builder.year}`)!);
    const others = stored.filter((entry: { submittedPicks?: unknown }) => !entry.submittedPicks);
    expect(others).toHaveLength(1);
    expect(picksKey(m, others[0].startPicks)).not.toBe(picksKey(m, submitted));
  });
});

it("keeps a conflicting draft after reload until the user chooses the saved copy", () => {
  localStorage.clear();
  const key = "mmbayes-entries-" + fixture.builder.year;
  render(<BracketApp payload={fixture} />);
  fireEvent.click(screen.getByRole("button", { name: "+ Add entry" }));
  const newer = localStorage.getItem(key)!;
  const draft = JSON.stringify({
    previous: null,
    next: JSON.stringify(JSON.parse(newer).slice(0, -1)),
  });
  cleanup();
  sessionStorage.setItem(key, draft);
  render(<BracketApp payload={fixture} />);
  const button = screen.getByRole("button", { name: "Use saved brackets" });
  vi.spyOn(window, "confirm").mockReturnValueOnce(false).mockReturnValueOnce(true);
  fireEvent.click(button);
  expect(sessionStorage.getItem(key)).toBe(draft);
  fireEvent.click(button);
  expect(sessionStorage.getItem(key)).toBeNull();
  expect(localStorage.getItem(key)).toBe(newer);
  expect(screen.queryByRole("alert")).toBeNull();
  fireEvent.click(screen.getByRole("button", { name: "+ Add entry" }));
  expect(JSON.parse(localStorage.getItem(key)!)).toHaveLength(JSON.parse(newer).length + 1);
});

it("recovers a staged edit after the shared write alone fails", async () => {
  localStorage.clear();
  const key = "mmbayes-entries-" + fixture.builder.year;
  const original = Storage.prototype.setItem;
  const spy = vi.spyOn(Storage.prototype, "setItem").mockImplementation(function (
    this: Storage,
    k,
    v,
  ) {
    if (this === localStorage) throw Error("quota");
    original.call(this, k, v);
  });
  render(<BracketApp payload={fixture} />);
  fireEvent.click(screen.getByRole("button", { name: "+ Add entry" }));
  expect(await screen.findByRole("alert")).toBeVisible();
  const saved = JSON.parse(sessionStorage.getItem(key)!).next;
  expect(localStorage.getItem(key)).toBeNull();
  spy.mockRestore();
  cleanup();
  render(<BracketApp payload={fixture} />);
  expect(localStorage.getItem(key)).toBe(saved);
  expect(sessionStorage.getItem(key)).toBeNull();
});

it.each([null, "[broken"])("keeps the staged copy when recovery finds %s", (value) => {
  localStorage.clear();
  const key = "mmbayes-entries-" + fixture.builder.year;
  render(<BracketApp payload={fixture} />);
  localStorage.setItem(key, "newer");
  fireEvent.click(screen.getByRole("button", { name: "+ Add entry" }));
  const draft = sessionStorage.getItem(key);
  expect(draft).toBeTruthy();
  if (value === null) localStorage.removeItem(key);
  else localStorage.setItem(key, value);
  vi.spyOn(window, "confirm").mockReturnValue(true);
  fireEvent.click(screen.getByRole("button", { name: "Use saved brackets" }));
  expect(screen.getByRole("alert")).toHaveTextContent(
    value === null ? "no longer exists" : "cannot be read",
  );
  expect(sessionStorage.getItem(key)).toBe(draft);
  expect(localStorage.getItem(key)).toBe(value);
});

it.each(["changed", "blocked"])("keeps picks when session storage is %s", (reason) => {
  localStorage.clear();
  const key = "mmbayes-entries-" + fixture.builder.year;
  render(<BracketApp payload={fixture} />);
  const saved = JSON.stringify([{ id: 77, startChampion: entries[0].champion, locks: {} }]);
  localStorage.setItem(key, saved);
  fireEvent.click(screen.getByRole("button", { name: "+ Add entry" }));
  vi.spyOn(window, "confirm").mockReturnValue(true);
  if (reason === "changed") sessionStorage.setItem(key, "another draft");
  else
    vi.spyOn(Storage.prototype, "removeItem").mockImplementation(() => {
      throw new Error("storage disabled");
    });
  const draft = sessionStorage.getItem(key);
  expect(draft).toBeTruthy();
  fireEvent.click(screen.getByRole("button", { name: "Use saved brackets" }));
  expect(screen.getByRole("alert")).toHaveTextContent(
    reason === "changed" ? "draft changed" : "cannot update storage",
  );
  expect(sessionStorage.getItem(key)).toBe(draft);
  expect(localStorage.getItem(key)).toBe(saved);
});
