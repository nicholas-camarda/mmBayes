import { afterEach, vi, beforeEach, describe, expect, it } from "vitest";
import { fireEvent, render, screen, within } from "@testing-library/react";
import { BracketApp } from "./BracketApp";
import bracketFixture from "../../../tests/fixtures/dashboard_payload_bracket.json";
import type { BracketPayload } from "../types/payload";
import { buildBracketModel, matchup, solve, favoriteBracket } from "../lib/bracketModel";

// jsdom has no Web Locks. Browser tests exercise actual cross-tab serialization.
beforeEach(() => {
  sessionStorage.clear();
  vi.stubGlobal("navigator", {
    locks: { request: async (_key: string, write: () => void) => write() },
  });
});
afterEach(() => {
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
