import { beforeEach, describe, expect, it } from "vitest";
import { fireEvent, render, screen, within } from "@testing-library/react";
import { BracketApp } from "./BracketApp";
import bracketFixture from "../../../tests/fixtures/dashboard_payload_bracket.json";
import type { BracketPayload } from "../types/payload";
import { buildBracketModel, matchup, solve } from "../lib/bracketModel";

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
