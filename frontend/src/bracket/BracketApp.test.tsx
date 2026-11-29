import { beforeEach, describe, expect, it } from "vitest";
import { fireEvent, render, screen, within } from "@testing-library/react";
import { BracketApp } from "./BracketApp";
import bracketFixture from "../../../tests/fixtures/dashboard_payload_bracket.json";
import type { BracketPayload } from "../types/payload";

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
