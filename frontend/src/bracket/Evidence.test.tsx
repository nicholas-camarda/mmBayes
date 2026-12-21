import { Replay } from "./Replay";
import { render, screen, fireEvent, cleanup } from "@testing-library/react";
import { it, expect, afterEach, vi } from "vitest";
import { Evidence, type Change } from "./Evidence";
import { Hint } from "../components/Hint";
afterEach(() => {
  cleanup();

  vi.restoreAllMocks();
});
it("uses the entry and pool size when both entries change the same game", () => {
  const id = "South|Elite 8|1";
  const item: Change = {
    entry: 1,
    size: 500,
    id,
    pick: "Red",
    back: "Blue",
    other: "Green",
    model: [0.4, 0.3],
    public: [0.5, 0.5],
    linked: [id],
  };
  const estimate = {
    baseline: 0.1,
    pool: 0.2,
    lower: -0.01,
    upper: 0.21,
    trials: 100,
    score: 110,
    best: 111,
  };
  const source: import("./Replay").PoolEvidence = {
    year: 2026,
    estimates: { 10: estimate, 50: estimate, 500: estimate },
    changes: [
      item,
      { ...item, entry: 2, size: 50, pick: "Gold" },
      { ...item, entry: 2, pick: "Green" },
    ],
  };
  render(<Evidence ids={[3, 4]} changes={source.changes} size={500} entry={2} game={id} />);
  const dlg = document.querySelector("dialog")!;
  dlg.showModal = () => dlg.setAttribute("open", "");
  fireEvent.click(screen.getByText(/Why this pick/));
  expect(screen.getByRole("heading", { level: 2 })).toHaveTextContent("Blue → Green");
  expect(screen.getByText(/impossible bracket/)).toBeVisible();
  expect(screen.queryByText(/first-place share averaged/)).toBeNull();
  expect(screen.getAllByRole("option")).toHaveLength(2);
  expect(screen.getAllByRole("option")[1]).toHaveTextContent("Entry 4");
  expect(screen.getByText(/equally popular/)).toBeVisible();
  cleanup();
  render(<Replay source={source} size={500} year={2026} ids={[3, 4]} />);
  fireEvent.click(screen.getByText(/Strategy summary/));
  const summaryDlg = document.querySelector("dialog")!;
  summaryDlg.showModal = () => summaryDlg.setAttribute("open", "");
  fireEvent.click(screen.getByText(/Explore all/));
  expect(screen.getAllByRole("option")[0]).toHaveTextContent("Entry 3");
});
it("explains on hover and keyboard focus, supports pinning and dismisses on Escape", () => {
  render(<Hint term="Probability">About six in ten.</Hint>);
  const trigger = screen.getByRole("button");
  fireEvent.mouseEnter(trigger);
  expect(screen.getByRole("tooltip")).toHaveTextContent("six in ten");
  fireEvent.click(trigger);
  fireEvent.mouseLeave(trigger);
  expect(screen.getByRole("tooltip")).toBeVisible();
  fireEvent.keyDown(trigger, { key: "Escape" });
  expect(screen.queryByRole("tooltip")).toBeNull();
  fireEvent.focus(trigger);
  expect(screen.getByRole("tooltip")).toBeVisible();
  fireEvent.blur(trigger);
  expect(screen.queryByRole("tooltip")).toBeNull();
});
it("separates game outcomes from uncertainty about the odds", () => {
  const item: Change = {
    entry: 1,
    size: 50,
    id: "East|Sweet 16|1",
    pick: "Red",
    back: "Blue",
    other: "Green",
    model: [0.3, 0.4],
    public: [0.4, 0.3],
    linked: [],
    effect: {
      keep: 0.02,
      revert: 0.02,
      gain: 0,
      lo: -0.01,
      hi: 0.01,
      better: 1,
      worse: 1,
      equal: 98,
      mean: 0.5025,
      interval: [0.5022, 0.5028],
      bins: { counts: [1, 1], breaks: [0.502, 0.5025, 0.503] },
    },
  };
  render(<Evidence ids={[1, 2]} changes={[item]} size={50} entry={1} game={item.id} />);
  const dlg = document.querySelector("dialog")!;
  dlg.showModal = () => dlg.setAttribute("open", "");
  fireEvent.click(screen.getByText(/Why this pick/));
  expect(dlg).toHaveTextContent("50.25%");
  expect(dlg).toHaveTextContent("49.75%");
  expect(dlg).toHaveTextContent("Team ratings stay fixed");
  expect(dlg).toHaveTextContent("fair coin");
});
