import { describe, expect, it } from "vitest";
import { render, screen, within } from "@testing-library/react";
import { TechnicalApp } from "./TechnicalApp";
import technicalFixture from "../../../tests/fixtures/dashboard_payload_technical.json";
import type { TechnicalPayload } from "../types/payload";

const fixture = technicalFixture as unknown as TechnicalPayload;

describe("TechnicalApp", () => {
  it("shows the model comparison with its run record", () => {
    render(<TechnicalApp payload={fixture} />);
    const section = screen.getByRole("region", { name: "Which winner model" });
    expect(
      within(section).getByRole("rowheader", { name: "Barthag gap only, Bayesian (production)" }),
    ).toBeInTheDocument();
    expect(within(section).getByText("+0.0052 (SE 0.0035); worse in 2 of 3")).toBeInTheDocument();
    expect(within(section).getByText(/at commit fixture/)).toBeInTheDocument();
    // Every measure shows at once so the models can be compared.
    expect(within(section).getAllByRole("columnheader")).toHaveLength(7);
    expect(within(section).queryByRole("combobox")).toBeNull();
    // Worse than production sits right of zero.
    for (const dot of section.querySelectorAll<HTMLElement>(".range-bar b"))
      expect(parseFloat(dot.style.left)).toBeGreaterThan(50);
    // The fitted Barthag-only logistic duplicates the production row and is left out.
    expect(within(section).queryByText("Barthag gap only, fitted logistic")).toBeNull();
  });

  it("shows calibration and the backtest by tournament and by round", () => {
    render(<TechnicalApp payload={fixture} />);
    expect(
      screen.getByRole("img", { name: "Predicted against observed win rate" }),
    ).toBeInTheDocument();
    const yearly = screen.getByRole("region", { name: "Backtest by tournament" });
    expect(within(yearly).getAllByRole("row")).toHaveLength(1 + 3 + 1);
    expect(within(yearly).getByText("112")).toBeInTheDocument();
  });

  it("says how to produce a missing comparison or backtest instead of showing empty panels", () => {
    render(
      <TechnicalApp payload={{ ...fixture, model_comparison: undefined, backtest: undefined }} />,
    );
    expect(screen.getByText(/No recorded model comparison/)).toBeInTheDocument();
    expect(screen.getByText(/This run has no backtest/)).toBeInTheDocument();
  });
});
