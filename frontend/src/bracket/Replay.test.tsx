import { render, screen } from "@testing-library/react";
import { it, expect } from "vitest";
import { Replay } from "./Replay";

it("keeps pool estimates tied to their replay, size and starting pair", () => {
  const generic = {
    baseline: 0.12,
    pool: 0.13,
    lower: -0.02,
    upper: 0.04,
    trials: 3000,
    score: 110,
    best: 111,
  };
  const source: import("./Replay").PoolEvidence = {
    year: 2024,
    estimates: {
      10: generic,
      13: generic,
      50: { ...generic, pool: 0.14, lower: 0.01 },
      500: { ...generic, pool: 0.1, upper: -0.01 },
    },
    changes: [],
  };
  const { container, rerender } = render(
    <Replay ids={[3, 4]} source={source} year={2025} size={10} />,
  );
  expect(container).toBeEmptyDOMElement();
  rerender(<Replay ids={[3, 4]} source={source} year={2024} size={10} />);
  expect(screen.getByText(/Too close to call/)).toBeVisible();
  expect(screen.getByText("13.00%")).toBeVisible();
  rerender(<Replay ids={[3, 4]} source={source} year={2024} size={50} />);
  expect(screen.getByText(/Pool pair ahead/)).toBeVisible();
  expect(screen.getByText("14.00%")).toBeVisible();
  expect(screen.queryByText(/Explore all six/)).toBeNull();
  rerender(<Replay ids={[3, 4]} source={source} year={2024} size={500} />);
  expect(screen.getByText(/Best Score ahead/)).toBeVisible();
});
