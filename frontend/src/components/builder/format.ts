export const pct = (x: number) => `${Math.round(x * 100)}%`;

export const signed = (x: number, digits = 1) =>
  `${x >= 0 ? "+" : "−"}${Math.abs(x).toFixed(digits)}`;

export const roundPlace = (round: string, region: string) =>
  region === "National" ? round : `${round}, ${region}`;
