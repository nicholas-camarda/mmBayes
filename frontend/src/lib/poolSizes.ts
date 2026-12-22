/** Pool sizes offered, in people including the user, with two brackets each. */
export const POOL_SIZES = [10, 13, 50, 500] as const;
export type PoolSize = (typeof POOL_SIZES)[number];

/** Menu label. Only sizes whose pair passed the agreed simulation rule go without "experimental". */
export const poolLabel = (size: PoolSize) =>
  `${size} people` +
  (size === 13 ? " · family and friends" : size === 500 ? "" : " · experimental");
