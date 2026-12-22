const signed = (v: number, digits: number) =>
  Math.abs(v) < 0.5 * 10 ** -digits ? "0" : (v > 0 ? "+" : "−") + Math.abs(v).toFixed(digits);

/** An estimate and its range around zero. Rows sharing a limit share one scale. */
export function RangeBar({
  value,
  lo,
  hi,
  limit,
  labels,
  digits = 2,
}: {
  value: number;
  lo: number;
  hi: number;
  limit: number;
  labels?: boolean;
  digits?: number;
}) {
  const at = (v: number) => 50 + (42 * v) / limit + "%";
  return (
    <span
      className={"range-bar" + (labels ? " has-labels" : "")}
      role="img"
      aria-label={`${signed(value, digits)}, range ${signed(lo, digits)} to ${signed(hi, digits)}`}
    >
      <i style={{ left: at(lo), right: `calc(100% - ${at(hi)})` }} />
      <b style={{ left: at(value) }} />
      {labels && (
        <>
          <em className="is-top" style={{ left: at(value) }}>
            {signed(value, digits)}
          </em>
          <em style={{ left: at(lo) }}>{signed(lo, digits)}</em>
          <em style={{ left: at(hi) }}>{signed(hi, digits)}</em>
        </>
      )}
    </span>
  );
}
