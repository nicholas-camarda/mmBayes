import { Evidence } from "../../bracket/Evidence";
import type { BracketModel } from "../../lib/bracketModel";
import type { EntrySetsPayload } from "../../lib/entrySets";
import { POOL_SIZES, type PoolSize } from "../../lib/poolSizes";
import type { EntryView } from "./useEntries";
import { roundPlace } from "./format";

// Compare the generated starting pair by entry position. A pending menu choice,
// a subsequent manual pick or an official entry must never supply the baseline.
export function comparePool(
  sets: EntrySetsPayload | undefined,
  model: BracketModel,
  personal: EntryView[],
  preferred?: PoolSize,
) {
  const pairs = sets?.pool_pairs;
  if (!sets || !pairs || sets.entries.length !== 2 || personal.length !== 2) return;
  const matches = POOL_SIZES.filter((n) => {
    const pair = pairs[n];
    return (
      Array.isArray(pair) &&
      pair.length === 2 &&
      pair.every(
        (p, i) =>
          Array.isArray(p) &&
          p.length === sets.games.length &&
          sets.games.every((g, j) => personal[i].startPicks?.[g] === p[j]),
      )
    );
  });
  if (!matches.length) return;
  const groups = personal.map((entry, i) => {
    const base = sets.entries[i].picks;
    const changes = sets.games.flatMap((id, j) => {
      const after = entry.startPicks![id];
      if (after === base[j]) return [];
      const node = model.nodes[id];
      return [
        {
          id,
          place: roundPlace(node.round!, node.region),
          before: base[j],
          after,
          edited: entry.solution.picks[id] !== after,
        },
      ];
    });
    return { id: entry.id, champion: entry.startPicks![model.root.id], changes };
  });
  const total = groups.reduce((n, g) => n + g.changes.length, 0);
  const size =
    preferred && matches.includes(preferred)
      ? preferred
      : matches.length === 1
        ? matches[0]
        : undefined;
  if (!total && !preferred) return;
  return {
    groups,
    matches,
    edited: groups.reduce((n, g) => n + g.changes.filter((c) => c.edited).length, 0),
    total,
    size,
    slots: sets.games.length * 2,
    same: groups.every((g, i) => g.champion === sets.entries[i].champion),
  };
}

export function StrategyChanges({
  evidence,
  comparison,
  jump,
}: {
  evidence?: EntrySetsPayload["pool_evidence"];
  comparison: NonNullable<ReturnType<typeof comparePool>>;
  jump: (entry: number, id: string) => void;
}) {
  return (
    <div className="bb-strategy">
      <h2 id="decisions-heading" tabIndex={-1}>
        Strategy changes
      </h2>
      <div className="bb-switch-row bb-note">
        <span>Best Score</span>
        <span />
        <span>Pool pick</span>
      </div>
      {comparison.groups.map((group, index) => (
        <section key={group.id}>
          <h3>
            Entry {group.id} · {group.champion} <small>{group.changes.length} changed</small>
          </h3>
          {group.changes.map((change) => (
            <div key={change.id}>
              <button type="button" onClick={() => jump(group.id, change.id)}>
                <small>
                  {change.place}
                  {change.edited ? " · Edited since" : ""}
                </small>
                <span className="bb-switch-row">
                  <span>{change.before}</span>
                  <span>→</span>
                  <strong>{change.after}</strong>
                </span>
              </button>
              {comparison.size && evidence && (
                <Evidence
                  ids={comparison.groups.map((g) => g.id)}
                  changes={evidence.changes}
                  size={comparison.size}
                  entry={index + 1}
                  game={change.id}
                />
              )}
            </div>
          ))}
        </section>
      ))}
    </div>
  );
}
