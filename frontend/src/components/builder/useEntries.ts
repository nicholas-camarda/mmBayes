import { useEffect, useMemo, useState } from "react";
import type { BuilderPayload } from "../../types/payload";
import {
  lockPick,
  nextEntryChampion,
  solve,
  type BracketModel,
  type Locks,
  type Solution,
} from "../../lib/bracketModel";

export interface Entry {
  id: number;
  /** Champion the entry was created with; the user can change it like any pick. */
  startChampion: string;
  locks: Locks;
  history: Locks[];
}

export interface EntryView extends Entry {
  solution: Solution;
  /** Picks the user made that differ from the entry's starting bracket. */
  ownPicks: number;
}

const storageKey = (year: number) => `mmbayes-entries-${year}`;

function startingEntries(builder: BuilderPayload, model: BracketModel): Entry[] {
  return builder.entries.map((entry) => ({
    id: entry.id,
    startChampion: entry.champion,
    locks: { [model.root.id]: entry.champion },
    history: [],
  }));
}

function loadSaved(builder: BuilderPayload, model: BracketModel): Entry[] | null {
  try {
    const raw = window.localStorage?.getItem(storageKey(builder.year));
    if (!raw) return null;
    const saved = JSON.parse(raw) as Entry[];
    // Saved picks must still be valid for this year's bracket.
    const valid = saved.every(
      (entry) =>
        Object.entries(entry.locks).every(([id, team]) => model.nodes[id]?.teams.includes(team)) &&
        solve(model, entry.locks) !== null,
    );
    return valid && saved.length ? saved.map((entry) => ({ ...entry, history: [] })) : null;
  } catch {
    return null;
  }
}

export function useEntries(builder: BuilderPayload, model: BracketModel) {
  const [entries, setEntries] = useState<Entry[]>(
    () => loadSaved(builder, model) ?? startingEntries(builder, model),
  );
  const [activeId, setActiveId] = useState<number>(entries[0].id);
  const [notice, setNotice] = useState<string | null>(null);

  useEffect(() => {
    try {
      window.localStorage?.setItem(
        storageKey(builder.year),
        JSON.stringify(entries.map((entry) => ({ ...entry, history: [] }))),
      );
    } catch {
      // Storage can be unavailable (private browsing); picks then last for the session.
    }
  }, [builder.year, entries]);

  const views: EntryView[] = useMemo(
    () =>
      entries.map((entry) => {
        const solution = solve(model, entry.locks)!;
        const start = solve(model, { [model.root.id]: entry.startChampion })!;
        const ownPicks = Object.keys(entry.locks).filter(
          (id) => entry.locks[id] !== start.picks[id],
        ).length;
        return { ...entry, solution, ownPicks };
      }),
    [entries, model],
  );
  const active = views.find((entry) => entry.id === activeId) ?? views[0];

  const update = (id: number, change: (entry: Entry) => Entry) =>
    setEntries((current) => current.map((entry) => (entry.id === id ? change(entry) : entry)));

  const pick = (gameId: string, team: string) => {
    if (active.solution.picks[gameId] === team) return;
    const result = lockPick(model, active.locks, gameId, team);
    setNotice(
      result.dropped.length
        ? `Changed ${result.dropped.length === 1 ? "an earlier pick" : `${result.dropped.length} earlier picks`} that no longer fit: ${result.dropped
            .map((d) => `${d.team} (${model.nodes[d.gameId].round})`)
            .join(", ")}. The best remaining choice is filled in instead.`
        : null,
    );
    update(active.id, (entry) => ({
      ...entry,
      locks: result.locks,
      history: [...entry.history, entry.locks],
    }));
  };

  const undo = () => {
    setNotice(null);
    update(active.id, (entry) =>
      entry.history.length
        ? {
            ...entry,
            locks: entry.history[entry.history.length - 1],
            history: entry.history.slice(0, -1),
          }
        : entry,
    );
  };

  const reset = () => {
    setNotice(null);
    update(active.id, (entry) => ({
      ...entry,
      locks: { [model.root.id]: entry.startChampion },
      history: [...entry.history, entry.locks],
    }));
  };

  const addEntry = () => {
    const taken = views.map((entry) => entry.solution.champion);
    const champion = nextEntryChampion(model, taken);
    if (!champion) return;
    const id = Math.max(...entries.map((entry) => entry.id)) + 1;
    setEntries((current) => [
      ...current,
      { id, startChampion: champion, locks: { [model.root.id]: champion }, history: [] },
    ]);
    setActiveId(id);
    setNotice(null);
  };

  const removeEntry = (id: number) => {
    if (entries.length <= 1) return;
    setEntries((current) => current.filter((entry) => entry.id !== id));
    if (id === activeId) setActiveId(entries.find((entry) => entry.id !== id)!.id);
  };

  return {
    entries: views,
    active,
    setActiveId: (id: number) => {
      setActiveId(id);
      setNotice(null);
    },
    pick,
    undo,
    reset,
    addEntry,
    removeEntry,
    notice,
  };
}
