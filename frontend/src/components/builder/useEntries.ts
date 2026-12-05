import { useEffect, useMemo, useState } from "react";
import type { BuilderPayload } from "../../types/payload";
import {
  lockPick,
  nextEntryChampion,
  solve,
  type BracketModel,
  type Locks,
  type Picks,
  type Solution,
} from "../../lib/bracketModel";

export interface FinalScore {
  champion: string;
  runnerUp: string;
  winnerScore: number;
  runnerUpScore: number;
}

export interface Entry {
  id: number;
  /** Champion the entry was created with; the user can change it like any pick. */
  startChampion: string;
  locks: Locks;
  history: Locks[];
  submittedPicks?: Picks;
  submittedTiebreaker?: number;
  submittedFinalScore?: FinalScore;
}

export interface EntryView extends Entry {
  solution: Solution;
  /** Picks the user made that differ from the entry's starting bracket. */
  ownPicks: number;
}

const storageKey = (year: number) => `mmbayes-entries-${year}`;

export function startingBracket(
  builder: BuilderPayload,
  model: BracketModel,
  id: number,
  champion: string,
) {
  const start = solve(model, { [model.root.id]: champion })!;
  const recommended = builder.entries.find(
    (record) => record.id === id && record.champion === champion,
  );
  const frozen = builder.frozen_entries?.entries.find((record) => record.id === id);
  if (!recommended || !frozen) return start;

  const picks = { ...start.picks };
  for (const pick of frozen.picks) {
    picks[`${pick.region}|${pick.round}|${pick.matchup_number}`] = pick.winner;
  }
  return { ...start, picks, score: recommended.expected_score };
}

function startingEntries(builder: BuilderPayload, model: BracketModel): Entry[] {
  return builder.entries.map((entry) => ({
    id: entry.id,
    startChampion: entry.champion,
    locks: { [model.root.id]: entry.champion },
    history: [],
  }));
}

function loadSaved(
  builder: BuilderPayload,
  model: BracketModel,
): { entries: Entry[]; notice: string | null } {
  let saved: Entry[] | undefined;
  try {
    const raw = window.localStorage?.getItem(storageKey(builder.year));
    saved = raw ? JSON.parse(raw) : undefined;
  } catch {
    // The defaults are usable if browser storage is unavailable or unreadable.
  }
  const changed = new Set<string>();
  const entries = (Array.isArray(saved) ? saved : []).flatMap((entry) => {
    if (!entry || !Number.isInteger(entry.id) || !entry.locks) return [];
    let locks: Locks = {};
    for (const [id, team] of Object.entries(entry.locks)) {
      const known = model.playInWinner(team);
      if (model.nodes[id]?.teams.includes(team) && (!known || known === team)) {
        locks = lockPick(model, locks, id, team).locks;
      } else {
        changed.add(team);
      }
    }
    const start = solve(model, {}, entry.startChampion);
    if (!start) changed.add(entry.startChampion);
    return [
      {
        ...entry,
        startChampion: start?.champion ?? solve(model, locks)!.champion,
        locks,
        history: [],
      },
    ];
  });
  return {
    entries: entries.length ? entries : startingEntries(builder, model),
    notice: changed.size
      ? `Updated draft picks after the field changed: ${[...changed].join(", ")}.`
      : null,
  };
}

export function useEntries(builder: BuilderPayload, model: BracketModel) {
  const [saved] = useState(() => loadSaved(builder, model));
  const [entries, setEntries] = useState(saved.entries);
  const [activeId, setActiveId] = useState<number>(entries[0].id);
  const [notice, setNotice] = useState(saved.notice);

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
        const start = startingBracket(builder, model, entry.id, entry.startChampion);
        const ownPicks = Object.keys(entry.locks).filter(
          (id) => entry.locks[id] !== start.picks[id],
        ).length;
        const solution = ownPicks ? solve(model, entry.locks)! : start;
        return { ...entry, solution, ownPicks };
      }),
    [builder, entries, model],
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

  const recordSubmission = (tiebreaker?: number, finalScore?: FinalScore) => {
    if (active.submittedPicks) return;
    update(active.id, (entry) => ({
      ...entry,
      submittedPicks: { ...active.solution.picks },
      submittedTiebreaker: tiebreaker,
      submittedFinalScore: finalScore,
    }));
  };

  const removeEntry = (id: number) => {
    if (entries.length <= 1 || entries.find((entry) => entry.id === id)?.submittedPicks) return;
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
    recordSubmission,
    notice,
  };
}
