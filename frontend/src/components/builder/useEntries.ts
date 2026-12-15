import { useEffect, useMemo, useRef, useState } from "react";
import type { BuilderPayload } from "../../types/payload";
import {
  lockPick,
  matchup,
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

// The preview must never replace the delivered entries. Results share the frozen deadline.
function storageKey(builder: BuilderPayload) {
  const base = `mmbayes-entries-${builder.year}`;
  return builder.frozen_entries ? base + "-" + builder.frozen_entries.entry_deadline : base;
}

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

/** A recorded submission must describe one complete, possible path and its final. */
function validSubmission(entry: Entry, model: BracketModel, frozen: boolean) {
  const { submittedPicks: picks, submittedFinalScore: score, submittedTiebreaker: total } = entry;
  if (picks === undefined) return score === undefined && total === undefined;
  if (
    !picks ||
    typeof picks !== "object" ||
    Array.isArray(picks) ||
    !Number.isInteger(total) ||
    !total ||
    total < 0
  )
    return false;
  for (const game of model.games) {
    const [a, b] = matchup(game, picks);
    const winner = picks[game.id];
    if (!winner || (winner !== a && winner !== b)) return false;
    if (game.round === "First Four") {
      const confirmed = model.playInWinner(a);
      if (confirmed && confirmed !== winner) return false;
    }
  }
  if (score === undefined) return !frozen;
  const [a, b] = matchup(model.root, picks);
  const champion = picks[model.root.id];
  return (
    score &&
    score.champion === champion &&
    score.runnerUp === (champion === a ? b : a) &&
    Number.isInteger(score.winnerScore) &&
    Number.isInteger(score.runnerUpScore) &&
    score.runnerUpScore >= 0 &&
    score.winnerScore > score.runnerUpScore &&
    score.winnerScore + score.runnerUpScore === total
  );
}

interface PendingWrite {
  previous: string | null;
  next: string;
}

function loadSaved(builder: BuilderPayload, model: BracketModel) {
  let raw: string | null;
  let pending: PendingWrite | null;
  let saved: Entry[];
  try {
    const key = storageKey(builder);
    raw = window.localStorage.getItem(key);
    const staged = window.sessionStorage.getItem(key);
    pending = staged === null ? null : JSON.parse(staged);
    if (
      staged !== null &&
      (!pending ||
        typeof pending.next !== "string" ||
        !(pending.previous === null || typeof pending.previous === "string"))
    ) {
      throw new Error("Invalid pending save");
    }
    const source = pending?.next ?? raw;
    saved = source === null ? [] : JSON.parse(source);
    if (
      !Array.isArray(saved) ||
      (source !== null &&
        builder.frozen_entries?.entries.some((f) => !saved.some((e) => e.id === f.id))) ||
      new Set(saved.map((e) => e.id)).size !== saved.length ||
      saved.some(
        (e) =>
          !Number.isSafeInteger(e.id) ||
          e.id < 1 ||
          !validSubmission(e, model, !!builder.frozen_entries) ||
          typeof e.startChampion !== "string" ||
          !e.locks ||
          Array.isArray(e.locks) ||
          typeof e.locks !== "object" ||
          Object.values(e.locks).some((team) => typeof team !== "string"),
      )
    ) {
      throw new Error("Invalid entry data");
    }
  } catch {
    // Never write over records we could not read.
    return {
      entries: startingEntries(builder, model),
      notice: null,
      raw: undefined,
      pending: null,
    };
  }
  const changed = new Set<string>();
  const entries = saved.map((entry) => {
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
    return {
      ...entry,
      startChampion: start?.champion ?? solve(model, locks)!.champion,
      locks,
      history: [],
    };
  });
  return {
    raw,
    pending,
    entries: entries.length ? entries : startingEntries(builder, model),
    notice: changed.size
      ? `Updated draft picks after the field changed: ${[...changed].join(", ")}.`
      : null,
  };
}

export function useEntries(builder: BuilderPayload, model: BracketModel) {
  const [saved] = useState(() => loadSaved(builder, model));
  const [entries, setCurrentEntries] = useState(saved.entries);
  const [activeId, setActiveId] = useState<number>(entries[0].id);
  const [notice, setNotice] = useState(saved.notice);

  const previous = useRef(saved.pending ? saved.pending.previous : saved.raw);
  const [pending, setPending] = useState(saved.pending);
  const [saveFailed, setSaveFailed] = useState(saved.raw === undefined);
  const saveState = saveFailed ? "failed" : pending ? "pending" : "ok";
  const key = storageKey(builder);
  const nextId = useRef(Math.max(...saved.entries.map((e) => e.id)) + 1);

  function setEntries(change: (current: Entry[]) => Entry[]) {
    const updated = change(entries);
    setCurrentEntries(updated);
    if (previous.current === undefined) return;
    // Persist the intent synchronously in this tab before waiting for the shared lock.
    const write = {
      previous: previous.current,
      next: JSON.stringify(updated.map((entry) => ({ ...entry, history: [] }))),
    };
    try {
      window.sessionStorage.setItem(key, JSON.stringify(write));
      setSaveFailed(false);
      setPending(write);
    } catch {
      setPending(null);
      setSaveFailed(true);
    }
  }

  useEffect(() => {
    if (!pending) return;
    let canceled = false;
    const commit = async () => {
      await navigator.locks.request(key, () => {
        if (canceled || window.sessionStorage.getItem(key) !== JSON.stringify(pending)) return;
        const stored = window.localStorage.getItem(key);
        if (stored !== pending.next) {
          if (stored !== pending.previous) {
            setSaveFailed(true);
            return;
          }
          window.localStorage.setItem(key, pending.next);
        }
        previous.current = pending.next;
        window.sessionStorage.removeItem(key);
        setPending(null);
      });
    };
    void commit().catch(() => {
      if (!canceled) setSaveFailed(true);
    });
    return () => {
      canceled = true;
    };
  }, [key, pending]);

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
    const id = nextId.current++;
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
    saveState,
    recordSubmission,
    notice,
  };
}
