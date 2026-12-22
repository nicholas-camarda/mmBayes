import { useEffect, useMemo, useRef, useState } from "react";
import type { BuilderPayload } from "../../types/payload";
import type { PoolSize } from "../../lib/poolSizes";
import {
  EntryCountError,
  forecastSignature,
  generateEntries,
  type Progress,
} from "../../lib/entrySets";
import {
  expectedPoints,
  isLegalPicks,
  lockPick,
  matchup,
  nextEntryChampion,
  picksFromSet,
  reconcilePlayIn,
  picksKey,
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
  /** Complete starting bracket from a prepared set; absent for entries from the champion rule. */
  startPicks?: Picks;
  /** Forecast the starting bracket was generated from, to report a later change. */
  forecast?: string;
  locks: Locks;
  history: Locks[];
  submittedPicks?: Picks;
  submittedTiebreaker?: number;
  submittedFinalScore?: FinalScore;
}

export type { Progress };

const noun = (count: number) => `${count} bracket${count === 1 ? "" : "s"}`;

export type CountResult = { ok: boolean; message: string };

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
  entry: Pick<Entry, "id" | "startChampion" | "startPicks">,
) {
  if (entry.startPicks) {
    const picks = entry.startPicks;
    return {
      picks,
      score: expectedPoints(model, picks),
      champion: picks[model.root.id],
      championValues: {} as Record<string, number>,
    };
  }
  const { id, startChampion: champion } = entry;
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

/** A generated bracket as a starting entry. */
function generatedEntry(
  builder: BuilderPayload,
  model: BracketModel,
  id: number,
  startPicks: Picks,
): Entry {
  const champion = startPicks[model.root.id];
  return {
    id,
    startChampion: champion,
    startPicks,
    forecast: forecastSignature(builder.entry_sets),
    locks: { [model.root.id]: champion },
    history: [],
  };
}

/** The entries the forecast was built with, from the picks the generator wrote. */
function defaultEntries(builder: BuilderPayload, model: BracketModel): Entry[] | null {
  const sets = builder.entry_sets;
  if (!sets) return null;
  const entries: Entry[] = [];
  for (const prepared of sets.entries) {
    const picks = picksFromSet(model, sets.games, prepared.picks);
    if (!picks) return null;
    entries.push(generatedEntry(builder, model, entries.length + 1, picks));
  }
  return entries;
}

function startingEntries(builder: BuilderPayload, model: BracketModel): Entry[] {
  // A frozen delivery keeps its own picks; only new entries come from the generator.
  const generated = builder.frozen_entries ? null : defaultEntries(builder, model);
  if (generated) return generated;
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
  if (!isLegalPicks(model, picks)) return false;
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

function loadSaved(builder: BuilderPayload, model: BracketModel, sharedOnly = false) {
  let raw: string | null;
  let pending: PendingWrite | null;
  let saved: Entry[];
  try {
    const key = storageKey(builder);
    raw = window.localStorage.getItem(key);
    const staged = sharedOnly ? null : window.sessionStorage.getItem(key);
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
    // Opening Round winners are unscored placeholders; reset them to the actual outcome before
    // checking that the scored picks are legal. Scored picks are never changed here.
    if (Array.isArray(saved)) {
      saved = saved.map((e) =>
        e && typeof e === "object"
          ? {
              ...e,
              startPicks: e.startPicks ? reconcilePlayIn(model, e.startPicks) : e.startPicks,
              submittedPicks: e.submittedPicks
                ? reconcilePlayIn(model, e.submittedPicks)
                : e.submittedPicks,
            }
          : e,
      );
    }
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
          (e.startPicks !== undefined &&
            (!e.startPicks ||
              typeof e.startPicks !== "object" ||
              Array.isArray(e.startPicks) ||
              Object.values(e.startPicks).some((team) => typeof team !== "string"))) ||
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
  let forecastChanged = false;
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
    // A saved starting bracket is kept while it is still a possible bracket, so a refresh
    // never merges distinct brackets. A changed forecast is reported, not applied silently.
    const startPicks =
      entry.startPicks && isLegalPicks(model, entry.startPicks) ? entry.startPicks : undefined;
    if (entry.startPicks && !startPicks) changed.add(entry.startChampion);
    if (startPicks && entry.forecast !== forecastSignature(builder.entry_sets)) {
      forecastChanged = true;
    }
    const start = startPicks ? null : solve(model, {}, entry.startChampion);
    if (!startPicks && !start) changed.add(entry.startChampion);
    return {
      ...entry,
      startPicks,
      forecast: startPicks ? entry.forecast : undefined,
      startChampion: startPicks
        ? startPicks[model.root.id]
        : (start?.champion ?? solve(model, locks)!.champion),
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
      : forecastChanged
        ? "The forecast was updated. Your saved brackets keep the picks they were saved with; choose the count again to refresh untouched ones."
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
  const [recoveryError, setRecoveryError] = useState<string | null>(null);
  const [conflict, setConflict] = useState(false);
  const saveState = saveFailed ? "failed" : pending ? "pending" : "ok";
  const key = storageKey(builder);
  const nextId = useRef(Math.max(...saved.entries.map((e) => e.id)) + 1);
  const busy = useRef(false);

  function setEntries(change: (current: Entry[]) => Entry[]) {
    setRecoveryError(null);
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
            setConflict(true);
            setSaveFailed(true);
            return;
          }
          window.localStorage.setItem(key, pending.next);
        }
        setConflict(false);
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

  function restoreSharedCopy() {
    if (
      !pending ||
      busy.current ||
      !window.confirm(
        "Discard this tab’s unsaved changes and open the saved brackets? Download your picks first if you want to keep them.",
      )
    )
      return;
    const shared = loadSaved(builder, model, true);
    if (shared.raw === undefined || shared.raw === null) {
      setRecoveryError(
        shared.raw === null
          ? "The saved copy no longer exists. Your draft is still here."
          : "The saved copy cannot be read. Your draft is still here.",
      );
      return;
    }
    try {
      if (window.sessionStorage.getItem(key) !== JSON.stringify(pending)) {
        setRecoveryError("The draft changed. Your picks are still here.");
        return;
      }
      window.sessionStorage.removeItem(key);
    } catch {
      setRecoveryError("This tab cannot update storage. Your draft is still here.");
      return;
    }
    setRecoveryError(null);
    previous.current = shared.raw;
    nextId.current = Math.max(...shared.entries.map((e) => e.id)) + 1;
    setPending(null);
    setConflict(false);
    setSaveFailed(false);
    setCurrentEntries(shared.entries);
    setActiveId(shared.entries[0].id);
    setNotice(shared.notice);
  }

  const views: EntryView[] = useMemo(
    () =>
      entries.map((entry) => {
        const start = startingBracket(builder, model, entry);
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

  /** Locks that both the preview of an alternative and an actual edit start from. */
  const previewLocks = active.ownPicks ? active.locks : { ...active.solution.picks };

  const pick = (gameId: string, team: string) => {
    if (busy.current) return;
    if (active.solution.picks[gameId] === team) return;
    // The first edit keeps every other pick of the bracket shown (the same base the preview uses).
    const result = lockPick(model, previewLocks, gameId, team);
    let locks = result.locks;
    if (active.startPicks || (builder.entry_sets && frozenIds.has(active.id))) {
      // A prepared bracket, or a frozen official copy when entries are chosen together, keeps the complete resolved edit, so a refresh with new
      // probabilities cannot change picks downstream of it.
      const resolved = solve(model, locks);
      if (resolved) locks = { ...resolved.picks };
    }
    setNotice(
      result.dropped.length
        ? `Changed ${result.dropped.length === 1 ? "an earlier pick" : `${result.dropped.length} earlier picks`} that no longer fit: ${result.dropped
            .map((d) => `${d.team} (${model.nodes[d.gameId].round})`)
            .join(", ")}. The best remaining choice is filled in instead.`
        : null,
    );
    update(active.id, (entry) => ({
      ...entry,
      locks,
      history: [...entry.history, entry.locks],
    }));
  };

  const undo = () => {
    if (busy.current) return;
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
    if (busy.current) return;
    setNotice(null);
    update(active.id, (entry) => ({
      ...entry,
      locks: { [model.root.id]: entry.startChampion },
      history: [...entry.history, entry.locks],
    }));
  };

  const addEntry = () => {
    if (busy.current) return;
    const taken = views.map((entry) => entry.solution.champion);
    const champion = nextEntryChampion(model, taken);
    if (!champion) {
      setNotice("Every possible champion already has an entry, so no new entry was added.");
      return;
    }
    const id = nextId.current++;
    setEntries((current) => [
      ...current,
      { id, startChampion: champion, locks: { [model.root.id]: champion }, history: [] },
    ]);
    setActiveId(id);
    setNotice(null);
  };

  const frozenIds = new Set(builder.frozen_entries?.entries.map((entry) => entry.id));
  /** The official delivered brackets: archived and scored separately, never part of the user's count. */
  const isBenchmark = (entry: { id: number }) => frozenIds.has(entry.id);
  /** Personal entries holding the user's picks or a submission are never replaced. */
  const isProtected = (entry: EntryView) => entry.ownPicks > 0 || !!entry.submittedPicks;
  const personal = views.filter((entry) => !isBenchmark(entry));

  const latest = useRef({ entries, views });
  useEffect(() => {
    latest.current = { entries, views };
  });
  const abort = useRef<AbortController | null>(null);
  const [generating, setGenerating] = useState<Progress | null>(null);
  const defaultKeys = useMemo(() => {
    const defaults = builder.frozen_entries ? null : defaultEntries(builder, model);
    return defaults ? defaults.map((entry) => picksKey(model, entry.startPicks!)).sort() : null;
  }, [builder, model]);

  const cancelGeneration = () => abort.current?.abort();

  /** Choose the requested number of personal brackets together, keeping every entry that holds the user's work. */
  const setCount = async (requested: number, people?: PoolSize): Promise<CountResult> => {
    const sets = builder.entry_sets;
    if (!sets) return { ok: false, message: "This forecast offers one bracket at a time." };
    if (busy.current) return { ok: false, message: "Brackets are already being chosen." };
    if (!Number.isSafeInteger(requested) || requested < 1) {
      return { ok: false, message: "Enter a whole number of brackets, 1 or more." };
    }
    const kept = personal.filter(isProtected);
    if (people !== undefined && (kept.length || requested !== 2)) {
      return {
        ok: false,
        message:
          "Pool optimization needs two fresh brackets. Your picks and submissions are unchanged.",
      };
    }
    if (kept.length > requested) {
      return {
        ok: false,
        message: `${kept.length} of your brackets hold your picks or a submission, so ${requested} would not fit. Remove some first, or choose at least ${kept.length}.`,
      };
    }
    if (kept.length === personal.length && requested === personal.length) {
      return { ok: true, message: `Already showing ${noun(requested)}.` };
    }
    const keptIds = kept.map((entry) => entry.id).join(",");
    const controller = new AbortController();
    abort.current = controller;
    busy.current = true;
    setGenerating({ moves: 0, budget: 1 });
    let result;
    try {
      if (people !== undefined) {
        const pair = sets.pool_pairs?.[people];
        const invalid = {
          ok: false as const,
          message: "This pool pair is unavailable or invalid. Your entries are unchanged.",
        };
        if (!Array.isArray(pair) || pair.length !== 2 || !pair.every(Array.isArray)) return invalid;
        const a = picksFromSet(model, sets.games, pair[0]);
        const b = picksFromSet(model, sets.games, pair[1]);
        if (!a || !b || picksKey(model, a) === picksKey(model, b)) return invalid;
        result = { picks: [a, b] };
      } else
        result = await generateEntries(model, sets, requested, {
          fixed: kept.map((entry) => entry.submittedPicks ?? entry.solution.picks),
          signal: controller.signal,
          onProgress: setGenerating,
        });
    } catch (error) {
      if (error instanceof DOMException && error.name === "AbortError") {
        return { ok: false, message: "Canceled. Your entries are unchanged." };
      }
      if (error instanceof EntryCountError) return { ok: false, message: error.message };
      return { ok: false, message: "Could not generate the brackets. Your entries are unchanged." };
    } finally {
      abort.current = null;
      busy.current = false;
      setGenerating(null);
    }
    if (controller.signal.aborted)
      return { ok: false, message: "Canceled. Your entries are unchanged." };
    const now = latest.current;
    const protectedNow = now.views.filter((entry) => !isBenchmark(entry) && isProtected(entry));
    if (protectedNow.map((entry) => entry.id).join(",") !== keptIds) {
      return {
        ok: false,
        message:
          "Your entries changed while brackets were being chosen. Nothing was replaced; try again.",
      };
    }
    // Benchmarks and protected entries keep their numbers; the rest take the lowest free ones.
    const used = new Set([...protectedNow.map((entry) => entry.id), ...frozenIds]);
    const ids: number[] = [];
    for (let id = 1; ids.length < result.picks.length; id++) if (!used.has(id)) ids.push(id);
    const fresh = result.picks.map((picks, i) => generatedEntry(builder, model, ids[i], picks));
    const keep = now.entries.filter((entry) => used.has(entry.id));
    const next = [...keep, ...fresh].sort((a, b) => a.id - b.id);
    nextId.current = Math.max(nextId.current, ...next.map((entry) => entry.id + 1));
    setEntries(() => next);
    // Land on the user's own work: keep the selected personal bracket, else the first one.
    setActiveId((current) => {
      const selected = next.find((entry) => entry.id === current);
      if (selected && !isBenchmark(selected)) return current;
      return (next.find((entry) => !isBenchmark(entry)) ?? next[0]).id;
    });
    setNotice(null);
    if (people !== undefined)
      return { ok: true, message: `Showing two brackets chosen for a ${people}-person pool.` };
    return {
      ok: true,
      message: kept.length
        ? `Showing ${noun(requested)}: ${kept.length} with your picks or a submission kept, ${fresh.length} chosen around them.`
        : requested === 1
          ? "Showing 1 bracket with the highest expected score."
          : `Showing ${requested} brackets chosen together for the best score.`,
    };
  };

  /**
   * What the score line may claim. One bracket: its exact expected points. The forecast's own
   * set (untouched): the independent estimate R wrote. Any other set was chosen on the shared
   * tournaments, so no independent estimate exists and none is shown.
   */
  const score = (() => {
    const clean = personal.filter((entry) => !entry.ownPicks && !entry.submittedPicks);
    if (!personal.length || clean.length !== personal.length) return null;
    if (personal.length === 1) {
      return { kind: "exact" as const, value: personal[0].solution.score };
    }
    const sets = builder.entry_sets;
    if (
      sets &&
      defaultKeys &&
      // The same brackets, counting repeats: [X, X] is not [X, Y].
      personal
        .map((entry) => picksKey(model, entry.solution.picks))
        .sort()
        .join("\n") === defaultKeys.join("\n")
    ) {
      return { kind: "independent" as const, value: sets.expected_best, v1: sets.v1_expected_best };
    }
    return null;
  })();

  const recordSubmission = (tiebreaker?: number, finalScore?: FinalScore) => {
    if (busy.current) return;
    if (active.submittedPicks) return;
    update(active.id, (entry) => ({
      ...entry,
      submittedPicks: { ...active.solution.picks },
      submittedTiebreaker: tiebreaker,
      submittedFinalScore: finalScore,
    }));
  };

  const removeEntry = (id: number) => {
    if (busy.current) return;
    if (frozenIds.has(id)) return;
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
    setCount,
    cancelGeneration,
    previewLocks,
    generating,
    score,
    personalCount: personal.length,
    isBenchmark,
    removeEntry,
    saveState,
    recoveryError,
    restoreSharedCopy: conflict && pending ? restoreSharedCopy : null,
    recordSubmission,
    notice,
  };
}
