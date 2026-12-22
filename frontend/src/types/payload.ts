/** Schema version each page was built for; a payload must share its major version. */
export const SUPPORTED_SCHEMA_VERSIONS = { bracket: "1.4.0", technical: "2.0.0" } as const;

export interface BuildMetadata {
  git_commit?: string;
  render_timestamp?: string;
  rendered_at?: string;
  rendered_at_label?: string;
  commit_short?: string;
  commit_full?: string;
  repo_snapshot_synced?: boolean;
  repo_snapshot_label?: string;
  [key: string]: unknown;
}

export interface MatchupRow {
  slot_key: string;
  region: string;
  round: string;
  matchup_number: number;
  teamA: string;
  teamB: string;
  teamA_seed: number;
  teamB_seed: number;
  winner: string;
  win_prob_A: number;
  [key: string]: unknown;
}

export interface Candidate {
  candidate_id: number;
  type: string;
  champion: string;
  final_four?: string[];
  bracket_log_prob?: number | null;
  mean_game_prob?: number | null;
  title_path_mean_prob?: number | null;
  path_support_label?: string | null;
  matchups?: MatchupRow[];
}

interface PayloadBase {
  dashboard_schema_version: string;
  bracket_year: number;
  generated_at: string;
  build_metadata: BuildMetadata;
}

export interface BracketPayload extends PayloadBase {
  dashboard: "bracket";
  builder: BuilderPayload;
}

export interface BuilderTeam {
  team: string;
  seed: number;
  region: string;
  conf: string;
  barthag: number;
  adj_oe: number;
  adj_de: number;
  tempo: number;
  wab: number;
  turnover_rate: number;
  forced_turnover_rate: number;
  off_rebound: number;
  def_rebound: number;
  three_pct: number;
  three_pct_allowed: number;
}

export interface FrozenPick {
  region: string;
  round: string;
  matchup_number: number;
  winner: string;
}

interface ChampionshipScores {
  winner_score?: number;
  runner_up_score?: number;
}

interface BracketScore {
  champion: string;
  points: number;
  correct: number;
}

export interface BuilderPayload {
  year: number;
  round_points: Record<string, number>;
  champion_margin_points?: number;
  final_four_pairing: [string, string][];
  regions: Record<string, (string | string[])[]>;
  teams: BuilderTeam[];
  advancement: { Team: string; round: string; win_prob: number }[];
  pairings: {
    a: string;
    b: string;
    round: string;
    p: number;
    lo: number;
    hi: number;
    gap: number;
  }[];
  title_tiebreakers: ({ a: string; b: string; tiebreaker: number } & ChampionshipScores)[];
  play_in_winners?: { teamA: string; teamB: string; winner: string }[];
  /** Completed games of this tournament, present once games are played. */
  results?: { round: string; teamA: string; teamB: string; winner: string }[] | null;
  frozen_entries?: {
    entry_deadline: string;
    entries: ({ id: number; tiebreaker: number; picks: FrozenPick[] } & ChampionshipScores)[];
    favorites: FrozenPick[];
  };
  season_scores?: {
    run_id: string;
    played: number;
    complete: boolean;
    favorites: BracketScore;
    entries: (BracketScore & { id: number; tiebreaker: number; points_vs_favorites: number })[];
  };
  entries: { id: number; champion: string; expected_score: number }[];
  /**
   * Simulated tournaments the entries were chosen on (#100). The app chooses any
   * number of brackets from them itself; `entries` is the count the forecast
   * was built with.
   */
  entry_sets?: {
    pool_evidence?: import("../bracket/Replay").PoolEvidence;
    pool_pairs?: Record<import("../lib/poolSizes").PoolSize, [string[], string[]]>;
    default_count: number;
    /** The 63 scored game ids; picks and simulated winners align with them. */
    games: string[];
    /** Team names; `simulations` refers to them by position from 1. */
    teams: string[];
    simulations: {
      n: number;
      /** Base64, one byte per game per tournament, tournament by tournament. */
      winners: string;
    };
    /** Mean best score of the default entries on independent tournaments. */
    expected_best: number;
    /** The same for one entry per champion (v1.0). */
    v1_expected_best: number;
    entries: { champion: string; expected_score: number; picks: string[] }[];
  };
  model_views: {
    curve: { gap: number; p: number; lo: number; hi: number }[];
    calibration: { bin: number; gap: number; win_rate: number; games: number }[];
    seed_rates: { seed: number; round: string; wins: number; rate: number }[];
    history_years: number;
  };
}

export interface CalibrationRow {
  bin: string;
  mean_predicted: number;
  empirical_rate: number;
  n_games: number;
}

export interface RoundPerformanceRow {
  round: string;
  games: number;
  accuracy: number;
  log_loss: number;
  brier: number;
}

export interface YearlyBacktestRow {
  year: number;
  log_loss: number;
  brier: number;
  accuracy: number;
  bracket_score?: number;
  correct_picks?: number;
}

export interface BacktestPayload {
  source_label?: string;
  summary: {
    mean_log_loss: number;
    mean_brier: number;
    mean_accuracy: number;
    mean_bracket_score?: number;
    mean_correct_picks?: number;
  };
  calibration: CalibrationRow[];
  round_performance?: RoundPerformanceRow[];
  yearly?: YearlyBacktestRow[];
  backtest_years?: string;
}

export interface ModelOverviewPayload {
  engine?: string;
  engine_label?: string;
  predictor_count?: number;
  predictor_columns?: string[];
  prior_type?: string;
  interaction_terms?: string[];
  configured_history_window?: number | string;
  effective_historical_years?: number;
}

export interface ComparisonRow {
  model: string;
  holdout_years: number;
  mean_log_loss: number;
  se_log_loss: number;
  mean_brier: number;
  mean_accuracy: number;
  mean_bracket_score?: number;
  se_bracket_score?: number;
  calibration_slope: number;
}

export interface ModelComparisonPayload {
  run_info: {
    run_at: string;
    commit: string;
    working_tree_clean: boolean;
    holdout_years: number[];
  };
  candidates: ComparisonRow[];
  paired_differences: {
    model: string;
    versus: string;
    mean_log_loss_difference: number;
    se_difference: number;
    years_worse: number;
    years: number;
  }[];
  baselines: ComparisonRow[];
}

export interface TechnicalPayload extends PayloadBase {
  dashboard: "technical";
  model_overview?: ModelOverviewPayload;
  backtest?: BacktestPayload;
  model_comparison?: ModelComparisonPayload;
}

export interface DashboardPayloads {
  bracket: BracketPayload;
  technical: TechnicalPayload;
}

export function assertSchemaCompatible(payload: BracketPayload | TechnicalPayload): void {
  const supported = SUPPORTED_SCHEMA_VERSIONS[payload.dashboard];
  const major = (v: string) => v.split(".")[0];
  if (major(payload.dashboard_schema_version) !== major(supported)) {
    throw new Error(
      `Unsupported dashboard_schema_version ${payload.dashboard_schema_version}; ` +
        `this frontend supports ${supported}`,
    );
  }
}
