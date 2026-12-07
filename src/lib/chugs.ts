// The Chug Tracker's list: every position player (not a kicker or defense)
// who was in a starting lineup and scored 0 or less this season. Each one is
// a chug owed by the owner who started him (constitution 1.2).
//
// Built on the server from starters.json, with the NFL stat line behind each
// zero from chug-stats.json (scripts/convert_data.py). Which chugs have been
// redeemed is NOT here: that lives in src/data/chug-redeemed.json and is read
// live by the page (see app/chug-tracker/ChugTracker.tsx).

import chugStatsJson from "@/data/chug-stats.json";
import { BENCH_SLOTS, getLeagueData } from "./data";

interface ChugStat {
  status: "played" | "dnp" | "bye";
  line?: string;
  team?: string;
  opp?: string;
}
const chugStats = chugStatsJson as Record<string, ChugStat>;

const EXEMPT = new Set(["K", "DST", "D/ST"]);

export interface Chug {
  /** season-week-franchise-player: the key in src/data/chug-redeemed.json */
  id: string;
  season: number;
  week: number;
  owner: string;
  franchise: string;
  playerId: number;
  player: string;
  pos: string;
  slot: string;
  /** his NFL team that week where the stats know it, else his team now */
  team: string | null;
  opp: string | null;
  score: number;
  projected: number | null;
  status: "played" | "dnp" | "bye" | "unknown";
  /** what he did: "0 rec on 2 targets, 0 yds" (played only) */
  line: string | null;
  /** how the owner's week went */
  result: "W" | "L" | "T" | null;
  teamScore: number | null;
  oppScore: number | null;
  oppOwner: string | null;
}

export interface ChugSeason {
  season: number;
  /** the last week with final scores */
  throughWeek: number;
  /** every owner this season, chugs or not */
  owners: string[];
  chugs: Chug[];
}

export function getChugs(): ChugSeason {
  const { starters, schedule, ownerByFranchise } = getLeagueData();
  const season = Math.max(...starters.map((s) => s.season));
  const rows = starters.filter((s) => s.season === season);
  const games = new Map(
    schedule.filter((g) => g.season === season).map((g) => [`${g.week}|${g.franchise_id}`, g])
  );

  const chugs: Chug[] = rows
    .filter(
      (s) =>
        !BENCH_SLOTS.has(s.lineup_slot) &&
        !EXEMPT.has(s.lineup_slot) &&
        !EXEMPT.has(s.pos) &&
        s.player_score != null &&
        s.player_score <= 0
    )
    .map((s) => {
      const stat = chugStats[`${season}-${s.week}-${s.player_id}`];
      const g = games.get(`${s.week}|${s.franchise_id}`);
      return {
        id: `${season}-${s.week}-${s.franchise_id}-${s.player_id}`,
        season,
        week: s.week,
        owner: s.owner,
        franchise: s.franchise_name,
        playerId: s.player_id,
        player: s.player_name,
        pos: s.pos,
        slot: s.lineup_slot,
        team: stat?.team ?? (s.team === "FA" ? null : s.team),
        opp: stat?.opp ?? null,
        score: s.player_score as number,
        projected: s.projected_score,
        status: stat?.status ?? "unknown",
        line: stat?.line ?? null,
        result: g?.result ?? null,
        teamScore: g?.franchise_score ?? null,
        oppScore: g?.opponent_score ?? null,
        oppOwner: g?.opponent_owner ?? null,
      };
    })
    // newest first; within a week, by owner
    .sort((a, b) => b.week - a.week || a.owner.localeCompare(b.owner) || a.player.localeCompare(b.player));

  const owners = [
    ...new Set(
      [...ownerByFranchise.entries()].filter(([k]) => k.startsWith(`${season}|`)).map(([, o]) => o)
    ),
  ].sort();

  return { season, throughWeek: Math.max(0, ...rows.map((s) => s.week)), owners, chugs };
}
