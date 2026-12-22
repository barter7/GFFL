#!/usr/bin/env python3
"""Convert the cached RDS files in data/ into JSON consumed by the Next.js site.

Run after refreshing data with fetch_data.R:
    pip install pyreadr rdata pandas
    python3 scripts/convert_data.py

Outputs compact columnar JSON ({"columns": [...], "rows": [[...]]}) into src/data/.

Safety properties (the daily CI refresh depends on these):
  * Required columns are asserted per input file -> exits non-zero on
    ffscrapr schema drift instead of silently emitting empty columns.
  * Schedule rows with a null result (future / unplayed games) are dropped.
  * For the newest season, weeks that are still in progress (any matchup with
    a null result or a zero score) are dropped from schedule AND starters, so
    a daily snapshot never records a half-played Thursday game as final.
  * FAIL CLOSED: all payloads are built in memory and compared against the
    existing src/data/*.json before anything is written. If a season vanished
    or a historical season shrank (e.g. because an expired ESPN cookie wiped
    the fetch), the script exits non-zero WITHOUT writing any file.
"""

import json
import math
import os
import re
import sys

import pandas as pd
import pyreadr
import rdata

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
OUT_DIR = os.path.join(ROOT, "src", "data")

# Columns each output file needs. If ffscrapr renames/drops one of these the
# conversion aborts instead of shipping JSON with silently-missing columns.
REQUIRED_COLUMNS = {
    "standings": [
        "season", "franchise_id", "franchise_name", "league_rank",
        "h2h_wins", "h2h_losses", "h2h_ties", "h2h_winpct",
        "points_for", "points_against",
        "allplay_wins", "allplay_losses", "allplay_winpct",
    ],
    "schedule": [
        "season", "week", "franchise_id", "franchise_score",
        "result", "opponent_id", "opponent_score",
    ],
    "drafts": [
        "season", "round", "pick", "overall", "franchise_id", "franchise_name",
        "user_nickname", "player_id", "player_name", "pos", "team", "is_keeper",
    ],
    "starters": [
        "season", "week", "franchise_id", "franchise_name", "franchise_score",
        "lineup_slot", "player_score", "projected_score",
        "player_id", "player_name", "pos", "team",
    ],
}


def die(msg: str) -> None:
    print(f"\nERROR: {msg}", file=sys.stderr)
    print("Aborting WITHOUT writing anything: src/data/*.json is untouched.",
          file=sys.stderr)
    sys.exit(1)


def read_rds(name: str) -> pd.DataFrame:
    path = os.path.join(ROOT, "data", f"{name}.rds")
    try:
        return pyreadr.read_r(path)[None]
    except Exception:
        return rdata.read_rds(path)


def assert_columns(name: str, df: pd.DataFrame) -> None:
    missing = [c for c in REQUIRED_COLUMNS[name] if c not in df.columns]
    if missing:
        die(
            f"data/{name}.rds is missing required column(s) {missing} "
            f"(has: {sorted(map(str, df.columns))}). This usually means the "
            f"ffscrapr schema changed - update REQUIRED_COLUMNS / the site "
            f"before refreshing data."
        )
    if len(df) == 0:
        die(f"data/{name}.rds has zero rows.")


def fix_encoding(val):
    """RDS strings come through double-encoded (UTF-8 bytes read as latin-1)."""
    if not isinstance(val, str):
        return val
    try:
        fixed = val.encode("latin1").decode("utf8")
        return fixed
    except (UnicodeEncodeError, UnicodeDecodeError):
        return val


def normalize_name(name) -> str:
    """Normalize a player name for headshot lookup.

    MUST stay in sync with normalizeName() in src/lib/data.ts:
    lowercase -> strip periods -> strip trailing generational suffix
    (jr|sr|ii|iii|iv) -> collapse whitespace.
    """
    s = str(name).lower()
    s = s.replace(".", "")
    s = re.sub(r"\s+(jr|sr|ii|iii|iv)$", "", s)
    s = re.sub(r"\s+", " ", s).strip()
    return s


def clean(df: pd.DataFrame, columns: list[str]) -> pd.DataFrame:
    df = df[[c for c in columns if c in df.columns]].copy()
    for col in df.columns:
        if df[col].dtype == object or pd.api.types.is_string_dtype(df[col]):
            df[col] = df[col].map(fix_encoding)
    return df


def build_payload(df: pd.DataFrame) -> dict:
    rows = []
    for row in df.itertuples(index=False):
        out = []
        for v in row:
            if v is None or v is pd.NA or (isinstance(v, float) and math.isnan(v)):
                out.append(None)
            elif isinstance(v, float) and v.is_integer() and abs(v) < 2**40:
                out.append(int(v))
            elif hasattr(v, "item"):
                out.append(v.item())
            else:
                out.append(v)
        rows.append(out)
    return {"columns": [str(c) for c in df.columns], "rows": rows}


def season_counts(payload: dict) -> dict[int, int]:
    idx = payload["columns"].index("season")
    counts: dict[int, int] = {}
    for row in payload["rows"]:
        s = int(row[idx])
        counts[s] = counts.get(s, 0) + 1
    return counts


def validate_no_data_loss(payloads: dict[str, dict]) -> None:
    """Compare new payloads against the existing src/data/*.json (fail closed).

    (a) every season present in the old file must be present in the new one;
    (b) for every old season except the newest old season (which may still be
        gaining or losing in-progress weeks), new row count >= old row count.
    Violations abort the run before anything is written, so an expired ESPN
    cookie can never wipe the site's data.
    """
    problems = []
    for name, new_payload in payloads.items():
        path = os.path.join(OUT_DIR, f"{name}.json")
        if not os.path.exists(path):
            continue
        with open(path) as f:
            old_payload = json.load(f)
        if "season" not in old_payload.get("columns", []):
            continue
        old_counts = season_counts(old_payload)
        new_counts = season_counts(new_payload)
        newest_old = max(old_counts)
        for season, old_n in sorted(old_counts.items()):
            new_n = new_counts.get(season)
            if new_n is None:
                problems.append(
                    f"{name}: season {season} ({old_n} rows) vanished from the new data"
                )
            elif season != newest_old and new_n < old_n:
                problems.append(
                    f"{name}: season {season} shrank from {old_n} to {new_n} rows"
                )
    if problems:
        for p in problems:
            print(f"  DATA LOSS: {p}", file=sys.stderr)
        die(
            "new data would lose rows/seasons vs the current src/data/*.json "
            "(expired ESPN_S2/ESPN_SWID cookies? partial ESPN response?)"
        )


def drop_incomplete_weeks(schedule: pd.DataFrame, starters: pd.DataFrame):
    """Snapshot safety for the in-progress (max) season.

    A week counts as complete only if EVERY matchup row that week has a
    non-null result and both scores > 0. Incomplete weeks are dropped from
    both schedule and starters so half-played games are never baked in as
    final. Historical seasons are left untouched.
    """
    max_season = int(schedule["season"].max())
    # Playoff byes: ESPN lists the bye team with no opponent (and a 0 opponent
    # score). They aren't games, so they're dropped here, and their lineups
    # with them, before the completeness check (a bye row would otherwise
    # mark every playoff week incomplete forever).
    bye = schedule["opponent_id"].isna() & (schedule["season"] == max_season)
    if bye.any():
        byes = schedule[bye][["season", "week", "franchise_id"]]
        print(f"  Dropping {len(byes)} playoff bye row(s): "
              + ", ".join(f"wk{int(r.week)} team {int(r.franchise_id)}" for r in byes.itertuples()))
        schedule = schedule[~bye]
        if {"season", "week", "franchise_id"} <= set(starters.columns):
            keys = set(map(tuple, byes.astype(int).values.tolist()))
            on_bye = [
                (int(se), int(wk), int(f)) in keys
                for se, wk, f in zip(starters["season"], starters["week"], starters["franchise_id"])
            ]
            starters = starters[[not x for x in on_bye]]
    cur = schedule[schedule["season"] == max_season]
    incomplete = []
    for week, grp in cur.groupby("week"):
        complete = (
            grp["result"].notna().all()
            and (grp["franchise_score"].fillna(0) > 0).all()
            and (grp["opponent_score"].fillna(0) > 0).all()
        )
        if not complete:
            incomplete.append(week)
    if incomplete:
        print(
            f"  Dropping incomplete week(s) {sorted(int(w) for w in incomplete)} "
            f"of season {max_season} (in progress)"
        )
        schedule = schedule[
            ~((schedule["season"] == max_season) & (schedule["week"].isin(incomplete)))
        ]
        if "week" in starters.columns and "season" in starters.columns:
            starters = starters[
                ~((starters["season"] == max_season) & (starters["week"].isin(incomplete)))
            ]
    # Any remaining null-result rows (future weeks of unplayed games in
    # historical seasons) are unplayed games: drop them too.
    n_null = int(schedule["result"].isna().sum())
    if n_null:
        print(f"  Dropping {n_null} schedule row(s) with null result (unplayed games)")
        schedule = schedule[schedule["result"].notna()]
    return schedule, starters


def build_headshots(player_ids: pd.DataFrame, drafts: pd.DataFrame,
                    starters: pd.DataFrame) -> dict:
    """Map normalized player name -> espn_id, restricted to players who
    actually appear in league data (keeps the file small). Keys use the same
    normalization as normalizeName() in src/lib/data.ts."""
    league_names = set()
    for df in (drafts, starters):
        league_names.update(
            normalize_name(fix_encoding(n)) for n in df["player_name"].dropna()
        )
    headshots = {}
    for row in player_ids[["name", "espn_id"]].dropna().itertuples(index=False):
        key = normalize_name(row.name)
        if key in league_names and key not in headshots:
            try:
                headshots[key] = int(float(row.espn_id))
            except (TypeError, ValueError):
                continue
    return headshots


# ---- Chug Tracker: what each zero-point starter actually did -----------------
# A position player (not a kicker or defense) started at 0 or less owes his
# owner a chug. The page finds those in starters.json itself; this adds the
# NFL stat line behind each one, from the weekly stats fetch_data.R already
# saves, so the card can say "1 rec on 2 targets, 5 yds; 1 fumble lost",
# "did not play" or "bye week". Current season only. Never fatal: with no
# stats the page still lists every chug, just without the line.

# ESPN's team codes -> nflverse's
ESPN_TO_NFLVERSE = {
    "KCC": "KC", "NEP": "NE", "GBP": "GB", "TBB": "TB", "NOS": "NO",
    "SFO": "SF", "JAC": "JAX", "OAK": "LV", "LAR": "LA", "WSH": "WAS",
}
CHUG_EXEMPT = {"K", "DST", "D/ST"}
BENCH = {"BE", "IR"}


def _n(row, key) -> int:
    val = row.get(key)
    try:
        f = float(val)
    except (TypeError, ValueError):
        return 0
    return 0 if f != f else int(round(f))


def chug_stat_line(row) -> str:
    """One NFL stat line, only the parts he took part in."""
    parts = []
    if _n(row, "attempts") > 0:
        p = (f"{_n(row, 'completions')}/{_n(row, 'attempts')} passing, "
             f"{_n(row, 'passing_yards')} yds, {_n(row, 'passing_tds')} TD, "
             f"{_n(row, 'passing_interceptions')} INT")
        if _n(row, "sacks_suffered") > 0:
            p += f", sacked {_n(row, 'sacks_suffered')}x"
        parts.append(p)
    if _n(row, "carries") > 0:
        p = f"{_n(row, 'carries')} car, {_n(row, 'rushing_yards')} yds"
        if _n(row, "rushing_tds") > 0:
            p += f", {_n(row, 'rushing_tds')} TD"
        parts.append(p)
    if _n(row, "targets") > 0 or _n(row, "receptions") > 0:
        tgt = _n(row, "targets")
        p = (f"{_n(row, 'receptions')} rec on {tgt} target{'' if tgt == 1 else 's'}, "
             f"{_n(row, 'receiving_yards')} yds")
        if _n(row, "receiving_tds") > 0:
            p += f", {_n(row, 'receiving_tds')} TD"
        parts.append(p)
    lost = _n(row, "fumbles_lost_total")
    if lost > 0:
        parts.append(f"{lost} fumble{'' if lost == 1 else 's'} lost")
    return "; ".join(parts) if parts else "Played, no targets or touches"


def build_chug_stats(starters: pd.DataFrame, player_ids: pd.DataFrame) -> dict:
    season = int(starters["season"].max())
    s = starters[starters["season"] == season]
    s = s[~s["lineup_slot"].isin(BENCH | CHUG_EXEMPT) & ~s["pos"].isin(CHUG_EXEMPT)]
    s = s[s["player_score"].notna() & (s["player_score"] <= 0)]
    if s.empty:
        return {}

    stats = read_rds("player_stats")
    stats = stats[(stats["season"] == season) & (stats["season_type"] == "REG")]
    if stats.empty:
        return {}
    by_player = {(int(r["week"]), r["player_id"]): r for r in stats.to_dict("records")}
    # who each NFL team played each week (no rows that week: a bye)
    opponent = {(int(r["week"]), r["team"]): r["opponent_team"]
                for r in stats[["week", "team", "opponent_team"]].drop_duplicates().to_dict("records")}
    played_weeks = {wk for wk, _ in opponent}

    gsis = {}
    for row in player_ids[["espn_id", "gsis_id"]].dropna().itertuples(index=False):
        try:
            gsis[int(float(row.espn_id))] = row.gsis_id
        except (TypeError, ValueError):
            pass

    out = {}
    for r in s.to_dict("records"):
        week, pid = int(r["week"]), int(r["player_id"])
        if week not in played_weeks:
            continue  # the week's NFL stats aren't in yet
        team = ESPN_TO_NFLVERSE.get(r.get("team"), r.get("team"))
        line = by_player.get((week, gsis.get(pid)))
        if line is not None:
            entry = {"status": "played", "line": chug_stat_line(line),
                     "team": line["team"], "opp": line["opponent_team"]}
        elif (week, team) in opponent:
            entry = {"status": "dnp", "team": team, "opp": opponent[(week, team)]}
        elif any(t == team for _, t in opponent):
            entry = {"status": "bye", "team": team}
        else:
            entry = {"status": "dnp"}  # a free agent now: his team that week isn't known
        out[f"{season}-{week}-{pid}"] = entry
    return out


def write_chug_stats(starters: pd.DataFrame, player_ids: pd.DataFrame) -> None:
    path = os.path.join(OUT_DIR, "chug-stats.json")
    try:
        stats = build_chug_stats(starters, player_ids)
    except Exception as e:  # an enrichment: never hold the league data back
        print(f"  [warn] chug stat lines not rebuilt ({e}); keeping the last file")
        return
    if not stats and os.path.exists(path):
        print("  [warn] no chug stat lines built; keeping the last file")
        return
    with open(path, "w") as f:
        json.dump(stats, f, separators=(",", ":"), ensure_ascii=False, sort_keys=True)
    print(f"  src/data/chug-stats.json  ({len(stats)} zero-point starters)")


def main():
    os.makedirs(OUT_DIR, exist_ok=True)

    # ---- Read + validate inputs -------------------------------------------
    standings = read_rds("standings")
    schedule = read_rds("schedule")
    drafts = read_rds("drafts")
    starters = read_rds("starters")
    for name, df in (("standings", standings), ("schedule", schedule),
                     ("drafts", drafts), ("starters", starters)):
        assert_columns(name, df)

    # ---- Snapshot safety: unplayed games / in-progress weeks ---------------
    schedule, starters = drop_incomplete_weeks(schedule, starters)

    # ---- Build every payload in memory (nothing written yet) ---------------
    payloads = {
        "standings": build_payload(clean(standings, REQUIRED_COLUMNS["standings"])),
        "schedule": build_payload(clean(schedule, REQUIRED_COLUMNS["schedule"])),
        "drafts": build_payload(clean(drafts, REQUIRED_COLUMNS["drafts"])),
        "starters": build_payload(clean(starters, REQUIRED_COLUMNS["starters"])),
    }

    player_ids = read_rds("player_ids")
    if "name" not in player_ids.columns or "espn_id" not in player_ids.columns:
        die("data/player_ids.rds is missing 'name'/'espn_id' columns.")
    headshots = build_headshots(player_ids, drafts, starters)
    if not headshots:
        die("headshots mapping came out empty - refusing to write.")

    # ---- Fail closed: compare against existing output before writing -------
    validate_no_data_loss(payloads)

    # ---- All validations passed: write everything ---------------------------
    for name, payload in payloads.items():
        path = os.path.join(OUT_DIR, f"{name}.json")
        with open(path, "w") as f:
            json.dump(payload, f, separators=(",", ":"), ensure_ascii=False)
        counts = season_counts(payload)
        print(
            f"  src/data/{name}.json  ({len(payload['rows'])} rows, "
            f"{os.path.getsize(path) // 1024} KB, "
            f"seasons {min(counts)}-{max(counts)})"
        )

    path = os.path.join(OUT_DIR, "headshots.json")
    with open(path, "w") as f:
        json.dump(headshots, f, separators=(",", ":"), ensure_ascii=False)
    print(f"  src/data/headshots.json  ({len(headshots)} players, "
          f"{os.path.getsize(path) // 1024} KB)")

    write_chug_stats(starters, player_ids)


if __name__ == "__main__":
    main()
