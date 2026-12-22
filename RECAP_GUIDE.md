# Writing the weekly GFFL Recap

Game-by-game, in the voice of the original Groupies blog (2019–2024; the
archive lives in the auction repo at `nfl_auction/data/blog/posts.json`).
Published Tuesday after Monday Night Football once the daily refresh has
recorded the week as final (dispatch `update-data.yml` if it hasn't run).

## 0. When and how it runs

A scheduled Claude routine writes and publishes the recap every Tuesday
around 10 a.m. ET (it waits for the week to be final in `src/data`,
dispatching `update-data.yml` if needed), then sends the commissioner the
link. Fix anything with the **✎ Edit this recap** button. Length: about
1,500–2,000 words. Tone: same level of ribbing as weeks 1–3.

**League notes:** read `RECAP_NOTES.md` first and work its notes in (inside
jokes, trades, trash talk). After publishing, clear the notes you used from
that file in the same commit, leaving its header.

## 1. Facts

- **Start here**: `npx tsx scripts/recap-facts.ts <season> <week>` prints every
  matchup with both lineups and benches (points, projections, draft round),
  each team's best possible lineup and best bench swaps, whether a better
  lineup would have flipped the result, renames since last week's recap, the
  week's superlatives computed across all matchups, and the standings.

- **Lineups, scores, bench**: `src/data/starters.json` (week rows appear only
  once every matchup is final), `schedule.json`, `drafts.json` (round,
  overall, keeper). Franchise names come from the *latest* data, so compare
  against last week's recap to catch renames. They make good material.
- **Why a player boomed or busted**: `python3 ../nfl_auction/scripts/game_stories.py
  --season <S> --week <W>` prints every NFL game's score path, win-probability
  swings, outlier lines, QB stints and the week's RotoWire injury news. A
  2.5-point first-rounder reads very differently when his team scored 7, or
  when he left in the first quarter with a torn ACL.
- **Check every superlative against the whole week.** "Closest game", "highest", "first", "only": compute it across all matchups before writing it. Week 3 called a 7.5-point game "the closest game of the week" one paragraph above a 2.68-point game, and the league noticed.
- **Projections**: after the fact, ESPN often reports a player's projection
  as his final score. Quote a projection only when it clearly differs from
  the final.

## 2. Shape

```
*epigraph (a new one every week)*
Intro: 3–5 sentences, the week's theme. No re-explaining the bench or draft-capital rules.

## Winner score — Loser score        (one per matchup, most interesting first)
Winner paragraph, then loser paragraph. How the game went (close? decided
Monday night? decided on a bench?), the studs with the NFL context behind
them, the busts with the reason, and bench decisions only when they matter
(eligible swaps only; say when a swap would have flipped the result).

## Superlatives
**Award:** ... — keep Highest/Lowest Scoring Team and Highest Scoring Player;
invent the rest from the week.

## Standings
---
Sign-off. *Message From the Commissioner: "one or two lines."* — in the
commissioner's voice but in the third person ("The office…", "The
commissioner…"), never "I" (see §3).
```

About 1,500–2,000 words. The original ran about 1,300.

## 3. Voice and freshness

- Tell the matchup's story: close, lopsided, decided on Monday night, decided on a bench.
- Give fantasy scores their NFL cause (injury, backup QB, blowout script,
  garbage time, a walk-off field goal).
- Keep running storylines alive (a repeat bench mistake, a team rename, a
  scolded player's response), but don't reuse the same *jokes* or phrases.
  Grep the last two recaps before publishing ("the log", "roast", "editorial
  policy" were overused in weeks 1–2).
- **Never write in the first person for the commissioner** (Tom, Remix to
  Commission). The column has no "I", "me", "my" or "we": cover Tom and
  Remix to Commission in the third person like any other manager, with the
  same ribbing. The commissioner's message is in the third person too ("The
  office notes…", "The commissioner has…"). Tom asked for this in December
  2026; earlier recaps used "I" and shouldn't be copied on this point.

## 4. Editing a posted recap

Every recap page has **✎ Edit this recap** at the bottom. It opens the
markdown file in GitHub's editor (you must be signed in to GitHub with
write access to barter7/GFFL). Edit, use the Preview tab if you like,
then **Commit changes** to `main`. Vercel redeploys and the change is live
in about two minutes. Every edit is a commit, so nothing is ever lost:
the file's History shows each version and any of them can be restored.
