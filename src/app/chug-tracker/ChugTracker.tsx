"use client";

// The Chug Tracker page. The chugs themselves come from the build (props);
// which ones are redeemed is a small JSON file in the repository,
// src/data/chug-redeemed.json, read live from GitHub when the page opens so a
// mark shows for everyone at once without a redeploy (vercel-ignore.sh leaves
// that file out of what triggers a build; the copy bundled at the last build
// is what shows until the live one arrives). The commissioner marks a chug
// from this page: his browser commits the file through the GitHub API with a
// token he saves once on his device.

import { useCallback, useEffect, useMemo, useState } from "react";
import Link from "next/link";
import Modal from "@/components/Modal";
import PageHeader from "@/components/PageHeader";
import type { Chug, ChugSeason } from "@/lib/chugs";
import s from "./styles.module.css";

/** chug id -> when it was redeemed (ISO date) */
export type Redeemed = Record<string, { at: string }>;

const REPO = "barter7/GFFL";
const FILE = "src/data/chug-redeemed.json";
const API = `https://api.github.com/repos/${REPO}/contents/${FILE}`;
const RAW = `https://raw.githubusercontent.com/${REPO}/main/${FILE}`;
const TOKEN_KEY = "gffl-chug-token";
const NEW_TOKEN_URL = "https://github.com/settings/personal-access-tokens/new";

type Filter = "all" | "owed" | "redeemed";

// (not lib/data's fmt: importing that would put the whole league's data in this page's script)
const fmt = (n: number, digits = 1) =>
  n.toLocaleString("en-US", { minimumFractionDigits: digits, maximumFractionDigits: digits });

const parse = (j: unknown): Redeemed => {
  const r = (j as { redeemed?: unknown } | null)?.redeemed;
  return r && typeof r === "object" ? (r as Redeemed) : {};
};

/** the live list: the API first (always current), then the raw file */
async function loadLive(): Promise<Redeemed | null> {
  for (const [url, headers] of [
    [`${API}?ref=main`, { Accept: "application/vnd.github.raw+json" }],
    [RAW, {}],
  ] as [string, Record<string, string>][]) {
    try {
      const r = await fetch(url, { headers, cache: "no-store" });
      if (r.ok) return parse(await r.json());
    } catch {
      /* try the next one */
    }
  }
  return null;
}

const b64 = (text: string) => {
  let bin = "";
  for (const b of new TextEncoder().encode(text)) bin += String.fromCharCode(b);
  return btoa(bin);
};
const unb64 = (data: string) =>
  new TextDecoder().decode(Uint8Array.from(atob(data.replace(/\s/g, "")), (c) => c.charCodeAt(0)));

class SaveError extends Error {}

/** commit one change to the redeemed list; resolves to the list as saved */
async function saveMark(token: string, chug: Chug, on: boolean): Promise<Redeemed> {
  const auth = { Authorization: `Bearer ${token}`, Accept: "application/vnd.github+json" };
  for (let attempt = 0; attempt < 3; attempt++) {
    const cur = await fetch(`${API}?ref=main`, { headers: auth, cache: "no-store" });
    if (cur.status === 401) throw new SaveError("GitHub didn't accept the token. Check it, or make a new one.");
    if (!cur.ok && cur.status !== 404) throw new SaveError(`Couldn't read the list (GitHub ${cur.status}).`);
    const file = cur.ok ? ((await cur.json()) as { sha: string; content: string }) : null;
    const list: Redeemed = file ? parse(JSON.parse(unb64(file.content))) : {};
    if (on) list[chug.id] = { at: new Date().toISOString().slice(0, 10) };
    else delete list[chug.id];
    const sorted = Object.fromEntries(Object.entries(list).sort(([a], [b]) => a.localeCompare(b, "en", { numeric: true })));
    const put = await fetch(API, {
      method: "PUT",
      headers: { ...auth, "Content-Type": "application/json" },
      body: JSON.stringify({
        message: `Chug ${on ? "redeemed" : "un-redeemed"}: ${chug.owner}, ${chug.player} (week ${chug.week})`,
        content: b64(JSON.stringify({ redeemed: sorted }, null, 2) + "\n"),
        branch: "main",
        ...(file ? { sha: file.sha } : {}),
      }),
    });
    if (put.ok) return sorted;
    if (put.status === 409 || put.status === 422) continue; // someone else saved first: read again
    if (put.status === 401) throw new SaveError("GitHub didn't accept the token. Check it, or make a new one.");
    if (put.status === 403 || put.status === 404)
      throw new SaveError(`This token can't write to ${REPO}. It needs "Contents: Read and write" on that repository.`);
    throw new SaveError(`Couldn't save (GitHub ${put.status}).`);
  }
  throw new SaveError("Couldn't save: the list kept changing. Try again.");
}

const day = (iso: string) => {
  const d = new Date(`${iso.slice(0, 10)}T12:00:00`);
  return isNaN(d.getTime()) ? "" : d.toLocaleDateString("en-US", { month: "short", day: "numeric" });
};

/** a mug: full for a chug still owed, drained once it's redeemed */
function Mug({ full, size = 16 }: { full: boolean; size?: number }) {
  return (
    <svg width={size} height={size} viewBox="0 0 20 20" aria-hidden="true" className={full ? s.mugFull : s.mugEmpty}>
      <path d="M4 5h9v11a1.5 1.5 0 0 1-1.5 1.5h-6A1.5 1.5 0 0 1 4 16V5z" className={s.mugGlass} />
      <path d="M13 7.5h1.6A1.9 1.9 0 0 1 16.5 9.4v2.2a1.9 1.9 0 0 1-1.9 1.9H13" fill="none" className={s.mugHandle} />
      {full && (
        <g className={s.mugFoam}>
          <circle cx="6" cy="4.7" r="1.9" />
          <circle cx="8.7" cy="4.2" r="2.1" />
          <circle cx="11.4" cy="4.8" r="1.8" />
        </g>
      )}
    </svg>
  );
}

function Photo({ chug }: { chug: Chug }) {
  const [failed, setFailed] = useState(false);
  const initials = chug.player
    .split(/\s+/)
    .slice(0, 2)
    .map((w) => w[0])
    .join("");
  return (
    <div className={s.photo}>
      {failed ? (
        <span className={s.initials}>{initials}</span>
      ) : (
        // eslint-disable-next-line @next/next/no-img-element
        <img
          src={`https://a.espncdn.com/combiner/i?img=/i/headshots/nfl/players/full/${chug.playerId}.png&w=220&h=160&cb=1`}
          alt=""
          loading="lazy"
          onError={() => setFailed(true)}
        />
      )}
    </div>
  );
}

/** what he did that day, in a line */
function whatHappened(c: Chug): { text: string; tone: "played" | "out" } {
  if (c.status === "played") return { text: c.line ?? "Played", tone: "played" };
  if (c.status === "bye") return { text: "On a bye week. Started anyway.", tone: "out" };
  if (c.status === "dnp") return { text: "Did not play. Started anyway.", tone: "out" };
  return { text: "No stat line on file yet.", tone: "out" };
}

function ChugCard({
  chug,
  redeemedAt,
  canMark,
  busy,
  onMark,
}: {
  chug: Chug;
  redeemedAt: string | null;
  canMark: boolean;
  busy: boolean;
  onMark: (chug: Chug, on: boolean) => void;
}) {
  const done = redeemedAt != null;
  const what = whatHappened(chug);
  const game = chug.team ? `${chug.team}${chug.opp ? ` vs ${chug.opp}` : ""}` : null;
  return (
    <article className={`${s.card} ${done ? s.cardDone : s.cardOwed}`}>
      <header className={s.cardHead}>
        <span className={s.week}>Week {chug.week}</span>
        <span className={`${s.badge} ${done ? s.badgeDone : s.badgeOwed}`}>
          <Mug full={!done} size={14} />
          {done ? `Redeemed${day(redeemedAt) ? ` ${day(redeemedAt)}` : ""}` : "Chug owed"}
        </span>
      </header>

      <div className={s.who}>
        <Photo chug={chug} />
        <div className={s.player}>
          <div className={s.playerName}>{chug.player}</div>
          <div className={s.playerMeta}>
            {chug.pos}
            {game && <> · {game}</>}
            {chug.slot !== chug.pos && <> · started at {chug.slot}</>}
          </div>
        </div>
        <div className={s.score}>
          <div className={s.scoreNum}>{fmt(chug.score, 1)}</div>
          <div className={s.scoreLabel}>points</div>
        </div>
      </div>

      <dl className={s.facts}>
        <div className={what.tone === "out" ? s.factOut : undefined}>
          <dt>Stat line</dt>
          <dd>{what.text}</dd>
        </div>
        {chug.projected != null && chug.projected > 0 && (
          <div>
            <dt>Projected</dt>
            <dd>{fmt(chug.projected, 1)}</dd>
          </div>
        )}
        {chug.result && chug.teamScore != null && chug.oppScore != null && (
          <div>
            <dt>That week</dt>
            <dd>
              {chug.result === "W" ? "Won" : chug.result === "L" ? "Lost" : "Tied"} {fmt(chug.teamScore, 2)}–
              {fmt(chug.oppScore, 2)}
              {chug.oppOwner ? ` vs ${chug.oppOwner}` : ""}
            </dd>
          </div>
        )}
      </dl>

      <footer className={s.cardFoot}>
        <div className={s.owner}>
          <span className={s.ownerName}>{chug.owner}</span>
          <span className={s.franchise}>{chug.franchise}</span>
        </div>
        {canMark && (
          <button
            type="button"
            className={`${s.markBtn} ${done ? s.markUndo : ""}`}
            disabled={busy}
            onClick={() => onMark(chug, !done)}
          >
            {busy ? "Saving…" : done ? "Undo" : "Mark redeemed"}
          </button>
        )}
      </footer>
    </article>
  );
}

export default function ChugTracker({ data, builtRedeemed }: { data: ChugSeason; builtRedeemed: Redeemed }) {
  const { chugs, owners, season, throughWeek } = data;
  const [redeemed, setRedeemed] = useState<Redeemed>(builtRedeemed);
  const [filter, setFilter] = useState<Filter>("all");
  const [owner, setOwner] = useState<string | null>(null);
  const [token, setToken] = useState<string | null>(null);
  const [setup, setSetup] = useState(false);
  const [draft, setDraft] = useState("");
  const [busy, setBusy] = useState<string | null>(null);
  const [err, setErr] = useState<string | null>(null);

  // the list as it is now, and again whenever the page is looked at
  const refresh = useCallback(() => {
    void loadLive().then((live) => live && setRedeemed(live));
  }, []);
  useEffect(() => {
    refresh();
    const onShow = () => document.visibilityState === "visible" && refresh();
    document.addEventListener("visibilitychange", onShow);
    return () => document.removeEventListener("visibilitychange", onShow);
  }, [refresh]);
  useEffect(() => {
    try {
      setToken(localStorage.getItem(TOKEN_KEY));
    } catch {
      /* private mode: no saved token */
    }
  }, []);

  const isDone = useCallback((c: Chug) => c.id in redeemed, [redeemed]);

  const tally = useMemo(() => {
    const rows = owners.map((o) => {
      const mine = chugs.filter((c) => c.owner === o);
      const paid = mine.filter(isDone).length;
      // oldest first, so the mugs read left to right through the season
      return { owner: o, total: mine.length, paid, owed: mine.length - paid, mugs: [...mine].reverse().map(isDone) };
    });
    return rows.sort((a, b) => b.owed - a.owed || b.total - a.total || a.owner.localeCompare(b.owner));
  }, [owners, chugs, isDone]);

  const totalPaid = chugs.filter(isDone).length;
  const totalOwed = chugs.length - totalPaid;
  const shown = chugs.filter(
    (c) => (!owner || c.owner === owner) && (filter === "all" || (filter === "redeemed") === isDone(c))
  );

  const mark = async (chug: Chug, on: boolean) => {
    if (!token) return;
    setErr(null);
    setBusy(chug.id);
    try {
      setRedeemed(await saveMark(token, chug, on));
    } catch (e) {
      setErr(e instanceof SaveError ? e.message : "Couldn't reach GitHub. Check your connection and try again.");
    } finally {
      setBusy(null);
    }
  };

  const saveToken = () => {
    const t = draft.trim();
    if (!t) return;
    try {
      localStorage.setItem(TOKEN_KEY, t);
    } catch {
      /* it still works until the page closes */
    }
    setToken(t);
    setDraft("");
    setSetup(false);
    setErr(null);
  };
  const forgetToken = () => {
    try {
      localStorage.removeItem(TOKEN_KEY);
    } catch {
      /* nothing saved */
    }
    setToken(null);
    setSetup(false);
  };

  return (
    <>
      <PageHeader kicker={`This Season · ${season}`} title="Chug Tracker">
        Start a position player who scores zero or less and you owe the league a chug. Kickers and defenses
        don&apos;t count. It&apos;s in the <Link href="/constitution">constitution</Link>.
      </PageHeader>

      <section className={s.summary} aria-label="Totals">
        <div className={`${s.stat} ${s.statOwed}`}>
          <div className={s.statNum}>{totalOwed}</div>
          <div className={s.statLabel}>still owed</div>
        </div>
        <div className={`${s.stat} ${s.statDone}`}>
          <div className={s.statNum}>{totalPaid}</div>
          <div className={s.statLabel}>redeemed</div>
        </div>
        <div className={s.stat}>
          <div className={s.statNum}>{chugs.length}</div>
          <div className={s.statLabel}>earned through week {throughWeek}</div>
        </div>
      </section>

      <section className={s.tally} aria-label="By owner">
        <div className={s.sectionHead}>
          <h2 className={s.h2}>The tab</h2>
          <span className={s.hint}>Tap an owner to see only theirs</span>
        </div>
        <div className={s.owners}>
          {tally.map((t) => (
            <button
              key={t.owner}
              type="button"
              className={`${s.ownerBtn} ${owner === t.owner ? s.ownerOn : ""} ${t.total === 0 ? s.ownerClean : ""}`}
              aria-pressed={owner === t.owner}
              onClick={() => setOwner(owner === t.owner ? null : t.owner)}
            >
              <span className={s.ownerBtnName}>{t.owner}</span>
              <span className={s.ownerBtnCount}>
                {t.total === 0 ? "Clean" : t.owed === 0 ? "Paid up" : `${t.owed} owed`}
              </span>
              <span className={s.mugs}>
                {t.mugs.map((paid, i) => (
                  <Mug key={i} full={!paid} size={15} />
                ))}
              </span>
              {t.paid > 0 && t.owed > 0 && <span className={s.ownerBtnPaid}>{t.paid} redeemed</span>}
            </button>
          ))}
        </div>
      </section>

      <section aria-label="Every chug">
        <div className={s.sectionHead}>
          <h2 className={s.h2}>
            {owner ? `${owner}'s chugs` : "Every chug"}
            {owner && (
              <button type="button" className={s.clear} onClick={() => setOwner(null)}>
                show everyone
              </button>
            )}
          </h2>
          <div className={s.seg} role="tablist" aria-label="Show">
            {(
              [
                ["all", "All"],
                ["owed", "Owed"],
                ["redeemed", "Redeemed"],
              ] as [Filter, string][]
            ).map(([id, label]) => (
              <button
                key={id}
                type="button"
                role="tab"
                aria-selected={filter === id}
                className={filter === id ? s.segOn : ""}
                onClick={() => setFilter(id)}
              >
                {label}
              </button>
            ))}
          </div>
        </div>

        {err && (
          <p className={s.error} role="alert">
            {err}
          </p>
        )}

        {shown.length === 0 ? (
          <p className={s.empty}>
            {chugs.length === 0
              ? "No chugs owed yet this season. Give it a week."
              : filter === "redeemed"
                ? "Nothing redeemed here yet."
                : filter === "owed"
                  ? "Nothing owed here. All paid up."
                  : "No chugs here."}
          </p>
        ) : (
          <div className={s.grid}>
            {shown.map((c) => (
              <ChugCard
                key={c.id}
                chug={c}
                redeemedAt={redeemed[c.id]?.at ?? null}
                canMark={!!token}
                busy={busy === c.id}
                onMark={mark}
              />
            ))}
          </div>
        )}
      </section>

      <p className={s.commish}>
        {token ? (
          <>
            Commissioner mode is on for this device: every card has a redeem button.{" "}
            <button type="button" className={s.linkBtn} onClick={forgetToken}>
              Turn it off
            </button>
          </>
        ) : (
          <button type="button" className={s.linkBtn} onClick={() => setSetup(true)}>
            Commissioner: mark chugs redeemed
          </button>
        )}
      </p>

      <Modal open={setup} onClose={() => setSetup(false)} title="Commissioner mode" maxWidth={520}>
        <div className={s.setup}>
          <p>
            Marking a chug redeemed saves it to the league&apos;s GitHub repository, where everyone&apos;s page
            reads it. That takes a GitHub access token, once, on this device.
          </p>
          <ol>
            <li>
              Open{" "}
              <a href={NEW_TOKEN_URL} target="_blank" rel="noreferrer">
                GitHub&apos;s new token page
              </a>{" "}
              (fine-grained token).
            </li>
            <li>
              Repository access: <b>Only select repositories</b>, then <b>{REPO}</b>.
            </li>
            <li>
              Permissions, Repository permissions, <b>Contents: Read and write</b>.
            </li>
            <li>Generate it and paste it here.</li>
          </ol>
          <input
            type="password"
            className="form-control"
            placeholder="github_pat_…"
            autoComplete="off"
            value={draft}
            onChange={(e) => setDraft(e.target.value)}
            onKeyDown={(e) => e.key === "Enter" && saveToken()}
            aria-label="GitHub access token"
          />
          <div className={s.setupActions}>
            <button type="button" className={s.markBtn} disabled={!draft.trim()} onClick={saveToken}>
              Save on this device
            </button>
            <button type="button" className={s.linkBtn} onClick={() => setSetup(false)}>
              Cancel
            </button>
          </div>
          <p className={s.setupNote}>
            The token stays in this browser and is sent only to GitHub. Turn commissioner mode off to remove it.
          </p>
        </div>
      </Modal>
    </>
  );
}
