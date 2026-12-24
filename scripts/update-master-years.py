#!/usr/bin/env python3
#
# The original year of the records' albums: the year of the Discogs master (its first
# release), for the album page's header (concepts.md, 9). The collection query gives only the
# master's id, so each master is asked for once and kept in ~/Sync/clutter/master-years.json
# (CLUTTER_MASTER_YEARS overrides):
#
#   {"masters": {"12345": {"year": 1973, "checked": "2026-12-24"}}}     year null: none there
#
# Discogs allows 60 calls a minute; written every 50 masters, a second run goes on from there.
# One run at a time (a lock); update-json, which the server runs, asks for a few (--limit).
#
#   scripts/update-master-years.py [--dry-run] [--limit N]
#
import argparse
import datetime as dt
import fcntl
import glob
import json
import os
import sys
import time
import urllib.error
import urllib.request

HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
STORE = os.environ.get("CLUTTER_MASTER_YEARS") or os.path.expanduser("~/Sync/clutter/master-years.json")


def collection_masters() -> set[int]:
    out = set()
    for fn in glob.glob(os.path.join(HERE, "cache", "draw*.json")):
        try:
            for r in json.load(open(fn, encoding="utf-8"))["releases"]:
                out.add((r.get("basic_information") or {}).get("master_id") or 0)
        except (OSError, ValueError, KeyError) as e:
            print(f"update-master-years: {fn}: {e}", file=sys.stderr)
    return out - {0}


def discogs_token() -> str | None:
    """the Discogs token from tok.json; never printed"""
    try:
        return json.load(open(os.path.join(HERE, "tok.json"), encoding="utf-8")).get("tok") or None
    except (OSError, ValueError):
        return None


def fetch_year(mid: int, token: str | None) -> tuple[bool, int | None]:
    """(answered, year or None); not answered: asked again next time"""
    headers = {"User-Agent": "clutter/0.1"}
    if token:
        headers["Authorization"] = "Discogs token=" + token
    for attempt in range(3):
        req = urllib.request.Request(f"https://api.discogs.com/masters/{mid}", headers=headers)
        try:
            with urllib.request.urlopen(req, timeout=30) as r:
                left = r.headers.get("X-Discogs-Ratelimit-Remaining")
                year = json.load(r).get("year")
        except urllib.error.HTTPError as e:
            if e.code == 429:
                time.sleep(30 * (attempt + 1))
                continue
            return (e.code == 404, None)
        except (urllib.error.URLError, TimeoutError, ValueError):
            return (False, None)
        time.sleep(3.0 if left is not None and left.isdigit() and int(left) < 5 else 1.05)
        return (True, year if isinstance(year, int) and year > 0 else None)
    return (False, None)


def read_store() -> dict:
    try:
        s = json.load(open(STORE, encoding="utf-8"))
    except FileNotFoundError:
        return {"masters": {}}
    if not isinstance(s.get("masters"), dict):
        sys.exit(f"update-master-years: {STORE} is not a store; left alone")
    return s


def write_store(store: dict) -> None:
    tmp = STORE + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(store, f, ensure_ascii=False, indent=0, sort_keys=True)
    os.replace(tmp, STORE)


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--limit", type=int, default=0, help="ask for at most N masters")
    args = ap.parse_args()
    lock = open(STORE + ".lock", "w")
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        print("update-master-years: another run is at work; nothing done")
        return
    store = read_store()
    masters = store["masters"]
    todo = sorted(m for m in collection_masters() if str(m) not in masters)
    n_all = len(todo)
    todo = todo[:args.limit] if args.limit else todo
    print(f"{len(masters)} master years known, {n_all} to ask for; asking for {len(todo)}", flush=True)
    if args.dry_run or not todo:
        return
    token = discogs_token()
    today = dt.date.today().isoformat()
    failed = 0
    for n, m in enumerate(todo, 1):
        ok, year = fetch_year(m, token)
        if ok:
            masters[str(m)] = {"year": year, "checked": today}
        else:
            failed += 1
        if n % 50 == 0:
            write_store(store)
            print(f"  {n}/{len(todo)}, {failed} failed", flush=True)
    write_store(store)
    print(f"done: asked {len(todo)}, {failed} failed (asked again next time)")


if __name__ == "__main__":
    main()
