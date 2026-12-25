#!/usr/bin/env python3
#
# Playing times for the Discogs releases, for the length.* tags and the album page's Length row.
#
# A record's length and track count are its own (concepts.md): the sum of the track durations
# of the Discogs release, kept in ~/Sync/clutter/album-lengths.json (CLUTTER_ALBUM_LENGTHS
# overrides) by release id:
#
#   {"secs": 2920, "tracks": 12, "source": "discogs", "checked": "2026-12-24"}
#
# Many vinyl entries have no durations at Discogs: "secs" is null then. If the album has Tidal
# editions, but none with the record's track count in the Tidal store (tidal-albums.json, which
# the server reads itself), the figures of another edition are kept beside it, as what they
# are: the first with that track count, else the first that has any:
#   "tidal": {"id": 31849193, "secs": 2920, "tracks": 12}
#
# Until 2026-12-24 Tidal was asked first and its figures stored as the record's ("source":
# "tidal:<id>"), and a record with a Tidal version in the store was left out: both are asked
# for now. Only releases without an entry of their own are asked for; --recheck asks again
# for those without a length. Discogs allows 60 calls a minute; the store is written every 50
# releases, and a second run picks up where the first stopped. One run at a time (a lock);
# update-json, which the server runs, asks for a few at a time (--limit).
#
#   scripts/update-lengths.py [--dry-run] [--limit N] [--recheck]
#
import collection_log
import argparse
import datetime as dt
import fcntl
import glob
import json
import os
import re
import sys
import time
import urllib.error
import urllib.request

HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
HOME = os.path.expanduser("~")
STORE = os.environ.get("CLUTTER_ALBUM_LENGTHS") or os.path.join(HOME, "Sync", "clutter", "album-lengths.json")
TIDAL_STORE = os.environ.get("CLUTTER_TIDAL_ALBUMS") or os.path.join(HOME, "Sync", "clutter", "tidal-albums.json")
CACHE = os.path.join(HERE, "cache")
# Tidal's public web-client token: enough to read an album record
WEB_TOKEN = "CzET4vdadNUFQ5JU"


def read_collection():
    coll = {}
    for fn in glob.glob(os.path.join(CACHE, "draw*.json")):
        try:
            for r in json.load(open(fn))["releases"]:
                coll[r["id"]] = r
        except (OSError, ValueError, KeyError):
            pass
    return coll


_EDITIONS = None


def tidal_editions(rid):
    """the Tidal editions of the release's album, from clutter's collection log"""
    global _EDITIONS
    if _EDITIONS is None:
        _EDITIONS = collection_log.editions_of_releases(collection_log.release_links())
    return _EDITIONS.get(rid, [])


def tidal_store_tracks():
    """Tidal album id -> track count, of those whose length the server has from the album store
    (not the ones removed from clutter)"""
    try:
        albums = json.load(open(TIDAL_STORE)).get("albums", {})
    except (OSError, ValueError):
        return {}
    return {int(k): (e.get("album") or {}).get("numberOfTracks") for k, e in albums.items()
            if k.isdigit() and not e.get("dropped") and ((e.get("album") or {}).get("duration") or 0) > 0}


def discogs_token():
    """the Discogs token from tok.json; never printed"""
    try:
        return json.load(open(os.path.join(HERE, "tok.json"))).get("tok") or None
    except (OSError, ValueError):
        return None


def fetch_tidal(tid):
    """(secs, tracks), or "gone" (404), or None on a failure worth retrying later"""
    req = urllib.request.Request(f"https://api.tidal.com/v1/albums/{tid}?countryCode=US",
                                 headers={"x-tidal-token": WEB_TOKEN, "User-Agent": "clutter"})
    try:
        with urllib.request.urlopen(req, timeout=20) as r:
            a = json.load(r)
    except urllib.error.HTTPError as e:
        return "gone" if e.code == 404 else None
    except (urllib.error.URLError, TimeoutError, ValueError):
        return None
    secs = a.get("duration")
    return (secs if isinstance(secs, int) and secs > 0 else None, a.get("numberOfTracks"))


def seconds(text):
    """"3:44" or "1:02:03" -> seconds; anything else -> None"""
    parts = (text or "").strip().split(":")
    if not 2 <= len(parts) <= 3:
        return None
    try:
        nums = [int(p) for p in parts]
    except ValueError:
        return None
    total = 0
    for n in nums:
        total = total * 60 + n
    return total or None


def track_durations(tracklist):
    """one duration (or None) per track; an index entry counts by its own duration, else by its sub-tracks"""
    out = []
    for e in tracklist or []:
        typ = e.get("type_", "track")
        if typ == "heading":
            continue
        own = seconds(e.get("duration"))
        subs = e.get("sub_tracks") or []
        if typ == "index" and own is None and subs:
            out.extend(track_durations(subs))
        else:
            out.append(own)
    return out


def track_count(tracklist):
    """the tracks as the album page lists them (Tracks.hs, dTracks): an index by its sub-tracks"""
    n = 0
    for e in tracklist or []:
        typ = e.get("type_", "track")
        if typ == "index":
            n += sum(1 for s in e.get("sub_tracks") or [] if s.get("type_", "track") == "track")
        elif typ == "track":
            n += 1
    return n


def fetch_discogs(rid, token):
    """(secs or None, tracks), or None on a failure worth retrying later; waits out the rate limit"""
    headers = {"User-Agent": "clutter/0.1"}
    if token:
        headers["Authorization"] = "Discogs token=" + token
    for attempt in range(3):
        req = urllib.request.Request(f"https://api.discogs.com/releases/{rid}", headers=headers)
        try:
            with urllib.request.urlopen(req, timeout=30) as r:
                remaining = r.headers.get("X-Discogs-Ratelimit-Remaining")
                rel = json.load(r)
        except urllib.error.HTTPError as e:
            if e.code == 429:
                time.sleep(30 * (attempt + 1))
                continue
            if e.code == 404:
                return (None, None)
            return None
        except (urllib.error.URLError, TimeoutError, ValueError):
            return None
        # stay under 60 a minute; slow down further when the window is nearly used up
        time.sleep(3.0 if remaining is not None and remaining.isdigit() and int(remaining) < 5 else 1.05)
        ds = track_durations(rel.get("tracklist"))
        n = track_count(rel.get("tracklist")) or None
        return (sum(ds) if ds and all(d is not None for d in ds) else None, n)
    return None


def read_store():
    try:
        s = json.load(open(STORE))
        if isinstance(s.get("releases"), dict):
            return s
    except (OSError, ValueError):
        pass
    return {"releases": {}}


def write_store(store):
    os.makedirs(os.path.dirname(STORE), exist_ok=True)
    tmp = STORE + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(store, f, ensure_ascii=False, indent=0, sort_keys=True)
    os.replace(tmp, STORE)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--dry-run", action="store_true", help="report what would be asked, write nothing")
    ap.add_argument("--limit", type=int, default=0, help="ask for at most N releases")
    ap.add_argument("--recheck", action="store_true", help="ask again for releases stored without a length")
    args = ap.parse_args()

    coll = read_collection()
    if not coll:
        sys.exit("no Discogs collection in cache/draw*.json -- run ./update-json first")
    lock = open(STORE + ".lock", "w")
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        print("update-lengths: another run is at work; nothing done")
        return
    known_tidal = tidal_store_tracks()
    store = read_store()
    rel = store["releases"]
    today = dt.date.today().isoformat()

    def own(e):
        return bool(e) and e.get("source") == "discogs"

    todo = [rid for rid in sorted(coll)
            if not own(rel.get(str(rid))) or (args.recheck and not rel[str(rid)].get("secs"))]
    waiting = len(todo)
    if args.limit:
        todo = todo[:args.limit]
    print(f"{len(coll)} releases: {sum(1 for r in coll if own(rel.get(str(r))) and rel[str(r)].get('secs'))} with a length of their own, "
          f"{sum(1 for r in coll if own(rel.get(str(r))) and not rel[str(r)].get('secs'))} have none at Discogs, "
          f"{waiting} to ask for; asking for {len(todo)}", flush=True)
    if args.dry_run or not todo:
        return

    token = discogs_token()
    got = failed = 0
    for n, rid in enumerate(todo, 1):
        d = fetch_discogs(rid, token)
        if d is None:
            failed += 1
            continue
        old = rel.get(str(rid)) or {}
        entry = {"secs": d[0], "tracks": d[1], "source": "discogs", "checked": today}
        editions = tidal_editions(rid)

        def fits(tracks):  # as the server decides (Details.standInLength)
            return d[1] is None or tracks == d[1]

        if d[0] is None and not any(t in known_tidal and fits(known_tidal[t]) for t in editions):
            for tid in editions:
                if tid in known_tidal:
                    continue
                if old.get("source") == f"tidal:{tid}":
                    other = {"id": tid, "secs": old.get("secs"), "tracks": old.get("tracks")}
                elif (old.get("tidal") or {}).get("id") == tid:
                    other = old["tidal"]
                else:
                    t = fetch_tidal(tid)
                    if not (isinstance(t, tuple) and t[0]):
                        continue
                    other = {"id": tid, "secs": t[0], "tracks": t[1]}
                if fits(other.get("tracks")):
                    entry["tidal"] = other
                    break
                entry.setdefault("tidal", other)
        rel[str(rid)] = entry
        got += 1 if entry["secs"] else 0
        if n % 50 == 0:
            write_store(store)
            print(f"  {n}/{len(todo)}: {got} with a length, {failed} failed", flush=True)
    write_store(store)
    print(f"done: asked {len(todo)}, {got} with a length, {len(todo) - got - failed} without, {failed} failed "
          f"(a failed one is asked again next time)")


if __name__ == "__main__":
    main()
