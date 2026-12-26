#!/usr/bin/env python3
#
# clutter's Apple Music album store (docs/apple-music-plan.md, step 1).
#
# Keeps ~/Sync/clutter/apple-albums.json (CLUTTER_APPLE_ALBUMS overrides) with what Apple's
# public lookup (itunes.apple.com, no login) says of every Apple Music album clutter knows by
# id: the versions in the collection log and the albums the Tidal store's barcode lookup
# names. Per id:
#
#   album    title, artist, date, genre, copyright, track count, cover, link
#   seen     when it was first read;  checked: when Apple last answered for it
#   missed   the day Apple did not answer for it; not again on a later day: gone (since when)
#   dropped  removed from clutter by hand (--drop; --undrop, or linking it again, takes it back)
#
# Go easy on Apple (LATB 2026-12-25): 100 albums per request, one request at a time, PAUSE
# seconds apart, at most two more tries after a refusal, then the run ends with what it has.
# An album is asked for when it is new, when it was missed on an earlier day, and otherwise
# once a month (at most RECHECK requests a run). Run by update-json --tidal.
#
#   scripts/update-apple-albums.py [--dry-run] [--max-requests N]
#   scripts/update-apple-albums.py --album AID …   ask for these again ("Update this album")
#   scripts/update-apple-albums.py --take AID      take a newly linked album in; exit 1 if Apple has none
#   scripts/update-apple-albums.py --drop AID | --undrop AID
#
import argparse
import datetime as dt
import json
import os
import shutil
import sys
import time
import urllib.error
import urllib.request

import collection_log

SYNC = os.path.join(os.path.expanduser("~"), "Sync", "clutter")
STORE = os.environ.get("CLUTTER_APPLE_ALBUMS") or os.path.join(SYNC, "apple-albums.json")
TIDAL = os.environ.get("CLUTTER_TIDAL_ALBUMS") or os.path.join(SYNC, "tidal-albums.json")
LOOKUP = "https://itunes.apple.com/lookup?country=US&id="
BATCH = 95  # and the CONTROLS
PAUSE = 4  # seconds between requests: Apple allows about 20 a minute
WAITS = (30, 60)  # after a refusal (403, 429)
RECHECK_DAYS = 30
RECHECK = 3  # requests a run
CONTROLS = 5  # albums Apple had when last asked, sent along: is an answer to be believed?
FIELDS = ("collectionName", "artistName", "artistId", "releaseDate", "primaryGenreName", "copyright",
          "trackCount", "artworkUrl100", "collectionExplicitness", "collectionViewUrl")


class NoAnswer(Exception):
    pass


def ask(ids):
    """{id: album} of those Apple has; NoAnswer if it did not answer"""
    for wait in WAITS + (None,):
        try:
            with urllib.request.urlopen(LOOKUP + ",".join(ids), timeout=60) as r:
                res = json.load(r)["results"]
            return {str(x["collectionId"]): {k: x[k] for k in FIELDS if x.get(k) is not None}
                    for x in res if x.get("wrapperType") == "collection" and x.get("collectionName")}
        except urllib.error.HTTPError as e:
            if e.code not in (403, 429) or wait is None:
                raise NoAnswer(f"HTTP {e.code}") from None
            time.sleep(wait)
        except (urllib.error.URLError, TimeoutError, ValueError, KeyError, TypeError) as e:
            raise NoAnswer(type(e).__name__) from None
    raise NoAnswer("refused")


def read_store():
    if not os.path.exists(STORE):
        return {"albums": {}}
    with open(STORE, encoding="utf-8") as f:
        store = json.load(f)  # a broken store stops the run: it is never written over
    if not isinstance(store.get("albums"), dict):
        sys.exit(f"update-apple-albums: {STORE}: no albums in it")
    return store


def write_store(store):
    store["updated"] = dt.datetime.now().astimezone().isoformat(timespec="seconds")
    if os.path.exists(STORE):
        shutil.copy2(STORE, STORE + ".bak")
    tmp = STORE + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(store, f, ensure_ascii=False, indent=0, sort_keys=True)
    os.replace(tmp, STORE)


def known_ids():
    """every Apple Music album clutter knows by id"""
    ids = {k[1:] for k in collection_log.album_log().member if k[0] == "A"}
    try:
        with open(TIDAL, encoding="utf-8") as f:
            ids |= {str(e["apple"]["id"]) for e in json.load(f)["albums"].values() if (e.get("apple") or {}).get("id")}
    except (OSError, ValueError, KeyError) as e:
        print(f"update-apple-albums: the Tidal store was not read ({type(e).__name__})", file=sys.stderr)
    return {i for i in ids if i.isdigit()}


def take_answer(albums, i, got, today):
    """write what Apple said of album i (None: nothing) into the store; what changed, in words"""
    e = albums.setdefault(i, {})
    if got is None:
        if e.get("gone"):
            e["checked"] = today
            return "gone from Apple Music"
        first = e.setdefault("missed", today)
        if first == today:
            return "Apple does not have it today; asked once more another day"
        e["gone"], e["checked"] = first, today
        return "gone from Apple Music"
    old = e.get("album")
    back = e.pop("gone", None)
    e.pop("missed", None)
    e["album"], e["checked"] = got, today
    e.setdefault("seen", today)
    if back:
        return "back on Apple Music"
    if old is None:
        return "taken in"
    names = {"collectionName": "title", "artistName": "artist", "artworkUrl100": "cover", "releaseDate": "date",
             "trackCount": "tracks", "primaryGenreName": "genre"}
    diff = [n for k, n in names.items() if old.get(k) != got.get(k)]
    return ", ".join(diff) if diff else "unchanged"


def plain(a):
    return a[1:] if a[:1] in "Aa" else a


def due(albums, ids, today):
    """(to ask for now, to check again after a month: the longest unasked first)"""
    new = sorted((i for i in ids if i not in albums), key=int)
    old = (dt.date.fromisoformat(today) - dt.timedelta(days=RECHECK_DAYS)).isoformat()
    missed, again = [], []
    for i in ids & albums.keys():
        e = albums[i]
        if e.get("dropped"):
            continue
        if e.get("missed") and not e.get("gone"):
            if e["missed"] < today:
                missed.append(i)
        elif (e.get("checked") or "") <= old:
            again.append(i)
    again.sort(key=lambda i: (albums[i].get("checked") or "", int(i)))
    return new + sorted(missed, key=int), again[:RECHECK * BATCH]


def controls(albums, batch):
    """albums Apple had when last asked, the latest first, none of this batch"""
    good = [i for i, e in albums.items() if e.get("album") and not e.get("missed") and not e.get("gone") and i not in batch]
    return sorted(good, key=lambda i: (albums[i].get("checked") or "", int(i)), reverse=True)[:CONTROLS]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--dry-run", action="store_true", help="say what would be asked; ask and write nothing")
    ap.add_argument("--max-requests", type=int, metavar="N", help="at most N requests in this run")
    ap.add_argument("--album", action="append", metavar="AID", help="only ask for this album again (repeatable)")
    ap.add_argument("--take", metavar="AID", help="only take this album in")
    ap.add_argument("--drop", metavar="AID", help="only mark an album as removed from clutter")
    ap.add_argument("--undrop", metavar="AID", help="only take a removed album back")
    a = ap.parse_args()
    today = dt.date.today().isoformat()
    store = read_store()
    albums = store["albums"]

    if a.drop or a.undrop:
        i = plain(a.drop or a.undrop)
        if a.drop and i.isdigit():  # (also one Apple never answered for)
            albums.setdefault(i, {})["dropped"] = dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
        elif a.drop or albums.get(i, {}).pop("dropped", None) is None:
            sys.exit(f"update-apple-albums: album {i} is not {'a number' if a.drop else 'removed'}")
        write_store(store)
        return

    if a.album or a.take:
        ids = [plain(x) for x in ([a.take] if a.take else a.album)]
        if not all(i.isdigit() for i in ids):
            sys.exit("update-apple-albums: an Apple Music album is A<number>")
        try:
            got = ask(ids)
        except NoAnswer as e:
            sys.exit(f"Apple did not answer ({e})")
        if a.take and ids[0] not in got:
            sys.exit(f"Apple has no album {ids[0]}")
        for i in ids:
            print(f"A{i}: {take_answer(albums, i, got.get(i), today)}")
        write_store(store)
        print(f"{len(ids)} albums asked")  # the server leaves the last line out
        return

    first, again = due(albums, known_ids() | albums.keys(), today)
    batches = [q[i:i + BATCH] for q in (first, again) for i in range(0, len(q), BATCH)]
    if a.max_requests is not None:
        batches = batches[:a.max_requests]
    if a.dry_run:
        print(f"update-apple-albums: {len(first)} new or missed, {len(again)} to check again: {len(batches)} requests")
        return
    asked, why = 0, ""
    said = {}
    for n, b in enumerate(batches):
        if n:
            time.sleep(PAUSE)
        try:
            sure = controls(albums, set(b))
            got = ask(b + sure)
        except NoAnswer as e:
            why = str(e)
            break
        # an answer without most of the albums it must have (the controls; in a new store,
        # with none yet, of all albums) is no word on those missing. Not by the share of the
        # batch alone: one of missed albums only comes back empty (seen 2026-12-26)
        asked_for = sure or b
        back = sum(1 for i in asked_for if i in got)
        if back * 2 < len(asked_for):
            why = f"only {back} of {len(asked_for)} albums that should be there in an answer"
            break
        for i in b:
            w = take_answer(albums, i, got.get(i), today)
            said[w] = said.get(w, 0) + 1
        asked += len(b)
        if n % 10 == 9:
            write_store(store)
    if asked:
        write_store(store)
    changes = "; ".join(f"{c} {w}" for w, c in sorted(said.items(), key=lambda x: -x[1]))
    print(f"update-apple-albums: {len(albums)} albums, asked {asked}" + (f": {changes}" if changes else ""), file=sys.stderr)
    if why:
        sys.exit(f"update-apple-albums: stopped, Apple did not answer as it should ({why})")


if __name__ == "__main__":
    main()
