#!/usr/bin/env python3
"""A box, shelf or cube as it stands now, read off a photo: what came in, what left, what moved
(~/aiws/clutter/docs/places-plan.md, step 4).

    python3 scripts/place-box.py box-cd6 box.tsv [--count row|stacks]            show it
    python3 scripts/place-box.py box-cd6 box.tsv [--count …] --write             write it

box.tsv: a line per record, position and release: "B14<tab>D363846[<tab>catalogue number as
read off the spine]"; # begins a comment. The catalogue number is held against Discogs'. A
record that was in the place and is not in the file has no place afterwards. The lines go to the
collection log after a copy of it; the running server takes them in at the next page load.
"""

import argparse
import glob
import json
import os
import re
import shutil
import sys
from datetime import datetime

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import collection_log as cl  # noqa: E402


def hand_list(path: str) -> list:
    """one entry a line, commas and brackets optional (src/HandList.hs)"""
    text = open(path).read()
    try:
        return json.loads(text)
    except json.JSONDecodeError:
        lines = [x.strip().rstrip(", \t") for x in text.splitlines()]
        return [json.loads(x) for x in lines if x and x not in "[]" and not x.startswith(("#", "//"))]


def digits(s: str) -> str:
    return re.sub(r"\D", "", s)


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("place")
    ap.add_argument("tsv")
    ap.add_argument("--count", choices=["row", "stacks"], help="change how the place is numbered")
    ap.add_argument("--write", action="store_true")
    a = ap.parse_args()

    log = cl.log_path()
    places_file = os.path.expanduser(os.environ.get("CLUTTER_PLACES") or os.path.join(os.path.dirname(log), "places.json"))
    places = hand_list(places_file)
    names = {p["id"]: p["name"] for p in places}
    if a.place not in names:
        sys.exit(f"no place {a.place}; there are: {', '.join(names)}")

    held = {}
    for f in glob.glob("cache/draw*.json"):
        for r in json.load(open(f))["releases"]:
            held.setdefault(f"D{r['id']}", r["basic_information"])
    if not held:
        sys.exit("no Discogs snapshot in cache/: run this from the clutter directory")

    want, wrong = {}, []
    for n, line in enumerate(open(a.tsv), 1):
        line = line.split("#")[0].rstrip()
        if not line:
            continue
        pos, key, *cat = line.split("\t")
        if key not in held:
            wrong.append(f"line {n}: {key} is not in the collection")
        elif key in want:
            wrong.append(f"line {n}: {key} is there twice")
        elif cat and digits(cat[0]) not in "|".join(digits(x["catno"]) for x in held[key]["labels"]):
            wrong.append(f"line {n}: {cat[0]} is not {key}, {title(held[key])} ({held[key]['labels'][0]['catno']})")
        want[key] = pos
    if wrong:
        sys.exit("\n".join(wrong))

    now = {}
    for e in cl._lines(log):
        if e.get("op") == "place":
            t = (e["key"], e.get("part", ""))
            if e.get("place"):
                now[t] = (e["place"], e.get("pos", ""))
            else:
                now.pop(t, None)

    was = {k for (k, part), (p, _) in now.items() if p == a.place and part == ""}
    parts = [t for t, (p, _) in now.items() if p == a.place and t[1]]
    print(f"{names[a.place]}: {len(want)} records, {len(was)} before")
    for k, pos in want.items():
        old = now.get((k, ""))
        origin = "stays" if k in was else f"from {names.get(old[0], old[0])}" if old else "had no place"
        print(f"  {pos:4} {k:10} {title(held[k]):75} {origin}")
    gone = sorted(was - set(want))
    if gone:
        print("no longer there, no place afterwards:")
        for k in gone:
            print(f"  {k:10} {title(held[k]) if k in held else '(left the collection)'}")
    for k, part in parts:
        print(f"a part is there too and stays: {k} {part}")

    ts = datetime.now().astimezone().isoformat(timespec="seconds")
    lines = [{"ts": ts, "op": "place", "key": k, "place": a.place, "pos": pos, "via": "place-box"} | named(held[k]) for k, pos in want.items() if now.get((k, "")) != (a.place, pos)]
    lines += [{"ts": ts, "op": "place", "key": k, "place": None, "via": "place-box"} | named(held[k]) for k in gone if k in held]
    if not a.write:
        print(f"nothing written; --write writes {len(lines)} lines" + (f" and sets {a.place} to {a.count}" if a.count else ""))
        return
    shutil.copy2(log, log + ".before-box")
    if a.count:
        for p in places:
            if p["id"] == a.place:
                p["count"] = a.count
        with open(places_file + ".tmp", "w") as f:
            f.write("".join(json.dumps(p, ensure_ascii=False) + "\n" for p in places))
        os.replace(places_file + ".tmp", places_file)
    cl.append_lines(log, lines)
    print(f"written: {len(lines)} lines (before: {log}.before-box); reload clutter's page")


def named(b: dict) -> dict:
    return {"title": b["title"], "artist": ", ".join(re.sub(r" \(\d+\)$", "", x["name"]) for x in b["artists"])}


def title(b: dict) -> str:
    n = named(b)
    return f"{n['artist'][:30]}: {n['title'][:40]}"


if __name__ == "__main__":
    main()
