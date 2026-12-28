#!/usr/bin/env python3
"""The places of the records, brought over once from Discogs' location lists and from the CD
boxes read off photos (~/aiws/clutter/docs/places-plan.md › Bringing it over).

    python3 scripts/import-places.py            show what would be written
    python3 scripts/import-places.py --write    write places.json and the log's place lines

Reads cache/ (the Discogs snapshot) and cd-boxes.tsv; writes beside the collection log, after a
copy of it. Nothing is written to Discogs. Run from the clutter directory.
"""

import glob
import json
import os
import re
import shutil
import sys
from collections import Counter, defaultdict
from datetime import datetime

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import collection_log as cl  # noqa: E402

BOXES = os.path.expanduser(os.environ.get("CLUTTER_BOXES", "~/aiws/clutter/docs/cd-boxes.tsv"))
SLOT_BOX = "Box CDs"
LOST = "my.lostfound"
# LATB, 2026-12-28: records on two lists, or with a part elsewhere: part -> place ("" the record)
SETTLED = {
    4950291: {"": "Cube C5 Pop", "DVD": SLOT_BOX},
    1122316: {"": "Cube C5 Pop", "2nd copy": "Cube F5 Pop"},
    4625539: {"": "Elsa", "CD": SLOT_BOX},
}
# the jazz records of Cube F5 were on a list of their own too; they stay in the cube
NO_PLACE = ("Shelf CDs", "Cube F5 iii: Jazz")
LOST_TOO = (26996904, 4921645)
GROUPS = {"Cube": "Cubes", "Shelf": "Shelves", "Box": "CD boxes"}


def slug(name: str) -> str:
    return re.sub(r"[^a-z0-9]+", "-", name.lower()).strip("-")


def main() -> None:
    write = "--write" in sys.argv[1:]
    log = cl.log_path()
    places_file = os.path.expanduser(os.environ.get("CLUTTER_PLACES") or os.path.join(os.path.dirname(log), "places.json"))
    if os.path.exists(places_file) or any(e.get("op") == "place" for e in cl._lines(log)):
        sys.exit(f"{places_file} or place lines in {log} are there already: this runs once")

    held, location = {}, {}
    for f in sorted(glob.glob("cache/draw*.json")):
        for r in json.load(open(f))["releases"]:
            held.setdefault(r["id"], r["basic_information"])
            for n in r.get("notes", []):
                if n["field_id"] == 4:
                    location.setdefault(r["id"], n["value"])
    if not held:
        sys.exit("no Discogs snapshot in cache/: run this from the clutter directory")

    lists = {}
    for f in glob.glob("cache/l*-raw.json"):
        d = json.load(open(f))
        name = str(d.get("name") or "")
        if name.split()[:1] and name.split()[0] in ("Basement", "Box", "Cube", "Shelf"):
            lists[name] = [i["id"] for i in d["items"] if i.get("type") == "release"]
    for n in NO_PLACE:
        lists.pop(n, None)

    rows = [line.rstrip("\n").split("\t") for line in open(BOXES)][1:]
    boxes, lost, waiting = defaultdict(list), list(LOST_TOO), []
    for box, pos, key, _cat, artist, title, *_ in rows:
        if key == "?" or int(key[1:]) not in held:
            waiting.append(f"{box} {pos}: {artist}, {title}")
        elif box == "Lost&Found":
            lost.append(int(key[1:]))
        else:
            boxes[box].append((int(key[1:]), pos))

    def count(name: str) -> str:
        if name == SLOT_BOX:
            return "slots"
        if name.startswith("Box "):
            ps = [p for _, p in boxes[name[4:]]]
            return "stacks" if any(re.fullmatch(r"[A-Z]\d+", p) for p in ps) else "row" if any(ps) else "none"
        return "row" if name.split()[0] in ("Cube", "Shelf") else "none"

    names = sorted(n for n in lists if n.startswith("Cube")) + sorted(n for n in lists if n.startswith("Shelf"))
    names += [f"Box {b}" for b in sorted(boxes)] + [SLOT_BOX] + sorted(n for n in lists if n.startswith("Basement")) + ["Elsa"]
    places = [{"id": slug(n), "name": n, "group": GROUPS.get(n.split()[0], "Elsewhere"), "count": count(n)} for n in names]

    put, notes = {}, []  # (release, part) -> (place, pos)
    for b, items in boxes.items():
        for rid, pos in items:
            put[rid, ""] = (f"Box {b}", pos)
    where = defaultdict(list)
    for n in names:
        for i, rid in enumerate(lists.get(n, []), 1):
            where[rid].append((n, i))
    for rid, at in where.items():
        if rid not in held:
            notes.append(f"not in the collection, left out: {rid} ({at[0][0]})")
            continue
        if (rid, "") in put:
            notes.append(f"{title_of(held[rid])}: {put[rid, ''][0]}, not {', '.join(n for n, _ in at)}")
            continue
        parts = SETTLED.get(rid) or {"": at[0][0]}
        if rid not in SETTLED and len(at) > 1:
            sys.exit(f"on several lists, not settled: {title_of(held[rid])}: {at}")
        for part, n in parts.items():
            pos = "" if count(n) == "none" else str(dict(at).get(n, ""))
            if n == SLOT_BOX:
                m = re.search(r"(?:^|\s)(C\d+)\b", location.get(rid, ""))
                pos = m[1] if m else ""
                if not m:
                    notes.append(f"{title_of(held[rid])}: {SLOT_BOX} without a number")
            put[rid, part] = (n, pos)
            if len(parts) > 1:
                notes.append(f"{title_of(held[rid])}: {part or 'the record'}: {n} {pos}")
    for rid, loc in location.items():
        if rid in held and (rid, "") not in put and re.match(r"Elsa\b", loc.strip()):
            put[rid, ""] = ("Elsa", "")

    ts = datetime.now().astimezone().isoformat(timespec="seconds")
    order = {n: i for i, n in enumerate(names)}
    lines = []
    for (rid, part), (n, pos) in sorted(put.items(), key=lambda kv: (order[kv[1][0]], num(kv[1][1]))):
        e = {"ts": ts, "op": "place", "key": f"D{rid}"} | ({"part": part} if part else {}) | {"place": slug(n)}
        if pos:
            e["pos"] = pos
        lines.append(e | {"via": "import-places"} | named(held[rid]))
    al = cl.album_log(log)
    for rid in lost:
        # what a tag is written against: the version's key while it is the album's only one
        name = al.album_of(f"D{rid}")
        name = f"D{rid}" if len(al.versions(name)) < 2 else name
        lines.append({"ts": ts, "op": "tag", "album": name, "tag": LOST, "value": True, "via": "import-places"} | named(held[rid]))

    print(f"{len(held)} records, {len({r for r, _ in put})} get a place")
    c = Counter(p for p, _ in put.values())
    for p in places:
        print(f"  {c[p['name']]:4}  {p['name']:24} {p['group']:10} {p['count']:7} {p['id']}")
    print("\nsettled or left out:")
    for x in notes:
        print("  " + x)
    print("\nin a box, not in the Discogs collection:")
    for x in waiting:
        print("  " + x)
    print("\nLost&Found: " + "; ".join(title_of(held[r]) for r in lost))
    print("\nwithout a place:")
    for rid in held:
        if (rid, "") not in put:
            print(f"  D{rid} {title_of(held[rid])}")

    if not write:
        print(f"\nnothing written; --write writes {places_file} and {len(lines)} lines to {log}")
        return
    shutil.copy2(log, log + ".before-places")
    with open(places_file, "x") as f:
        f.write("[\n" + ",\n".join("  " + json.dumps(p, ensure_ascii=False) for p in places) + "\n]\n")
    cl.append_lines(log, lines)
    print(f"\nwritten: {places_file} and {len(lines)} lines to {log} (before: {log}.before-places)")


def num(pos: str) -> tuple:
    m = re.fullmatch(r"([A-Z]*)(\d+)", pos)
    return (0, m[1], int(m[2])) if m else (1, pos, 0)


def artist_of(b: dict) -> str:
    return ", ".join(re.sub(r" \(\d+\)$", "", a["name"]) for a in b["artists"])


def named(b: dict) -> dict:
    return {"title": b["title"], "artist": artist_of(b)}


def title_of(b: dict) -> str:
    return f"{artist_of(b)[:40]}: {b['title'][:50]}"


if __name__ == "__main__":
    main()
