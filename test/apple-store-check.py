#!/usr/bin/env python3
# The rules of scripts/update-apple-albums.py, with made-up answers: nothing is asked of Apple.
#   python3 test/apple-store-check.py
import datetime as dt
import importlib.util
import json
import os
import sys
import tempfile

HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.dont_write_bytecode = True
sys.path.insert(0, os.path.join(HERE, "scripts"))
tmp = tempfile.mkdtemp()
os.environ["CLUTTER_APPLE_ALBUMS"] = os.path.join(tmp, "apple.json")
spec = importlib.util.spec_from_file_location("apple", os.path.join(HERE, "scripts", "update-apple-albums.py"))
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)
m.time.sleep = lambda s: None
failed = 0


def check(what, ok):
    global failed
    failed += not ok
    print(("ok   " if ok else "FAIL ") + what)


def al(title):
    return {"collectionName": title, "trackCount": 3}


D1, D2, D3 = "2026-01-01", "2026-01-02", "2026-02-20"
a = {}
check("new: taken in", m.take_answer(a, "1", al("x"), D1) == "taken in" and a["1"]["seen"] == D1)
check("unchanged, checked moves on", m.take_answer(a, "1", al("x"), D2) == "unchanged" and a["1"]["checked"] == D2)
check("a change is named", m.take_answer(a, "1", al("y"), D2) == "title")
m.take_answer(a, "1", None, D2)
check("missed once: not gone, details stay", "gone" not in a["1"] and a["1"]["album"] == al("y"))
m.take_answer(a, "1", None, D2)
check("missed twice on one day: still not gone", "gone" not in a["1"])
check("not due again that day", m.due(a, {"1"}, D2) == ([], []))
check("due the next day", m.due(a, {"1"}, "2026-01-03") == (["1"], []))
m.take_answer(a, "1", None, "2026-01-03")
check("missed on a later day: gone since the first", a["1"]["gone"] == D2 and a["1"]["album"] == al("y"))
check("gone: asked again after a month, not before", m.due(a, {"1"}, "2026-01-20") == ([], []) and m.due(a, {"1"}, D3) == ([], ["1"]))
check("back", m.take_answer(a, "1", al("y"), D3) == "back on Apple Music" and "gone" not in a["1"] and "missed" not in a["1"])
a["1"]["dropped"] = "x"
check("removed: not asked", m.due(a, {"1"}, "2027-01-01") == ([], []))
many = {str(i): {"album": al("x"), "checked": D1} for i in range(1000)}
check("the monthly check is limited", len(m.due(many, set(many), D3)[1]) == m.RECHECK * m.BATCH)


def run(ids, answer, *args):
    asked = []

    def ask(b):
        asked.append(len(b))
        return answer(b)
    m.ask, m.known_ids = ask, lambda: set(ids)
    sys.argv = ["x", *args]
    try:
        m.main()
        code = 0
    except SystemExit as e:
        code = e.code
    return asked, code, (json.load(open(m.STORE))["albums"] if os.path.exists(m.STORE) else {})


ids = [str(i) for i in range(1, 251)]
asked, code, st = run(ids, lambda b: {})
check("an empty answer is no word on a new store's albums", asked == [95] and code and st == {})


def then_refused(b, n=[0]):
    n[0] += 1
    if n[0] == 2:
        raise m.NoAnswer("HTTP 403")
    return {i: al("t") for i in b}


asked, code, st = run(ids, then_refused)
check("refused in the middle: what came stays, the run ends", asked == [95, 100] and code and len(st) == 95)
asked, code, st = run(ids, lambda b: {i: al("t") for i in b})
check("the next run asks only for the rest", asked == [100, 65] and code == 0 and len(st) == 250)
asked, code, st = run(ids, lambda b: {})
check("nothing due: nothing asked", asked == [] and code == 0)
old = json.load(open(m.STORE))
for i in range(1, 41):
    old["albums"][str(i)]["missed"] = D1
json.dump(old, open(m.STORE, "w"))
asked, code, st = run(ids, lambda b: {})
check("missed ones asked again, nothing at all comes back: not believed", code and not any(e.get("gone") for e in st.values()))
asked, code, st = run(ids, lambda b: {i: al("t") for i in b if int(i) > 40})
check("40 missed ones asked again, only the controls come back: gone", asked == [45] and code == 0 and sum(1 for e in st.values() if e.get("gone") == D1) == 40)
run(ids, None, "--drop", "A7")
check("--drop", "dropped" in json.load(open(m.STORE))["albums"]["7"])
run(ids, None, "--undrop", "7")
run(ids, None, "--drop", "A555")
check("--drop of one without details", "dropped" in json.load(open(m.STORE))["albums"]["555"])
check("--undrop", "dropped" not in json.load(open(m.STORE))["albums"]["7"])
asked, code, st = run(ids, lambda b: {}, "--take", "999")
check("--take of an unknown album: nothing written", bool(code) and "999" not in st)
print("failed:", failed)
sys.exit(1 if failed else 0)
