#!/usr/bin/env python3
"""Slice 1 check of the album layer (docs/album-layer-plan.md › Slices): the Haskell reader
(src/AlbumLayer.hs via Collection.readAlbumLog, in cabal repl) and the Python one
(scripts/collection_log.py) read the same scratch log and must both give the answers
worked out by hand below.

Covers (slice 8 added Discogs references): last line wins (membership, keep, rate, lead), merge chain, merge back, split
(what was recorded against the key follows it), alias chain (a version line naming a
stand-in), a move, a move + alias loop that must end, names by C id and by version key,
tags folded in order (case folded), lines that cannot be read are skipped, the lead rule
with and without dates, plays resolved through moves and aliases, and the format line
switching the old link/unlink lines off in the old Python reader (collection_log.read;
the server's old reader went with slice 2, so the Haskell half has two answers fewer).

Run from the repository root:  python3 test/album-layer-check.py [--no-haskell]
cabal must be on PATH (with CABAL_DIR as the build needs); --no-haskell checks Python only.
"""

import json
import os
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(ROOT, "scripts"))
import collection_log as cl  # noqa: E402

J1, J2, J3, JX, JY = ("J" + c * 32 for c in "123ab")
# slice 13: ids of albums of one version. K1: moved there and back; K4 -> K5, then K4 -> K6
# (K5 stands alone again); K7 -> K8 -> K9
K1, K2, K4, K5, K6, K7, K8, K9 = ("J" + c * 32 for c in "456789cd")
H50, H50b = cl.computed_id("T50"), cl.computed_id("T50", 1)
H60 = cl.computed_id("D60")

LOG = [
    {"op": "link", "key": "D100", "version": J1, "via": "inventory:sure"},
    {"op": "link", "key": "D100", "version": "T500", "via": "clutter"},
    {"op": "keep", "key": "D100", "value": "yes"},
    {"op": "version", "album": "Caaaaaa", "key": "D100"},
    {"op": "version", "album": "Caaaaaa", "key": "T500"},
    {"op": "version", "album": "Cbbbbbb", "key": "D200"},
    {"op": "version", "album": "Cbbbbbb", "key": J1},
    {"op": "keep", "key": "Cbbbbbb", "value": "no"},
    {"op": "tag", "album": "D200", "tag": "My.Petra", "value": True},
    {"op": "merge", "from": "Cbbbbbb", "into": "Caaaaaa"},
    {"op": "tag", "album": "Caaaaaa", "tag": "my.jazz", "value": True},
    {"op": "tag", "album": "D100", "tag": "my.piano", "value": True},
    {"op": "tag", "album": "T500", "tag": "my.piano", "value": False},
    {"op": "rate", "album": "D100", "stars": 4},
    {"op": "rate", "album": "Cbbbbbb", "stars": 3},
    {"op": "moved", "from": J1, "to": J3},
    # merge chain C -> D -> E; a lead line naming the first id
    {"op": "version", "album": "Ccccccc", "key": "T600"},
    {"op": "version", "album": "Ccccccc", "key": "A700"},
    {"op": "merge", "from": "Ccccccc", "into": "Cdddddd"},
    {"op": "merge", "from": "Cdddddd", "into": "Ceeeeee"},
    {"op": "lead", "album": "Ccccccc", "key": "A700"},
    {"op": "keep", "key": "A700", "value": "yes"},
    # merge back: G -> H, then H -> G
    {"op": "version", "album": "Cgggggg", "key": "D300"},
    {"op": "version", "album": "Chhhhhh", "key": "D301"},
    {"op": "rate", "album": "D301", "stars": 2},
    {"op": "merge", "from": "Cgggggg", "into": "Chhhhhh"},
    {"op": "merge", "from": "Chhhhhh", "into": "Cgggggg"},
    # split; a lead line naming a version no longer in the album
    {"op": "version", "album": "Cjjjjjj", "key": "T800"},
    {"op": "version", "album": "Cjjjjjj", "key": "T801"},
    {"op": "version", "album": "Cjjjjjj", "key": "T802"},
    {"op": "keep", "key": "T801", "value": "no"},
    {"op": "lead", "album": "Cjjjjjj", "key": "T801"},
    {"op": "ref", "album": "T801", "discogs": "master/801"},
    {"op": "ref", "album": "Cjjjjjj", "discogs": "release/8000"},
    {"op": "split", "key": "T801"},
    {"op": "rate", "album": "T801", "stars": 5},
    {"op": "rate", "album": "T801", "stars": 0},
    # last line wins for membership: T802 goes over to album K
    {"op": "version", "album": "Ckkkkkk", "key": "T802"},
    # alias chain D900 -> D901 -> T901; a version line names the stand-in
    {"op": "alias", "from": "D900", "to": "D901"},
    {"op": "alias", "from": "D901", "to": "T901"},
    {"op": "version", "album": "Ckkkkkk", "key": "D900"},
    {"op": "version", "album": "Ckkkkkk", "key": J2},
    {"op": "keep", "key": "D901", "value": "yes"},
    {"op": "keep", "key": "Ckkkkkk", "value": "unset"},
    {"op": "keep", "key": J2, "value": "yes"},
    {"op": "lead", "album": J2, "key": "T802"},
    {"op": "lead", "album": "Ckkkkkk"},
    # a loop: moved JX -> JY, alias JY -> JX
    {"op": "moved", "from": JX, "to": JY},
    {"op": "alias", "from": JY, "to": JX},
    {"op": "keep", "key": JX, "value": "yes"},
    # merges in both orders (review of 11-26): b -> c then a -> b, and a -> b then b -> c
    {"op": "version", "album": "Cmmmmmm", "key": "D11"},
    {"op": "version", "album": "Cmmmmmm", "key": "T11"},
    {"op": "version", "album": "Cnnnnnn", "key": "D12"},
    {"op": "version", "album": "Cnnnnnn", "key": "T12"},
    {"op": "version", "album": "Cpppppp", "key": "D13"},
    {"op": "version", "album": "Cpppppp", "key": "T13"},
    {"op": "merge", "from": "Cnnnnnn", "into": "Cpppppp"},
    {"op": "merge", "from": "Cmmmmmm", "into": "Cnnnnnn"},
    {"op": "version", "album": "Cqqqqqq", "key": "D21"},
    {"op": "version", "album": "Crrrrrr", "key": "D22"},
    {"op": "version", "album": "Cssssss", "key": "D23"},
    {"op": "merge", "from": "Cqqqqqq", "into": "Crrrrrr"},
    {"op": "merge", "from": "Crrrrrr", "into": "Cssssss"},
    # aliases in both orders
    {"op": "alias", "from": "T31", "to": "T32"},
    {"op": "alias", "from": "D39", "to": "T31"},
    {"op": "alias", "from": "D49", "to": "T41"},
    {"op": "alias", "from": "T41", "to": "T42"},
    # an album id where a version key is meant: not read (were it read, Ctttttt would hold
    # Caaaaaa, T600 would be read as Cvvvvvv, and a play of Cwwwwww would be T5's)
    {"op": "version", "album": "Ctttttt", "key": "Caaaaaa"},
    {"op": "split", "key": "Caaaaaa"},
    {"op": "lead", "album": "D100", "key": "Caaaaaa"},
    {"op": "alias", "from": "T600", "to": "Cvvvvvv"},
    {"op": "alias", "from": "Cwwwwww", "to": "T5"},
    # Discogs references: by version key and C id, taken off; a stand-in alias from a D key
    # gives one (D900, D901 to Ckkkkkk; D39, D49 to T32, T42), which a ref line can take off
    {"op": "ref", "album": "D100", "discogs": "master/111"},
    {"op": "ref", "album": "Caaaaaa", "discogs": "release/222"},
    {"op": "ref", "album": "T500", "discogs": "master/111", "value": False},
    {"op": "ref", "album": "Cbbbbbb", "discogs": "release/200"},
    {"op": "ref", "album": "Ckkkkkk", "discogs": "release/900", "value": False},
    {"op": "ref", "album": "T5", "discogs": "artist/5"},
    {"op": "ref", "album": "T5", "discogs": "release/5", "value": "yes"},
    # slice 13. T50 with a computed id gets files, then is taken off: the album keeps the id,
    # T50 has the next one; D60's id merged into another album, D60 taken off
    {"op": "rate", "album": "T50", "stars": 4},
    {"op": "version", "album": H50, "key": "T50"},
    {"op": "version", "album": H50, "key": "D51"},
    {"op": "tag", "album": H50, "tag": "my.both", "value": True},
    {"op": "split", "key": "T50"},
    {"op": "version", "album": H60, "key": "D60"},
    {"op": "version", "album": H60, "key": "T61"},
    {"op": "merge", "from": H60, "into": "Caaaaaa"},
    {"op": "split", "key": "D60"},
    {"op": "split", "key": "T61"},
    {"op": "moved", "from": K1, "to": K2},
    {"op": "moved", "from": K2, "to": K1},
    {"op": "moved", "from": K4, "to": K5},
    {"op": "moved", "from": K4, "to": K6},
    {"op": "moved", "from": K7, "to": K8},
    {"op": "moved", "from": K8, "to": K9},
    # not the same album: said of versions, meant of their albums, both ways; taken back from
    # the other side and by other versions; two that are one album by now
    {"op": "notsame", "version": "T600", "key": "D100"},
    {"op": "notsame", "version": J1, "key": "T5"},
    {"op": "notsame", "version": "T801", "key": "D300"},
    {"op": "notsame", "version": "D301", "key": "T801", "undo": True},
    {"op": "notsame", "version": "D100", "key": "T500"},
    # by id: it stays with the album T801 was taken off
    {"op": "notsame", "version": "Cjjjjjj", "key": "Cnnnnnn"},
    # lines left to other readers, and lines that cannot be read
    {"op": "skip", "version": J2},
    {"op": "notsame", "version": J2, "key": "D100"},
    {"op": "version", "album": "D5", "key": "T5"},
    {"op": "version", "album": "Cilouxx", "key": "T5"},
    {"op": "rate", "album": "T5", "stars": 9},
    {"op": "tag", "album": "T5", "tag": "x", "value": "yes"},
    {"op": "format", "format": 2, "via": "migration"},
    {"op": "link", "key": "D100", "version": "A999", "via": "clutter"},
]

NAMES = ["D100", "T500", "D200", J1, J3, "Caaaaaa", "Cbbbbbb", "T600", "A700", "Ccccccc", "Cdddddd",
         "Ceeeeee", "D300", "D301", "Cgggggg", "Chhhhhh", "T800", "T801", "T802", "Cjjjjjj", "D900", "D901",
         "T901", J2, "Ckkkkkk", JX, JY, "T5",
         "D11", "T12", "Cmmmmmm", "Cnnnnnn", "Cpppppp", "D21", "Cqqqqqq", "Crrrrrr", "Cssssss",
         "D39", "T31", "D49", "T41", "Ctttttt"]
ADDED = {"D200": "2020-01-01", "D100": "2021-05-05"}
HOLDS = ["D100", "T500", "D200", J3, "T600", "A700", "D300", "D301", "T800", "T801", "T802", "T901", J2, JY, "T5"]
PLAYS = [["D900", "T999"], [J1], ["D555", "T500"], ["D555"], [JX], ["Cwwwwww"]]
# single lines through each reader's line parser: read or not
LINES = [
    {"op": "version", "album": "Ctttttt", "key": "Caaaaaa"},
    {"op": "split", "key": "Caaaaaa"},
    {"op": "lead", "album": "D100", "key": "Caaaaaa"},
    {"op": "alias", "from": "Cwwwwww", "to": "T5"},
    {"op": "alias", "from": "T5", "to": "Cwwwwww"},
    {"op": "version", "album": "Ctttttt", "key": "T5"},
    {"op": "lead", "album": "Ctttttt", "key": "T5"},
    {"op": "alias", "from": "D5", "to": "T5"},
    {"op": "ref", "album": "T5", "discogs": "master/5"},
    {"op": "ref", "album": "T5", "discogs": "release/0"},
    {"op": "ref", "album": "T5", "discogs": "release/12a"},
    {"op": "ref", "album": "T5", "discogs": "release/5", "value": None},
    {"op": "notsame", "version": "T5", "key": "D5"},
    {"op": "notsame", "version": "T5", "key": "D5", "undo": "yes"},
    {"op": "notsame", "version": "Ctttttt", "key": "D5"},
    {"op": "notsame", "version": "Ctttttt", "key": "D5x"},
    {"op": "skip", "version": "T5"},
]
# version key -> its album's id (none of it in the log for an album of one version)
IDS = {"T1": cl.computed_id("T1"), "D100": "Caaaaaa", "T50": H50b, "D51": H50, "D60": cl.computed_id("D60", 1),
       "T61": cl.computed_id("T61"), "T31": cl.computed_id("T32"), K1: cl.computed_id(K1), K2: cl.computed_id(K1),
       K4: cl.computed_id(K4), K5: cl.computed_id(K5), K6: cl.computed_id(K4), K9: cl.computed_id(K7), K7: cl.computed_id(K7)}
# computed once and for all: ids are not written down, so these may never change
FIXED = {("T1", 0): "Ckcjsj5rc", ("D123", 0): "C34eg6pd9", ("D123", 1): "Ctbpej2tf", ("J" + "0123456789abcdef" * 2, 0): "C8v2hp7q5"}
NOTSAME = {"D100": "Ceeeeee,T5,Ckkkkkk", "A700": "Caaaaaa", "T5": "Caaaaaa", J2: "Caaaaaa", "T801": "-", "T800": "Cpppppp", "D11": "Cjjjjjj", "Cgggggg": "-"}
REFNAMES = ["D100", "Caaaaaa", "T801", "T800", "D900", "Ckkkkkk", "D39", "T41", "T5", "T600"]


def expected() -> list:
    # name | album | versions | keep | tags | rating | lead (with dates) | lead (no dates)
    a = f"Caaaaaa|D100,T500,D200,{J3}|no|my.jazz,my.petra|3|D200|D100"
    e = "Ceeeeee|T600,A700|yes|-|-|A700|A700"
    g = "Cgggggg|D300,D301|-|-|2|D300|D300"
    k = f"Ckkkkkk|T802,T901,{J2}|yes|-|-|T802|T802"
    j = "Cjjjjjj|T800|-|-|-|T800|T800"
    by = {n: a for n in ["D100", "T500", "D200", J1, J3, "Caaaaaa", "Cbbbbbb"]}
    by |= {n: e for n in ["T600", "A700", "Ccccccc", "Cdddddd", "Ceeeeee"]}
    by |= {n: g for n in ["D300", "D301", "Cgggggg", "Chhhhhh"]}
    by |= {n: k for n in ["T802", "D900", "D901", "T901", J2, "Ckkkkkk"]}
    by |= {"T800": j, "Cjjjjjj": j, "T801": "T801|T801|no|-|-|T801|T801",
           JX: f"{JY}|{JY}|yes|-|-|{JY}|{JY}", JY: f"{JY}|{JY}|yes|-|-|{JY}|{JY}", "T5": "T5|T5|-|-|-|T5|T5"}
    m = "Cpppppp|D11,T11,D12,T12,D13,T13|-|-|-|D11|D11"
    s = "Cssssss|D21,D22,D23|-|-|-|D21|D21"
    by |= {n: m for n in ["D11", "T12", "Cmmmmmm", "Cnnnnnn", "Cpppppp"]}
    by |= {n: s for n in ["D21", "Cqqqqqq", "Crrrrrr", "Cssssss"]}
    by |= {"D39": "T32|T32|-|-|-|T32|T32", "T31": "T32|T32|-|-|-|T32|T32",
           "D49": "T42|T42|-|-|-|T42|T42", "T41": "T42|T42|-|-|-|T42|T42", "Ctttttt": "Ctttttt|-|-|-|-|-|-"}
    out = [f"{n}|{by[n]}" for n in NAMES] + ["format|True", "rated|True"]
    out += [f"play {','.join(p)}|{r}" for p, r in zip(PLAYS, ["T901", J3, "T500", "-", JY, "-"])]
    out += [f"line {i}|{r}" for i, r in enumerate(["not read"] * 5 + ["read"] * 4 + ["not read"] * 3 + ["read", "not read", "read", "not read", "not read"])]
    refs = {"D100": "release/200,release/222", "Caaaaaa": "release/200,release/222", "T801": "master/801",
            "T800": "release/8000", "D900": "release/901", "Ckkkkkk": "release/901", "D39": "release/39",
            "T41": "release/49", "T5": "-", "T600": "-"}
    out += [f"refs {n}|{refs[n]}" for n in REFNAMES]
    out += [f"notsame {k}|{v}" for k, v in NOTSAME.items()]
    out += [f"id {k}|{v}" for k, v in IDS.items()] + [f"hash {k} {n}|{v}" for (k, n), v in FIXED.items()]
    # the ids that lead to an album without being its name
    former = {H60: "Caaaaaa", cl.computed_id("D100"): "Caaaaaa", cl.computed_id("D51"): H50, cl.computed_id(K9): IDS[K9], cl.computed_id("T31"): IDS["T31"], "Cbbbbbb": "Caaaaaa"}
    out += [f"former {c}|{v}" for c, v in former.items()]
    return out + ["old log.jsonl|files 0|streams 0", "old log-noformat.jsonl|files 1|streams 2"]


def python_answers(d: str) -> list:
    al = cl.album_log(os.path.join(d, "log.jsonl"))
    f = lambda x: "-" if x is None else ("yes" if x is True else "no" if x is False else str(x))  # noqa: E731
    out = []
    for n in NAMES:
        out.append("|".join([n, al.resolve(n), ",".join(al.versions(n)) or "-", f(al.keep_of(n)),
                             ",".join(sorted(al.tags_of(n))) or "-", f(al.rating_of(n)),
                             f(al.lead_of(n, ADDED.get)), f(al.lead_of(n))]))
    out.append(f"format|{al.format}")
    out.append(f"rated|{al.rated}")
    holds = set(HOLDS)
    out += [f"play {','.join(p)}|{f(al.play_version(holds.__contains__, p))}" for p in PLAYS]
    out += [f"line {i}|{'read' if cl._event(e) else 'not read'}" for i, e in enumerate(LINES)]
    out += [f"refs {n}|{','.join(al.refs_of(n)) or '-'}" for n in REFNAMES]
    out += [f"notsame {n}|{','.join(al.notsame_of(n)) or '-'}" for n in NOTSAME]
    out += [f"id {k}|{al.id_of(k)}" for k in IDS] + [f"hash {k} {n}|{cl.computed_id(k, n)}" for k, n in FIXED]
    out += [w for w in expected() if w.startswith("former ")]  # the server's alone (AlbumLayer.formerIds)
    for p in ("log.jsonl", "log-noformat.jsonl"):
        r = cl.read(os.path.join(d, p))
        out.append(f"old {p}|files {len(r['files'])}|streams {sum(len(v) for v in r['streams'].values())}")
    return out


GHCI = r'''
:m
:set -XOverloadedStrings
import Prelude
import qualified AlbumLayer as AL
import qualified Collection as Co
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString.Lazy.Char8 as LB
import Types (AlbumKey (..), parseKey, keyText)
import Data.Maybe (mapMaybe)
import Data.List (intercalate)
:{
albumLayerCheck :: IO ()
albumLayerCheck = do
  al <- Co.readAlbumLog "DIR/log.jsonl"
  let names = mapMaybe parseKey (T.words "NAMES")
      added k = M.lookup k (M.fromList (mapMaybe (\(a, b) -> (\x -> (x, b)) <$> parseKey a) ADDED))
      f = maybe "-" id
      b = fmap (\x -> if x then "yes" else "no")
      ks = T.unpack . keyText
      csv xs = if null xs then "-" else intercalate "," xs
      out = putStrLn . ("OUT " ++)
  mapM_ (\n -> out $ intercalate "|"
      [ ks n, ks (AL.resolveName al n), csv (map ks (AL.versionsOf al n)), f (b (AL.keepOf al n))
      , csv (map T.unpack (S.toList (AL.tagsOf al n))), f (show <$> AL.ratingOf al n)
      , f (ks <$> AL.leadOf added al n), f (ks <$> AL.leadOf (const (Nothing :: Maybe String)) al n) ]) names
  out ("format|" ++ show (AL.alFormat al))
  out ("rated|" ++ show (AL.alRated al))
  let holds = (`elem` mapMaybe parseKey (T.words "HOLDS"))
  mapM_ (\w -> out ("play " ++ T.unpack w ++ "|" ++ f (ks <$> AL.playVersion holds al (mapMaybe parseKey (T.splitOn "," w))))) (T.words "PLAYS")
  mapM_ (\(i, l) -> out ("line " ++ show i ++ "|" ++ either (const "not read") (maybe "not read" (const "read")) (A.eitherDecode l >>= AT.parseEither AL.logEvent)))
    (zip [0 :: Int ..] LINES)
  mapM_ (\n -> out ("refs " ++ ks n ++ "|" ++ csv (map (T.unpack . AL.refText) (AL.refsOf al n)))) (mapMaybe parseKey (T.words "REFNAMES"))
  mapM_ (\n -> out ("notsame " ++ ks n ++ "|" ++ csv (map ks (M.findWithDefault [] (AL.resolveName al n) (AL.alNotSame al))))) (mapMaybe parseKey (T.words "APARTKEYS"))
  mapM_ (\k -> out ("id " ++ ks k ++ "|" ++ ks (AL.idOfKey al k))) (mapMaybe parseKey (T.words "IDKEYS"))
  mapM_ (\(t, n) -> out ("hash " ++ T.unpack t ++ " " ++ show n ++ "|" ++ maybe "-" (\k -> 'C' : T.unpack (AL.computedId k n)) (parseKey t))) HASHES
  let former = AL.formerIds al (mapMaybe parseKey (T.words "IDKEYS"))
  mapM_ (\c -> out ("former " ++ ks c ++ "|" ++ f (ks <$> M.lookup c former))) (mapMaybe parseKey (T.words "FORMER"))
:}
albumLayerCheck
'''


def haskell_answers(d: str) -> list:
    script = (GHCI.replace("DIR", d).replace("REFNAMES", " ".join(REFNAMES)).replace("NAMES", " ".join(NAMES))
              .replace("APARTKEYS", " ".join(NOTSAME)).replace("IDKEYS", " ".join(IDS)).replace("HASHES", "[" + ", ".join(f'("{k}", {n} :: Int)' for k, n in FIXED) + "]")
              .replace("FORMER", " ".join(w[7:].split("|")[0] for w in expected() if w.startswith("former "))).replace("HOLDS", " ".join(HOLDS))
              .replace("PLAYS", " ".join(",".join(p) for p in PLAYS))
              .replace("LINES", "[" + ", ".join("LB.pack " + json.dumps(json.dumps(e)) for e in LINES) + "]")
              .replace("ADDED", "[" + ", ".join(f'("{k}", "{v}" :: String)' for k, v in ADDED.items()) + "]"))
    r = subprocess.run(["cabal", "repl", "--offline", "-v0", "lib:clutter", *os.environ.get("CLUTTER_CABAL_ARGS", "").split()], input=script, cwd=ROOT,
                       capture_output=True, text=True)
    out = [line.split("OUT ", 1)[1] for line in r.stdout.splitlines() if "OUT " in line]
    if not out:
        sys.stderr.write(r.stdout[-3000:] + r.stderr[-3000:])
    return out


def compare(name: str, got: list, want: list) -> bool:
    bad = [(w, g) for w, g in zip(want, got) if w != g]
    if len(got) != len(want):
        print(f"{name}: {len(got)} answers, want {len(want)}")
    for w, g in bad:
        print(f"{name}:\n  want {w}\n  got  {g}")
    ok = not bad and len(got) == len(want)
    print(f"{name}: {'OK' if ok else 'FAILED'} ({len(want)} answers)")
    return ok


def main() -> None:
    with tempfile.TemporaryDirectory() as d:
        ts = "2026-11-26T20:00:00-06:00"
        with open(os.path.join(d, "log.jsonl"), "w") as f:
            for e in LOG:
                f.write(json.dumps({"ts": ts, **e}) + "\n")
            f.write("not json\n")
        with open(os.path.join(d, "log-noformat.jsonl"), "w") as f:
            for e in LOG:
                if e["op"] != "format":
                    f.write(json.dumps({"ts": ts, **e}) + "\n")
        want = expected()
        ok = compare("python", python_answers(d), want)
        if "--no-haskell" not in sys.argv:
            # the server's old link reader is gone (slice 2): no "old …" answers
            ok = compare("haskell", haskell_answers(d), [w for w in want if not w.startswith("old ")]) and ok
    sys.exit(0 if ok else 1)


if __name__ == "__main__":
    main()
