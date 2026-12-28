// the Music menu's rule (frontend/src/Music.purs): a tag of the focus is a chip, unless it was
// picked in the menu. Needs the compiled frontend (frontend/output, from nix run .#bundle or
// spago build). Run from the clutter directory:
//   node test/music-menu-check.mjs
const from = (m) => import(new URL(`../frontend/output/${m}/index.js`, import.meta.url));
const { musicOf, otherFocus, otherList, withMusic } = await from("Music");
const { Tuple } = await from("Data.Tuple");
const { Just, Nothing } = await from("Data.Maybe");
const none = Nothing.value, just = (x) => new Just(x);
// "+my.jazz": has the tag, "-my.jazz": has it not
const tag = (s) => new Tuple(s.slice(1), s[0] === "+");
const shown = (ts) => ts.map((t) => (t.value1 ? "+" : "-") + t.value0).join(" ");
const curated = [
  { ctTag: "my.classical", ctName: "Classical", ctCount: 1, ctMenu: just(true), ctNot: just("Non-classical") },
  { ctTag: "my.jazz", ctName: "Jazz", ctCount: 1, ctMenu: just(true), ctNot: just("") },
  { ctTag: "my.incoming", ctName: "Incoming", ctCount: 1, ctMenu: just(false), ctNot: just("") },
];
const state = (focus, picked) => ({ curated, menu: { ffs: focus.map(tag), music: picked ? just(tag(picked)) : none } });
let bad = 0, n = 0;
const is = (what, got, want) => { n++; if (got !== want) { bad++; console.log(`wrong: ${what}: "${got}", should be "${want}"`); } };
const check = (what, st, button, chips, next) => {
  const m = musicOf(st);
  is(`${what}, button`, m instanceof Just ? m.value0.name : "All", button);
  is(`${what}, chips`, shown(otherFocus(st)), chips);
  is(`${what}, next list`, shown(otherList(st)), next);
};
check("a tag", state(["+my.jazz"]), "All", "+my.jazz", "");
check("a tag negated", state(["+my.piano", "-my.jazz"]), "All", "+my.piano -my.jazz", "");
check("picked", state(["+my.classical"], "+my.classical"), "Classical", "", "+my.classical");
check("picked without", state(["-my.classical"], "-my.classical"), "Non-classical", "", "-my.classical");
check("a tag and a pick", state(["-my.jazz", "+my.classical"], "+my.classical"), "Classical", "-my.jazz", "+my.classical");
check("the pick's tag is gone from the focus", state(["+my.jazz"], "+my.classical"), "All", "+my.jazz", "");
is("menu to All keeps the chips", shown(withMusic(state(["-my.jazz", "+my.classical"], "+my.classical"))(none)), "-my.jazz");
is("another pick takes the place of the first", shown(withMusic(state(["+my.classical"], "+my.classical"))(just(tag("+my.jazz")))), "+my.jazz");
is("a pick of a tag that is a chip: once", shown(withMusic(state(["-my.jazz"]))(just(tag("+my.jazz")))), "+my.jazz");
console.log(`${n - bad} of ${n} right`);
process.exit(bad ? 1 : 0);
