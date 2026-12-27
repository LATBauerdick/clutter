// the lists' search (frontend/src/SearchWords.js) against test/search-words.tsv, which the
// server's (src/SearchWords.hs) is held to by `nix build`. Run from the clutter directory:
//   node test/search-words-check.mjs
import { readFileSync } from "node:fs";
const js = readFileSync(new URL("../frontend/src/SearchWords.js", import.meta.url), "utf8");
const { searchFor } = await import("data:text/javascript," + encodeURIComponent(js));
let bad = 0, n = 0;
for (const line of readFileSync(new URL("search-words.tsv", import.meta.url), "utf8").split("\n").filter(Boolean)) {
  const [q, text, want] = line.split("\t");
  n++;
  if (searchFor(q)(text) !== (want === "yes")) { bad++; console.log(`wrong: "${q}" in "${text}", should be ${want}`); }
}
// the composers' spellings must be the same in both
const groups = (s) => [...s.matchAll(/"((?:[a-z]+ )+[a-z]+)"/g)].map((m) => m[1]).join("\n");
const hs = readFileSync(new URL("../src/SearchWords.hs", import.meta.url), "utf8");
const table = (s, from) => groups(s.slice(s.indexOf(from)));
if (table(js, "const spellings") !== table(hs, "spellings ::")) { bad++; console.log("the spellings differ between SearchWords.hs and SearchWords.js"); }
console.log(`${n} cases, ${bad} wrong`);
process.exit(bad ? 1 : 0);
