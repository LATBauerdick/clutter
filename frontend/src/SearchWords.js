"use strict";

// The rule of src/SearchWords.hs, for the lists; test/search-words.tsv holds both to it
// (node test/search-words-check.mjs).

const letters = { "ß": "ss", "ø": "o", "æ": "ae", "œ": "oe", "ł": "l", "đ": "d", "ı": "i" };
const plain = (s) =>
  s.replace(/[ßøæœłđı]/g, (c) => letters[c]).normalize("NFD").replace(/\p{M}/gu, "")
    .split(/[^\p{L}\p{N}]+/u).filter((w) => w !== "");
const umlauts = (s) => plain(s.replace(/ä/g, "ae").replace(/ö/g, "oe").replace(/ü/g, "ue"));
const joined = (s) => plain(s.replace(/[./'’-]/g, ""));
const lower = (s) => s.toLowerCase().normalize("NFC");

const spellings = [
  "rachmaninov rachmaninoff rachmaninow",
  "tchaikovsky tschaikowsky tschaikowski tchaikowsky tchaikovski tschaikovsky tchaikovskij tcaikovsky",
  "shostakovich schostakowitsch schostakovich chostakovitch",
  "prokofiev prokofieff prokofiew prokofjew",
  "stravinsky strawinsky stravinski strawinski",
  "mussorgsky moussorgsky mussorgski",
  "handel haendel",
  "scriabin scriabine skrjabin skryabin",
  "schoenberg schonberg",
  "korsakov korsakoff korsakow korsakyov",
  "glazunov glasunow",
  "khachaturian khachaturyan chatschaturjan",
  "rostropovich rostropovitch rostropowitsch",
  "oistrakh oistrach",
  "mravinsky mravinski mrawinsky",
].map((l) => l.split(" "));

// a list is filtered anew with every key and every drawing of the page: the words of a text are kept
const known = new Map();
const tokens = (text) => {
  let ts = known.get(text);
  if (!ts) {
    const t = lower(text);
    ts = [...new Set([...plain(t), ...umlauts(t), ...joined(t)])];
    known.set(text, ts);
  }
  return ts;
};

const hitter = (w) => {
  if (/^[0-9]+$/.test(w)) return (ts) => ts.some((t) => t.startsWith(w) && !/^[0-9]/.test(t.slice(w.length)));
  const others = w.length < 5 ? [] : spellings.filter((g) => g.some((s) => s.startsWith(w))).flat();
  return (ts) => ts.some((t) => t.startsWith(w) || others.includes(t));
};

const wanted = (c) => {
  const ws = plain(c);
  if (ws.length === 0) return [];
  const initials = ws.length > 1 && ws.every((w) => /^\p{L}$/u.test(w));
  return [(initials ? [joined(c)] : [ws, umlauts(c), joined(c)]).map((r) => r.map(hitter))];
};

// what was typed -> does a text have it; without a word in it ("!!!") the text must contain it
export const searchFor = (q) => {
  const cs = lower(q).trim().split(/\s+/).flatMap(wanted);
  if (cs.length === 0) return (text) => lower(text).includes(lower(q).trim());
  return (text) => {
    const ts = tokens(text);
    return cs.every((readings) => readings.some((r) => r.every((hit) => hit(ts))));
  };
};
