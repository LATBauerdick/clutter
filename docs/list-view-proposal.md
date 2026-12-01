# List view: cleaning up the album card — initial proposal

2026-12-01 · proposal for discussion, nothing built. Based on the code
(`frontend/src/Render.purs` `renderAlbumTN`, `renderBadges`; `static/style.css`)
and on screenshots of the live lists (Collection, CD, Listened 2026, Cube A4).

## What is on a card today

A 205 px cover with up to nine overlays, then title and artist.

| Where | What | Problem |
|---|---|---|
| top left | number in a grey pill | row number in some lists, shelf position in others (CD shows 94, 2, 91 …; Listened shows the record's shelf position); sits on the rounded corner |
| top right | ×n versions | not seen in Collection, where card 1 has three sources (to check) |
| bottom, 7 fixed slots | Tidal, Apple Music, location barcode, plays, rating, Jellyfin, format | fixed positions leave gaps; Tidal is bottom left as a second source and bottom right as the lead; five icon styles; translucent white squares vanish on light covers |
| plays | check mark, then thermometers in orange and red | needs a legend; "played before the log" is a grey check |
| each icon | a link of its own (tidal://, music://, Jellyfin web, Discogs) | 16 px targets, each going somewhere different |
| above the cover | a small grey stub | the empty box of the cover's `<button>` (its image is absolutely positioned) |
| hover | blue glow, then a card with title and artist again, year, format, plays, location | repeats the two lines below; says "Jellyfin" for files |

Layout: fixed 205 px tiles in a left-aligned flex row, so the right margin is
ragged (about 140 px unused at 1400 px width). Title 14 px, artist 11 px Helvetica;
the rest of the app uses the system font.

Code: the card's CSS is spread over `cover-obackground`, `-1` … `-4`, `.rat`,
`.rat0`, `.plays`, `.loc`, `.idx`, `.vers` between old `#navbar` rules; the rating
is five hand-written cases (about 45 lines).

## Proposal

Principle: the cover is the picture; facts go in one quiet line below it; what is
looked up rather than scanned for goes to the hover card and the album page.

1. **Clean cover.** No overlays. Corner radius 16 → 6 px, no padding, no blue glow.
2. **One facts line** under the artist, 12 px grey:
   left `CD · Tidal · Files` (the versions held, in the face order — this replaces
   the format icon, the three source icons and ×n); right `★★★★ · ▶ 3` (rating only
   when set; play count, nothing when unplayed).
3. **Position only where the list is an order of records** (shelves, cubes, boxes):
   `#12` leads the facts line. No number in other lists.
4. **Listened:** the play's date and time take the left of the facts line; the
   versions move to the hover card there.
5. **Hover card** keeps its delay and becomes the place for what left the cover:
   location (a click shows that shelf, as the barcode does today), last played,
   year. Title and artist only when the lines below are cut off.
6. **Links off the card.** A click opens the album page; Open in there has every
   link. (Question 1.)
7. **Grid:** `grid-template-columns: repeat(auto-fill, minmax(190px, 1fr))` with a
   16 px gap — covers fill the width, no ragged margin.
8. **Select mode** unchanged (outline and dimmed cover); a tick top left fits the
   now empty corner when bulk operations come.
9. **Code:** one `.card` block in the CSS, the old overlay classes deleted; rating
   and plays as small functions; the button stub fixed. Frontend only
   (`Render.purs`, `style.css`), no server change unless ×n in Collection turns out
   to be a missing field.

## Variant B

Keep marks on the cover, but as one pill bottom left with uniform monochrome
glyphs (record, Tidal, files, Apple) and rating/plays in the facts line. Smaller
change to the row height, but the cover is still written on.

## Questions

1. Are the icon links on the cards used (Tidal app, Apple Music, Jellyfin, Discogs)?
   If the Tidal one is, it could stay as the one link in the facts line.
2. Clean cover (proposal) or variant B?
3. The number: only on shelf lists, as proposed?
4. Plays as a count, or is played / not played enough?
5. A size switch (small / large covers) now, or later with the list-view work?

## Status 2026-12-01

LATB's answers: the Discogs and Tidal links are used and stay; the number only on
shelf lists; plays as played / played more than once; a size switch is wanted.

Variant A is built as a test, not in `~/clutter`: working copy
`~/Library/Caches/claude/clutter-ui/` (`frontend/src/*.purs`, `GetStuff.js`,
`static/style.css`, bundle built there with `nix run ~/clutter#bundle`), shown by
`proxy8085.py` in that folder on port 8085 — the new `index.js` and `style.css`,
everything else read from the live server; GET only, so nothing can be changed there.

- Facts line: `#12 · Vinyl · Tidal · Files` left (record name → Discogs, Tidal →
  the Tidal app), `★★★★ ✓✓` right (✓ played, ✓✓ more than once, grey ✓ before the log).
- Listened keeps the play's date on a line of its own (it did not fit the facts line).
- Hover card sits under the whole tile, so it never covers the links; location is a
  button there.
- "Covers: large / small" in the toolbar, kept per browser (`clutter.cards`).
- The start list now gets its versions too (`Main.purs` dropped `lversions`; that was
  the missing ×n in Collection).
- New class names (`.cards`, `.tile…`); the old `.album-thumb` / `.cover-*` rules stay
  for the old server-rendered pages until those are retired.

To take it over: copy the changed files into `~/clutter` (the CSS and bundle are live
on reload there), commit.

Second round, same day (LATB: no ticks; Listened's extra line is fine; show multi-record
media as Roon does, `Screenshot 2026-11-22 at 5.43.40 PM.png`):

- Played is a small dot: grey once, paler for before the log, blue for more than once
  (the count and last date in its tooltip).
- A record of several discs: `Vinyl ×2` in the facts line and the number in a dark
  folded corner top right of the cover. From the face's format (`Vinyl x 2`, which
  `FromDiscogs` already writes); only where the face is the record.

Taken into `~/clutter` on LATB's word 2026-12-01 13:57 (live on reload), not committed.
