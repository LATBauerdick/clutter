# clutter next to Roon — comparison and proposal

2026-12-12 · proposal for discussion, nothing built. Roon's side is from the screenshots in
`docs/` and from what I know of Roon 2.x; clutter's side is from `CLAUDE.md`, the plans in
`docs/` and the code. Items marked ⚠️ rest on an API I have not probed.

## The short version

Roon is three things: a **metadata browser** (artists, works, credits, all cross-linked), a
**listening companion** (now playing, queue, history, stats, recommendations) and an **audio
engine** (zones, RAAT, DSP). clutter is a fourth thing Roon is not: the **database of what LATB
owns and has heard** — records on shelves, streams, files, one album with its versions, and a
play log back to 2019 that includes vinyl.

The album page already follows Roon (`album-page-plan.md`). What clutter lacks is mostly on the
*companion* side and in the *cross-links*: there is nothing between a list of albums and one
album. The proposal is to take those from Roon, and to leave the audio engine to Roon and BluOS.

**Revised 2026-12-12, same day: LATB ends the Roon subscription at the end of December.** So
clutter does not sit beside Roon; from January it is the only front end, with the BluOS and
TIDAL apps as fallbacks. That changes the order (below) and adds a section, *Without Roon*.
The numbered items keep their first numbering.

**LATB's priorities (12-12, all long-term):** Tidal playlists, with plays logged for them, are
the main thing; a Now Playing screen that can be shown on a web page or an Apple TV; more
players, e.g. an iPad on the DAC, over a documented protocol. These are items 7 (extended),
10 and 11 (new). Added 12-13: two Raspberry Pi streamers LATB already has (one S/PDIF for
the Mojo 2, one with an Allo Katana DAC) as output devices — item 11 › Raspberry Pi streamers.

Order now: **7** Tidal playlists with their plays · **1** player (the watcher under it serves
7, 2 and 10) · **10** Now Playing screen · **2** plays noticed · **6** one search box · **3**
artist page · **4** home page with statistics · **5** saved focus and own tags · **8** new from
my artists · **9** composers and works · **11** more players, as each one is wanted.

## Without Roon

What Roon did day to day and what takes its place:

| Roon did | From January | Gap |
|---|---|---|
| Play Tidal on the Node | clutter ▶ (BluOS `/Add`), works today | none |
| Play files from umini on the Node | clutter ▶ files (`/api/nodeplayfiles`, the Node's own index of the share) | HiRez/DSD on the Node still to try (hub, Next); artwork over 600 KB not shown (backlog) |
| See and steer what plays: queue, seek, next | ⏯ ⏭ ⏹ only | **item 1 — now the first thing to build** |
| Other players (zones) | nothing | item 1's device picker and drivers; which players, see questions. Two unused Raspberry Pi streamers are candidates (item 11 › Raspberry Pi streamers) |
| Find something to play: search, artist, discography | Tidal's own app, then paste an id | **items 6 and 3** |
| Tidal playlists | TIDAL app only | item 7 |
| History of what played | the button | item 2 |
| Keep playing after the album (Roon Radio) | silence | not proposed; BluOS or Tidal may offer an album radio ⚠️ — only if missed |
| Works and composers | nothing | item 9 |
| DSP, EQ, volume levelling, grouping | nothing | not replaced — say if any of it was in use |

**Before the subscription ends** — things only Roon holds, to take out while it still runs:

- **Export the library to Excel** (Roon: select all albums › ⋯ › Export › Excel). Useful for
  clutter as a check on the file albums and Tidal albums (what Roon identified that the
  inventory left unsure), and it carries Roon's tags.
- **Roon's own playlists** (not the Tidal ones, which stay in Tidal): export each, or copy to
  Tidal, if any exist.
- **Roon tags and bookmarks**, if used: screenshots or the export are enough to rebuild them
  as clutter tags and bookmarks (item 5).
- **Play history / play counts:** only if Roon knows plays the clutter log lacks. The export
  has no per-play dates ⚠️ (to confirm on the export itself), so at best a count per album.
- **Screenshots of the screens to imitate:** artist page (a pianist and a band), a composition
  page (e.g. one Beethoven sonata with its recordings), Home with the listening statistics,
  the queue, the Focus panel opened, a search result. With these in `docs/` the pages can be
  built after Roon is gone.
- **Item 9's sample:** for some 20 classical albums, note how Roon groups the works — the
  reference to judge MusicBrainz against.

## Comparison

✅ clutter has it · 🟡 partly · ❌ missing · — deliberately not

| Roon | clutter today | |
|---|---|---|
| **Library** | | |
| Albums from files + Tidal/Qobuz in one library | records (Discogs), Tidal, files (Jellyfin), Apple/Qobuz links | ✅ more |
| Versions tab, primary version | album layer: versions, face rule, best-quality play default | ✅ more |
| Physical records, shelf location | shelves, boxes, barcode | ✅ Roon has none |
| "Library" vs. catalogue, add to library | Collection / Inbox / keep mark, "+ Tidal", Save for later | ✅ |
| Identify album, edit metadata | Link a stream, Same album as…, Unsure matches | 🟡 no editing of facts (slice 7) |
| Multi-disc corner on the cover | folded corner (12-01) | ✅ |
| **Browsing** | | |
| Album grid, sort, cover size | lists, sorts, large/small covers | ✅ |
| Focus: facets (genre, format, resolution, date added, played, label, performer …) | `#tag` / `-#tag` focus, tag picker; one built-in preset | 🟡 no facet panel |
| Bookmarks (a saved focus) | — (backlog: saved searches) | ❌ |
| Tags on albums, bulk tagging | Discogs lists and folders as tags; bulk Keep only | 🟡 |
| Artist page: bio, in library, discography, similar | "more by the artists" strip on the album page | ❌ |
| Composer and composition pages (all recordings of a work) | — | ❌ |
| Clickable credits (person → everything they play on) | credits shown as text | ❌ |
| Genre pages, label pages | genre/style chips → focus | 🟡 enough |
| Track browser | — | — album-centred by design |
| Search across library and Tidal | filter box inside a list; ids via the loupe; links out to Tidal's search | ❌ |
| **Album page** | | |
| Hero, facts, chips, review, tracks, credits, versions, strips | phases 0–3 built | ✅ |
| Works/movements grouped in the track list | flat track list | ❌ |
| Play one track, play from here | whole album only | ❌ |
| ♥ favourite | decided no (11-22) | — |
| **Listening** | | |
| Now-playing bar, queue, seek | ⏯ ⏭ ⏹ buttons, no state shown; concept parked (`node-player-plan.md`) | 🟡 |
| Zones, zone picker, transfer | one Node; drivers sketched | 🟡 |
| Multi-room grouping, DSP, signal path, volume levelling | — | — Roon's and BluOS's job |
| Roon Radio after the queue ends | — | — |
| History: every track, automatic | album plays, by hand, since 2019, vinyl too; Obsidian + Day One | 🟡 deeper, but manual |
| Home: recently played, recently added, listening stats | opens the last view; "Listened YYYY" lists; plays-per-year bar on an album | ❌ |
| Recommendations, daily mixes, new releases for you | similar albums on the album page | ❌ |
| Playlists (own and Tidal's) | — | ❌ |
| Lyrics, concerts, live radio | — | — |
| **Operations** | | |
| Scheduled database backup | stores in `~/Sync/clutter` (synced); `tok.json`, `cache/` unprotected | 🟡 |
| ARC (phone away from home) | web app over the tailnet, phone layout | ✅ |

## Proposal

Sizes are relative: S = a session, M = a few, L = a plan of its own.

### 1 · Now playing and queue (M) — un-park `node-player-plan.md`, slices 1–3

Roon's bottom bar is what makes it feel like a player rather than a catalogue. The concept is
written and the Node's `/Status` was read live on 12-04: watcher thread, `/api/nodestate`, a
now-playing chip, a pop-over with transport and queue, the playing album linked to its clutter
page. Without Roon this is no longer slices 1–3 but the whole plan: seek, repeat, shuffle, clear
(slice 4), the device picker, and a driver for each other player LATB wants to keep using.
File albums must play as reliably as Tidal ones, since Roon was the other way to play them.
Still open from that plan: chip or bottom bar (with clutter as the main player, the bottom bar
is the better fit). The plan's question about Roon holding the Node falls away.

Add, small: **play one track / play from here** on the album page's track list (BluOS `/Add`
with a track id ⚠️), which Roon has and the plan lists under "later".

### 2 · Plays noticed, not typed (M)

Roon's history writes itself; clutter's needs the *Album Played* button, so plays are missed.
With the watcher running, clutter sees what the Node plays from **any** controller — clutter,
the BluOS app, the TIDAL app, TIDAL Connect from a phone.

- The server keeps a small log of albums the Node played most of (say, more than half the
  tracks, or the last track reached).
- These appear as **"Heard on lblue — log it?"** on the home page and in the player pop-over:
  one click writes the play with the time it actually happened; × forgets it.
- Never automatic (LATB, 11-21: playing does not log). Vinyl stays the button.
- A Tidal album heard this way that clutter does not hold yet is offered for the Inbox.

This is the single feature that most improves the data clutter exists for.

### 3 · Artist page (M–L)

The largest hole next to Roon: clicking an artist goes nowhere. 730 artists have more than one
album here, covering about 70 % of album entries.

- **Header:** name, picture (the Tidal store has them), the Wikipedia lead (the lookup of
  album-page phase 3, per artist), Wikipedia / AllMusic links (Wikidata store).
- **In my collection:** the artist's albums as the usual cards, with clutter's own line on top:
  n albums · n plays · first and last heard.
- **Discography** from Tidal (`artists/{id}/albums`, probed 11-22), by kind — albums, EPs and
  singles, appearances — with an "in collection" mark and "+ Tidal" on the rest. This is
  album-page phase 4, moved to where it belongs.
- **Similar artists** (Tidal), those in the collection first.
- **Credits become links:** a name in an album's credits opens the same page for that person,
  listing the albums in the collection they are credited on. For classical this is what makes
  a pianist or conductor browsable when the "artist" is the composer or the orchestra.

Needs an artist key that joins Discogs and Tidal names (Discogs artist id ↔ Tidal artist id,
via Wikidata where both are known, by name otherwise) — the one real design question here.
Fits best after album-layer slice 13, so the page lists albums, not versions.

### 4 · Home page with listening statistics (M)

Roon opens on Home; clutter reopens the last list. A start page from data clutter already has:

- now playing (item 1) and "heard — log it?" (item 2)
- recently played · recently added, across records, Tidal and files
- Inbox and Unsure-matches counts, as links
- **Statistics** for a period (week / month / year / all): plays over time, top artists, albums
  and genres, the split record / stream / files, new vs. heard before. Roon cannot count vinyl;
  clutter can.
- **Rediscover:** kept albums not heard for N years; never-played vinyl (the existing preset);
  "on this day".

All of it is computed from the play log and the tags; no new lookup.

### 5 · Saved focus and clutter's own tags (S–M)

- **Bookmarks:** name the current list + focus + sort and keep it in the sidebar. Stored as
  lines in a clutter-owned log. "★ Never-played vinyl" and "Gone from Tidal" become ordinary
  bookmarks (closes two backlog entries).
- **Own tags, bulk tagging:** the Select toolbar gains "Tag…" next to Keep. Tags written to the
  collection log on the album, not to Discogs. Already in the hub's Next behind the list-view
  rethink.
- **Facet panel** (optional, later): Roon's Focus shows the facets with counts — format,
  quality, decade, genre, length, played, storage — instead of a flat tag picker. Worth it only
  if the tag picker is felt to be the limit.

### 6 · One search box (M)

Roon's loupe searches everything. clutter's box filters the list on show. Proposed: one box in
the top bar that answers in groups — albums in the collection, artists (item 3), tags and
bookmarks, then **Tidal's catalogue** (album search via the API, already in the hub's Next), each
catalogue hit with "+ Tidal", "Link to…" and ▶. That also replaces today's detour through
Tidal's own search page to find an id, and gives "Same album as…" and "find another edition"
(backlog) their free search.

### 7 · Tidal playlists, read-only (M)

The screenshot shows what LATB uses them for: reviewers' demo lists and per-device test lists.
Roon only mirrors them. clutter can do one thing more — say where each track's album stands.

- Sidebar section "Playlists" from the Tidal account (own and saved) ⚠️ endpoint to probe.
- Playlist page: tracks with cover, artist, length; per track the album's state — in the
  collection (link to the clutter page, with shelf if it is a record), in the Inbox, or not
  held (with "+ Tidal").
- ▶ on the Node for the whole list ⚠️ (BluOS can add a Tidal playlist by id, to check) and for
  one track.
- "Albums of this playlist" as an album list, so a demo playlist becomes a way to find albums.
- No editing and no clutter-side playlists: an album list is a tag (item 5); track lists stay
  Tidal's.

**Playlist plays in the log (LATB 12-12).** Today a play is an album key and a time. Proposed:

- A playlist gets a key of its own, `P<tidal playlist uuid>`, and "Playlist Played" writes
  `{"key":"P…","at":…,"title":…,"tracks":n}` into the same `listened/YYYY.jsonl`. The title is
  kept in the line because playlists are renamed and deleted; the track list at that moment
  goes to a store (`~/Sync/clutter/playlists/<uuid>.json`, a dated snapshot when it changed),
  so an old play can still say what was heard.
- The Listened lists show playlist plays between the album plays, with the mosaic cover; the
  playlist page shows its play history as an album page does. Obsidian note and Day One entry
  as for albums, where those are on.
- **A playlist play does not count for the albums of its tracks** (LATB 12-12). An album's
  play count stays "heard the album". (A "track heard in <playlist>" note on the album page
  was proposed, not asked for — leave it out unless wanted.)
- With the watcher (item 1) a playlist played on the Node is noticed like an album (item 2):
  BluOS reports the queue, and a queue that matches a known playlist is offered as "Heard:
  <playlist> — log it?". Whether `/Status` names the playlist itself is to check ⚠️.
- **No per-track detail** (LATB 12-12): the log says the playlist was playing, nothing about
  which tracks or how far.

### 8 · New from my artists (S, after 3)

Roon's "new releases for you" without a recommender: for artists with several albums or recent
plays, ask Tidal's discography on the normal refresh and list what appeared since the last
look. A list "New releases" with "+ Tidal" / "Not for me". Cheap once item 3's lookup exists.

### 9 · Composers and works (L, its own plan)

For a library with this much piano and orchestral music, Roon's composition view — every
recording of op. 111 side by side — is its most distinctive feature and the hardest to copy:
Roon licenses the work data. A staged substitute:

1. **Composer as a facet:** from Tidal credits and Discogs `extraartists` (role *Composed By*)
   → tag `composer.<name>`, focusable, and the artist page (item 3) for a composer lists the
   albums with their music. Modest and mechanical.
2. **Works in the track list:** group `Work: Movement` titles (the heuristic noted in
   `album-page-plan.md`) so a sonata shows as one line with its movements.
3. **Other recordings of this work** in the collection: only with a real work id. MusicBrainz
   has works and recording↔work links ⚠️ coverage for this collection unknown; a sample of 50
   classical albums would say whether it is worth building.

Stage 1 belongs with item 3; stages 2–3 only if the sample is encouraging.

### 10 · Now Playing screen (S–M, after item 1's watcher)

What Roon calls a display: a page that shows nothing but what plays.

- **`/now`** — full screen, dark, large cover, track · artist · album, progress, quality, the
  next track; for a file album or a record's stream the clutter cover. It reads
  `/api/nodestate` (item 1) and never needs a click, so it can stay open on any screen with a
  browser: an old iPad, a Mac, a TV's browser. `?player=<name>` once there is more than one.
- **Apple TV:** tvOS has no browser. Two routes: (a) AirPlay a Mac or iPad showing `/now` to
  the Apple TV — works with what exists, but ties up the sending device; (b) a small tvOS app
  that draws the same state from `/api/nodestate` — a few hundred lines of SwiftUI, but it
  needs Xcode and a developer account (a free one re-signs every 7 days; the paid one lasts a
  year). Start with (a); build (b) only if the screen earns it.
- A vinyl play has no player to watch: "Album Played" on a record could put that album on the
  screen until the next play — optional.

### 11 · More players over documented protocols (L, long-term, one driver at a time)

The player concept (`node-player-plan.md`) already has a driver per kind of device. Candidates
for an iPad on a DAC, and in general — none probed ⚠️:

| driver | how | plays | notes |
|---|---|---|---|
| **Browser player** | the clutter page on the iPad *is* the player; other clutter pages steer it through the server | files straight from Jellyfin (documented HTTP API, FLAC plays in Safari); Tidal through TIDAL's published web player SDK | no extra app. To check: whether the SDK gives lossless/hi-res in Safari, and whether iPadOS passes the stream's sample rate to a USB DAC from a browser or resamples |
| **Jellyfin remote control** | Jellyfin's documented Sessions API tells a Jellyfin app on the iPad to play an album | files only | clutter already holds the Jellyfin key; depends on the app honouring remote play |
| **UPnP / OpenHome** | clutter as control point for a renderer app on the iPad or any streamer | files (Jellyfin serves them); Tidal only where the renderer has its own Tidal login (OpenHome) | old, open, widely implemented; the Node is not a UPnP renderer |
| **AirPlay via Music.app** | already in the concept | Apple Music, 16/44.1 | an iPad is not an AirPlay receiver, so not for this case |
| **TIDAL Connect** | already in the concept | Tidal | partner-only protocol; the iPad's TIDAL app is a controller, not a receiver |

**The DAC side (LATB 12-12):** today a Chord Mojo 2 or an AudioQuest DragonFly, on USB or
possibly through a USB-to-optical converter; may be upgraded later. So the driver must not
depend on the DAC: whatever plays on the iPad just sees a USB audio output. What the test has
to show is whether the stream's sample rate reaches the DAC unchanged (the Mojo 2's colour and
the DragonFly's logo colour show the incoming rate, so it can be read off the device). Ceiling
to keep in mind: the DragonFly takes up to 24/96 and optical carries up to 24/192, so anything
above is resampled or refused before the DAC regardless of the player.

Recommendation for the iPad-on-DAC case: the **browser player** first — it is the only one
that covers files and Tidal with documented interfaces and no third-party app — after a short
test of what actually reaches the DAC.

#### Raspberry Pi streamers (LATB 12-13)

LATB has two Pi streamers, neither in use: one with an **S/PDIF output** only (to feed the
Chord Mojo 2), one carrying an **Allo Katana DAC**. Nothing here is probed ⚠️; the Pi models,
the make of the S/PDIF board and what is on their SD cards are not known yet.

A Pi differs from the iPad in the one way that matters for a driver: it is a box whose
software we choose. It can run a receiver for nearly every protocol in the table above, it
hands the stream to ALSA unchanged (no question of the system resampling), and it needs no
screen or app. So the S/PDIF Pi in front of the Mojo 2 does the job of "an iPad on the DAC"
with fewer unknowns, and the iPad is left to be the remote.

**The two as outputs**

| | S/PDIF Pi → Mojo 2 | Katana Pi |
|---|---|---|
| what it is | a transport: digital out, the Mojo 2 converts | a complete player: ES9038Q2M DAC on I2S, line out to an amplifier input |
| ceiling | S/PDIF carries PCM to 24/192; the Mojo 2 takes 768 kHz on its coax input but officially only 96 kHz on optical — so use coax | PCM to 32/384, DSD64/128 as DoP (Allo's manual) |
| DSD | DSD64 as DoP only (rides in 176.4 kHz PCM) | as above |
| to check | the Mojo 2's coax input is a 3.5 mm socket: an RCA- or BNC-to-3.5 mm mono cable is needed | Allo documents it for the Pi 2 and 3; needs `dtoverlay=allo-katana-dac-audio`, which the audio distributions offer by name ⚠️; the stack wants its own clean supply |

**What runs on the Pi decides the driver.** Each row is a receiver the Pi can run and the
driver clutter would need for it:

| on the Pi | clutter driver | files | Tidal | notes |
|---|---|---|---|---|
| **MPD** (also what moOde and Volumio are underneath) | new: MPD — a documented text protocol on port 6600 | yes: clutter queues Jellyfin's stream URL per track, or MPD mounts umini's share with the paths the Node already uses | no | the simplest and most stable. `status` and `idle` give state, queue and position, so the watcher (item 1), noticed plays (item 2) and `/now` (item 10) work as for the Node. Gapless, bit-perfect |
| **Squeezelite** + Lyrion Music Server on umini | new: LMS — documented JSON-RPC | yes | yes, by LMS's Tidal plugin (community, since 2024) ⚠️ whether it delivers Max/hi-res is not confirmed | one driver for files and Tidal, and LMS plays several Pis in sync. Cost: one more server with a library of its own on umini |
| **upmpdcli** (a switch in moOde) | UPnP / OpenHome, from the table above | yes | by upmpdcli's Tidal plugin; hi-res needs its PKCE login ⚠️ third-party, has broken before | makes the Pi a standard renderer; any UPnP app can steer it too |
| **jellyfin-mpv-shim** | Jellyfin remote control, from the table above | yes | no | ⚠️ headless use and gapless to check |
| **shairport-sync** | AirPlay via Music.app, already in the concept | — | — | Apple Music at 16/44.1; makes the Pi one more AirPlay target for lmini |
| **TIDAL Connect** container | none — the TIDAL app steers it | — | yes | unofficial: the receiver binary is lifted from a vendor's firmware, 32-bit ARM, trouble on a Pi 5, can stop working any day. Licensed only in Volumio Premium — a subscription again |
| Roon Bridge / RoPieee | — | — | — | probably what the Pis were bought for; goes with Roon |

**Tidal is the weak point on a Pi.** Every route is either a community plugin (LMS, upmpdcli),
an unofficial binary, or a paid distribution. Files have no such problem. So the plain
division is: the Node stays the Tidal player; a Pi is first a *files* player — which is also
where the Node is weakest (HiRez/DSD untried, its own index of the share, artwork limit).

**Proposal**

1. Put **moOde** on both (free, MPD underneath, lists both kinds of board ⚠️, and has
   switches for UPnP, AirPlay and Squeezelite — so the later drivers can be tried on the same
   image without reflashing). Check by hand, before any clutter code: a 24/192 file and a
   DSD64 file from umini reach the Mojo 2 unchanged (its colour shows the rate), and the
   Katana plays the same.
2. **MPD driver** in clutter: ▶ files on a Pi, transport, queue, state for the watcher. This
   is the first second driver in `node-player-plan.md`, and a good one to prove the driver
   seam with — the protocol is small and fully documented.
3. Only if Tidal on a Pi is wanted: the **LMS** route (Squeezelite on the Pi, LMS on umini)
   after a test of what quality its Tidal plugin really delivers; the TIDAL Connect container
   as a stop-gap steered from the TIDAL app, outside clutter.

This moves ahead of the iPad browser player in item 11: less to find out, and nothing in it
depends on TIDAL's web SDK.

**Revised the same day after LATB's answers (12-13).** Both are Pi 2 or 3 (still to be
found); the S/PDIF board is a HiFiBerry Digi; the Pi sits next to the Mojo 2; **the Node is to
be decommissioned eventually**; Tidal on the Pi is wanted; **Volumio is out**. That turns the
proposal above round: the Pi is no longer a files player beside the Node but its successor,
so Tidal is a requirement and the choice of receiver follows from Tidal, not from files.

*Connecting the Mojo 2.* Three ways, all from the same Pi:

| | how | ceiling | notes |
|---|---|---|---|
| **USB** | a Pi USB-A port to the Mojo 2's USB-C or micro-USB *data* input; no board needed | PCM to 768 kHz, DSD to DSD256 as DoP | the Mojo 2 is a class-compliant USB audio device, Linux needs no driver. Its charging port is separate, so it can stay on its charger. Caveat for a Pi 2/3: Ethernet and all USB ports share one USB 2.0 bus, the classic source of clicks with USB DACs at high rates — usually fine to 192 kHz, to be tried; Wi-Fi instead of Ethernet (Pi 3) takes load off the bus. A Pi 4 has no such sharing |
| **coax** from the Digi | RCA to 3.5 mm mono cable | 24/192; DSD64 as DoP | HiFiBerry describes the Digi boards as having an optical *and* an electrical (RCA) output ⚠️ to confirm on LATB's board when found. No shared-bus problem: the board is fed over I2S |
| **optical** from the Digi | Toslink | 96 kHz per Chord (192 reported to work) | galvanic isolation from the Pi and its supply — the one thing the other two lack |

Start with USB (nothing to buy, highest ceiling); fall back to the Digi's coax or optical if
the shared bus misbehaves. The Mojo 2's colour shows the incoming rate in all three cases.

*Tidal without Volumio.* What remains, with what was found on 12-13:

| route | steered by clutter | quality | standing |
|---|---|---|---|
| **Lyrion Music Server** (on umini) + **Squeezelite** on the Pi (piCorePlayer) | yes — documented JSON-RPC; files and Tidal through the same driver | 16/44.1 lossless certain; hi-res ⚠️ — reports from 2024 say no, a pull request adding "Hi-Res (FLAC)" to the plugin reports 24/96 working on Lyrion 9.1, merge state not checked | the Tidal plugin is by Lyrion's own lead developer; still not a Tidal-licensed client |
| **upmpdcli** on MPD (moOde, or plain MPD) | yes — UPnP/OpenHome driver | hi-res with its PKCE login ⚠️ | one-man plugin on the unofficial `tidalapi`; has broken and been repaired before |
| **Mopidy** + mopidy-tidal | yes — Mopidy speaks the MPD protocol, so the MPD driver would cover it | hi-res with PKCE ⚠️ | same unofficial library; heavier on a Pi 2 |
| **TIDAL Connect** container | no — the TIDAL app steers it; clutter cannot see what plays | what Connect gives | unofficial binary, 32-bit ARM (suits a Pi 2/3), can stop any day |

None of these is licensed by TIDAL; the first three all rest on a login TIDAL tolerates
rather than supports. That is the price of a Pi. The licensed alternatives are a Connect
streamer in a box (what the Node is) — steerable only as far as its maker documents.

**Proposal, revised**

1. **Lyrion + Squeezelite first.** It is the only route where one documented protocol gives
   clutter files *and* Tidal, with state and queue for the watcher, noticed plays and `/now`.
   piCorePlayer runs from RAM on a Pi 2/3 and lists the Digi and the Katana ⚠️. Trial by hand,
   no clutter code: Lyrion on umini, piCorePlayer on the first Pi found, Mojo 2 on USB; play a
   16/44.1 and a 24/192 Tidal album and a 24/192 and a DSD64 file, read the rate off the
   Mojo 2. That one afternoon answers the hi-res question and the shared-bus question.
2. If it holds: **LMS driver** in clutter (▶ album, tracks, playlist; transport; queue; state).
   Lyrion's own library is not used — clutter hands it Tidal ids and file URLs.
3. If Lyrion's Tidal is stuck at 16/44.1 and that is not enough: MPD + upmpdcli on the same Pi
   (moOde), and the UPnP driver instead.
4. The TIDAL Connect container can run beside either as a second way in from the TIDAL app.
5. **The Node goes only when** the Pi has played files and Tidal from clutter for a while,
   including playlists (item 7) — until then it stays the reference player. Item 1's watcher
   and queue should therefore be written against the driver seam from the start, not against
   BluOS alone.

The Katana Pi is then a second zone of the same kind (Squeezelite again), for another
amplifier input or room; Lyrion can play the two in sync.

**The comparison set-up (LATB 12-13, later).** LATB wants to try the outputs side by side and
keep what he likes best. What he has, as found so far:

- A Pi with **two USB 3 ports** — that is a **Pi 4** (or 5), not a Pi 3: a Pi 3 has four
  USB 2.0 ports. Good news: on a Pi 4 Ethernet and USB no longer share a bus, so the caveat
  above about clicks at high rates does not apply. → the USB transport for the Mojo 2.
- A Pi with an **optical-only** HiFiBerry-compatible S/PDIF board (uses the `hifiberry-digi`
  driver). No coax, so 96 kHz into the Mojo 2 per Chord.
- The **Katana Pi**. This and the optical one are Pi 2 or 3; the model is printed on the
  board, and a Pi 3 has Wi-Fi.
- A **Transporter** (Slim Devices / Logitech). This is not only a DAC: it is itself a
  Squeezebox network player, and Lyrion still serves that hardware. On the network it shows
  up in Lyrion as a player with no Pi involved. Limits: 24/96 (Lyrion resamples anything
  higher for it), no DSD (converted to PCM on the server ⚠️ plugin), Tidal through the server
  ⚠️ to try. It also has digital inputs (optical, coax, BNC, AES/EBU), so the optical Pi can
  feed it as a plain DAC.

LATB used LMS before Roon, so the server is familiar. With the Transporter the Lyrion route
is no longer just the first candidate — it is the one server under which all of this hardware
appears as players:

| player in Lyrion | chain | ceiling |
|---|---|---|
| A | Pi 4 → USB → Mojo 2 | 768 kHz, DSD256 (DoP) |
| B | Pi 2/3 + Katana → line out | 384 kHz, DSD128 (DoP) |
| C | Transporter on the network, its own DAC | 24/96 |
| D (optional) | Pi 2/3 optical → Transporter or Mojo 2 as DAC | 24/96 |

Lyrion can **synchronise** players, so A, B and C play the same track at the same moment and
the comparison is a turn of the amplifier's input selector — match the levels first, the
louder one always wins otherwise (the Mojo 2 and the Transporter have volume controls; the
Katana through Squeezelite's). For this trial nothing in clutter is needed; Lyrion's own web
page or app steers it. What clutter needs afterwards is unchanged: one LMS driver reaches
whichever player wins, and the others too.

**Trial steps (prepared 12-13).** The server side is one switch: `lyrionEnable = true` in
`~/dotfiles/machines/umini.nix` (commit `adbbcb5`, not pushed or deployed) turns on NixOS's
`services.slimserver` — nixpkgs' name for Lyrion, version 9.1.1 — with a soft 1 G memory cap.
Ports 9000 and 3483 were already open on umini. The file parses; a full build was not run.

1. LATB: push, pull on umini, `make switch`. Then `http://umini.local:9000`.
2. In Lyrion's settings: one media folder to start with (a small one, e.g. the `_Piano`
   share — a scan of everything costs memory umini is short of); check the `slimserver` user
   can read it ⚠️. Plugins: **TIDAL** (log in by the device link), and the DSD plugin if DSD
   is to be tried.
3. Pi 4: flash piCorePlayer, output = USB audio (the Mojo 2), point it at umini.
4. Transporter: on the network, server = umini. The default package ships no Squeezebox
   firmware (not free); only matters if the Transporter asks for an update — then
   `enableUnfreeFirmware`.
5. Katana Pi: piCorePlayer again, output = Allo Katana.
6. Play the four test items of the revised proposal on each; sync A, B, C to compare.

**What clutter will use (LATB asked 12-13).** Lyrion's API is JSON-RPC over HTTP: POST to
`http://umini:9000/jsonrpc.js` with `{"method":"slim.request","params":[<player MAC>,
[<command>…]]}`. The same commands exist on a telnet port (9090). The ones a driver needs:
`players` (list), `status` (state, position, queue, current track with cover and quality),
`playlist play <url>` / `add` / `clear` / `index`, `pause`, `time` (seek), `mixer volume`,
`sync`. Changes can be subscribed to, so the watcher need not poll. Tidal goes through the
same door: the plugin registers `tidal://` URLs, so a Tidal track is
`playlist play tidal://<track id>.flac`; whether one URL loads a whole album or playlist, or
clutter queues the tracks itself (it already has the track lists), is to read off the plugin
⚠️. Files are a URL too — Jellyfin's stream URL, or a path under Lyrion's media folder.

**First results (12-13, evening).** Lyrion 9.1.1 runs on umini, `lmojo` (Pi 4, piCorePlayer,
Mojo 2 on USB) plays Tidal and files.

- **Tidal quality: CD only, for now.** A "Max" album played at 44.1 kHz and the settings offer
  nothing above CD. Read off the installed plugin (TIDAL 1.11.1): the hi-res code is there
  ("Hi-Res (FLAC)", `HI_RES_LOSSLESS`), but TIDAL delivers hi-res only as MPEG-DASH and the
  plugin offers it only when the *server* can play DASH (`Slim::Player::Protocols::DASH`).
  That support was merged into Lyrion's 9.2 development branch on 2026-12-01 (slimserver pull
  request 1743); 9.1.1 does not have it. Its author tested a 24/48 album; the top rate, synced
  players and the Transporter are untested there. So hi-res Tidal needs Lyrion 9.2 — a
  released one later, or the development branch built from the dotfiles now.
- **Addresses clutter can use — read from the plugin, answered:** one address loads a whole
  album or playlist: `tidal://album:<id>`, `tidal://playlist:<uuid>` (also `artist:`, `mix:`),
  a track is `tidal://<id>.flc`; the plain `https://tidal.com/album/<id>` links work too. So
  ▶ is `playlist play tidal://album:<id>`, and item 7's playlists need no track queueing.
- **Tidal hi-res works on Lyrion 9.2 (12-13, 19:15).** umini now runs 9.2.0 from the
  development branch (dotfiles overlay `overlays/slimserver.nix`, commit `6b23d65`, pinned to
  public/9.2 at `6d68cd9`). The TIDAL plugin then offers "Hi-Res (FLAC)", and Max albums
  arrive at the Mojo 2 at 96 kHz (green) and 192 kHz (blue). So the Pi 4 + Mojo 2 plays
  Tidal at full quality and every file in the library: nothing the Node does is missing on
  the audio side. Remove the overlay once nixpkgs has a 9.2 release.
- **Files: every rate arrives unchanged** (LATB, read off the Mojo 2's colour): 24/96 green,
  24/192 blue, 24/352.8 purple, DSD64 as DoP white; no clicks, also at 352.8 kHz. Lyrion plays
  DSD natively (no plugin), Squeezelite on lmojo runs with `-D dop`. Media folders on umini:
  `/media/music/Music-Origs` and `/media/music/HiRez` (445 albums, 5,256 songs). Not tried:
  DSD128 (three tracks exist). So USB from the Pi 4 into the Mojo 2 has no ceiling that the
  library reaches; the open quality point is Tidal hi-res alone.
- **Lyrion driver in clutter (12-13, built, uncommitted):** `/api/players` and `?player=` on
  the play and transport routes; a chooser in the top bar picks the player (kept per
  browser). ▶ on an album page then plays its Tidal album or its files on a Lyrion player,
  with the same four modes as on the Node. Tested against lmojo on a test port. Details in
  `CLAUDE.md`. Still to come from item 1: the watcher, queue and now-playing for either kind.
- **Getting there took three fixes**, all recorded in the daily log of 12-13: leftover state
  from a 2023 install; a dotfiles overlay that pinned the package to 8.3.0; and Lyrion issue
  1730 — with SQLite 3.53.2 or later the Full Text Search plugin makes Lyrion wipe its library
  after each scan. That plugin is **disabled** on umini as the workaround; leave it off.

## Not proposed

- **Audio engine:** DSP, signal path, volume levelling, multi-room grouping, radio. Nothing
  replaces these when Roon goes (BluOS has a little of it); clutter sends an album to a player
  and watches.
- **A track library:** tracks appear inside albums and playlists only.
- **♥ toggle, per-track plays and picks:** decided against (11-22), or no use for the journal.
- **Lyrics, concerts, live radio.**

## Small things seen on the way

- `tok.json` has no backup, and the play log's safety is syncthing alone; Roon backs its
  database up on a schedule. A nightly copy of `~/Sync/clutter` and `tok.json` to umini's
  snapshotted dataset would close that.
- The comparison says nothing new about the album layer: slice 13 (the album as the row) stays
  the next structural step and items 3, 4 and 6 are simpler after it.

## Questions for LATB

1. ~~Beside Roon, or instead of it?~~ Answered 12-12: Roon ends this month. Instead: **what
   brought you back to Roon last time?** That is the feature most worth having by January.
   And: which players other than the Node did Roon drive, and was any DSP/EQ or grouping in
   use?
2. Is item 2 (noticed plays) wanted, given the 11-21 decision that playing never logs? It stays
   a confirmation, never automatic.
3. Artist page: are performers in classical credits the main use, or the pop/jazz discography?
   It decides whether the artist key or the credits links come first.
4. Playlists: read-only as proposed, or is making playlists in clutter the point of the 11-22
   idea?
5. ~~Which three first?~~ Answered 12-12: playlists with plays, Now Playing screen, more
   players; all long-term.
7. ~~Playlist plays~~ Answered 12-12: not counted for the albums; no per-track detail.
8. ~~Which DAC~~ Answered 12-12 (Mojo 2 or DragonFly over USB). Still open: which app plays
   on the iPad today, and other players to plan for.
6. Does Roon hold anything not in Tidal or clutter — its own playlists, tags, bookmarks?
9. ~~The two Pis~~ Answered 12-13: Pi 2 or 3, HiFiBerry Digi, next to the Mojo 2, Tidal
   wanted, no Volumio, the Node to go eventually. Still open: is 16/44.1 from Tidal enough on
   the Pi if hi-res proves unreliable, and where does the Katana Pi go?
