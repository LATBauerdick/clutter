# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

**The docs moved (2026-12-22, LATB):** every `docs/…` named below is in `~/aiws/clutter/docs/` (synced between machines, no longer in this repository).

## Project Overview

Clutter is a music library management web application with a Haskell backend and PureScript frontend. It integrates with multiple music services (Tidal, Apple Music, Discogs) to provide a unified interface for managing and browsing music collections.

## Build and Development Commands

### Backend (Haskell)

The backend uses Cabal with hpack for package management and is configured for Nix:

```bash
# Build the project
cabal build

# Run the executable (default port 8080; serves from cache/ and refreshes it itself)
cabal run clutter

# Custom port; -o offline: no refresh at start, no timer (development). -c is accepted and ignored
cabal run clutter -- -o 8081
```

Static assets (`index.js`, `style.css`, `bootstrap.min.css`, `icons/`) are served from
`static/`, resolved **relative to the working directory** and absent from the installed
Nix package — so the server must be started from the source directory, or
`CLUTTER_STATIC` must point at a `static/` directory. It logs the resolved path to
stderr at startup and warns there if `index.js` is missing. Note that `tok.json` and
`cache/` are working-directory-relative too, so the source directory is still the only
place the server starts cleanly.

```bash

# Development with auto-reload
ghcid --command="cabal repl app/Main.hs"

# Enter Nix development shell
nix develop
```

### Frontend (PureScript)

Located in the `frontend/` directory:

```bash
cd frontend

# Install dependencies (runs spago install)
npm install

# Build frontend
npm run build

# Build and serve with hot reload
npm run serve

# Bundle for production (outputs to frontend/index.js, which static/index.js symlinks to)
npm run bundle

# Run tests
npm run test

# Clean build artifacts
npm run clean
```

## Architecture

### Backend Structure

The backend is built using the Servant framework with a ReaderT-based application monad:

- **AppM**: `type AppM = ReaderT Env Handler` - The main application monad providing access to shared state
- **Env**: Mutable references (IORef) for albums, lists, locations, tags, and provider configurations
- **EnvR**: Immutable snapshot of Env for safe reading

Key modules:

- `App.hs`: Defines the Servant API and server implementation. The ClutterAPI combines multiple API types (HTML rendering, JSON APIs for frontend, provider integrations)
- `Types.hs`: Core data types including Album, Release, Env, AppM, SortOrder, MenuParams
- `Provider.hs`: Abstraction layer for reading from different music services
- `Env.hs`: Environment initialization and update operations (envInit, envUpdateAlbum; the snapshot reloads after a refresh)
- `FromDiscogs.hs`, `FromTidal.hs`, `FromAMusic.hs`: Service-specific API integrations
- `Render*.hs`: Lucid-based HTML rendering for different views

### Provider Integration Pattern

Providers (Discogs, Tidal, Apple Music) can operate in two modes:
1. **Session mode**: Direct API calls to the service
2. **File/Cache mode**: Read from cached JSON files in `cache/` directory

All provider data is normalized to the `Release` type, then converted to `Album` for display.

Authentication tokens are read from `tok.json` (git-ignored; `tok.dat` is obsolete). Keys: `amt aky tok usr jky tid tsi tcc tdt` — Discogs token `tok`, user `usr` (= `LATB`), Tidal fields last. **Never print, echo or `cat` it** (`update-json` echoes tokens — redirect its output to a file); read values inside a script.

### Frontend Structure

PureScript application using Halogen or similar framework:

- `Main.purs`: Application entry point
- `Types.purs`: Frontend type definitions mirroring backend JSON responses
- `Render.purs`: UI rendering logic
- `AlbumComponent.purs`: Component for album display
- `GetStuff.purs`: HTTP client for backend API calls

Frontend communicates with backend through JSON APIs under `/api/` routes.

### API Endpoints

Album ids are typed (since 2026-11-01): `D6715388` Discogs, `T283130328` Tidal, `A…` Apple Music, `J…` Jellyfin (`Types.AlbumKey`). A bare number means a Discogs release. A Jellyfin key is `J` + the item id, 32 hex digits (`J Text`, since 2026-11-25).

**File albums (Jellyfin), since 2026-11-25** — plan, model and status in `docs/jellyfin-plan.md`; read it before touching this. `scripts/update-jellyfin-albums.py` fills `~/Sync/clutter/jellyfin-albums.json` (`CLUTTER_JELLYFIN_ALBUMS`) from Jellyfin's API (key `jky` in `tok.json`; the store remembers the URLs, `CLUTTER_JELLYFIN` overrides the browser one); `src/Jellyfin.hs` reads it at start. Each album: `J` key, format `Jellyfin`, tags `provider.jellyfin` + `storage.<name>` (storage location, from `~/Sync/clutter/storage-map.json`, folder prefix → name). Lists `Server` and `Server <storage>` (sidebar "On the server"). `MenuParams.mjellyfin` gives the frontend Jellyfin's address. **Portability rule (LATB):** no host names or installation paths in code — configuration or stores.

**Album layer, since slice 2 (2026-11-26; read `docs/album-layer-plan.md` first):** an album is a set of versions (`D`, `T`, `A`, `Q`, `J`) named by a `C` id in `collection.jsonl` (`version`/`split`/`merge`/`alias` lines, `src/AlbumLayer.hs`); link/unlink lines are no longer read once the log has its `format` line (the server warns at start if it has none, and refuses links). The server keeps the albums as read (`Env.baseR`) and derives the rest in `Env.rebuild` after every change (`Collection.buildLayer`, `attachAlbums`, …). In every list but a shelf an album shows once, as its lead version's row; a shelf list keeps records and filters on `shelfTagsR`. Keep marks are the album's; plays count for the album. `/api/albumstream` and `/api/albumlink` write `version`/`split` lines. Check: `test/album-layer-compare.py` (two servers, list by list).

**Collection and keep mark, since 2026-11-25** (`src/Collection.hs`, `docs/jellyfin-plan.md` › Membership): an album is in the collection if it is marked keep, or is not marked and is a record on a shelf (a Discogs release, unless the log reads it as another through an alias; the stand-in folders Streaming and Files and `CLUTTER_STANDIN_FOLDERS` are gone since 2026-11-27) or has a play. Marks live in clutter's own append-only log `~/Sync/clutter/collection.jsonl` (`CLUTTER_COLLECTION`), written by `/api/albumkeep/:id?value=yes|no|unset`. Tags `collection.in|inbox|out`, `keep.yes|no` (`attachCollection`, in `Env.withPlays` — after `attachPlays`, it needs the `played.*` tags). Lists `Collection` and `Inbox` are computed from the tags (`Provider.memberList`); `All` is everything minus stand-ins. clutter-owned data = append-only `.jsonl`; fetched data = rebuildable JSON snapshots.

**Review of the unsure matches, since 2026-11-25** (`docs/jellyfin-plan.md` › Slice 10): sidebar On the server › Unsure matches. `/api/reviewq` lists the file albums of `~/Sync/clutter/link-candidates.tsv` (`CLUTTER_INVENTORY`; with the stores since 2026-11-28, `jellyfin-inventory.py` copies it there from `cache/jellyfin-inventory/`) that were not linked for sure and that the log has not decided, each with up to five candidate albums; Link = `/api/albumlink`, "None of these" = `/api/albumskip/J…`, which appends `{"op":"skip","version":"J…"}` to the collection log.

**Moved folders, since 2026-11-26** (`docs/jellyfin-plan.md` › Slice 16): Jellyfin gives a moved folder a new id; a full run of `update-jellyfin-albums.py` finds the albums clutter refers to again (title + artist, else folder name + playing time; exactly one fit) and appends `{"op":"moved","from":"J…","to":"J…"}` to the collection log. Every reader of J ids follows these lines (`Collection.followMove`, `collection_log.follow`); nothing is rewritten.

**Not the same album, since 2026-11-26:** × beside a "Same album as…" suggestion appends `{"op":"notsame","version":<this album>,"key":<suggestion>}` (since slice 13d each side is named like the other marks, `Layer.lyMark`: the `C…` id, or the key of a one-version album) to the collection log (`/api/albumnotsame/:id?cand=…[&op=undo]`); `/api/albumxq` leaves those out of `xcandidates` and lists them in `xnotsame`, where ↺ brings one back (`"undo":true`). It is said of two albums, so it shows on both pages and holds whichever version leads (`AlbumLayer.alNotSame`, `Layer.lyNotSame`; `notsame_of` in `scripts/collection_log.py`).

**Bulk Keep, since 2026-11-25** (`docs/jellyfin-plan.md` › Slice 11): "Select" in a list's toolbar, then Keep / Not for me / Take mark off for the selection. `POST /api/albumskeep?value=yes|no|unset` with the album keys as a JSON array in the body (the only POST endpoint; `GetStuff.postStrings`); one log line per changed mark, one tag recomputation (`Env.envSetMarks`).

**HTML Endpoints** (for direct browser access):
- `/album/:id` - Single album view
- `/albums/:list?sortBy=&sortOrder=&focus=` - Album list view with filtering
- `/app` - Main application view

**JSON Endpoints** (for frontend):
- `/api/albumq/:id` - Get album data: as clutter holds it, no Discogs call (since slice 18, 2026-11-26)
- `/api/albumrefresh/:id` - after the page is drawn: asks Discogs whether a release changed; the album if it did (taken in with the old full update), else none (`docs/jellyfin-plan.md` › Slice 18)
- **No "the Tidal album" of an album (slice 13d, 2026-12-25):** `albumTidal`, `albumAMusic`, `albumQobuz`, `albumJellyfin` and `albumFiles` are gone from `Album` and its JSON; which versions an album has is asked of the layer (`allVersionsOf`, `versionsOfKey`). `albumLookup` is what is left: the Apple Music album the Tidal store's lookup names. `AlbumFacts` are a version's own only (`Details.factsFor`); a length standing in for a missing one, for the page and the `length.*` tags, is `Details.standInLength`. The strips (`src/Related.hs`) show albums by their `C…` id with the lead's face; "Other versions" (same Discogs master) is gone, those albums are among the others by the artist.
- **The album page shows an album on one of its versions (slice 13b, 2026-12-24; `~/aiws/clutter/docs/slice-13-plan.md`).** Any key of an album (its `C…` id, any version's key, a removed edition's) gives the whole album: `/api/albumq/<key>` → `album` = the row (the lead), `aid` = the version the page opens on; `/api/albumxq/<key>` → `xvers`, every version with its own facts (`VersionJ` in `App.hs`, `VersionX` in `Types.purs`), plus `xname`, `xyear`, `xstyles`, `xartists`, `xrelated`, `xcandidates`, `xnotsame`, `xrefs`. The fields `xfacts`, `xversions`, `xvinfo`, `xfiles`, `xfavs`, `xgone`, `xmembers`, `xof` … named in older entries below are gone. `State.version` is always a version's key (never `""` with an album there, never `"tidal"`); cover, facts, tracks, ▶, ♪, heart and "No longer on Tidal" follow it, title and artist stay the album's. A version's key opens the album on that version, a `C` id by the start rule; a reload keeps the version. Of Tidal editions of equal quality ▶ takes a favourite (LATB 12-24). A length that stands in for a missing one has `veSecsFrom` ("83 min on Tidal"). The review is the album's (`Tracks.albumReview`: the best one cached among its versions). `/api/albumtq` has no `source` any more. A play line names the version played and no other id (`Listened.playEvent`).
- `/api/albumxq/:id` - the album page's details (fields: see the entry above) (`docs/album-page-plan.md`, phase 1): `xfacts` (length, tracks, quality, label, full date, kind, explicit, styles — `src/Details.hs`, read from `cache/draw*.json` and the Tidal album store at start); a record's or file album's length and track count are its own, its linked Tidal album's only where it has none (2026-12-24; `album-lengths.json` keeps the two apart: `secs`/`tracks` from Discogs, `tidal` beside them) and `xrelated` (other versions, more by the artists, similar albums — `src/Related.hs`). The frontend asks for it after `albumq`, so `Album` stays small in lists
- **Album page with tabs (2026-12-22, frontend only; mockup `docs/album-page-mockup-2.html`):** header with "▶ Play on <player>" + ▾ (the four modes), round buttons (collection mark with its menu, ♪ Album Played, ⋯), genre chips followed by the curated tags and "+ tag"; three facts (Length, Plays, Rating); tabs Tracks · Credits · Versions · Plays (`State.tab`, `ShowTab`). Versions = one row per version with its own links and controls (use cover, + Tidal, ×) and "Add a version" (what was "Same album as…" and "Link a stream"); a click on a row's cover or name is `ShowVersion`, and the large cover follows it. A record on show has no ▶: one small button per version that plays (Tidal, each file album) instead. **Step 2 (12-22, needs the server):** `/api/albumxq` gives `xvinfo` — cover, tracks, seconds, quality and date added of each other version clutter holds — for the rows; the artist and similar strips show an album once (`onceRel` in `App.hs`); the header date is the earliest version's year ("1973 · this edition 2014"). **Several editions of one stream service:** on a stream album's page `/api/albumstream` adds another edition of the same service as one more version. A `T…` row is picked like any version (`ShowVersion "T<id>"`: `albumq` takes an edition clutter does not hold into the store, then its tracks; ▶ plays it), and `Quality.bestVersion` counts held Tidal editions, so the page starts on the better one.
- **Removing an edition, favourites from the page (2026-12-22):** × on a Tidal row that clutter holds opens two choices. "Remove this edition" = `/api/albumdrop/T…` (the store's `dropped`): the edition leaves clutter but stays the album's version in the log, so its plays stay with the album (`Collection.buildLayer`: a play counts for an album clutter shows); `/api/albumxq` leaves a dropped edition that is not held out of `xversions` and `xmembers` (`tidalDropped`, read again when the store file changes). "Not this album" is the old split: an album of its own, its plays with it. A Tidal row shows "♥ Tidal" for a favourite — a click is `/api/tidaladd/:id?op=remove` (`scripts/tidal-favourite.py --remove`, a DELETE on the favourites; also how to drop a favourite that is gone from Tidal) — and "+ Tidal" otherwise; `xvinfo` carries `viFav`/`viGone` from the albums as read (`baseR`), because an album's rows lend their tags to its versions. A Tidal album that is linked is taken into the store at once (`takeTidal`). The DELETE works (LATB used it live, 12-22). It is not asked first (LATB 12-23). The heart is also after the rating stars (`shownHeart` in `Render.purs`), for the Tidal edition on show, on a record's page the one ▶ plays; a click keeps the version on show. "Gone from Tidal" is judged per edition too (`xgone`, `Quality.tidalGone`), not by the album's combined tags: one gone edition had marked a good one as gone (Fillmore East, 12-23). Later the same evening: the pill became a heart (♥ favourite, ♡ not), each edition by its own state (`xfavs`, from `baseR` — the page first read the album's combined tags, so one edition's heart followed the other's), and a row's rarely used controls moved into one ⋯ menu: Use as album cover, Remove this edition, Not this album.
- **Names lead into Tidal (2026-12-22):** the artists in the album page's header and every name in Credits are links (`person` in `Render.purs`): `tidal://artist/<id>` where clutter knows Tidal's id, else a search in the web player (dotted underline). Ids come from `xfacts.afArtists` (the album's Tidal album in the store, `Details.hs`; also for a record with a linked Tidal album that the store holds), the `ta:` artist keys, and `crIds` on credits Tidal gave (`Tracks.hs`; a credits cache written before has none until ⋯ › Fetch tracks and review again). The way back is `/app?open=<Tidal link>` (a clipboard Shortcut on the Mac). Not checked: a search deep link for the Tidal app.
- `/api/albumtq/:id[?refresh=1][&source=tidal|files]` - tracks, credits and review (phase 2, `src/Tracks.hs`): fetched on demand and cached per album in `~/Sync/clutter/album-details/<key>.json` (`CLUTTER_ALBUM_DETAILS`); `refresh` refetches. A Discogs release shows the Discogs tracklist (review from its linked Tidal album); `source=tidal` gives its Tidal version (`<key>-tidal.json`); a Tidal album shows Tidal's. A file album shows its tracks from Jellyfin, with the files' quality (`atQuality`, "FLAC 24/96", "DSD64"), no credits; `source=files` gives an album's linked files (`<key>-files.json`) — `docs/jellyfin-plan.md` › Slice 17. Jellyfin is slow here (~50 ms a track). Reads `tok.json` at fetch time and runs `./tidalauth` once on a Tidal 401, so it works past the 4 h token life. Where Tidal has no review, the review slot gets the lead of the Wikipedia article (phase 3, 2026-11-23): the album's page, else the first linked artist's who is not a composer in the credits — performer before composer — (`atReviewSource = "Wikipedia"`, `atReviewUrl`, `atReviewAbout`); asked once per cache file (`atAboutChecked`) and again on `refresh`
- **Files' quality ahead of time** (album-layer slice 9, 2026-11-27): `~/Sync/clutter/file-quality.json` (`CLUTTER_FILE_QUALITY`), Jellyfin id → "FLAC 24/96" (`""` = Jellyfin gave none). Filled by `App.fillFileQuality` 20 s after start and after each server update, for every file album that shares an album with another version and has no quality yet (in neither the tracks cache nor this store): Jellyfin's tracks alone, one album every ~0.2 s, no review, no Wikipedia, nothing in the tracks cache; stops after ten failures in a row. `/api/albumxq` gives `fvQuality` / `fvNode` per file version and `xquality` for a file album; the frontend (`Quality.purs`) starts an album page opened from an album list on the playable version of the best quality (tie → Tidal).
- `/api/albumupdate/:aid` - "Update this album" (album-layer slice 10, ⋯ menu on an album page): each version asked again at its source — file albums via `update-jellyfin-albums.py --album J…` (entry, cover) and their files' quality, held Tidal albums via `update-tidal-albums.py --album T…` (record, quality, gone/back), records via the Discogs check (`envRefreshAlbumE`), Apple Music a stub (`updateAppleVersions`, until an Apple store exists) — then the stores taken in again; answers `RowJ` with per-version notes. Store-writing scripts run one at a time (`withStoreLock`); `file-quality.json` writes merge under their own lock.
- `/api/albumsq/:list?sortBy=&sortOrder=&focus=` - Get filtered album list
- `/api/paramsq/all` - Get menu parameters (sorts, lists, locations)
- `/api/req?event=` - Trigger backend actions, each a refresh of its source through `src/Refresh.hs` (one at a time; a second request for a source already running gets "Already updating from …"): `update` ("Update from Discogs": `./update-json --discogs`, then `Env.envDiscogsReload` — the whole collection, folders, lists, wants; a release no longer in the collection leaves; new ones get `--links`; about 80 s; since 2026-11-28, before that it only re-read `cache/`), `jellyfin` / `jellyfinfull`, and `tidal` ("Update from Tidal" in the ⋯ menu, 2026-11-22): runs `./update-json --tidal` (token refresh, favourites, **Tidal's "Save for later" list**, Apple lookup, Wikidata) and takes the album store in again with `Env.envTidalReload` — new Tidal albums without a restart; the Wikidata links and album facts are re-read too. Albums on the Save for later list are in the store as `later: {since, until}` (read from `openapi.tidal.com/v2/userCollectionSaveForLaters/me` with the `tdt` token) and carry the tag `tidal.later`. The script also stamps `gone` (since when an album is known to be off Tidal: Tidal keeps a vanished favourite, flagged `streamReady: false`, and its album page answers 404; 201 of 2,807 on 2026-11-22) → tag `tidal.gone`, also on a Discogs release whose Tidal album is gone; the page shows "No longer on Tidal" instead of the play buttons
- `/api/albumdrop/:id` - "Remove from clutter" on a stream album's page (T keys only): runs `scripts/update-tidal-albums.py --drop <id>` (store entry gets `dropped`), then `envTidalReload`; the server leaves dropped albums out, their plays stay in the log. `--undrop <id>` takes one back; saving or favouriting it again on Tidal after the drop does too (at the next update)
- **From the Tidal app into clutter (2026-12-23):** the queue is the Inbox, fed by Tidal's own "Save for later": `Refresh.laterLoop` runs `scripts/update-tidal-albums.py --later-changed` every 2 minutes (one question to Tidal; not with `-o`) and does the Tidal refresh only when the list is another than the store's. Not readable (the 4 h token): the refresh, which renews the token; not readable again, or a failed refresh: an hour's rest. An album saved again after it had left the list gets the new date, so it is at the Inbox's top. An album already in the collection does not show in the Inbox. Opening an album: `mac/open-in-clutter.js` (built on the Mac with `mac/build.sh`: pull `~/clutter` there first), a Dock app that takes the album link on the clipboard (Share › Copy link) and sends it to the open page (next entry). Reading the address off the TIDAL window needs System & App Protection Override; macOS 27.3 refused it although granted (-25211).
- **Colors (LATB, 2026-12-23):** links and highlights are indigo (`#5b5bd6`, `#2a3fb0`; tints `#e9ebfa`, `#dfe6ff`), orange is only the logo's dot (`#ff7000`), what plays the album (`#e8650a`: Play, and the DAC badge "Mojo" when the chosen player has it) and the Mac app's icon. All orange was tried for an afternoon (`7aa34ca`). The Tidal heart (`.av-heart`) is a CSS mask in the text colour, an outline or filled for a favourite, as in the TIDAL app; the page has no dark mode yet, and one would only have to set the colour.
- **Several streams of one service on any album (2026-12-23):** `/api/albumstream/:id?ref=&op=link` adds, it never replaces: before, a second Tidal album on a record's page took the first one off (a split line in the log); on a Tidal album's page that ended on 12-22. A wrong one is taken off with × / ⋯ on its row.
- **Tidal track links (2026-12-23):** `/api/trackalbum/:id` → `ReqJ`, `reqInfo` = the key of the album the track is on (`scripts/update-tidal-albums.py --track-album`, Tidal's public catalogue). Used by the Mac app, the loupe and `?open=` (`resolveLink` in `AlbumComponent.purs`); a link with the album in it (`…/album/1/track/2`) needs no question.
- **Questions (2026-12-23):** `GetStuff.confirmBox` (now an `Aff Boolean`) draws clutter's own `<dialog class="ask">`, not `window.confirm`: browsers add "Don't allow … to prompt you again" to theirs, and once ticked every question is answered no, unseen. First paragraph = the question; Return = OK, Escape, Cancel or a click beside it = no.
- **Quality in the Now Playing bar (2026-12-23):** `npQuality` as the player reports it, e.g. "FLAC 16/44.1", in `.np-qual` (not at phone width; the full view has it). Neither player gives a bitrate for Tidal; Lyrion's own ("921kb/s VBR", tag `r`) is added where it has one ("FLAC 24/96 · 2304 kbps"), and the Node's `quality` of 0 when stopped is left out.
- **New Arrivals (2026-12-23, `Provider.arrivalsList`):** a list in the side bar with what came in during the last 60 days: Tidal albums (favourites, saved for later, opened from the Tidal app) and new Discogs records, newest first by that version's own date (the row may be older, or a file album). An album stays whether or not it is played or in the collection (LATB); only "not for me" or removing it takes it off before. One on Tidal's "Save for later" list stays as long as it is there. What is still to be heard: + Focus, `played.never`. The server's files are left out (a re-index gives thousands a new date). An album new to clutter that is opened by its id or link (not one an album has as a version already, whose details are only fetched then, and not one linked by hand) gets `arrived` (time) in the Tidal store: its date added (before: none, so it sat at the Inbox's end) and the tag `tidal.arrived`. Albums taken in by a file (`--take` without `--found-only`) get none.
- **A word to an open page (2026-12-23, `src/Signal.hs`, `listenSignal` in `GetStuff.js`):** every page keeps `/api/signal?page=&idle=&had=&lists=` waiting (at most 25 s). `/api/show/:aid` → `ReqJ` shows an album on one page: on the machine that asks (same address: tailnet addresses, no proxy in front), the one used last; the page's next request (`had`) confirms it, else the next page is tried after 2.5 s, and `reqResult` 0 says that none is open. `ShowSent` asks for the album first, so an unknown one leaves the view as it is. `sgLists` changes after every Tidal refresh: a page showing the Inbox reads it again in place (`ListsChanged`; scroll and selection stay). The Mac app then brings the browser with the page to the front (the app that `lsof` says is connected to clutter's port; not Safari, whose connections belong to a system process). If no page is open it opens `/app?open=` as an ordinary link: LATB's default browser is Finicky, which has a rule that sends clutter to Zen (dotfiles `users/user/finicky/finicky.js`). The app's only setting is clutter's address.
- `/api/tidaladd/:tidalId` - Add a Tidal album to the Tidal collection (favourites): `scripts/tidal-favourite.py` POSTs to `v1/users/<tid>/favorites/albums` with the `tok.json` token (scope `w_usr`; one `./tidalauth` refresh on a 401), then the same `update-json --tidal` + store reload as "Update from Tidal"; returns `ReqJ`. The album page's Tidal row shows a "+ Tidal" button for an album on Tidal that is not in the collection (also saved-for-later or removed ones), instead of "not in the collection" (2026-11-27).
- `/api/nodeplay/:tidalId?mode=replace|now|next|last` - Play a Tidal album on the Bluesound Node via BluOS `/Add` (port 11000); returns `ReqJ` (`reqResult` 1 ok / 0 failed, `reqInfo` the message). Node address from `CLUTTER_BLUOS` (`clutter.env`; unset = no Node, since 2026-12-20 — it was a default `http://lblue.local:11000` in the code). The album view's "▶ Node" button uses it (mode `replace`). It does not log a play — "Album Played" stays separate. ⚠️ macOS **Local Network privacy**: the server process needs LAN access, granted per launching app (Rex Server, Ghostty, …). Without it every LAN connect fails with `No route to host` (errno 65) even though Apple's `curl` reaches the Node — a server started from the Claude app hits exactly that (2026-11-21). API notes: `~/Notes/Claude/2026-11-21-bluos-api-for-clutter.md`.
- `/api/nodectl/:cmd` (`toggle|pause|play|stop|skip`) - Node transport via BluOS `/Pause?toggle=1`, `/Pause`, `/Play`, `/Stop`, `/Skip` (next track, 2026-11-26); `reqInfo` is the player's new `<state>` ("next track" for skip). Used by the top menu's "⏯", "⏭" and "⏹" buttons (last answer in their tooltip). Note: the Node ignores `where=nextAlbum` — "next" and "now" from the album page go in after the current *song*.
- **Now Playing (2026-12-22)** - `/api/nowplaying?player=<id>[&since=<npSeq>]` → `NowJ`: state (`play|pause|stop|off`), track, position, quality, cover, `npKey` (the version that plays, as an album key) and the first 500 queue entries; with `since` it waits up to 25 s for something newer. One watcher thread per player (`watchPlayer` in `App.hs`), started by the first page that asks and ended 90 s after the last: the Node by long poll on `/Status` (etag), a Lyrion player every second; the queue is fetched again only when it changes. Reading the answers is pure, in `src/NowPlaying.hs`; so is finding the album (`albumOfNow`): the Node's Tidal `albumid`; Lyrion gives no album id, so its picture's Tidal id against `albumCover`; files by folder, compared from the end because every player mounts the share elsewhere; else title + artist. `/api/nowart?player=` serves the player's own picture where clutter has no cover. `nodectl` also takes `back`, `jump&to=<entry>`, `seek&to=<seconds>`. Frontend `RenderPlayer.purs`: a bar at the bottom of every page and a view filling the window; the position moves in `GetStuff.setProgress` without a redraw; a hidden tab does not ask (each waiting page holds one of the browser's few connections). The transport buttons left the top bar (still there while the bar is not), and what opens Now Playing (the bar's cover and title, the player's name, "<player>: playing") goes through `nowLink`: a player with `plWeb` opens its own page, Lyrion's Material, in a new tab (LATB prefers it, 12-22), where the bar's ≡ opens clutter's view; the Node opens clutter's view.
- **Players of a second kind: Lyrion Music Server (2026-12-13)** - `/api/players` lists every player ▶ can use: the Node (`node`, where it answers) and the connected players of the Lyrion server (`lms:<mac>`, e.g. `lmojo` = a Pi 4 with Squeezelite). `nodeplay`, `nodeplayfiles`, `nodectl` and `albumxq` take `?player=<id>`; absent, empty or `node` is the Node as before. A Lyrion player is steered through the server's JSON-RPC (`POST /jsonrpc.js`, `slim.request`; helpers `lmsRequest`, `lmsPlay`, `lmsCtl` in `App.hs`): a Tidal album is `playlist play tidal://album:<id>` (its TIDAL plugin loads the tracks), files are the album's Jellyfin folder (`lmsFolder`: Lyrion and Jellyfin both run on umini and see the same `/media/music/…` paths; the folder need not be in Lyrion's library). Modes: replace = `play`, now = `insert` then `playlist index +1`, next = `insert`, last = `add`. Server address `CLUTTER_LMS` (`clutter.env`; unset or empty = no Lyrion, since 2026-12-20 — it was a default `http://umini.local:9000` in the code). The frontend keeps the chosen player per browser (`clutter.player`) and shows a chooser in the top bar where there is more than one. Each Lyrion player carries `plWeb` (`<server>/material/?player=<mac>&page=now-playing&action=expandNowPlaying/true` — `page=` opens Now Playing in Material's narrow layout, the action expands it in the wide one; checked against Material 6.5.2), behind the chosen player's name in the top bar since 12-19 (the ▾ beside it is the chooser: a native select, invisible, over the arrow; the Node has no `plWeb`, so its name is plain text; until 12-19 the link was under Open in) and, since 12-16, behind the "<player>: playing" message next to the ▶ buttons. For the Node that message opens the album in the BluOS app (12-17): `sovi:/album?service=Tidal&albumid=<id>`, for files `service=LocalMusic&album=<title>&artist=<artist>` (must match the player's tags exactly; 93 % of the file albums do). One slash: the player (`/ui/resolveSoviURL`, header `x-sovi-ui-schema-version`) refuses `sovi://album`. The app has no link to its Now Playing; `sovi://player` only brings it to the front — a stand-in until clutter has its own Now Playing (12-13). Tested 12-13 on port 8086 against lmojo (files, Tidal, all modes, transport). Not built: volume, sync. Background: `docs/roon-comparison-proposal.md` › item 11.
- **A DAC with several sources (2026-12-20)** - `/api/dac?player=<id>[&take=1]` → `ReqJ`, `reqInfo` = the name of the source that has the DAC; `take=1` gives it to this player. Built for the Chord Mojo 2, which prefers USB while it has 5 V (USB > coax > optical): lmojo (Pi 4) on USB, lblue (the Node, which also carries the CD transport on its own input) on the other. The USB source has the DAC while its USB power is on; giving the DAC away or back pauses the source that had it (it would play on unheard — the Node also feeds the sub), switches the power over ssh (sysfs port `disable` files of a Pi 4, `usbPortFiles` in `App.hs`; all ports, the supply is ganged) and waits 1.5 s. Tested by hand on lmojo 12-20; Squeezelite plays on when the power is back. Config `CLUTTER_DAC="<name>: <USB player>=usb@<ssh host>, <other player>, …"` by player names (e.g. `Mojo: lmojo=usb@tc@lmojo.local, lblue`; key login, remote password-less sudo as piCorePlayer's `tc`); unset = no DAC. `/api/players` gives each source `plDac` (the DAC's name). ▶ (`nodeplay`, `nodeplayfiles`) and ⏯/play (`nodectl`) on a source give it the DAC first (`dacEnsure`). The top bar shows a "Mojo" badge beside the chosen player's name: filled = this player has it; grey = another source has it, a click gives it to this one; amber "Mojo?" = not known (tooltip has the error). Replaced the first cut (12-20), a ⏻ USB-power toggle with `/api/usbpower` and `CLUTTER_USB_SWITCH`. Decision note: `~/Notes/Claude/2026-12-20-mojo-inputs-streamer-choice.md`.
- **The loupe (search box) takes stream links (2026-12-19):** Enter on a pasted Tidal, Apple Music or Qobuz link opens it as `T…`, `A…`, `Q…` (`streamLinkId` in `AlbumComponent.purs`, the same links as `Collection.parseStreamRef`); `Q…` ids count as ids now. An unknown Tidal album is fetched by `albumq` as for a typed `T` id; Apple and Qobuz open only where clutter holds them or the log has them as a version.
- `/api/nodeinfo` - the player's name from BluOS `/SyncStatus` (`name="lblue"`) in `reqInfo`. The frontend loads it once on start (`LoadNodeName`, the component's `initialize`) and labels the Node buttons with it; "Node" until then or if the player is unreachable.

**Provider Update Endpoints**:

### Album Organization

Albums are organized by:
1. **Folders**: TagFolder enum (TDiscogs, TTidal, TAMusic, TAll)
2. **Lists**: Named collections from Discogs (e.g., "Box 1", "Cube 3", "Shelf 2")
3. **Tags**: Arbitrary text tags, referenced with `#tag` syntax
4. **Location**: Physical location info for albums with `pLocList` predicate (Box, Cube, Shelf, Incoming, Lost&Found)

Special list handling:
- Tidal and Apple Music albums that also exist in Discogs show the Discogs ID
- The "All" list includes everything except the stream albums another album stands for (`Provider.standIns`, 2026-11-23): a Tidal album named in a Discogs release's Location field, an Apple album named by a Discogs release or a Tidal album. A tag used as a list (`#tag`) leaves them out too. Plays, and so the `played.*` tags, sit on the standing album — the twin always reads `played.never`, which is why it must never be listed next to it
- The "Discogs" list excludes Tidal/Apple Music-only albums

### Sorting and Filtering

**Length tags (2026-11-23):** every album carries `length.<30min`, `<40min`, `<50min`, `<60min`, `<70min` (cumulative: a 25-minute album has all five), `length.>70min`, or `length.unknown` (`Details.attachLength`, applied wherever the play tags are). "50 minutes and more" is the focus *without* `length.<50min`. A stream's length comes from the Tidal album store; a record's is its own: the page's details cache, else `~/Sync/clutter/album-lengths.json` (`CLUTTER_ALBUM_LENGTHS`), which `scripts/update-lengths.py` fills from Discogs' track durations (`"secs": null` where Discogs has none, not asked again; `--recheck` does); only then its Tidal album's, if the track counts do not differ, then its files'. The collection query itself carries no tracklist. `update-json` runs the script for new releases; the server reads the store at start and on Update from Tidal. Last fallback: the summed tracks in the page's details cache. After the first fill (2026-11-23): 1,560 of 2,033 releases and 903 of 1,310 vinyl have a length; 473 have none on Discogs. No toolbar control: the tags are in the tag picker (LATB).

Sorting is implemented through `getSort` function in Env, which returns different sort functions based on sort name.
Filtering uses focus items (tags prefixed with `#`), with negation support using `-#tag` syntax. The focus stays on from list to list and over a reload; the toolbar with the focus chips is orange then, with a "Show all" button (`RenderTopMenu.renderTools`, `.tools-focus`, LATB 2026-12-23), except on My tags and saved focuses, which are not orange.

### Settings: `clutter.env` (2026-12-20)

Every setting is a `CLUTTER_*` environment variable, read with `lookupEnv` where it is used. At start (`app/Main.hs` → `src/Config.hs`) the server reads `clutter.env` from the working directory (git-ignored, next to `tok.json`) and sets each `NAME=value` that the environment does not already have — the shell wins. Only `CLUTTER_*` names; values taken as written (one pair of quotes stripped; no `~`, `$VAR` or trailing comments). It logs what it took, what the shell overrode and lines it refused, then `players: Node …, Lyrion …, USB switch …`. **`clutter.env.example` lists all 19 settings with their defaults — keep it current when adding one.** Host names live only in `clutter.env` (portability rule): without it the Node and Lyrion are off. A new `src/*.hs` module must also go into `clutter.cabal`'s `exposed-modules` and be `git add`ed (at least `-N`) before `nix build` sees it.

### Integration with External Tools

The app integrates with external tools when albums are played:
1. **Obsidian**: Writes notes to `AlbumsPlayed/` directory as markdown files
2. **Day One**: Uses `dayone` CLI to create journal entries with album cover images

These integrations are triggered via the `/api/albump/:id` endpoint.

**Optional and declared per host (2026-11-28, `App.playedEffects`):** `CLUTTER_PLAYED_NOTES` = the notes folder (unset: `./AlbumsPlayed` if it exists), `CLUTTER_DAYONE` = the Day One journal (unset: `Albums Played` if `dayone` is on `PATH`); `off` or empty turns one off. `CLUTTER_DAYONE_SSH` = the ssh host of the Mac that writes the entry, for a server elsewhere (2026-12-21, `App.dayoneOverSsh`): the journal, cover URL and text go to `scripts/dayone-entry.sh` there on standard input (forced command of a key of its own), which fetches the cover into Day One's container (needs Full Disk Access for remote logins). It runs beside the request and is not retried; a failure is on stderr. The play log is always written. The server says at start which are on (`Album Played also writes: …` on stderr); a failed note or entry is logged, the play stays.

## Project Conventions

- **Prelude**: Uses `relude` instead of standard Prelude (NoImplicitPrelude extension)
- **String types**: Primarily uses `Text` from `Data.Text`
- **Extensions**: OverloadedStrings and NoImplicitPrelude are default extensions
- **Error handling**: Uses Maybe/Either patterns, some areas use `error` for impossible states
- **Servant**: API routes use type-level DSL with `:<|>` combinators
- **HTML rendering**: Uses Lucid library for type-safe HTML generation
- **JSON**: Aeson for JSON serialization with Generic deriving

## Album Played and removed editions (2026-12-24)

- ♪ sends the key of the version on show (`AlbumPlayed` → `/api/albump/<key>`). The server logs it from the album as held, without asking Discogs, and answers without an album if the log could not be written; the page then says so. Nothing is written to Discogs any more (Play Count and Want list are gone; the section below is history).
- **Lists (slice 13c, 2026-12-25):** `/api/albumsq` and `/api/listenedq` give `lrows`, one `{id, open}` per row (`RowL` in `App.hs`, `RowRef` in `Types.purs`). `id` names the row: the album's `C…` id, on a shelf the record's own key (a play of an album clutter does not hold: the key it was logged with). Selecting and bulk Keep go by `albumID`, which finds the right album also from a list drawn before a split. `open` is what a click shows: the same, or in the lists of one kind of version (`versionKind`: Tidal, Server, Server <storage>) the version of that kind (`versionsToOpen`: best quality, a favourite on a tie, one gone from Tidal only if there is no other). Those lists sort (Default, Added) by that version's own date added, the lead's where it has none (a linked-only edition). `albumID` of a row is still its lead's key, whose title and cover the card shows. On the page a `C` id alone starts by the rule, a version's key on that version (`ShowRow`, `showAlbumAt`, `loadDetail`).
- How good a quality is (Hi-Res › lossless › lossy) is decided in one place, `src/Quality.hs`; the page gets it as `veRank`.
- The Tidal list is worked out when asked for (`Provider.tidalList`), so an edition linked or taken off shows at once.
- Two hearts after the rating stars (`shownHeart`, LATB 12-24; replaces the one described above): in front the edition on show's, a click sets it or takes it off; behind it a smaller grey one where another edition is a Tidal favourite, a click opens Versions.
- `Collection.buildLayer` leaves out Tidal editions removed from clutter (`Provider.readTidalDropped`), so cards, lists and pages agree; their plays still count (`lyPlay`). Apple Music albums from the store's lookup are versions too (`Layer.lyApple`, `App.allVersionsOf`), not yet in the log: that comes with slice 13.
- Header date (`headDate` in `Render.purs`, concepts.md 9): the original year (`xyear` = the earliest Discogs master year of the album's records, else the earliest version), then the version on show with its year where it differs. Master years: `scripts/update-master-years.py` → `~/Sync/clutter/master-years.json` (`CLUTTER_MASTER_YEARS`), new ones with `update-json --links`; read with the other facts (start, each refresh).
- Track counts of records and file albums in Versions come from the tracks cache at request time (`Tracks.cachedLength`); the page asks for its details again when a version's tracks arrive for the first time.
- What the code is measured against: `~/aiws/clutter/docs/concepts.md`; the review of 2026-12-24: `~/Notes/Claude/2026-12-24-clutter-concept-review.md`.

## Listened / play tracking — current state and planned change

**Current mechanism (a kludge, to be replaced):** pressing *Album Played* (`/api/albump/:id` → `App.updateAlbumsPlayed`) does five things:
1. writes an Obsidian note `AlbumsPlayed/<YYMMDD>-<artist> – <title>.md`
2. `PUT`s the release onto the Discogs **Want list**
3. prepends `YYYY-MM-DDTHH:MM` to the want's notes
4. increments the Discogs collection custom field **7** ("Plays", wraps at 6)
5. creates a Day One entry in the journal "Albums Played", with the cover staged in the Day One group container

The "Listened" menu shows the pseudo-list `"Want"` (id 7), sorted by those note dates. Earlier years live in the Discogs lists `2020 Listened` … `2025 Listened`, with dates in the item comments. The `albumListenedDates` field and `extractListenedDates` exist but are **disabled** (`listenedDatesMap = M.empty` in `Env.hs`; field commented out in `Types.hs`).

Known defects: Tidal-only albums have a Tidal id in `albumID`, so their plays go to `/wants/<tidal id>` and are lost, or land on an unrelated release. The Want list is read only up to 500 entries. The notes JSON is hand-built and escapes only newlines.

**State on 2026-11-01:** LATB's decisions are recorded in the plan. All 2026 plays so far (86 releases, 119 stamps) were moved from the Want list into the Discogs list `2026 Listened` (1656131), and the Want list was emptied. Phase 2 is implemented, but not yet deployed: once rebuilt, plays go to `~/Sync/clutter/listened/YYYY.jsonl` (`src/Listened.hs`), and the Want list is no longer written (`CLUTTER_DISCOGS_WANTS=1` turns it back on). The running server still writes the Want list until it is restarted. Snapshots are in `cache/listened-import/`.

**State on 2026-11-01, evening (Phases 1–4 built):** plays go to clutter's own log `~/Sync/clutter/listened/YYYY.jsonl` (2,066 events 2019–2026 after the backfill). The menu lists `Listened` and `Listened YYYY` and `GET /api/listenedq/:year` read it, and the plays hover counts it. The Want list is no longer written, and its pseudo-list is gone. The description of the old mechanism above is history.

**Plan:** `docs/listened-plan.md` replaces this with a per-year JSON Lines play log owned by clutter. It covers storage, typed album keys, the write and read paths, backfill from the Discogs lists + Want notes + `AlbumsPlayed` + Day One, the retirement of the Discogs writes, and the open questions for LATB. Read it before touching any play-tracking code.

## Running it (operations)

**Live on `uvm` since 2026-12-22** (NixOS VM on ftop), at `http://uvm:8080/app`, tailnet only. ⚠️ Never start clutter on lmini while uvm's runs: both would write plays, marks and stores. Fallback: `sudo systemctl stop clutter` on uvm, then start lmini's.
- systemd service `clutter`, defined in `~/dotfiles/machines/clutter.nix` (`live = true`); it runs `~/clutter/result/bin/clutter` with the settings in `clutter.env`. New version: `nix build`, then `sudo systemctl restart clutter`. Log: `journalctl -u clutter`.
- Test server on uvm: `HOME=/home/latb/clutter-test` in front **and** its own working directory (with `cache/`, `static/`, `tok.json`), port 8085. With the normal HOME it writes the live data; started in `~/clutter` it reads the live `clutter.env`: ▶ plays in the living room, Album Played writes to Day One.
- Before restarting ftop: `limactl stop uvm` there (macOS otherwise cuts the VM off); uvm starts again at boot.
- The Tidal login is uvm's own; never copy `tidal-session.json` between machines. Day One entries are written by lmini over ssh (`lmini-dayone`).

The rest of this section describes lmini, where clutter ran until 2026-12-22; the refresh and build notes still hold.


- **Start:** since 2026-11-19 LATB runs it as `cd ~/clutter && nix run` in a **Rex block** on lmini (herdr's launchd server is gone). `nix run` rebuilds first if the sources changed. Stop it with `Ctrl-C` in that block. After a reboot, start it again the same way. The Day One cover write needs the "access data from other apps" permission: the Rex server runs under launchd and `Rex Server.app` holds Full Disk Access, so its blocks have it (covers verified 2026-11-19). Started over SSH, curl exits 56 and entries get no art. The older way, `abduco -n clutter ./result/bin/clutter` from a local Ghostty window, still works.
- **Tidal token:** no separate step any more. `./update-json` runs `./tidalauth` first, and the server always serves from the snapshots (the old session mode and `/provider/*` were removed 2026-11-28), reading Tidal favourites from `cache/traw.json`. `tidalauth` is plain Python since 2026-10-31: it refreshes silently from `tidal-session.json` (git-ignored, mode 600), and `--login` forces a new device link. Run it by hand only before live Tidal calls from the server (`/provider/tidal`). Tidal access tokens live **4 h** (`expires_in: 14400`), and the server reads `tok.json` only at startup, so those calls die 4 h after launch. Making it re-read or refresh the token is an open thread (`Env.hs`).
- **Refresh data (self-refreshing cache, since 2026-11-28, `src/Refresh.hs`):** the server starts from `cache/` and the stores at once and refreshes each source itself in the background — Discogs every 24 h, Tidal every 6 h, Jellyfin's quick update every 24 h — checked a minute after start and then every 15 min, by the age of `cache/.refreshed-<Source>` (before the first refresh: the snapshot's own mtime). One refresh at a time; a failed one keeps the old snapshot, is logged (`refresh <source> FAILED, the old snapshot stays: <reason>`) and waits 1 h before the timer tries again; the ⋯ menu can always ask at once. Only a source with **no** snapshot at all is fetched before serving. `-o` turns the timer and the start check off. A refresh runs `./update-json --discogs | --tidal | --links` (no argument: all); each source is fetched into `cache/.new-<source>/`, checked with `jq`, and only then moved into `cache/`, so a failed fetch never leaves a half snapshot. ⚠️ no `curl --retry`: with it macOS curl 8 exits 0 on an HTTP 401. Safeguards (after a review, 2026-11-28): the collection pages must hold as many releases as Discogs counts (`pagination.items`); a list that cannot be fetched keeps its previous copy; the server refuses a Discogs snapshot that reads as empty or more than a tenth smaller than what it holds (`Env.envDiscogsReload`); the reloads swap `baseR` in one atomic step; each script gets 30 min, then it is stopped; under `--tidal` a links failure is a warning; "+ Tidal" waits for a running Tidal refresh and then runs its own (`Refresh.refreshAfter`). Collection pages: as many `draw<N>.json` as Discogs has pages of 500; the server reads every one there is. `--tidal` = token (`./tidalauth`), `traw.json`, `scripts/update-tidal-albums.py` (album store, Save for later, Apple lookup), then `--links` = `scripts/update-wikidata.py` (Wikipedia/AllMusic links, `~/Sync/clutter/wikidata.json`, `docs/wikidata-plan.md`) and `scripts/update-lengths.py`. Running `update-json` by hand is for an offline server; a running one takes a new snapshot in only through its own refresh (or a restart). A stale `traw.json` fails with *key "limit" not found*.
- **Build:** backend `nix build` → `result/bin/clutter`. `package.nix` passes only `src/ app/ test/ clutter.cabal package.yaml README.md LICENSE` to the build (since 2026-11-01), so edits to docs, scripts or the frontend no longer force a rebuild. A new top-level file the build needs must be added to that list. The frontend builds from the **same flake** since 2026-11-28: `nix run .#bundle` from `~/clutter` (npm install + bundle → `frontend/index.js`); `nix develop .#frontend` is the PureScript shell (`frontend/.envrc` uses it). `frontend/flake.nix` and its lock are gone; the toolchain is pinned by the `purescript-overlay` input of the root flake. The default dev shell has no `spago`. `frontend/spago.yaml` needs the `now` dependency.
- **Paths:** `tok.json`, `cache/` and `static/` resolve relative to the working directory, so start the server from `~/clutter`. `CLUTTER_STATIC` overrides `static/`. Startup diagnostics go to **stderr**, because stdout is block-buffered once redirected.
- `AlbumsPlayed` → `/Users/latb/Sync/AlbumsPlayed` since 2026-11-01. It moved out of the Obsidian vault and was `~/Notes/AlbumsPlayed` before. On lmini, home is `/Users/latb`; `/home/latb` is only a compatibility symlink, so write `/Users/latb` paths.
- **Backups:** the code is on GitHub (`LATBauerdick/clutter`). `tok.json` and `cache/` have **no backup**, so keep a copy of `tok.json` elsewhere. `cache/` can be regenerated.
- Full install/recovery recipe: `~/Notes/HowTo/HowTo install and run clutter.md`. Its older section still contains a Discogs token in plain text.

## Streaming IDs on Discogs releases

**Superseded 2026-11-25 (LATB): the Location field is no longer read for ids.** A release's Tidal / Apple Music / Qobuz album and its file albums are links in clutter's own log, `~/Sync/clutter/collection.jsonl` (`src/Collection.hs`; `{"op":"link","key":"D…","version":"T…|A…|Q…|J…"}`), set on the album page ("Link a stream", "Same album as…") or through `/api/albumstream` and `/api/albumlink`. The ids that were in Discogs were brought over once by `scripts/import-location-links.py` (`via: discogs-location`; 895 Tidal, 860 Apple, 28 Qobuz, 28 file albums; Apple library ids `Al.…` and old file paths dropped). Discogs is left untouched and LATB will not write ids there any more. Scripts read the log through `scripts/collection_log.py`. What follows in this section is history, except the matching hints. **Do not write to field 4.**

A Discogs release links to its streaming versions through the collection **Location** field (field **4**), value `T<tidal album id> A<apple album id>`. clutter parses it (`albumTidal`/`albumAMusic`), and `updateTidalFolderAids` then shows the Discogs release instead of the Tidal favourite.
- Write: `POST /users/LATB/collection/folders/{folder}/releases/{release}/instances/{instance}/fields/4` with body `{"value": "T… A…"}`.
- Releases bought only to anchor a stream go in the folder **Streaming** (3292597). Add one with `POST /users/LATB/collection/folders/3292597/releases/{id}`, which returns the `instance_id`.
- Matching: Tidal `GET https://api.tidal.com/v1/albums/{id}?countryCode=US` (Bearer `tdt`) gives title, UPC and tracks. Apple: `https://itunes.apple.com/lookup?upc=<UPC>&entity=album`, falling back to a text search. **Tidal's digital UPC usually differs from the physical barcode**, so match the Discogs release by cover + tracklist and use the barcode only as a cross-check. If the Tidal token has expired, Tidal search still works with the public web-client `x-tidal-token`. Now-playing can be read from the TIDAL window title via System Events. Album links for LATB: `tidal://album/<id>`.
- Done so far: Nikolayeva MK 418013 (9791348 → `T12571482 A206349046`), Nikolayeva Relief CR 861006 (17105709 → `T366233911 A1822507817`), ~~Richter Olympia OCD 336 (18907429 → `T60901746 A1116300345`), Levit Sonatas box (15079008, by LATB)~~ (removed 2026-11-01, see below), ~~Levit *Fantasia* (28759924 → `T315583200 A1694557348`)~~ (stand-in removed from the collection on 2026-11-01; its play is logged as Tidal), ~~Yudina Legacy Vol. 6 (6715388 → `T283130328 A1556465220`)~~: an ill match (the Tidal album is the RCD Schubert/Honegger/Bartók disc, which Discogs does not have). 6715388 was removed from the collection on 2026-11-01; the Tidal album is a favourite, and its play is logged as Tidal (`STAND_INS` in the importer).
- **2026-11-01: Streaming-folder stand-ins are being retired.** Removed from the collection: 6715388 Yudina, 28759924 Fantasia, and the five newest — 18907429 Richter Vol. 6 (`T60901746`), 15079008 Levit sonatas (`T113297816`), 2058580 Allman Brothers *At Fillmore East* (`T77622111`), 2538724 Rzewski/Hamelin (`T306130500`), 18168862 Wagner/Dudamel (`T39067731`). Their plays are Tidal plays (`STAND_INS` in the importer); the Tidal album store holds the albums whether or not they are in the Tidal collection. A Tidal album no longer needs a Discogs anchor.
- A UI for this lookup is a parked idea.

## History and lessons (from the aiws workspace logs, 2026-09 → 2026-11)

- **2026-09-14 AlbumsPlayed analysis**: 1,740 plays from 2020-12 on; report at `~/Notes/Claude/2026-09-albums-played-report.md`. ⚠️ Note timestamps (frontmatter `date:` and the file name prefix) are **UTC up to 2021-07-01 03:02** and local America/Chicago from 2021-07-01 22:42; 359 entries are affected. The **Day One "Albums Played" journal is the authoritative clock** (`DayOne.sqlite` in the group container, with `ZTIMEZONE`). Copy it before reading it.
- **2026-09-20 Day One covers**: `install_cli.sh` replaced `/usr/local/bin/dayone` with a symlink to the App-Sandboxed in-bundle CLI, which cannot read `/tmp`. Covers are now staged at `~/Library/Group Containers/5U8NS4GX82.dayoneapp2/__ac.jpg`. `curl -fsSL` keeps Discogs rate-limit bodies from being attached as JPEGs, and `-a` is passed only after a successful download (`e276cd5`).
- **2026-09-21 `/app` blank page**: the cause was the trailing slash plus relative asset URLs. They are now root-absolute, with `Cache-Control: no-cache` on js/css, a vendored bootstrap 4.4.1 and `CLUTTER_STATIC` (`51fe506`). `directory`/`filepath` had to be added to **both** `package.yaml` and `clutter.cabal` by hand, because the shell's hpack 0.38.3 differs from the 0.36.0 that generated the cabal file. This relude does not re-export `hPutStrLn`, so import `System.IO`.
- **2026-10-07**: rebuilt on lmini after the 10-04 disk wipe; the repo had been in neither Time Machine nor Arq. **2026-10-08**: icon 404s fixed (`static/icons/`), streaming badge changed `far fa-wifi` → `fas`.
- **2026-10-11/13**: cover failures came from a herdr server started over Tailscale SSH (TCC context). Fixed by the abduco-from-Ghostty start and later by the `local.herdr.server` launchd agent.
- **2026-10-31**: `tidalauth` rewritten in plain Python and now keeps the refresh token (`9ce41d7`). The old version discarded it, which is why the token was always stale.
- Stray checkouts: `~/Dev/clutter` copies are a stale 2022 checkout. lair's untracked `h.mcp/`, `neu.json` and `refac.md` were saved to `~/_from-lair-2026-10-11/`.

## Working rules for Claude in this repo

- **Do not `git commit` or push unless LATB says so.** LATB rebuilds, restarts the live server and commits. Say what needs a rebuild or restart.
- Never print secrets (`tok.json`, `tidal-session.json`). Don't send messages or post anything on LATB's behalf.
- Ask before writing to Discogs beyond what LATB requested: Want list clean-ups and list edits are his call. Reads are fine.
- Validate by building (`cabal build` / `nix build`) and by hitting the endpoints of a test server on another port (`cabal run clutter -- -o 8081`). Don't restart the live one on 8080.
- Facts that the other assistant (Hermes) or later aiws sessions need go into the aiws daily log (`~/aiws/memory/YYYY-MM-DD.md`), not only here.
