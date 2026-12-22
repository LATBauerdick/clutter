# Player in clutter — concept

2026-12-04 · status: **first part built 2026-12-22** (was: concept, parked 12-04) · mockup: `docs/node-player-mockup.html`

**Built 2026-12-22** (slices 1–3, seek and jump of slice 4), for the Node and the Lyrion players alike: `/api/nowplaying`, a bottom bar on every page, a full Now Playing view with the queue. How it works: `CLAUDE.md` › Now Playing. Different from the text below: the watcher runs only while a page asks (noticed plays will need it to run always); the bottom bar was taken, not the chip. Left: repeat, shuffle, clear, queue edits, a `/now` page for a display, noticed plays.

## Players of more than one kind

LATB has other TIDAL Connect players besides the Node, so the player is designed for **several devices of several kinds** from the start. The panel is the same for every device; what differs is a small driver behind it:

| kind | devices | how clutter talks to it | status |
|---|---|---|---|
| BluOS | the Node (lblue) | HTTP GET on port 11000, documented subset, no TIDAL token | works today: `/api/nodeplay`, `/api/nodeplayfiles`, `/api/nodectl` |
| Lyrion (LMS) | Squeezelite players (lmojo = Pi 4 + Mojo 2), a Transporter | JSON-RPC to the Lyrion server on umini (`slim.request`), documented | **built 2026-12-13**: play (Tidal album, files by folder, four modes) and transport via `?player=lms:<mac>`; status and queue since 2026-12-22 |
| TIDAL Connect | the other Connect players | mDNS `_tidalconnect._tcp`, WebSocket over TLS (TIDAL CA), JSON commands, a TIDAL token handed to the player | protocol read from the TIDAL app, **not tried**; open items below |

| Music.app → AirPlay | the Node and every AirPlay device lmini sees (checked 12-04: lblue, Home Theater, HomePod, TVs …) | AppleScript to Music.app on lmini: `set current AirPlay devices`, then play. Catalogue album by id: open `music://…/album/<id>`; scripted play only for albums in the Apple Music library | the Node has **no Apple Music service** in BluOS (`/Services`: TIDAL, Library, radio, inputs), so AirPlay is the only Apple route; AirPlay sends CD quality, not hi-res |

A driver provides: discovery (name, kind, online), status (transport, now playing, progress, queue), commands (play album, pause/resume, next/previous, seek, jump, repeat, shuffle, stop) and capabilities, so the panel hides what a device cannot do (volume on the fixed-output Node; seek where not allowed; files on Connect-only players).

Two things follow for the panel:

- A **device picker** in the pop-over (lblue · kitchen · …) next to the source badge; ▶ on an album page plays on the chosen device.
- What can play where: Tidal versions on every kind; file albums only where the player indexes the share (BluOS today).

**Open items for the TIDAL Connect driver** (details in `~/Notes/Claude/2026-12-04-tidal-connect-for-clutter.md`): a TIDAL user token the player may `switch_client` from (clutter's own client probably can't; the TIDAL app's client id would mean posing as the app); where `sessionCredential` and `appId` come from; the cloud-queue format of `loadCloudQueue`. The protocol is partner-only (licensed to device makers, no public specification) but very stable in practice: the player side is in shipped firmware and must stay backward compatible. The risk is the missing documentation and partner agreement, not churn. First step when this resumes: trace those three in the TIDAL app's web client, still without sending anything to a player.

The BluOS details below stay as the first driver.

## What the Node reports (read live 2026-12-04)

`/Status` (long-poll: `?etag=<etag>&timeout=100` answers only when something changes):

| field | example | use |
|---|---|---|
| `state` | `play` `pause` `stop` `stream` | transport button |
| `service` | `Tidal`, `LocalMusic`, `Raat` (Roon), `TidalConnect` … | source label; what clutter may control |
| `albumid` | `234254578` | Tidal album id → clutter album `T234254578` |
| `fn` | `Tidal:234254595` or a share path | track; for files, map the path to the file album (`nodeFolder` in reverse) |
| `title1/2/3` | track · artist · album | the text line |
| `song`, `pid` | `16`, `465` | current index in the queue; queue id (changes → fetch the queue again) |
| `secs`, `totlen` | `0`, `156` | progress |
| `canSeek` | `0`/`1` | show seek only when 1 |
| `repeat`, `shuffle` | `2`, `0` | toggles (repeat 0 = queue, 1 = track, 2 = off) |
| `image` | `/Artwork?service=Tidal&songid=…` | cover when clutter has none |
| `volume` | `-1` | **fixed output: no volume control on this Node** |

`/Playlist?start=a&end=b`: the queue, each `<song id=…>` with title, artist, album, `track`, `discno`, `time`, `quality` (`hd`, `cd`, `mqa`…), `albumid`.

Commands (all GET): `/Pause?toggle=1`, `/Play`, `/Play?id=<n>` (jump to entry), `/Play?seek=<secs>`, `/Skip`, `/Back`, `/Stop`, `/Repeat?state=n`, `/Shuffle?state=n`, `/Clear`, `/Delete?id=<n>`, `/Move?new=<n>&old=<m>`. The first five are already in use or trivial; the rest are from the BluOS API and still to check against this firmware before use.

## Backend

1. **One watcher thread** at server start: long-polls `/Status` with the last etag, keeps the newest status in a `TVar NodeState`. When `pid` changes it fetches `/Playlist` once. If the Node is off or unreachable it backs off (30 s → 5 min) and marks the state `offline`. One connection, no work while nothing changes.
2. **Mapping:** `service=Tidal` → `T<albumid>` if clutter knows the album (the version's album → its clutter album key). `LocalMusic` → the share path → file album. Anything else (Roon, Spotify, radio, Connect from the phone) is shown as text only.
3. **`GET /api/nodestate?since=<n>`**: answers right away if the state is newer than `n`, otherwise waits up to 25 s (a long-poll mirror of the Node's own). No SSE or WebSocket needed. JSON: transport, source, now-playing with clutter album key/cover, progress with a timestamp so the browser can advance the bar itself, queue.
4. **`/api/nodectl/:cmd`** grows: `back`, `jump?id=`, `seek?secs=`, `repeat`, `shuffle`, `clear`. Same pattern as today.
5. **`/api/nodeart?…`** proxies the Node's `/Artwork`, so a phone on the tailnet, or an https page, never talks to the LAN address directly.

⚠️ The server must still run under an app with macOS Local Network permission (Rex Server, Ghostty); see the 11-21 note.

## Frontend

The top bar's ⏯ ⏭ ⏹ become a **now-playing chip**: small cover · title — artist · a 2 px progress line under it, with ⏯ and ⏭ kept next to it. Hidden when the Node is stopped with an empty queue; greyed out with "lblue offline" when unreachable.

Click the chip → a **player pop-over** (right-aligned like ⋯):

- cover, track, artist, album; the album title links to the clutter album page when mapped; quality badge from the queue entry; source (TIDAL / files / Roon)
- ⏮ ⏯ ⏭ ⏹, seek bar when `canSeek`, repeat and shuffle toggles
- the queue: album groups (artist — album, n tracks), current track bold, click a track to jump; "Clear" at the bottom
- for Roon or another app in control: read-only, "playing from Roon"

The mockup also shows a second placement, a **bottom bar** (as in TIDAL or Roon) that stays on every page, for comparison.

## Slices

1. Watcher + `/api/nodestate` + chip (read-only: what is playing, progress).
2. Pop-over with transport, queue, jump to track, back.
3. Mapping to clutter albums: link, clutter's own cover, quality.
4. Seek, repeat, shuffle, clear; queue edits (delete/move) only if wanted.
5. Maybe: "Album Played?" prompt (see below).

## Open questions for LATB

- Which are the other TIDAL Connect players (make and model)? Some may also speak their own local API, which would be steadier than Connect.
- Chip + pop-over in the top bar, or a bottom bar on every page?
- When an album clutter started on the Node plays through to its last track: offer a one-click "Album Played" (today playing never logs; decided 11-21)? Never automatic.
- Queue editing (remove, reorder) or just jump and clear?
- Roon also drives the Node (Raat). Show Roon's playback read-only, or hide the chip while Roon has the Node?
