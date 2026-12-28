{-# LANGUAGE TupleSections #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE MultiParamTypeClasses #-}
-- {-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module App (
  startApp,
  app,
  appWith,
)
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Numeric (showHex)
import Jellyfin (jellyfinPaths, shownTitles, workFiles)
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import System.IO.Unsafe (unsafePerformIO)
import Data.Time (ZonedTime, defaultTimeLocale, formatTime, getZonedTime)

import Control.Exception (try)
import Control.Monad (foldM)
import qualified Data.Char as Ch
import qualified Data.List as L (isInfixOf, nubBy)
import qualified Data.Text as T (length, map, null, strip, words)
import qualified Data.Set as Set
import qualified Data.Map.Strict as M
import Data.Text as T (breakOn, isInfixOf, isSuffixOf, stripPrefix, takeWhile, unlines, unpack)
import qualified Network.HTTP.Client as HC
import Data.Text.IO as TIO (writeFile)
import qualified Data.Vector as V
import Env (
  envGetTag,
  rebuild,
  envInit,
  envRefreshPlays,
  envReloadLog,
  envReloadPlaces,
  envTidalReload,
  envAppleReload,
  envJellyfinReload,
  envDiscogsReload,
  envLinksReload,
  envUpdateAlbum,
  envGetAlbum,
  envRefreshAlbum,
  envRefreshAlbumE,
  envUpdateMenuParams,
 )
import qualified AlbumLayer as AL
import AppleSearch (findOnApple)
import Collection (Curated (..), appendLead, appendMark, appendMerge, appendNotSame, appendPlace, appendRate, appendRef, parseDiscogsRef, appendSkip, appendSplit, appendTag, appendVersion, collectionFile, readCurated, followMove, parseStreamRef, readMoves, reviewedFiles, sameKind)
import qualified Data.Text as TX
import Listened (appendPlay, listenedDir, listenedName, listenedRows, playAlbum, playEvent)
import Related (Related (..), noRelated, related)
import NowPlaying (Now (..), QItem (..), albumOfNow, bluosEtag, bluosNow, bluosQueue, lmsNow, lmsQueue, lmsTags)
import Quality (qualityRank)
import Refresh (Source (..), missingSnapshots, refreshAfter, refreshGuarded, refreshLoop, laterLoop, sourceName, withStoreLock)
import Signal (Said (..), listen, listsChanged, showOn, usedWithin)
import Provider (readTidalDropped, storeOnly)
import Places (PlaceEdit (..), Put (..), editPlaces, placeListName, posFor, readPlaces, readPuts, writePlaces)
import qualified Places as PL (Place (..))
import Search (searchAlbums, searchArtists)
import SearchWords (searchFor)
import TidalSearch (Hit (..), Kind (..), Want (..), findOnTidal)
import Tracks (AlbumTracks, DiscogsRef (..), albumReview, albumTracks, cachedFileQuality, cachedLength, discogsRef, fetchFileQuality, readFileQualities, writeFileQualities)
import Control.Concurrent (forkIO, threadDelay)
import System.Timeout (timeout)
import Control.Exception (finally)
import qualified Lucid as L
import Network.HTTP.Media ((//), (/:))
import Network.Wai
import Network.Wai.Handler.Warp
import Relude
import Render (renderAlbumJournal, renderAlbumText, renderApp)
import Servant
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, getTemporaryDirectory, makeAbsolute)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn)
import System.Process (rawSystem, readProcessWithExitCode)
import Types (
  Album (..),
  AlbumFacts (..),
  Facts (..),
  AlbumKey (..),
  ArtistRef (..),
  keyText,
  AppM,
  Env (..),
  EnvR (..),
  Layer (..),
  MenuParams (..),
  PlayEvent (..),
  SortOrder (..),
  TidalArtist (..),
  envGetEnvr,
  allVersionsOf,
  heldKey,
  nameOf,
  pLocList,
  PlaceAt (..),
  parseKey,
  rowOf,
  rowOfName,
  versionsOfKey,
 )

import Data.Aeson (ToJSON (..), Value (..), eitherDecode, encode, object, (.=))
import qualified Data.Aeson.KeyMap as KM

data HTML

newtype RawHtml = RawHtml {unRaw :: BL.ByteString}

instance Accept HTML where
  contentType _ = "text" // "html" /: ("charset", "utf-8")

instance MimeRender HTML RawHtml where
  mimeRender _ = unRaw

data Picture -- browsers look at the bytes, whatever image type this says
instance Accept Picture where
  contentType _ = "image" // "jpeg"
instance MimeRender Picture RawHtml where
  mimeRender _ = unRaw

------------- Clutter API defined in Servant

type API4 =
  "api"
    :> "albumq"
    :> Capture "aid" AlbumKey
    :> Get '[JSON] AlbumJ
    -- a Discogs release asked again after its page is drawn: the album if Discogs changed it
    :<|> "api"
      :> "albumrefresh"
      :> Capture "aid" AlbumKey
      :> Get '[JSON] AlbumJ

type API5 =
  "api"
    :> "albumsq"
    :> Capture "list" Text
    :> QueryParam "sortBy" Text
    :> QueryParam "sortOrder" Text
    :> QueryParams "focus" Text
    :> Get '[JSON] AlbumsJ

type API6 =
  "api"
    :> "paramsq"
    :> "all"
    :> Get '[JSON] ParamsJ

type API7 =
  "api"
    :> "req"
    :> QueryParam "event" Text
    :> Get '[JSON] ReqJ

type API8 =
  "api"
    :> "albump"
    :> Capture "aid" AlbumKey
    :> Get '[JSON] AlbumJ

type API9 =
  "app"
    :> Get '[HTML] RawHtml

-- the play log, one row per play: "all" or a year
type API10 =
  "api"
    :> "listenedq"
    :> Capture "year" Text
    :> QueryParam "sortBy" Text
    :> QueryParam "sortOrder" Text
    :> QueryParams "focus" Text
    :> Get '[JSON] ListenedJ

-- play a Tidal album on the Bluesound Node through its BluOS API (port 11000)
-- mode: replace (default) | now | next | last
type API11 =
  "api"
    :> "nodeplay"
    :> Capture "tid" Int
    :> QueryParam "mode" Text
    :> QueryParam "player" Text
    :> Get '[JSON] ReqJ

-- a player's transport: toggle (pause/resume) | pause | play | stop | skip | back |
-- jump (to = the queue's entry, from 0) | seek (to = seconds); the Node also takes
-- optical (its optical input) | queue (from an input back to its queue,
-- which does not start)
type API12 =
  "api"
    :> "nodectl"
    :> Capture "cmd" Text
    :> QueryParam "player" Text
    :> QueryParam "to" Int
    :> Get '[JSON] ReqJ

-- /api/players: every player ▶ can use -- the Node ("node") and the players of the Lyrion
-- Music Server ("lms:<mac>"); the play and transport routes take one as ?player=
type API13 =
  ( "api"
      :> "players"
      :> Get '[JSON] [PlayerJ]
  )
    -- the DAC a player feeds (CLUTTER_DAC): which of its sources has it (reqInfo, a player's
    -- name); take=1 gives it to this player
    :<|> ( "api"
            :> "dac"
            :> QueryParam "player" Text
            :> QueryParam "take" Text
            :> Get '[JSON] ReqJ
         )
    -- what a player plays, with its queue (NowJ). since = the npSeq the page has: the answer
    -- then waits until there is something newer, at most 25 s
    :<|> ( "api"
            :> "nowplaying"
            :> QueryParam "player" Text
            :> QueryParam "since" Text
            :> Get '[JSON] NowJ
         )
    -- the picture the player itself has for what it plays (for what clutter has no cover of);
    -- fetched by the server: a browser elsewhere on the tailnet does not reach the player
    :<|> ( "api"
            :> "nowart"
            :> QueryParam "player" Text
            :> Get '[Picture] RawHtml
         )
    -- the request an open page keeps waiting (src/Signal.hs): an album to show, or the lists
    -- changed. page = its id, idle = seconds since it was used, had = the last show's number,
    -- lists = the lists as it knows them
    :<|> ( "api"
            :> "signal"
            :> RemoteHost
            :> QueryParam "page" Text
            :> QueryParam "idle" Double
            :> QueryParam "had" Int
            :> QueryParam "lists" Text
            :> Get '[JSON] SignalJ
         )
    -- show an album on the page that is open on the machine that asks; reqResult 0: none is
    :<|> ( "api"
            :> "show"
            :> RemoteHost
            :> Capture "aid" AlbumKey
            :> Get '[JSON] ReqJ
         )
    -- the album a Tidal track is on: reqInfo = its key (T<id>), or why not (reqResult 0)
    :<|> ( "api"
            :> "trackalbum"
            :> Capture "track" Int
            :> Get '[JSON] ReqJ
         )

data SignalJ = SignalJ
  { sgNum :: Int
  , sgShow :: Text
  , sgLists :: Text
  }
  deriving (Show, Generic)
instance ToJSON SignalJ

data NowJ = NowJ
  { npSeq :: Text -- a new one with every change
  , npState :: Text -- play | pause | stop | off (not reachable: npInfo says why)
  , npInfo :: Text
  , npSource :: Text
  , npTitle :: Text
  , npArtist :: Text
  , npAlbum :: Text
  , npSecs :: Double -- position now
  , npLen :: Double
  , npSeek :: Bool
  , npQuality :: Text
  , npKey :: Maybe AlbumKey -- the version that plays, where clutter knows it
  , npCover :: Text
  , npIndex :: Int
  , npTotal :: Int
  , npQueue :: [QItem] -- the first 500 entries
  }
  deriving (Eq, Show, Generic)
instance ToJSON NowJ

data PlayerJ = PlayerJ
  { plId :: Text -- "node" or "lms:<mac>"
  , plName :: Text
  , plKind :: Text -- "BluOS" or "Lyrion"
  , plWeb :: Maybe Text -- the player's page on the server's web UI (Lyrion: Material, this player chosen)
  , plDac :: Maybe Text -- the DAC it is a source of (CLUTTER_DAC, e.g. "Mojo"); /api/dac says which source has it
  }
  deriving (Eq, Show, Generic)
instance ToJSON PlayerJ

-- the album page's details (docs/album-page-plan.md, phase 1): facts from the stores and
-- the album strips. Asked for when an album is opened, so that Album stays small in lists.
type API14 =
  "api"
    :> "albumxq"
    :> Capture "aid" AlbumKey
    :> QueryParam "player" Text
    :> Get '[JSON] AlbumXJ

-- The album (slice 13b): whichever of its keys was asked for, the answer is the whole album
-- with every version it has, each with its own facts.
data AlbumXJ = AlbumXJ
  { xid :: AlbumKey -- the album's row: its lead version's key
  , xname :: AlbumKey -- the album's id (C…)
  , xvers :: [VersionJ] -- every version of the album, the lead first
  , xleadSet :: Bool -- a lead line chose the lead, not the rule
  , xyear :: Maybe Int -- the album's original year: of the Discogs master of its records (the earliest), if known
  , xstyles :: [Text] -- the Discogs styles of its records
  , xartists :: [TidalArtist] -- the artists of its Tidal editions, for the links to their Tidal pages
  , xrelated :: Related
  , xcandidates :: [CandV] -- the albums it may be the same as, best first
  , xnotsame :: [CandV] -- suggestions marked "not the same album" (×), which ↺ can bring back
  , xrefs :: [Text] -- the Discogs entries that describe the album ("master/…", "release/…"), not owned
  }
  deriving (Show, Generic)
instance ToJSON AlbumXJ

-- One version of an album. Every fact is its own (docs/concepts.md 2: a version never shows
-- another version's fact as its own); a length that stands in for a missing one says whose
-- it is (veSecsFrom).
data VersionJ = VersionJ
  { veKey :: AlbumKey
  , veHeld :: Bool -- clutter has details of it; False: a stream that is only linked
  , veMember :: Bool -- it can be taken off the album ("Not this album")
  , veTitle :: Text
  , veArtist :: Text
  , veFormat :: Text -- a record's Discogs format, "Tidal", "Files · 1001"
  , veUrl :: Text
  , veCover :: Text
  , veReleased :: Text -- the full date where known
  , veAdded :: Text
  , veTracks :: Maybe Int
  , veSecs :: Maybe Int
  , veSecsFrom :: Maybe Text -- the length is not its own: "on Tidal", "in the files"
  , veQuality :: Maybe Text -- a Tidal album's ("Hi-Res lossless") or the files' ("FLAC 24/96")
  , veRank :: Int -- how good that is (Quality.qualityRank): 3 Hi-Res, 2 lossless, 1 lossy, 0 not known
  , veLabel :: Maybe Text -- a record's label and catalogue number, a Tidal album's copyright line
  , veKind :: Maybe Text -- "EP", "Single" (Tidal says so)
  , veExplicit :: Bool
  , veFav :: Bool -- a Tidal favourite
  , veGone :: Bool -- off Tidal
  , veGoneSince :: Maybe Text
  , veLater :: Bool -- on Tidal's "Save for later" list
  , vePlays :: Bool -- the chosen player can play it: a Tidal album not gone, files in a folder it has
  , vePlaces :: [PlaceAt] -- a record's place, then those of its parts
  , veStorage :: Text -- a file album's storage location, "" if none
  }
  deriving (Show, Generic)
instance ToJSON VersionJ

-- an album a file album may be a version of (docs/jellyfin-plan.md, linking by hand)
data CandV = CandV
  { cvKey :: AlbumKey
  , cvTitle :: Text
  , cvArtist :: Text
  , cvFormat :: Text
  , cvReleased :: Text
  , cvCover :: Text
  , cvHas :: Text -- for a stream album: the album of that service the release has now ("T235035298"), "" if none
  }
  deriving (Show, Generic)
instance ToJSON CandV

-- tracks, credits and review of an album (docs/album-page-plan.md, phase 2): fetched from
-- Discogs (a physical release) or Tidal (a stream) when first asked for, then from the
-- per-album cache; refresh=1 refetches. The tracks and credits are the version's, the review
-- is the album's (Tracks.albumReview)
type API15 =
  "api"
    :> "albumtq"
    :> Capture "aid" AlbumKey
    :> QueryParam "refresh" Text
    :> Get '[JSON] AlbumTJ

data AlbumTJ = AlbumTJ
  { tjId :: AlbumKey
  , tjTracks :: Maybe AlbumTracks
  , tjError :: Text -- why there are none, "" otherwise
  }
  deriving (Show, Generic)
instance ToJSON AlbumTJ

-- remove a stream album from clutter (docs/album-page-plan.md): marked "dropped" in the Tidal
-- album store, by the script that owns the store, and left out from then on; its plays stay
type API16 =
  "api"
    :> "albumdrop"
    :> Capture "aid" AlbumKey
    :> QueryParam "for" AlbumKey -- the edition that takes its place, and with it its date added
    :> Get '[JSON] ReqJ

-- give an album a Tidal, Apple Music or Qobuz album by hand
-- (docs/jellyfin-plan.md): /api/albumstream/D375065?ref=<T…, A…, Q… or a share link>&op=link,
-- appended to the collection log. Not a write to Discogs: the Location field stays as it is.
type API19 =
  "api"
    :> "albumstream"
    :> Capture "aid" AlbumKey
    :> QueryParam "ref" Text
    :> QueryParam "op" Text
    :> Get '[JSON] ReqJ

-- make a file album a version of an album (docs/jellyfin-plan.md):
-- /api/albumlink/D1365907?version=J32aa…&op=link, appended to the collection log
type API18 =
  "api"
    :> "albumlink"
    :> Capture "aid" AlbumKey
    :> QueryParam "version" AlbumKey
    :> QueryParam "op" Text
    :> Get '[JSON] ReqJ

-- the keep mark of an album (docs/jellyfin-plan.md): value = yes | no | unset, appended to
-- clutter's collection log; the collection.* tags and the Collection and Inbox lists follow
type API17 =
  "api"
    :> "albumkeep"
    :> Capture "aid" AlbumKey
    :> QueryParam "value" Text
    :> Get '[JSON] ReqJ

-- the review of the inventory's unsure matches (docs/jellyfin-plan.md, "Review of the
-- unsure matches"): the file albums scripts/jellyfin-inventory.py could not link for sure,
-- each with the albums it may be a version of. Link with /api/albumlink; none of them:
type API20 =
  "api"
    :> "reviewq"
    :> Get '[JSON] ReviewJ

-- /api/albumskip/J32aa…: none of the albums offered is this file album; logged, not offered again
type API21 =
  "api"
    :> "albumskip"
    :> Capture "aid" AlbumKey
    :> Get '[JSON] ReqJ
    -- × under "Same album as…": the suggestion cand is not the same album; op=undo takes it back
    :<|> "api"
      :> "albumnotsame"
      :> Capture "aid" AlbumKey
      :> QueryParam "cand" AlbumKey
      :> QueryParam "op" Text
      :> Get '[JSON] ReqJ

-- the keep mark for many albums at once (bulk Keep in a list): POST /api/albumskeep?value=
-- yes | no | unset, the album keys as a JSON array in the body. One log line per album
-- whose mark changes, one recomputation of the tags.
type API22 =
  "api"
    :> "albumskeep"
    :> QueryParam "value" Text
    :> ReqBody '[JSON] [AlbumKey]
    :> Post '[JSON] ReqJ

-- play an album's files on the Bluesound Node, from the player's own library (the shares
-- it has indexed): /api/nodeplayfiles/:id?mode=replace|now|next|last[&version=J…]. The id
-- is a file album, or an album that has file versions (the first, or the one named).
type API23 =
  "api"
    :> "nodeplayfiles"
    :> Capture "aid" AlbumKey
    :> QueryParam "mode" Text
    :> QueryParam "version" AlbumKey
    :> QueryParam "player" Text
    :> Get '[JSON] ReqJ

-- the album layer by hand (docs/album-layer-plan.md › Slices, 3):
--   /api/albumjoin/:aid?other=K     K's album and aid's are one album (version, merge lines)
--   /api/albumsplit/:aid?version=K  K, a version of aid's album, is its own album again
--   /api/albumlead/:aid?version=K   K leads aid's album; without version: back to the rule
--   /api/albumfind/:aid?q=words     any album row whose title and artist have all the
--                                   words, for "Same album as…" (not aid's own album); or
--                                   the album with that id (q=Cmsjq6ssr)
type API24 =
  "api"
    :> "albumjoin"
    :> Capture "aid" AlbumKey
    :> QueryParam "other" AlbumKey
    :> Get '[JSON] RowJ
    :<|> "api"
      :> "albumsplit"
      :> Capture "aid" AlbumKey
      :> QueryParam "version" AlbumKey
      :> Get '[JSON] RowJ
    :<|> "api"
      :> "albumlead"
      :> Capture "aid" AlbumKey
      :> QueryParam "version" AlbumKey
      :> Get '[JSON] RowJ
    :<|> "api"
      :> "albumfind"
      :> Capture "aid" AlbumKey
      :> QueryParam "q" Text
      :> Get '[JSON] [CandV]
    -- "Find on Tidal": Tidal's catalogue asked for this album (src/TidalSearch.hs), with own
    -- words in q; on = the version on show, whose tracks and length the hits are held against
    :<|> "api"
      :> "tidalfind"
      :> Capture "aid" AlbumKey
      :> QueryParam "q" Text
      :> QueryParam "on" AlbumKey
      :> QueryParam "all" Text -- not only what the barcode finds: the other versions too
      :> Get '[JSON] CatFindJ
    -- "Find on Apple Music": the same with Apple's public search (src/AppleSearch.hs)
    :<|> "api"
      :> "applefind"
      :> Capture "aid" AlbumKey
      :> QueryParam "q" Text
      :> QueryParam "on" AlbumKey
      :> QueryParam "all" Text
      :> Get '[JSON] CatFindJ
    -- the panel under the search box: what clutter has for the words (src/Search.hs); all the
    -- albums are the list "Search <words>", an artist's the list "Artist <name>"
    :<|> "api"
      :> "search"
      :> QueryParam "q" Text
      :> Get '[JSON] SearchJ

data SearchJ = SearchJ
  { srQ :: Text -- the words, as asked
  , srTotal :: Int -- how many albums
  , srAlbums :: [CandV] -- the first of them (the page leaves out those of the list on show); cvKey: the album's id
  , srArtists :: [ArtistHit]
  , srArtistsTotal :: Int
  }
  deriving (Show, Generic)
instance ToJSON SearchJ

data ArtistHit = ArtistHit {ahName :: Text, ahAlbums :: Int}
  deriving (Show, Generic)
instance ToJSON ArtistHit

-- what a catalogue (Tidal's or Apple's) has for an album, best first
data CatFindJ = CatFindJ
  { cfWords :: Text -- the words asked for (the first query)
  , cfHits :: [CatHitJ]
  , cfError :: Text -- why there is no answer, "" if there is one
  }
  deriving (Show, Generic)
instance ToJSON CatFindJ

-- an album at Tidal or Apple Music
data CatHitJ = CatHitJ
  { chKey :: AlbumKey -- T<id>, A<id>
  , chTitle :: Text
  , chArtist :: Text
  , chReleased :: Text
  , chTracks :: Int
  , chSecs :: Int -- 0: not known
  , chQuality :: Text
  , chCover :: Text
  , chExplicit :: Bool
  , chKind :: Text -- "special edition", "radio edit", "clean version"; "" for the plain album
  , chBarcode :: Bool -- found by the barcode: of a gone Tidal edition of this album; at Apple, of its Tidal editions
  , chHere :: Bool -- a version of this album already
  , chElse :: Bool -- in clutter as another album, or a version of one
  , chFrom :: Text -- the album whose Tidal edition has this Apple Music album by the lookup: it moves here
  }
  deriving (Show, Generic)
instance ToJSON CatHitJ

-- curated tags and rating (docs/album-layer-plan.md › Slices, 5):
--   /api/albumtag/:aid?tag=my.piano&value=true|false   put a curated tag on aid's album, or take it off
--   /api/albumrate/:aid?stars=0..5                      the album's rating; 0 takes it off
--   /api/curated                                        the curated tags clutter offers, with
--                                                       their names and how many rows have each
type API25 =
  "api"
    :> "albumtag"
    :> Capture "aid" AlbumKey
    :> QueryParam "tag" Text
    :> QueryParam "value" Bool
    :> Get '[JSON] RowJ
    :<|> "api"
      :> "albumrate"
      :> Capture "aid" AlbumKey
      :> QueryParam "stars" Int
      :> Get '[JSON] RowJ
    :<|> "api"
      :> "curated"
      :> Get '[JSON] [CuratedJ]
    -- a record, or a part of it, put in a place (Places): /api/albumplace/D363846?place=box-cd3
    -- &pos=C11[&part=DVD]; pos as it is shown there, none: at the end; no place: in none
    :<|> "api"
      :> "albumplace"
      :> Capture "key" AlbumKey
      :> QueryParam "place" Text
      :> QueryParam "pos" Text
      :> QueryParam "part" Text
      :> Get '[JSON] RowJ
    -- the places themselves: /api/place?op=add&name=Box CD7&group=CD boxes,
    -- ?op=name&id=box-cd6&name=…&group=…, ?op=remove&id=… (an empty one)
    :<|> "api"
      :> "place"
      :> QueryParam "op" Text
      :> QueryParam "id" Text
      :> QueryParam "name" Text
      :> QueryParam "group" Text
      :> Get '[JSON] PlaceDoneJ

data PlaceDoneJ = PlaceDoneJ
  { pdInfo :: Text
  , pdResult :: Int
  , pdList :: Text -- the place's list, "" if nothing was done
  }
  deriving (Show, Generic)
instance ToJSON PlaceDoneJ

-- a curated tag: "my.piano", its name "Piano", and how many album rows have it
data CuratedJ = CuratedJ
  { ctTag :: Text
  , ctName :: Text
  , ctCount :: Int
  , ctMenu :: Bool -- in the lists' Music menu
  , ctNot :: Text -- there too: what everything without the tag is called, "" if not offered
  }
  deriving (Show, Generic)
instance ToJSON CuratedJ

-- Discogs references (docs/album-layer-plan.md › Discogs references): a release or master
-- that describes an album without being owned, written to the collection log
--   /api/albumref/:aid?ref=<discogs.com address, release/123, master/456>&value=true|false
--   /api/albumrefq/:aid[?refresh=1]   what each of the album's references says (credits,
--                                     label, year), fetched from Discogs and cached per entry
type API26 =
  "api"
    :> "albumref"
    :> Capture "aid" AlbumKey
    :> QueryParam "ref" Text
    :> QueryParam "value" Bool
    :> Get '[JSON] RowJ
    :<|> "api"
      :> "albumrefq"
      :> Capture "aid" AlbumKey
      :> QueryParam "refresh" Text
      :> Get '[JSON] [RefJ]

-- "Update this album" (docs/album-layer-plan.md › Slice 10): every version of the album asked
-- for again at its source -- file albums at Jellyfin (entry and files' quality), Tidal albums
-- at Tidal, records at Discogs; Apple Music not yet (stub) -- and the stores taken in again
--   /api/albumupdate/:aid
type API27 =
  "api"
    :> "albumupdate"
    :> Capture "aid" AlbumKey
    :> Get '[JSON] RowJ

-- add a Tidal album to the Tidal collection (the favourites; scripts/tidal-favourite.py),
-- then the update from Tidal as for "Update from Tidal"
--   /api/tidaladd/:tid
type API28 =
  "api"
    :> "tidaladd"
    :> Capture "tid" Int
    :> QueryParam "op" Text
    :> Get '[JSON] ReqJ

-- one reference of an album, with what Discogs says about it (Nothing: rfError says why)
data RefJ = RefJ
  { rfRef :: Text -- "release/123", "master/456"
  , rfUrl :: Text
  , rfData :: Maybe DiscogsRef
  , rfError :: Text
  }
  deriving (Show, Generic)
instance ToJSON RefJ

-- the answer to a change of the album layer: as ReqJ, and the key of the album's row
-- afterwards (the page to show)
data RowJ = RowJ
  { rjTime :: Text
  , rjInfo :: Text
  , rjResult :: Int
  , rjRow :: AlbumKey
  }
  deriving (Show, Generic)
instance ToJSON RowJ

data ReviewJ = ReviewJ
  { rvRows :: [ReviewRow]
  , rvDone :: Int -- the inventory's unsure rows already decided (linked, unlinked or skipped)
  , rvError :: Text -- why there is no list, "" otherwise
  }
  deriving (Show, Generic)
instance ToJSON ReviewJ

-- a file album to review and the albums it may be a version of, the inventory's choice first
data ReviewRow = ReviewRow
  { rrKey :: AlbumKey
  , rrTitle :: Text
  , rrArtist :: Text
  , rrYear :: Text
  , rrMins :: Text
  , rrStorage :: Text -- storage location, "" if none
  , rrFolder :: Text -- the album's folder on the server, its last part
  , rrUrl :: Text -- the album in Jellyfin
  , rrWhy :: Text -- why it was not linked for sure
  , rrCands :: [CandV]
  }
  deriving (Show, Generic)
instance ToJSON ReviewRow

data AlbumJ = AlbumJ
  { aid :: AlbumKey
  , album :: Maybe Album
  }
  deriving (Eq, Show, Generic)
instance ToJSON AlbumJ

data AlbumsJ = AlbumsJ
  { listName :: Text
  , -- , lalbums :: [Album]
    lalbums :: [(Album, Maybe (Text, Text))]
  , lrows :: [RowL] -- row by row: which album (or record) it is, and what a click opens
  , lversions :: [[VersionL]] -- row by row: the album's versions, key and label as the Versions block names them ("Vinyl", "Tidal", "Files · imspl"); [] for an album of one
  }
  deriving (Eq, Show, Generic)
instance ToJSON AlbumsJ

-- A row of a list (slice 13c). An album is named by its id, and a click opens it by the start
-- rule; in a list of one kind of version (Tidal, Server) a click opens it on the version the
-- row stands for. A row of a shelf is a record: its own key, both times. A play of an album
-- clutter does not hold has the key it was logged with.
data RowL = RowL
  { rwId :: AlbumKey
  , rwOpen :: AlbumKey
  , rwKey :: AlbumKey -- whose title and cover the row shows: the lead version, or the record; not sent (albumID)
  , rwLength :: Maybe (Int, Maybe Text) -- its length in seconds, for the hover card; whose it is where it stands in for a missing one ("on Tidal")
  }
  deriving (Eq, Show)
instance ToJSON RowL where
  toJSON r = object ["id" .= rwId r, "open" .= rwOpen r, "secs" .= (fst <$> rwLength r), "secsFrom" .= (snd =<< rwLength r)]

-- where a record itself is (its parts come after it)
firstPlace :: Map AlbumKey [PlaceAt] -> AlbumKey -> Maybe (Text, Text)
firstPlace m k = placeText <$> viaNonEmpty head (M.findWithDefault [] k m)

-- a place's list and the position as a card shows it: "C562 (DVD)"
placeText :: PlaceAt -> (Text, Text)
placeText p = (paList p, TX.strip (paPos p <> (if T.null (paPart p) then "" else " (" <> paPart p <> ")")))

rowL :: AlbumKey -> AlbumKey -> AlbumKey -> RowL
rowL i o k = RowL i o k Nothing

-- a row with its length: in a list of one kind of version (Tidal, Server) that of the version
-- a click opens, where it has one; else that of the version whose title the row shows, its own
-- or what stands in for it, as on the album page and in the length.* tags
withLength :: Layer -> Facts -> RowL -> RowL
withLength ly facts r = r{rwLength = opened <|> own (rwKey r) <|> standsIn}
 where
  opened = case rwOpen r of C _ -> Nothing; k -> own k
  own k = (,Nothing) <$> afLength (ownFacts facts k)
  standsIn = second Just <$> standIn facts (ownFacts facts) (versionsOfKey ly (rwKey r)) (rwKey r)

-- AlbumsJ plus, row by row, the time of that play (same JSON keys as AlbumsJ)
data ListenedJ = ListenedJ
  { ljName :: Text
  , ljAlbums :: [(Album, Maybe (Text, Text))]
  , ljPlayed :: [Text]
  , ljRows :: [RowL]
  , ljVersions :: [[VersionL]]
  }
  deriving (Eq, Show, Generic)
instance ToJSON ListenedJ where
  toJSON l = object ["listName" .= ljName l, "lalbums" .= ljAlbums l, "lplayed" .= ljPlayed l, "lrows" .= ljRows l, "lversions" .= ljVersions l]

data ParamsJ = ParamsJ
  { timeStamp :: Text
  , params :: MenuParams
  }
  deriving (Eq, Show, Generic)
instance ToJSON ParamsJ

data ReqJ = ReqJ
  { reqTime :: Text
  , reqInfo :: Text
  , reqResult :: Int
  }
  deriving (Eq, Show, Generic)
instance ToJSON ReqJ

type ClutterAPI =
  API4
    :<|> API5
    :<|> API6
    :<|> API7
    :<|> API8
    :<|> API9
    :<|> API10
    :<|> API11
    :<|> API12
    :<|> API13
    :<|> API14
    :<|> API15
    :<|> API16
    :<|> API17
    :<|> API18
    :<|> API19
    :<|> API20
    :<|> API21
    :<|> API22
    :<|> API23
    :<|> API24
    :<|> API25
    :<|> API26
    :<|> API27
    :<|> API28
    :<|> Raw

clutterAPI :: Proxy ClutterAPI
clutterAPI = Proxy

-- add "Middleware", see
-- https://mmhaskell.com/blog/2018/10/8/stuck-in-the-middle-adding-middleware-to-a-servant-server
-- where we modify the response header such that it includes CORS header Access-Control-Allow-Origin: *
--
addAllOriginsMiddleware :: Application -> Application
addAllOriginsMiddleware baseApp req responseFunc = baseApp req (responseFunc . addOriginsAllowed)

-- addAllOriginsMiddleware baseApp = \req responseFunc -> baseApp req (responseFunc . addOriginsAllowed)

addOriginsAllowed :: Response -> Response
addOriginsAllowed =
  mapResponseHeaders $
    (:) ("Access-Control-Allow-Origin", "*")

---
--- keep a rebuilt frontend bundle (or stylesheet) from being served out of a stale
--- browser cache. With no Cache-Control at all the browser is free to invent a
--- freshness lifetime from the file's age (~10% of it), so weeks after a build a
--- plain reload can still run the old index.js. "no-cache" does not disable the
--- cache, it only forces revalidation -- and the static file server answers
--- If-Modified-Since with a 304, so the cost is one conditional request.
---
addNoCacheMiddleware :: Application -> Application
addNoCacheMiddleware baseApp req responseFunc =
  baseApp req (responseFunc . if isAssetPath (pathInfo req) then addNoCache else id)

isAssetPath :: [Text] -> Bool
isAssetPath ps = case reverse ps of
  (p : _) -> any (`T.isSuffixOf` p) [".js", ".css"]
  [] -> False

addNoCache :: Response -> Response
addNoCache =
  mapResponseHeaders $
    (:) ("Cache-Control", "no-cache")

-- (:) ("Content-Security-Policy", "navigate-to * ")

-- type AppM = ReaderT Env Handler defined in Types.hs
nt :: Env -> (ReaderT Env) Handler a -> Handler a
nt env x = x `runReaderT` env

app :: Env -> Application
app = appWith "static"

appWith :: FilePath -> Env -> Application
appWith sd env = addAllOriginsMiddleware . addNoCacheMiddleware $ serve clutterAPI (hoistServer clutterAPI (`runReaderT` env) (clutterServer sd))

clutterServer :: FilePath -> ServerT ClutterAPI AppM
clutterServer sd =
  (serveAlbumq :<|> serveAlbumrefresh)
    :<|> serveAlbumsq
    :<|> serveParamsq
    :<|> serveReq
    :<|> serveAlbump
    :<|> serveApp
    :<|> serveListenedq
    :<|> serveNodeplay
    :<|> serveNodectl
    :<|> (servePlayers :<|> serveDac :<|> serveNowplaying :<|> serveNowart :<|> serveSignal :<|> serveShow :<|> serveTrackalbum)
    :<|> serveAlbumxq
    :<|> serveAlbumtq
    :<|> serveAlbumdrop
    :<|> serveAlbumkeep
    :<|> serveAlbumlink
    :<|> serveAlbumstream
    :<|> serveReviewq
    :<|> (serveAlbumskip :<|> serveAlbumnotsame)
    :<|> serveAlbumskeep
    :<|> serveNodeplayfiles
    :<|> (serveAlbumjoin :<|> serveAlbumsplit :<|> serveAlbumlead :<|> serveAlbumfind :<|> serveCatfind False :<|> serveCatfind True :<|> serveSearch)
    :<|> (serveAlbumtag :<|> serveAlbumrate :<|> serveCurated :<|> serveAlbumplace :<|> servePlace)
    :<|> (serveAlbumref :<|> serveAlbumrefq)
    :<|> serveAlbumupdate
    :<|> serveTidaladd
    :<|> serveDirectoryFileServer sd
 where
  decodeListQuery :: Text -> Maybe Text -> Maybe Text -> [Text] -> AppM (V.Vector RowL)
  decodeListQuery ln msb mso fs = do
    -- listName sortBy sortOrder focusItems
    env <- ask

    -- get ids from either list or tags (#tag)
    ly <- readIORef (layerR env)
    am <- readIORef (albumsR env)
    keys0 <- case T.stripPrefix "#" ln of
      Just tag -> envGetTag tag
      Nothing -> V.toList <$> getList env ln
    -- the CDR folder in the order of the CD box, where every CDR sits: by its slot
    -- (Env.slotsR), records without one last; the folder's
    -- own order is Discogs'. (The box holds CDs and DVDs too, so the box list stays the
    -- place list and CDR the medium.)
    slots <- (\ks -> M.fromList (zip ks [0 :: Int ..])) <$> (asks slotsR >>= readIORef)
    let slot k = M.lookup k slots
        keys = if ln == "CDR" then sortOn (\k -> (isNothing (slot k), slot k)) keys0 else keys0
    -- A shelf list's rows are records, each with its own tags (Collection.shelfIndexTags).
    -- Every other list shows an album once, as its row (its lead version), which matches
    -- on the tags of all its versions; a list of plays (Listened) has a row per play.
    let shelf = pLocList ln || ln == "No place" -- (there too the record itself: a CD without a place, not its album's LP)
        aids'
          | shelf = keys
          | isJust (listenedName ln) = map (rowOf ly) keys
          | otherwise = ordNub (map (rowOf ly) keys)
    ---------------------------------------------------------------------------------
    -- filter with focus if any
    aidset <- focusFilterIn (if shelf then shelfTagsR env else tagsR env) fs (Set.fromList aids')
    let aids = V.mapMaybe (\i -> if i `Set.member` aidset then Just i else Nothing) . V.fromList $ aids'
    ---------------------------------------------------------------------------------
    entitle <- liftIO shownTitles
    let sn = fromMaybe "Default" msb
        so = if mso == Just "Desc" then Desc else Asc
        doSort = getSort env (if sn == "Title" then M.map entitle am else am) sn
    -- a list of one work (Server <store>: <work>) keeps its own order: the recordings' numbers
    work <- case T.stripPrefix "Server " ln of
      Just s | ": " `TX.isInfixOf` s -> Just . Set.fromList . map (J . fst) . M.findWithDefault [] s <$> liftIO workFiles
      _ -> pure Nothing
    case ((\ks -> ((`Set.member` ks), Nothing)) <$> work) <|> versionKind ln of
      Nothing -> pure . V.map (\k -> let i = if shelf then k else nameOf ly k in rowL i i k) . doSort so $ aids
      -- a list of one kind of version: each album on the one it opens on, newest first by
      -- that version's own date, not the lead's (one that is only linked has none: then the
      -- lead's); by artist or title as the other lists
      Just kind -> do
        picked <- versionsToOpen ly am kind (V.toList aids)
        let open k = M.lookup k picked
            date k = fromMaybe "" (mfilter (not . T.null) (albumAdded <$> (open k >>= (`M.lookup` am))) <|> (albumAdded <$> M.lookup k am))
            newestFirst = V.fromList (sortOn (Down . date) (V.toList aids))
            sorted
              | sn == "Default", isJust work = doSort so aids
              | sn `elem` ["Default", "Added"] = case so of Asc -> newestFirst; Desc -> V.reverse newestFirst
              | otherwise = doSort so aids
        pure (V.map (\k -> let i = nameOf ly k in rowL i (fromMaybe i (open k)) k) sorted)

  -- the lists of one kind of version, and which versions those are; for one storage
  -- location of the server its name
  versionKind :: Text -> Maybe (AlbumKey -> Bool, Maybe Text)
  versionKind ln
    | ln == "Tidal" = Just (\case T _ -> True; _ -> False, Nothing)
    | ln == "Apple Music" = Just (isAppleKey, Nothing)
    | ln == "Server" = Just (isFileKey, Nothing)
    | otherwise = (\s -> (isFileKey, Just s)) <$> T.stripPrefix "Server " ln

  -- for each album (by its row's key) the version of that kind to open (LATB 12-24): the best
  -- quality, a favourite on a tie, one gone from its service only if there is no other
  versionsToOpen :: Layer -> Map AlbumKey Album -> (AlbumKey -> Bool, Maybe Text) -> [AlbumKey] -> AppM (Map AlbumKey AlbumKey)
  versionsToOpen ly am (ofKind, mstorage) ks = do
    base <- asks baseR >>= readIORef
    facts <- asks albumFactsR >>= readIORef
    qstore <- liftIO readFileQualities
    let ownTags k = maybe [] albumTags (M.lookup k base)
        there k = maybe True (\s -> ("storage." <> s) `elem` ownTags k) mstorage
        rank k = case k of
          J j -> maybe 0 qualityRank <$> cachedFileQuality qstore j
          _ -> pure (maybe 0 qualityRank (afQuality (ownFacts facts k)))
        score k = do
          q <- rank k
          let has t = t `elem` ownTags k
          pure (q * 2 + (if has "tidal.collection" then 1 else 0) + (if has "tidal.gone" || isJust (afGone (ownFacts facts k)) then 0 else 20))
    fmap (M.fromList . catMaybes) . forM ks $ \k ->
      case [v | v <- allVersionsOf ly k, ofKind v, M.member v am || isStreamKey v, there v] of
        [] -> pure Nothing
        [v] -> pure (Just (k, v))
        vs -> liftIO $ do
          scored <- mapM (\v -> (v,) <$> score v) vs
          pure ((k,) . fst <$> viaNonEmpty head (sortOn (Down . snd) scored))

  -- narrow a set of album ids by focus items: #tag keeps, -#tag drops
  focusFilter :: [Text] -> Set.Set AlbumKey -> AppM (Set.Set AlbumKey)
  focusFilter fs aidset' = asks tagsR >>= \r -> focusFilterIn r fs aidset'

  -- the same with a tags index: an album's row (tagsR) or a record's in a shelf (shelfTagsR)
  focusFilterIn :: IORef (Map Text [AlbumKey]) -> [Text] -> Set.Set AlbumKey -> AppM (Set.Set AlbumKey)
  focusFilterIn index fs aidset' = do
    tm <- readIORef index
    foldM
      ( \s (t, p) ->
          pure
            . ( if p
                  then Set.intersection s
                  else Set.difference s
              )
            . Set.fromList
            $ M.findWithDefault [] t tm
      )
      aidset'
      . map
        ( \t ->
            ( fromMaybe t (T.stripPrefix "-" t)
            , isNothing (T.stripPrefix "-" t)
            )
        )
      . mapMaybe (T.stripPrefix "#")
      $ fs

  -- every play of a year ("all": of every year). Sorted like the other lists: Default is
  -- the list's own order, newest play first; Artist, Title, Added sort the rows by their
  -- album (stable, so plays of one album stay newest first); sortOrder=Desc reverses.
  -- A play of an album clutter does not hold gets one made up from the play, and is
  -- dropped by any focus filter
  serveListenedq :: Text -> Maybe Text -> Maybe Text -> [Text] -> AppM ListenedJ
  serveListenedq y msb mso fs = do
    env <- ask
    es <- readIORef (playsR env)
    ly <- readIORef (layerR env)
    facts <- readIORef (albumFactsR env)
    envr <- envGetEnvr
    entitle <- liftIO shownTitles
    let my = if y == "all" then Nothing else Just y
        rows = second (fmap entitle) <$> listenedRows my es (fmap (rowOfName ly) . lyPlay ly) (albums envr)
        shown = [(e, a) | (e, Just a) <- rows]
    keep <- focusFilter fs (Set.fromList (albumID . snd <$> shown))
    let rows' =
          [ (e, fromMaybe (playAlbum e) ma)
          | (e, ma) <- rows
          , null fs || maybe False ((`Set.member` keep) . albumID) ma
          ]
        sorted = case msb of
          Just "Artist" -> sortOn (albumArtist . snd) rows'
          Just "Title" -> sortOn (albumTitle . snd) rows'
          Just "Added" -> sortOn (Down . albumAdded . snd) rows'
          _ -> rows'
        ordered = if mso == Just "Desc" then reverse sorted else sorted
    pure
      ListenedJ
        { ljName = if y == "all" then "Listened" else "Listened " <> y
        , ljAlbums = [(a, firstPlace (locs envr) (albumID a)) | (_, a) <- ordered]
        , ljPlayed = peTs . fst <$> ordered
        , ljRows = [let k = albumID a; i = nameOf ly k in withLength ly facts (rowL i i k) | (_, a) <- ordered]
        , ljVersions = [versionLabels ly (albums envr) (albumID a) | (_, a) <- ordered]
        }

  serveAlbumsq ::
    Text ->
    Maybe Text ->
    Maybe Text ->
    [Text] ->
    AppM AlbumsJ
  serveAlbumsq ln msb mso fs = do
    rows <- decodeListQuery ln msb mso fs
    envr <- envGetEnvr
    ly <- asks layerR >>= readIORef
    apple <- asks appleR >>= readIORef
    facts <- asks albumFactsR >>= readIORef
    -- a list of one work: the recordings' folder names for titles, since the files' own are all
    -- the work's, or "Unknown Album" (LATB 2026-12-27)
    folderNames <- case T.stripPrefix "Server " ln of
      Just s | ": " `TX.isInfixOf` s -> M.fromList . M.findWithDefault [] s <$> liftIO workFiles
      _ -> pure M.empty
    entitle <- liftIO shownTitles
    let am = albums envr
        folderTitle r a = case rwOpen r of
          J j | Just t <- M.lookup j folderNames -> a{albumTitle = t}
          _ -> entitle a
        -- the Tidal and Apple Music lists show the cover of the version a click opens (LATB
        -- 12-25), the album's where that one has none; title and artist stay the album's
        ownCover r a
          | ln `elem` ["Tidal", "Apple Music"]
          , Just v <- M.lookup (rwOpen r) am <|> M.lookup (rwOpen r) apple
          , not (T.null (albumCover v)) =
              a{albumCover = albumCover v}
          | otherwise = a
        -- in a place's list the position there, else the record's own place
        placeHere k = (placeText <$> find ((== ln) . paList) (M.findWithDefault [] k (locs envr))) <|> firstPlace (locs envr) k
        shown = [(r, folderTitle r (ownCover r a)) | r <- V.toList rows, Just a <- [M.lookup (rwKey r) am]]
    pure
      AlbumsJ
        { listName = ln
        , lalbums = [(a, placeHere (rwKey r)) | (r, a) <- shown]
        , lrows = map (withLength ly facts . fst) shown
        , lversions = [versionLabels ly am (rwKey r) | (r, _) <- shown]
        }

  -- the album as clutter holds it, at once (slice 18): Discogs is asked afterwards, by
  -- the page, through /api/albumrefresh
  -- An album by its id or by any version's key (slice 13b). The answer is always the album
  -- (its row, the lead version's); aid says which version the page is opened on: the one
  -- named, or the row's for an album id and for a version clutter has no details of.
  -- A Tidal album clutter does not hold (a version linked from a record, an id typed in) is
  -- taken into the store first, as update-tidal-albums.py --take does (held from then on,
  -- like a played non-favourite); not one that was removed from clutter: its album opens
  serveAlbumq :: AlbumKey -> AppM AlbumJ
  serveAlbumq i0 = do
    ly0 <- asks layerR >>= readIORef
    held0 <- asks albumsR >>= readIORef
    let i = if M.member i0 held0 then i0 else lyCanon ly0 i0
    case i of
      T n | M.notMember i held0 -> do
        dropped <- liftIO readTidalDropped
        -- an arrival, unless an album has it as a version already (only never fetched)
        let known = any (i `elem`) (M.elems (lyVersions ly0))
        unless (Set.member i dropped) $ void (takeTidal (not known) n)
      -- a release Discogs has and clutter not yet (added since the last refresh), unless the
      -- log knows it as a version of an album that is here
      D _ | M.notMember i held0 && M.notMember (albumRow ly0 i) held0 -> void (envGetAlbum i)
      _ -> pass
    ly <- asks layerR >>= readIORef
    am <- asks albumsR >>= readIORef
    apple <- asks appleR >>= readIORef
    let row = albumRow ly i
        opened = if (M.member i am || M.member i apple) && i `elem` allVersionsOf ly row then i else row
    entitle <- liftIO shownTitles
    pure AlbumJ{aid = opened, album = entitle <$> M.lookup row am}

  -- the row of the album any key names: its id, a version held or not, an Apple Music album
  -- the store's lookup gave it
  albumRow :: Layer -> AlbumKey -> AlbumKey
  albumRow ly k = case k of
    C _ -> rowOfName ly k
    _ -> rowOfName ly (fromMaybe (nameAny ly k) (fst <$> find ((k `elem`) . snd) (M.toList (lyApple ly))))

  -- a Tidal album clutter does not hold: into the album store (the script asks Tidal for
  -- it), then the store is read again; False if Tidal does not have it or the script failed
  -- arrived: it is new to clutter and gets today as its date added (New Arrivals)
  takeTidal :: Bool -> Int -> AppM Bool
  takeTidal arrived n = do
    tmp <- liftIO getTemporaryDirectory
    let fn = tmp <> "/clutter-take-" <> show n <> ".txt"
    liftIO $ TIO.writeFile fn (show n <> "\n")
    ran <- liftIO . try . withStoreLock $ readProcessWithExitCode "python3" (["scripts/update-tidal-albums.py", "--take", fn, "--found-only"] <> ["--arrived" | arrived]) ""
    case ran :: Either SomeException (ExitCode, String, String) of
      Right (ExitSuccess, _, _) -> envTidalReload >> liftIO listsChanged >> pure True
      _ -> pure False

  -- the same for an Apple Music album (scripts/update-apple-albums.py)
  takeApple :: Int -> AppM ()
  takeApple n = do
    ok <- appleScript ["--take", show n]
    when ok envAppleReload

  appleScript :: [String] -> AppM Bool
  appleScript args = do
    ran <- liftIO . try . withStoreLock $ readProcessWithExitCode "python3" ("scripts/update-apple-albums.py" : args) ""
    case ran :: Either SomeException (ExitCode, String, String) of
      Right (ExitSuccess, _, _) -> pure True
      Right (_, _, err) -> liftIO (hPutStrLn stderr ("apple music " <> toString (unwords (map toText args)) <> ": " <> err)) $> False
      Left _ -> pure False

  -- a version with details: an album clutter holds, or one of the Apple Music store with the
  -- Wikipedia links of its album's row
  heldVersion :: AlbumKey -> AppM (Maybe Album)
  heldVersion k = do
    am <- asks albumsR >>= readIORef
    apple <- asks appleR >>= readIORef
    ly <- asks layerR >>= readIORef
    let withLinks a = case M.lookup (albumRow ly k) am of
          Just r -> a{albumWiki = albumWiki r, albumAllMusic = albumAllMusic r, albumArtists = albumArtists r}
          Nothing -> a
    pure (M.lookup k am <|> (withLinks <$> M.lookup k apple))

  serveAlbumrefresh :: AlbumKey -> AppM AlbumJ
  serveAlbumrefresh i0 = keyOf i0 >>= \i -> AlbumJ i <$> envRefreshAlbum i

  serveAlbumxq :: AlbumKey -> Maybe Text -> AppM AlbumXJ
  serveAlbumxq i0 mplayer = do
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    facts <- asks albumFactsR >>= readIORef
    apple <- asks appleR >>= readIORef
    entitle <- liftIO shownTitles
    let i = albumRow ly i0
        -- the album's versions, the lead first: those clutter holds, and the streams that are
        -- only linked. Not a file album gone from the server, nor a stand-in release, unless
        -- it is the row (of an album none of whose versions clutter holds)
        standIns = concat (M.elems (lyStandIns ly))
        vs = ordNub (i : [k | k <- allVersionsOf ly i, k `notElem` standIns, M.member k am || isStreamKey k])
        held = [(k, b) | k <- vs, Just b <- [M.lookup k am]]
    -- the lengths of its records, file and Apple Music albums from the tracks cache, as it is now (the
    -- facts were read at start)
    counted <- liftIO $ M.fromList . catMaybes <$> mapM (\k -> fmap (k,) <$> cachedLength k) [k | k <- vs, isRecordKey k || isFileKey k || isAppleKey k]
    lcs <- asks locsR >>= readIORef
    -- the files' quality, from the tracks cache or the quality store, and which of them the
    -- chosen player can play: the Node those in a share it has indexed (asked for at most
    -- every two minutes), a Lyrion player every file album whose folder clutter knows
    let playerFolder = if isJust (mplayer >>= lmsPlayer) then lmsFolder else nodeFolder
        fileIds = [j | (J j, _) <- held]
    qstore <- liftIO readFileQualities
    fq <- liftIO $ M.fromList <$> mapM (\j -> (\q -> (j, q)) <$> cachedFileQuality qstore j) fileIds
    fnode <- liftIO $ M.fromList <$> mapM (\j -> (\f -> (j, isJust f)) <$> playerFolder j) fileIds
    -- the albums as read: a version's own tags (the album's rows lend theirs to its versions)
    base <- asks baseR >>= readIORef
    let -- a version's own facts, the length and track count as the tracks cache has them now
        factsNow k = case M.lookup k counted of
          Just (s, n) -> let f = ownFacts facts k in f{afLength = s <|> (if afTracks f == Just n || isNothing (afTracks f) then afLength f else Nothing), afTracks = Just n}
          Nothing -> ownFacts facts k
        storageOf b = fromMaybe "" (viaNonEmpty head (mapMaybe (T.stripPrefix "storage.") (albumTags b)))
        members = (let ms = membersOf ly i in if length ms > 1 then ms else []) <> lookupsOf ly i
        bare k =
          VersionJ
            { veKey = k, veHeld = False, veMember = k `elem` members, veTitle = "", veArtist = ""
            , veFormat = "", veUrl = "", veCover = "", veReleased = "", veAdded = ""
            , veTracks = Nothing, veSecs = Nothing, veSecsFrom = Nothing, veQuality = Nothing, veRank = 0
            , veLabel = Nothing, veKind = Nothing, veExplicit = False
            , -- one that is only linked: gone if Tidal did not have it when it was asked for
              veFav = False, veGone = isJust (afGone (ownFacts facts k)), veGoneSince = afGone (ownFacts facts k), veLater = False
            , -- a linked Tidal album plays, held or not
              vePlays = case k of T _ -> isNothing (afGone (ownFacts facts k)); _ -> False
            , vePlaces = [], veStorage = ""
            }
        -- (an Apple Music album has its details from the store of its own)
        versionV k = case M.lookup k am <|> M.lookup k apple of
          Nothing -> bare k
          Just b ->
            let f = factsNow k
                other = standIn facts factsNow vs k
                ownTags = maybe [] albumTags (M.lookup k base)
                has t = t `elem` ownTags
                st = if isFileKey k then storageOf b else ""
                quality = case k of
                  J j -> join (M.lookup j fq)
                  T _ -> afQuality f
                  _ -> Nothing
             in (bare k)
                  { veHeld = True
                  , veTitle = albumTitle (entitle b)
                  , veArtist = albumArtist b
                  , veFormat = if isFileKey k then "Files" <> (if T.null st then "" else " · " <> st) else albumFormat b
                  , veUrl = albumURL b
                  , veCover = albumCover b
                  , veReleased = fromMaybe (albumReleased b) (afReleased f)
                  , veAdded = albumAdded b
                  , veTracks = afTracks f
                  , veSecs = afLength f <|> (fst <$> other)
                  , veSecsFrom = snd <$> other
                  , veQuality = quality
                  , veRank = maybe 0 qualityRank quality
                  , veLabel = afLabel f
                  , veKind = afKind f
                  , veExplicit = afExplicit f
                  , veFav = has "tidal.collection"
                  , veGone = has "tidal.gone" || (isAppleKey k && isJust (afGone f))
                  , veGoneSince = afGone f
                  , veLater = has "tidal.later"
                  , vePlays = case k of
                      T _ -> not (has "tidal.gone")
                      J j -> M.findWithDefault False j fnode
                      _ -> False
                  , vePlaces = M.findWithDefault [] k lcs
                  , veStorage = st
                  }
        candV b = CandV{cvKey = albumID b, cvTitle = albumTitle (entitle b), cvArtist = albumArtist b, cvFormat = if isFileKey (albumID b) then "Files" <> (let st = storageOf b in if T.null st then "" else " · " <> st) else albumFormat b, cvReleased = albumReleased b, cvCover = albumCover b, cvHas = ""}
        -- the albums marked "not the same album" (×)
        excl = M.findWithDefault [] (nameOf ly i) (lyNotSame ly)
        heldFacts = map (factsNow . fst) held
    pure $ case M.lookup i am of
      Just a ->
        AlbumXJ
          { xid = i
          , xname = nameOf ly i
          , xvers = map versionV vs
          , xleadSet = Set.member (nameOf ly i) (lyLeadSet ly)
          , xyear = viaNonEmpty head (sort (mapMaybe afOriginal heldFacts))
          , xstyles = ordNub (concatMap afStyles heldFacts)
          , xartists = ordNubOn taId (concatMap afArtists heldFacts)
          , xrelated = related ly (M.map entitle am) a
          , xcandidates = filter ((`notElem` excl) . nameOf ly . cvKey) (candidatesFor ly am a)
          , xnotsame = mapMaybe (fmap candV . (`M.lookup` am) . rowOfName ly) excl
          , xrefs = lyRefs ly i
          }
      -- not in clutter (an album made up from a play): no details
      Nothing -> AlbumXJ{xid = i, xname = i, xvers = [], xleadSet = False, xyear = Nothing, xstyles = [], xartists = [], xrelated = noRelated, xcandidates = [], xnotsame = [], xrefs = []}

  -- the tracks of one version; the review with them is the album's, whichever version is on
  -- show (concepts.md 2)
  serveAlbumtq :: AlbumKey -> Maybe Text -> AppM AlbumTJ
  serveAlbumtq i0 mrefresh = do
    i <- keyOf i0
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    ma <- heldVersion i
    case ma of
      Nothing -> pure AlbumTJ{tjId = i, tjTracks = Nothing, tjError = "not in the collection"}
      Just a -> do
        r <- liftIO $ albumTracks (isJust mrefresh) (tidalEditions ly am i) a
        case r of
          Right t -> do
            t' <- liftIO $ albumReview (allVersionsOf ly i) t
            pure AlbumTJ{tjId = i, tjTracks = Just t', tjError = ""}
          Left err -> pure AlbumTJ{tjId = i, tjTracks = Nothing, tjError = err}

  serveAlbumdrop :: AlbumKey -> Maybe AlbumKey -> AppM ReqJ
  serveAlbumdrop i0 mfor = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        answer ok info = ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    case (i, M.lookup i am <|> M.lookup (albumRow ly i) am) of
      -- (held, or only linked and not at Tidal any more: the store has an entry for it)
      (T n, Just a) -> do
        ran <- liftIO . try . withStoreLock $ readProcessWithExitCode "python3" (["scripts/update-tidal-albums.py", "--drop", show n] <> concat [["--date-from", show new <> "=" <> show n] | Just (T new) <- [mfor]]) ""
        case ran :: Either SomeException (ExitCode, String, String) of
          Right (ExitSuccess, _, _) -> do
            _ <- envTidalReload
            liftIO $ hPutStrLn stderr ("removed from clutter: " <> show i)
            pure $ answer True ("Removed “" <> albumTitle a <> "” from clutter")
          _ -> pure $ answer False "Could not remove the album (the store was not changed)"
      -- (it is no row: its album is another version's)
      (A n, _) -> do
        name <- maybe (show i) albumTitle <$> heldVersion i
        ok <- appleScript ["--drop", show n]
        if ok
          then do
            envAppleReload
            liftIO $ hPutStrLn stderr ("removed from clutter: " <> show i)
            pure $ answer True ("Removed “" <> name <> "” from clutter")
          else pure $ answer False "Could not remove the album (the store was not changed)"
      (T _, Nothing) -> pure $ answer False "Not in clutter"
      -- a Discogs release leaves clutter when it leaves the Discogs collection
      _ -> pure $ answer False "Only a stream album can be removed here"

  isRecordKey :: AlbumKey -> Bool
  isRecordKey k = case k of
    D _ -> True
    _ -> False

  isFileKey :: AlbumKey -> Bool
  isFileKey k = case k of
    J _ -> True
    _ -> False

  isAppleKey :: AlbumKey -> Bool
  isAppleKey k = case k of
    A _ -> True
    _ -> False

  isStreamKey :: AlbumKey -> Bool
  isStreamKey k = case k of
    T _ -> True
    A _ -> True
    Q _ -> True
    _ -> False

  notAlbumFormat :: Text
  notAlbumFormat = "The collection log is not in the album format yet (scripts/album-layer-migrate.py --write): nothing was linked"

  -- a request may name an album by its id: then its row's key
  keyOf :: AlbumKey -> AppM AlbumKey
  keyOf k = (`heldKey` k) <$> (asks layerR >>= readIORef)

  -- the id of the album a key is a version of, held or not (a stream that is no favourite
  -- may be a version in the log)
  nameAny :: Layer -> AlbumKey -> AlbumKey
  nameAny ly k
    | M.member k (lyName ly) = nameOf ly k
    | otherwise = lyIdOf ly k

  -- The lines that join key o's album to key k's (docs/album-layer-plan.md › Log lines):
  -- one version line into an album the log has an id for; two version lines for two albums
  -- of one version each, under k's computed id, which the log has from then on; a merge (into
  -- k's) for two with ids in the log. So k's album keeps its id, unless only o's is in the
  -- log. alone: o leaves an album it was a version of and joins by itself (a version line
  -- moves it), instead of bringing it along.
  joinLines :: ZonedTime -> Layer -> Bool -> AlbumKey -> AlbumKey -> Album -> FilePath -> IO ()
  joinLines now ly alone k o a fn = do
    let nk = nameAny ly k
        no = nameAny ly o
        logged n = Set.member n (lyIds ly)
        oStays = logged no && not alone
    case () of
      _
       | nk == no -> pure ()
       | logged nk && oStays -> appendMerge fn now no nk a
       | logged nk -> appendVersion fn now nk (lyCanon ly o) a
       | oStays -> appendVersion fn now no (lyCanon ly k) a
       | otherwise -> do
           appendVersion fn now nk (lyCanon ly k) a
           appendVersion fn now nk (lyCanon ly o) a

  -- For a file album: the releases and stream albums it may be a version of, by title --
  -- the same, or one title inside the other ("Mind Maps 6" in "FSOLdigital Presents Mind
  -- Maps 6"), or most words shared -- with a shared artist word breaking ties.
  candidatesFor :: Layer -> Map AlbumKey Album -> Album -> [CandV]
  --
  -- Likewise for a stream album: the albums it may be a version of (a release, a file
  -- album, another edition of the stream); and for a record, other records of the same
  -- title and artist (a second pressing, the CD of a vinyl). Since slice 3 of the album
  -- layer a suggestion joins the two albums (/api/albumjoin); nothing is replaced.
  -- Only for an album's row, and never an album it is a version of already.
  candidatesFor ly am a
    | hidden (albumID a) = []
    | otherwise =
        take 8 . ordNubOn cvKey $
          [ CandV{cvKey = albumID b, cvTitle = albumTitle b, cvArtist = albumArtist b, cvFormat = albumFormat b, cvReleased = albumReleased b, cvCover = albumCover b, cvHas = has b}
          | b <- referenced <> map snd (take 8 (sortOn (Down . fst) scored))
          ]
   where
    -- a record whose release or master an album's Discogs reference names: that album first
    -- (docs/album-layer-plan.md › Discogs references)
    referenced = case albumID a of
      D n ->
        [ b
        | r <- ("release/" <> show n) : ["master/" <> m | m <- mapMaybe (TX.stripPrefix "dm:") (albumWikiKeys a)]
        , nm <- M.findWithDefault [] r (lyRefIndex ly)
        , let k = rowOfName ly nm
        , not (hidden k)
        , nameOf ly k /= nameOf ly (albumID a)
        , Just b <- [M.lookup k am]
        ]
      _ -> []
    -- the stream of that service the other album has already (it stays: a second edition)
    -- (not for a Tidal or Apple album itself: its own id)
    has b = case (albumID a, albumID b) of
      (_, T _) -> ""
      (_, A _) -> ""
      (k, _) | isStreamKey k -> maybe "" keyText (find (sameKind k) (allVersionsOf ly (albumID b)))
      _ -> ""
    -- what the album can be joined to: a record only to an album with a record of the same
    -- Discogs master (by title, an opera's other recordings would all look the same:
    -- Carmen, Aida); anything else to anything
    fits b = case (albumID a, albumID b) of
      (D _, D _) -> not (Set.null (masters a `Set.intersection` masters b))
      (D _, _) -> False
      _ -> True
    isRecord = case albumID a of D _ -> True; _ -> False
    masters x = Set.fromList (filter ("dm:" `TX.isPrefixOf`) (albumWikiKeys x))
    -- shown as another album's row: a version of an album, a key the log reads as another
    hidden k = rowOf ly k /= k
    -- words of two letters or more, and numbers ("Mind Maps 6" is not "Mind Maps 7")
    ws = filter (\w -> T.length w > 1 || TX.all Ch.isDigit w) . T.words . T.map (\c -> if Ch.isAlphaNum c then Ch.toLower c else ' ') . dropBrackets
    dropBrackets t = case T.breakOn "(" t of
      (x, r) | not (T.null r), not (T.null (T.strip x)) -> x
      _ -> t
    ta = ws (albumTitle a)
    aa = Set.fromList (ws (albumArtist a))
    scored =
      [ (s * 2 + (if shared then 1 else 0), b)
      | b <- M.elems am
      , fits b
      , not (hidden (albumID b))
      , nameOf ly (albumID b) /= nameOf ly (albumID a)
      , let tb = ws (albumTitle b)
      , let s = titleScore ta tb
      , let shared = not (Set.null (aa `Set.intersection` Set.fromList (ws (albumArtist b))))
      -- the same title is enough; a title inside a longer one ("The Gold" in "The Gold
      -- Collection", "Chopin", "Blues") or a similar one needs an artist word in common too
      -- (a record: the same master is enough, fits)
      , isRecord || s == 3 || (s >= 1 && shared)
      ]
    titleScore :: [Text] -> [Text] -> Int
    titleScore x y
      | null x || null y = 0
      | x == y = 3
      -- (a title inside a longer one counts only with a shared artist word: see scored)
      | x `L.isInfixOf` y || y `L.isInfixOf` x = 2
      | 5 * Set.size (sx `Set.intersection` sy) >= 3 * Set.size (sx `Set.union` sy) = 1
      | otherwise = 0
     where
      sx = Set.fromList x
      sy = Set.fromList y

  serveAlbumstream :: AlbumKey -> Maybe Text -> Maybe Text -> AppM ReqJ
  serveAlbumstream i0 mref mop = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        answer ok info = ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}
        logged act done = do
          wrote <- liftIO . try $ collectionFile >>= act
          case wrote :: Either SomeException () of
            Left _ -> pure $ answer False "Could not write the collection log (nothing changed)"
            Right () -> done
        name s = case s of
          T n -> "Tidal album " <> show n
          A n -> "Apple Music album " <> show n
          Q q -> "Qobuz album " <> q
          _ -> "stream"
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    -- the album's streams (held or not)
    -- Any version can take a stream (since 12-05): until the album layer, streams were kept
    -- per release or file album, so only those could hold one; now a link is a version line,
    -- and a Tidal-only album takes its Apple Music album like any other.
    let mine = filter isStreamKey (versionsOfKey ly i)
        selfKind s = isStreamKey i && sameKind s i
        -- a Tidal or Apple Music album that is linked is taken into clutter at once (12-22): its row in
        -- Versions has its cover, quality and tracks, and it can be shown and played
        -- One that was removed from clutter comes back: linking it by hand says so (only
        -- opening it by its id does not)
        takeIn s = case s of
          T n | M.notMember s am -> do
            removed <- liftIO readTidalDropped
            if Set.member s removed then untakeTidal n else void (takeTidal False n)
          A n -> do
            removed <- asks appleDroppedR >>= readIORef
            there <- M.member s <$> (asks appleR >>= readIORef)
            if Set.member s removed
              then appleScript ["--undrop", show n] >>= (`when` envAppleReload)
              else unless there (takeApple n)
          _ -> pass
        untakeTidal n = do
          ran <- liftIO . try . withStoreLock $ readProcessWithExitCode "python3" ["scripts/update-tidal-albums.py", "--undrop", show n] ""
          case ran :: Either SomeException (ExitCode, String, String) of
            Right (ExitSuccess, _, _) -> void envTidalReload
            _ -> liftIO $ hPutStrLn stderr ("could not take back T" <> show n)
    case (M.lookup i am, mref >>= parseStreamRef, mop) of
      _ | not (lyFormat ly) -> pure $ answer False notAlbumFormat
      (Nothing, _, _) -> pure $ answer False "Not in clutter"
      (Just a, Just s, Just "link")
        | s `elem` mine || s == i -> pure $ answer False ("Already linked: " <> name s)
        -- another edition of a service the album has a stream of already is one more version
        -- (12-22 on a stream album's page: the Max edition beside the High one; 12-23 on every
        -- page: Books I and II beside a record of both); nothing is replaced, × in Versions
        -- takes one off
        | selfKind s || any (sameKind s) mine ->
            -- the edition added may be a version of another album already (a record with
            -- its files, linked long ago): then the two are one album, and the page says so
            let ns = nameAny ly s
                rest = filter (/= s) (M.findWithDefault [] ns (lyVersions ly))
                along = case ns of
                  C _ | ns /= nameAny ly i && not (null rest) -> ". It already belonged to an album with " <> show (length rest) <> " more versions, so the two are one album now"
                  _ -> ""
             in logged (joinLines now ly False i s a) $ do
                  envReloadLog
                  takeIn s
                  pure $ answer True ("Added " <> name s <> " to “" <> albumTitle a <> "” as another edition" <> along <> " (⋯ on a row takes one off)")
        | otherwise ->
            -- the album's first stream of this service. One that is a version of another
            -- album brings that album along: the same stream, the same album.
            let ns = nameAny ly s
                along = case ns of
                  C _ | ns /= nameAny ly i && any (/= s) (M.findWithDefault [] ns (lyVersions ly)) -> ", together with the album it was a version of (" <> show (length (filter (/= s) (M.findWithDefault [] ns (lyVersions ly)))) <> " more versions; × in Versions takes one off)"
                  _ -> ""
             in logged (joinLines now ly False i s a) $ do
                  envReloadLog
                  takeIn s
                  pure $ answer True ("Linked " <> name s <> " to “" <> albumTitle a <> "”" <> along)
      (Just _, Nothing, _) -> pure $ answer False "Not a Tidal, Apple Music or Qobuz album: paste T<id>, A<id>, Q<id> or a share link"
      _ -> pure $ answer False "op must be link (/api/albumsplit takes a version off)"

  serveAlbumlink :: AlbumKey -> Maybe AlbumKey -> Maybe Text -> AppM ReqJ
  serveAlbumlink i0 mversion mop = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        answer ok info = ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}
        logged act done = do
          wrote <- liftIO . try $ collectionFile >>= act
          case wrote :: Either SomeException () of
            Left _ -> pure $ answer False "Could not write the collection log (nothing changed)"
            Right () -> done
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    case (i, M.lookup i am, mversion, mop) of
      (J _, _, _, _) -> pure $ answer False "A file album cannot stand for another album"
      _ | not (lyFormat ly) -> pure $ answer False notAlbumFormat
      (_, Nothing, _, _) -> pure $ answer False "Not in clutter"
      (_, Just a, Just (J j), Just "link")
        | J j `elem` versionsOfKey ly i -> pure $ answer False "These files are a version of this album already"
        -- The file album leaves the album it was a version of alone, as before, where that
        -- album keeps a record; else (files with their Tidal album, say) it brings that
        -- album along, so that no stream is left behind on its own
        | M.member (J j) am ->
            let rest = filter (/= J j) (versionsOfKey ly (J j))
                alone = any isRecordKey rest
                along = if alone || null rest then "" else ", together with its " <> show (length rest) <> " other versions"
             in logged (joinLines now ly alone i (J j) a) $ do
                  envReloadLog
                  pure $ answer True ("Linked the files to “" <> albumTitle a <> "”" <> along)
        | otherwise -> pure $ answer False "No such file album"
      _ -> pure $ answer False "version must be a file album (J…), op link (/api/albumsplit takes a version off)"

  -- The album layer by hand (docs/album-layer-plan.md › Slices, 3). Each answer carries
  -- the key of the album's row afterwards, the page the album is shown on.
  rowAnswer :: Bool -> Text -> AlbumKey -> AppM RowJ
  rowAnswer ok info k = do
    now <- liftIO getZonedTime
    pure RowJ{rjTime = toText (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now), rjInfo = info, rjResult = if ok then 1 else 0, rjRow = k}

  -- write the lines, read the log again, answer with the row of k's album as it is now
  layerWrite :: (FilePath -> IO ()) -> Text -> AlbumKey -> AppM RowJ
  layerWrite act info k = do
    wrote <- liftIO . try $ collectionFile >>= act
    case wrote :: Either SomeException () of
      Left _ -> rowAnswer False "Could not write the collection log (nothing changed)" k
      Right () -> do
        envReloadLog
        ly <- asks layerR >>= readIORef
        rowAnswer True info (rowOf ly k)

  -- what a version is, for the answers
  versionName :: AlbumKey -> Text
  versionName k = case k of
    D _ -> "the record"
    T _ -> "the Tidal album"
    A _ -> "the Apple Music album"
    Q _ -> "the Qobuz album"
    J _ -> "the file album"
    C _ -> "the album"

  -- the versions of the album a key belongs to, as the page may act on them: without the
  -- stand-in releases (shown as the row of an album none of whose versions clutter holds,
  -- but no version) and the Apple Music albums of the lookup (lookupsOf)
  membersOf :: Layer -> AlbumKey -> [AlbumKey]
  membersOf ly k = filter (`notElem` concat (M.elems (lyStandIns ly))) (versionsOfKey ly k)

  -- the Apple Music albums the album has through the Tidal store's lookup: they can be
  -- taken off, no more
  lookupsOf :: Layer -> AlbumKey -> [AlbumKey]
  lookupsOf ly k = M.findWithDefault [] (nameOf ly k) (lyApple ly)

  -- other's album and aid's are one album: other's joins aid's (a version line, a new id
  -- and two version lines, or a merge into aid's: joinLines). Any two albums -- a file
  -- album to anything, a second edition of a stream, a second record; nothing is
  -- replaced (a version that does not belong is taken off with albumsplit).
  serveAlbumjoin :: AlbumKey -> Maybe AlbumKey -> AppM RowJ
  serveAlbumjoin i0 mo0 = do
    i <- keyOf i0
    mo <- traverse keyOf mo0
    now <- liftIO getZonedTime
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    let n k = length (membersOf ly k)
    case (M.lookup i am, mo, mo >>= (`M.lookup` am)) of
      _ | not (lyFormat ly) -> rowAnswer False notAlbumFormat i
      (Nothing, _, _) -> rowAnswer False "Not in clutter" i
      (_, Nothing, _) -> rowAnswer False "other is missing: the album to join this one" i
      (_, _, Nothing) -> rowAnswer False "The other album is not in clutter" i
      (Just a, Just o, Just b)
        | nameAny ly i == nameAny ly o -> rowAnswer False "These are one album already" i
        | otherwise ->
            layerWrite
              (joinLines now ly False i o a)
              ( (if albumTitle a == albumTitle b then "The two “" <> albumTitle a <> "”" else "“" <> albumTitle b <> "” and “" <> albumTitle a <> "”")
                  <> " are one album now, of " <> show (n i + n o) <> " versions"
              )
              i

  -- version v is taken off aid's album: its own album again (a split line). What was
  -- recorded against v's key goes with it (its plays); what was recorded against the
  -- album's id stays with the album.
  serveAlbumsplit :: AlbumKey -> Maybe AlbumKey -> AppM RowJ
  serveAlbumsplit i0 mv = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    let vs = membersOf ly i
        rest = filter (/= v') vs
        v' = fromMaybe i mv
    case (M.lookup i am, mv) of
      _ | not (lyFormat ly) -> rowAnswer False notAlbumFormat i
      (Nothing, _) -> rowAnswer False "Not in clutter" i
      (_, Nothing) -> rowAnswer False "version is missing: the version to take off" i
      (Just a, Just v)
        -- from the lookup: the split line keeps it off (Collection.buildLayer)
        | v `elem` lookupsOf ly i ->
            layerWrite
              (\fn -> appendSplit fn now v a)
              ("Took " <> versionName v <> " off “" <> albumTitle a <> "”")
              i
        | v `notElem` vs -> rowAnswer False "That is not a version of this album" i
        | length vs < 2 -> rowAnswer False "An album of one version: nothing to take off" i
        -- what was recorded against the album's id (keep mark, lead) stays with the rest:
        -- the rest must be an album clutter shows
        | not (any (`M.member` am) rest) -> rowAnswer False ("The rest of the album is not in clutter's library: take " <> versionName (fromMaybe v (viaNonEmpty head rest)) <> " off instead") i
        | otherwise ->
            layerWrite
              (\fn -> appendSplit fn now v (fromMaybe a (M.lookup v am)))
              ("Took " <> versionName v <> " off “" <> albumTitle a <> "”: an album of its own again")
              -- the page shows the album that remains
              (if v == i then fromMaybe i (find (`M.member` am) rest) else i)

  -- version v leads aid's album (a lead line): the album's title, cover and row are v's.
  -- Without a version: back to the rule (record, Tidal, files, Apple Music, Qobuz).
  serveAlbumlead :: AlbumKey -> Maybe AlbumKey -> AppM RowJ
  serveAlbumlead i0 mv = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    let nm = nameOf ly i
        vs = membersOf ly i
    case (M.lookup i am, mv) of
      _ | not (lyFormat ly) -> rowAnswer False notAlbumFormat i
      (Nothing, _) -> rowAnswer False "Not in clutter" i
      _ | length vs < 2 -> rowAnswer False "An album of one version: it leads itself" i
      (Just a, Just v)
        | v `notElem` vs -> rowAnswer False "That is not a version of this album" i
        | not (M.member v am) -> rowAnswer False "clutter does not hold that version, so it cannot be the album's row" i
        | rowOf ly i == v && Set.member nm (lyLeadSet ly) -> rowAnswer False "That version leads already" v
        | otherwise ->
            layerWrite
              (\fn -> appendLead fn now nm (Just v) a)
              ("Now " <> versionName v <> " leads “" <> albumTitle a <> "”")
              v
      (Just a, Nothing)
        | not (Set.member nm (lyLeadSet ly)) -> rowAnswer False "The album follows the rule already" i
        | otherwise ->
            layerWrite
              (\fn -> appendLead fn now nm Nothing a)
              "The lead follows the rule again (record, Tidal, files, Apple Music, Qobuz)"
              i

  -- a curated tag (my.*) on aid's album, or taken off; written against the album
  -- (Layer.lyMark), and shown on every version
  serveAlbumtag :: AlbumKey -> Maybe Text -> Maybe Bool -> AppM RowJ
  serveAlbumtag i0 mt mv = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    let t = TX.toLower (TX.strip (fromMaybe "" mt))
        okTag = "my." `TX.isPrefixOf` t && TX.length t > 3 && TX.all (\c -> Ch.isAsciiLower c || Ch.isDigit c || c `elem` ("._-" :: String)) t
        v = fromMaybe True mv
    case M.lookup i am of
      _ | not (lyFormat ly) -> rowAnswer False notAlbumFormat i
      Nothing -> rowAnswer False "Not in clutter" i
      Just a
        | not okTag -> rowAnswer False "A curated tag is my. and letters or digits (my.piano)" i
        | v == (t `elem` albumTags a) -> rowAnswer False (if v then "The album has " <> t <> " already" else "The album does not have " <> t) i
        | otherwise ->
            layerWrite
              (\fn -> appendTag fn now (lyMark ly i) t v a)
              ((if v then "Tagged " else "Took off ") <> t)
              i

  -- record k, or a part of it ("DVD", "2nd copy"), is in this place now (Places), at the
  -- position as it is shown there; without a place: in none
  serveAlbumplace :: AlbumKey -> Maybe Text -> Maybe Text -> Maybe Text -> AppM RowJ
  serveAlbumplace k mplace mpos mpart = do
    now <- liftIO getZonedTime
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    fn <- liftIO collectionFile
    ps <- liftIO $ readPlaces fn
    puts <- liftIO $ readPuts fn
    let part = TX.unwords (TX.words (fromMaybe "" mpart))
        want = TX.strip (fromMaybe "" mplace)
        what = if T.null part then "the record" else "“" <> part <> "”"
        place = find (\p -> want `elem` [PL.plId p, placeListName (PL.plId p)]) ps
        others p = [u | (t, (_, u)) <- M.toList puts, t /= (k, part), puPlace u == PL.plId p, M.member (fst t) am]
    case (k, M.lookup k am) of
      (D _, Just a)
        | T.null want, M.notMember (k, part) puts -> rowAnswer False ("Not in a place: " <> what) (rowOf ly k)
        | T.null want -> layerWrite (\f -> appendPlace f now k part Nothing "" a) ("Taken out: " <> what <> " has no place now") k
        | Just p <- place -> do
            done <- layerWrite (\f -> appendPlace f now k part (Just (PL.plId p)) (posFor (PL.plCount p) (others p) (fromMaybe "" mpos)) a) "" k
            at <- find ((== part) . paPart) . M.findWithDefault [] k <$> (asks locsR >>= readIORef)
            pure $ if rjResult done /= 1 then done else done{rjInfo = "Moved " <> what <> " to " <> PL.plName p <> maybe "" (\x -> if T.null (paPos x) then "" else " · " <> paPos x) at}
        | otherwise -> rowAnswer False ("No such place: " <> want) (rowOf ly k)
      (D _, Nothing) -> rowAnswer False "Not in clutter" k
      _ -> rowAnswer False "Only a record has a place" (rowOf ly k)

  -- a place added, renamed (its id stays, so its records do too) or, if empty, removed
  servePlace :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> AppM PlaceDoneJ
  servePlace mop mid mname mgroup = do
    am <- asks albumsR >>= readIORef
    fn <- liftIO collectionFile
    let i0 = TX.strip (fromMaybe "" mid)
        i = fromMaybe i0 (TX.stripPrefix (placeListName "") i0)
        name = fromMaybe "" mname
        group = fromMaybe "" mgroup
        edit = case mop of
          Just "add" -> Just (AddPlace name group)
          Just "name" -> Just (RenamePlace i name group)
          Just "remove" -> Just (RemovePlace i)
          _ -> Nothing
        no info = PlaceDoneJ{pdInfo = info, pdResult = 0, pdList = ""}
    done <- liftIO . try . withStoreLock $ do
      ps <- readPlaces fn
      puts <- readPuts fn
      let taken = Set.fromList [puPlace u | (_, u) <- M.elems puts]
          full = Set.fromList [puPlace u | ((k, _), (_, u)) <- M.toList puts, M.member k am]
      case edit of
        Nothing -> pure (no "op: add, name or remove")
        -- (none read: the file is missing or broken, and must not be written over)
        Just _ | null ps -> pure (no "places.json could not be read: nothing changed")
        Just e -> case editPlaces taken full e ps of
          Left why -> pure (no why)
          Right (p, ps') -> do
            writePlaces fn ps'
            pure PlaceDoneJ{pdInfo = (case e of AddPlace _ _ -> "New place: "; RenamePlace{} -> "The place is now: "; RemovePlace _ -> "Removed: ") <> PL.plName p, pdResult = 1, pdList = placeListName (PL.plId p)}
    case done :: Either SomeException PlaceDoneJ of
      Left _ -> pure (no "Could not write places.json (nothing changed)")
      Right d -> when (pdResult d == 1) envReloadPlaces $> d

  -- the album's rating, 1–5, 0 takes it off. Refused until the log has clutter's ratings
  -- (scripts/import-discogs-curation.py --write): the first rate line makes every rating
  -- clutter's, so a lone one would hide all the ratings from Discogs.
  serveAlbumrate :: AlbumKey -> Maybe Int -> AppM RowJ
  serveAlbumrate i0 ms = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    case (M.lookup i am, ms) of
      _ | not (lyFormat ly) -> rowAnswer False notAlbumFormat i
      _ | not (lyRated ly) -> rowAnswer False "Ratings are still Discogs's: run scripts/import-discogs-curation.py --write first" i
      (Nothing, _) -> rowAnswer False "Not in clutter" i
      (Just a, Just s)
        | s < 0 || s > 5 -> rowAnswer False "stars: 0 to 5" i
        | otherwise ->
            layerWrite
              (\fn -> appendRate fn now (lyMark ly i) s a)
              (if s == 0 then "Rating taken off" else "Rated " <> show s <> "★")
              i
      (Just _, Nothing) -> rowAnswer False "stars: 0 to 5" i

  -- a Discogs release or master that describes aid's album, or taken off; written against
  -- the album (Layer.lyMark). Not for a release that is a record of
  -- the album already (that is a version, not a reference).
  serveAlbumref :: AlbumKey -> Maybe Text -> Maybe Bool -> AppM RowJ
  serveAlbumref i0 mref mv = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    let v = fromMaybe True mv
        md = mref >>= parseDiscogsRef
    case (M.lookup i am, md) of
      _ | not (lyFormat ly) -> rowAnswer False notAlbumFormat i
      (Nothing, _) -> rowAnswer False "Not in clutter" i
      (Just _, Nothing) -> rowAnswer False "Not a Discogs release or master: paste its address on discogs.com" i
      (Just a, Just d)
        | v, AL.DRelease n <- d, isRecordOf ly i (D n) -> rowAnswer False "That release is a record of this album already" i
        | v == (AL.refText d `elem` lyRefs ly i) ->
            rowAnswer False (if v then "The album has Discogs " <> AL.refText d <> " already" else "The album does not have Discogs " <> AL.refText d) i
        | otherwise ->
            layerWrite
              (\fn -> appendRef fn now (lyMark ly i) d v a)
              ((if v then "Added Discogs " else "Took off Discogs ") <> AL.refText d)
              i

  -- what the album's references say, each fetched from Discogs once and then cached;
  -- refresh=1 fetches them again
  serveAlbumrefq :: AlbumKey -> Maybe Text -> AppM [RefJ]
  serveAlbumrefq i0 mrefresh = do
    i <- keyOf i0
    ly <- asks layerR >>= readIORef
    let shown r = case AL.parseRef r of
          Just (AL.DRelease n) -> not (isRecordOf ly i (D n))
          _ -> True
    rs <- forM (filter shown (lyRefs ly i)) $ \r -> do
      res <- liftIO (discogsRef (mrefresh == Just "1") r)
      pure $ case res of
        Right d -> RefJ{rfRef = r, rfUrl = "https://www.discogs.com/" <> r, rfData = Just d, rfError = ""}
        Left err -> RefJ{rfRef = r, rfUrl = "https://www.discogs.com/" <> r, rfData = Nothing, rfError = err}
    -- an album with no cover of its own whose reference now has an image (just fetched): the
    -- albums are derived again, so its list cards show it too (Env.rebuild, slice 11)
    am <- asks albumsR >>= readIORef
    let noCover = maybe False (TX.null . albumCover) (M.lookup i am)
    when (noCover && any (isJust . (>>= drCover) . rfData) rs) rebuild
    pure rs

  -- a release that is one of the album's records (a version), not a stand-in read as it
  isRecordOf :: Layer -> AlbumKey -> AlbumKey -> Bool
  isRecordOf ly i k = k `elem` versionsOfKey ly i && k `notElem` concat (M.elems (lyStandIns ly))

  -- the curated tags clutter offers (curated-tags.json, then those in use it does not
  -- name), with how many albums of the list All have each
  serveCurated :: AppM [CuratedJ]
  serveCurated = do
    tix <- asks tagsR >>= readIORef
    ly <- asks layerR >>= readIORef
    am <- asks albumsR >>= readIORef
    let used = [t | t <- M.keys tix, "my." `TX.isPrefixOf` t]
        rows t = length (ordNub [nameOf ly k | k <- M.findWithDefault [] t tix, not (maybe False storeOnly (M.lookup k am))])
    ts <- liftIO (readCurated used)
    pure [CuratedJ{ctTag = cuTag c, ctName = cuName c, ctCount = rows (cuTag c), ctMenu = cuMenu c, ctNot = cuNot c} | c <- ts]

  -- "Update this album" (Slice 10): the album's versions asked for again, each at its source;
  -- the answer says per source what changed, and names the album's row afterwards
  serveAlbumupdate :: AlbumKey -> AppM RowJ
  serveAlbumupdate i0 = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    ly0 <- asks layerR >>= readIORef
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        keys = ordNub (versionsOfKey ly0 i <> [i])
        js = [j | J j <- keys]
        ts = [n | T n <- keys]
        ds = [k | k@(D _) <- keys]
        as = ordNub [n | A n <- keys <> lookupsOf ly0 i]
        lastLine = viaNonEmpty last . filter (not . TX.null) . TX.lines . toText
        script args = liftIO . try . withStoreLock $ readProcessWithExitCode "python3" args ""
        -- what a script said: its lines but the summary, else why it failed
        said :: Text -> Either SomeException (ExitCode, String, String) -> (Bool, [Text])
        said what = \case
          Right (ExitSuccess, out, _) -> (True, drop1End (filter (not . TX.null) (TX.lines (toText out))))
          Right (ExitFailure _, out, err) -> (False, drop1End (filter (not . TX.null) (TX.lines (toText out))) <> [what <> ": " <> fromMaybe "failed" (lastLine err)])
          Left _ -> (False, [what <> ": could not be run"])
        drop1End xs = take (length xs - 1) xs
    -- file albums: their entries at Jellyfin, then the store taken in again
    (jOk, jNotes) <-
      if null js then pure (True, []) else do
        r <- script ("scripts/update-jellyfin-albums.py" : concatMap (\j -> ["--album", toString j]) js)
        _ <- envJellyfinReload
        pure (said "Jellyfin" r)
    -- their files' quality: the tracks again where they are cached (so the cache and the
    -- page agree), else Jellyfin's tracks alone into the quality store
    am1 <- asks albumsR >>= readIORef
    qNotes <- liftIO $ forM js $ \j -> case M.lookup (J j) am1 of
      Nothing -> pure Nothing
      Just a -> do
        cached <- isJust <$> cachedFileQuality mempty j
        if cached
          then albumTracks True (tidalEditions ly0 am1 (J j)) a <&> either (\_ -> Just ("J" <> j <> ": tracks not fetched")) (const Nothing)
          else fetchFileQuality j >>= \case
            Right q -> writeFileQualities (M.singleton j (fromMaybe "" q)) $> Nothing
            Left _ -> pure (Just ("J" <> j <> ": quality not fetched"))
    -- Tidal albums: their records at Tidal (those clutter holds), then the store again
    (tOk, tNotes) <-
      if null ts then pure (True, []) else do
        r <- script ("scripts/update-tidal-albums.py" : concatMap (\n -> ["--album", show n]) ts)
        _ <- envTidalReload
        pure (said "Tidal" r)
    -- records: Discogs asked whether the release changed (as when a page opens)
    dAnswers <- forM ds $ \k -> envRefreshAlbumE k <&> \case
      Right (Just _) -> (True, keyText k <> ": changed on Discogs, updated")
      Right Nothing -> (True, keyText k <> ": unchanged")
      Left why -> (False, keyText k <> ": " <> why)
    let dNotes = map snd dAnswers
        dOk = all fst dAnswers
        qOk = all isNothing qNotes
    -- Apple Music albums: Apple asked for them again, in one request
    (aOk, aNotes) <-
      if null as then pure (True, []) else do
        r <- script ("scripts/update-apple-albums.py" : concatMap (\n -> ["--album", show n]) as)
        envAppleReload
        pure (said "Apple Music" r)
    ly <- asks layerR >>= readIORef
    am2 <- asks albumsR >>= readIORef
    let -- a version as the Versions block names it: "Files · imspl", "Tidal", "CD"
        labelOf k = case (k, M.lookup k am2) of
          (J _, Just a) -> "Files" <> maybe "" (" · " <>) (viaNonEmpty head (mapMaybe (T.stripPrefix "storage.") (albumTags a)))
          (J _, Nothing) -> "Files"
          (T _, _) -> if length ts > 1 then "Tidal " <> keyText k else "Tidal"
          (A _, _) -> if length as > 1 then "Apple Music " <> keyText k else "Apple Music"
          (D _, Just a) -> T.strip (fromMaybe (albumFormat a) (viaNonEmpty head (TX.splitOn "," (albumFormat a))))
          _ -> keyText k
        relabel t = fromMaybe t (viaNonEmpty head [labelOf k <> ":" <> rest | k <- ordNub (keys <> map A as), Just rest <- [T.stripPrefix (keyText k <> ":") t]])
        notes = map relabel (jNotes <> catMaybes qNotes <> tNotes <> dNotes <> aNotes)
        info = "Updated this album" <> (if null notes then "" else ": " <> TX.intercalate "; " notes)
    liftIO $ hPutStrLn stderr (toString info)
    pure RowJ{rjTime = dtl, rjInfo = info, rjResult = if jOk && tOk && qOk && dOk && aOk then 1 else 0, rjRow = rowOf ly i}

  -- any album row whose title and artist have all the words asked for (SearchWords), not aid's
  -- own album; at most 20, by title. An id (C, D, T, A, J …) of an album clutter has finds that
  -- album; a bare number stays a word
  serveAlbumfind :: AlbumKey -> Maybe Text -> AppM [CandV]
  serveAlbumfind i0 mq = do
    i <- keyOf i0
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    let me = nameAny ly i
        candOf b = CandV{cvKey = albumID b, cvTitle = albumTitle b, cvArtist = albumArtist b, cvFormat = albumFormat b, cvReleased = albumReleased b, cvCover = albumCover b, cvHas = ""}
        q = T.strip (fromMaybe "" mq)
        byId = do
          k <- if TX.all Ch.isDigit q then Nothing else parseKey q
          M.lookup (rowOf ly (heldKey ly k)) am
    pure $ case (byId, searchFor q) of
      (Just b, _) -> [candOf b | nameAny ly (albumID b) /= me]
      (_, Nothing) -> []
      (_, Just hit) ->
        map candOf . take 20 . sortOn (\b -> (TX.toLower (albumTitle b), TX.toLower (albumArtist b))) $
          [b | b <- M.elems am, rowOf ly (albumID b) == albumID b, hit (albumTitle b <> " " <> albumArtist b), nameAny ly (albumID b) /= me]

  serveSearch :: Maybe Text -> AppM SearchJ
  serveSearch mq = do
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    entitle <- liftIO shownTitles
    let q = fromMaybe "" mq
        rows = searchAlbums ly am entitle q
        people = searchArtists ly am q
        kinds b = case ordNub (map vlLabel (versionLabels ly am (albumID b))) of
          [] | J _ <- albumID b -> "Files" <> maybe "" (" · " <>) (viaNonEmpty head (mapMaybe (TX.stripPrefix "storage.") (albumTags b)))
             | otherwise -> fromMaybe (albumFormat b) (viaNonEmpty head (TX.splitOn "," (albumFormat b)))
          ls -> TX.intercalate ", " ls
        hitOf b0 =
          let b = entitle b0
           in CandV{cvKey = nameOf ly (albumID b), cvTitle = albumTitle b, cvArtist = albumArtist b, cvFormat = kinds b0, cvReleased = albumReleased b, cvCover = albumCover b, cvHas = ""}
    pure
      SearchJ
        { srQ = q
        , srTotal = length rows
        , srAlbums = map hitOf (take 200 (mapMaybe (`M.lookup` am) rows))
        , srArtists = map (uncurry ArtistHit) (take 5 people)
        , srArtistsTotal = length people
        }

  -- the album's title and artist (the lead's), the length and track count of the version on show
  -- (atApple: Apple's catalogue, else Tidal's)
  serveCatfind :: Bool -> AlbumKey -> Maybe Text -> Maybe AlbumKey -> Maybe Text -> AppM CatFindJ
  serveCatfind atApple i0 mq mon mall = do
    i <- keyOf i0
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    base <- asks baseR >>= readIORef
    facts <- asks albumFactsR >>= readIORef
    case M.lookup (rowOf ly i) am of
      Nothing -> pure CatFindJ{cfWords = "", cfHits = [], cfError = "Not in clutter"}
      Just a -> do
        apple <- asks appleR >>= readIORef
        let vs = allVersionsOf ly i
            shown = fromMaybe i (mfilter (`elem` vs) mon)
            f = ownFacts facts shown
        counted <- if isRecordKey shown || isFileKey shown || isAppleKey shown then liftIO (cachedLength shown) else pure Nothing
        let gone k = maybe False (("tidal.gone" `elem`) . albumTags) (M.lookup k base)
            -- an Apple Music version that Apple still has: then its barcode need not be asked for
            onApple = or [M.member k apple && isNothing (afGone (ownFacts facts k)) | k@(A _) <- vs]
            asked k = if atApple then not onApple else gone k
            byLookup k = [n | atApple, (n, ks) <- M.toList (lyApple ly), k `elem` ks, n /= nameOf ly i]
            want =
              Want
                { waArtists = case map arName (albumArtists a) of
                    [] -> TX.splitOn ", " (albumArtist a)
                    ns -> ns
                , waTitle = albumTitle a
                , waTracks = (snd <$> counted) <|> afTracks f
                , waSecs = (counted >>= fst) <|> afLength f
                , waBarcodes = [c | k@(T _) <- vs, asked k, Just c <- [afUpc (ownFacts facts k)]]
                }
            hitJ (h, coded, kind) =
              let k = (if atApple then A else T) (hiId h)
               in CatHitJ
                    { chKey = k
                    , chTitle = hiTitle h
                    , chArtist = TX.intercalate ", " (hiArtists h)
                    , chReleased = hiReleased h
                    , chTracks = hiTracks h
                    , chSecs = hiSecs h
                    , chQuality = fromMaybe "" (hiQuality h)
                    , chCover = maybe "" (\c -> if atApple then c else "https://resources.tidal.com/images/" <> TX.replace "-" "/" c <> "/320x320.jpg") (hiCover h)
                    , chExplicit = hiExplicit h
                    , chKind = case kind of Plain -> ""; Special -> "special edition"; Edited -> "radio edit"; Clean -> "clean version"
                    , chBarcode = coded
                    , chHere = k `elem` vs
                    , chElse = k `notElem` vs && (M.member k am || length (versionsOfKey ly k) > 1)
                    , chFrom = maybe "" albumTitle (viaNonEmpty head (byLookup k) >>= \n -> M.lookup (rowOfName ly n) am)
                    }
        (ws, r) <- liftIO $ (if atApple then findOnApple else findOnTidal) (isJust mall) mq want
        pure $ case r of
          Left e -> CatFindJ{cfWords = ws, cfHits = [], cfError = e}
          Right hs -> CatFindJ{cfWords = ws, cfHits = map hitJ hs, cfError = ""}

  serveAlbumkeep :: AlbumKey -> Maybe Text -> AppM ReqJ
  serveAlbumkeep i0 mv = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        answer ok info = ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}
        mark = case mv of
          Just "yes" -> Just (Just True, "Kept")
          Just "no" -> Just (Just False, "Marked as not for me")
          Just "unset" -> Just (Nothing, "Mark taken off")
          _ -> Nothing
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    case (M.lookup i am, mark) of
      (Nothing, _) -> pure $ answer False "Not in clutter"
      (_, Nothing) -> pure $ answer False "value must be yes, no or unset"
      (Just a, Just (m, said)) -> do
        -- against the album (Layer.lyMark)
        wrote <- liftIO . try $ collectionFile >>= \fn -> appendMark fn now (lyMark ly i) a m
        case wrote :: Either SomeException () of
          Left _ -> pure $ answer False "Could not write the collection log (nothing changed)"
          Right () -> do
            envReloadLog
            liftIO $ hPutStrLn stderr ("keep mark: " <> show i <> " " <> fromMaybe "?" (toString <$> mv))
            pure $ answer True (said <> ": “" <> albumTitle a <> "”")

  -- The inventory's matches that were not linked by themselves (2026-11-25): not
  -- "sure" (the artist differs, or only the title agrees), or several albums fit (the vinyl
  -- and the CD). Read from its TSV (CLUTTER_INVENTORY, else
  -- ~/Sync/clutter/link-candidates.tsv: with the stores, not in cache/) when asked for; a file album the log has
  -- decided (link, unlink, skip) or clutter does not hold is left out. Candidates: the
  -- inventory's choice -- a Tidal album a release has goes to that release -- then the
  -- title rule of the file album's page ("Same album as…"), five at most.
  serveReviewq :: AppM ReviewJ
  serveReviewq = do
    tsv <- liftIO inventoryFile
    got <- liftIO . try $ decodeUtf8 <$> readFileBS tsv
    case got :: Either SomeException Text of
      Left _ -> pure ReviewJ{rvRows = [], rvDone = 0, rvError = "No inventory: " <> toText tsv <> " (run scripts/jellyfin-inventory.py)"}
      Right body -> do
        ly <- asks layerR >>= readIORef
        -- decided: a line for it in the log, or a version of an album with others
        logged <- liftIO $ collectionFile >>= reviewedFiles
        let decided = logged <> Set.fromList [j | (J j, n) <- M.toList (lyName ly), length (M.findWithDefault [] n (lyVersions ly)) > 1]
        -- the inventory has the ids of its day; a folder moved since has a new one
        moves <- liftIO $ collectionFile >>= readMoves
        am <- asks albumsR >>= readIORef
        let rows = case map (TX.dropWhileEnd (== '\r')) (TX.lines body) of
              (h : ls) ->
                let cols = TX.splitOn "\t" h
                 in [M.fromList (zip cols (TX.splitOn "\t" l)) | l <- ls, not (TX.null (TX.strip l))]
              [] -> []
            col r c = M.findWithDefault "" c r
            unsure r = col r "grade" /= "sure" || not (TX.null (col r "flag"))
            open = filter unsure rows
            jid r = followMove moves (TX.toLower (col r "id"))
            done = length [() | r <- open, jid r `Set.member` decided]
            -- the row of the album this stream is a version of, if it is one
            holderOf s
              | M.member s am = Just (rowOf ly s)
              | otherwise = rowOf ly <$> (viaNonEmpty head . snd =<< find ((s `elem`) . snd) (M.toList (lyVersions ly)))
            proposal r = do
              k <- parseKey (col r "match")
              let k' = fromMaybe k (holderOf k)
              b <- M.lookup k' am
              pure CandV{cvKey = k', cvTitle = albumTitle b, cvArtist = albumArtist b, cvFormat = albumFormat b, cvReleased = albumReleased b, cvCover = albumCover b, cvHas = ""}
            why r = case (col r "grade", col r "flag") of
              ("sure", f) -> f <> " fit — the inventory chose one"
              ("likely", "") -> "the artist differs a little"
              ("likely", f) -> "the artist differs a little; " <> f
              (_, "") -> "only the title agrees"
              (_, f) -> "only the title agrees; " <> f
            rank r = case col r "grade" of
              "likely" -> 0 :: Int
              "sure" -> 1
              _ -> 2
            row r = do
              let j = jid r
              guard (not (j `Set.member` decided))
              f <- M.lookup (J j) am
              -- (the review links with albumlink: no other file album as the target)
              let cands = take 5 (L.nubBy ((==) `on` cvKey) (maybeToList (proposal r) <> filter (not . isFileKey . cvKey) (candidatesFor ly am f)))
              pure
                ( (rank r, TX.toLower (albumArtist f))
                , ReviewRow
                    { rrKey = J j
                    , rrTitle = albumTitle f
                    , rrArtist = albumArtist f
                    , rrYear = col r "year"
                    , rrMins = col r "mins"
                    , rrStorage = fromMaybe "" (viaNonEmpty head (mapMaybe (TX.stripPrefix "storage.") (albumTags f)))
                    , rrFolder = fromMaybe "" (viaNonEmpty last (filter (not . TX.null) (TX.splitOn "/" (col r "path"))))
                    , rrUrl = albumURL f
                    , rrWhy = why r
                    , rrCands = cands
                    }
                )
        pure ReviewJ{rvRows = map snd (sortOn fst (mapMaybe row open)), rvDone = done, rvError = ""}

  serveAlbumskip :: AlbumKey -> AppM ReqJ
  serveAlbumskip i = do
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        answer ok info = ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}
    am <- asks albumsR >>= readIORef
    case (i, M.lookup i am) of
      (J _, Just f) -> do
        wrote <- liftIO . try $ collectionFile >>= \fn -> appendSkip fn now f
        case wrote :: Either SomeException () of
          Left _ -> pure $ answer False "Could not write the collection log (nothing changed)"
          Right () -> pure $ answer True ("Skipped “" <> albumTitle f <> "”")
      (J _, Nothing) -> pure $ answer False "No such file album"
      _ -> pure $ answer False "Only a file album (J…) is skipped"

  serveAlbumnotsame :: AlbumKey -> Maybe AlbumKey -> Maybe Text -> AppM ReqJ
  serveAlbumnotsame i0 mcand mop = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        answer ok info = ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}
        excluded = mop /= Just "undo"
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    case (M.member i am, mcand >>= (`M.lookup` am)) of
      (False, _) -> pure $ answer False "Not in clutter"
      (_, Nothing) -> pure $ answer False "No such suggestion (cand=…)"
      (True, Just c) -> do
        wrote <- liftIO . try $ collectionFile >>= \fn -> appendNotSame fn now (lyMark ly i) (lyMark ly (albumID c)) c excluded
        case wrote :: Either SomeException () of
          Left _ -> pure $ answer False "Could not write the collection log (nothing changed)"
          Right () -> envReloadLog >> pure (answer True ((if excluded then "Not suggested again: “" else "Suggested again: “") <> albumTitle c <> "”"))

  -- the keep mark for many albums: those clutter holds and whose mark is not that already
  serveAlbumskeep :: Maybe Text -> [AlbumKey] -> AppM ReqJ
  serveAlbumskeep mv keys0 = do
    keys <- mapM keyOf keys0
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        answer ok info = ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}
        mark = case mv of
          Just "yes" -> Just (Just True, "Kept ")
          Just "no" -> Just (Just False, "Marked as not for me: ")
          Just "unset" -> Just (Nothing, "Mark taken off ")
          _ -> Nothing
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    case mark of
      Nothing -> pure $ answer False "value must be yes, no or unset"
      Just (m, said) -> do
        -- one line per album (two versions of one album selected: one mark)
        let byAlbum = M.fromListWith (\_ earlier -> earlier) [(nameOf ly k, a) | k <- ordNub keys, Just a <- [M.lookup k am]]
            todo = M.toList (M.filterWithKey (\nk _ -> M.lookup nk (lyKeep ly) /= m) byAlbum)
            n = length todo
            counted c = show c <> (if c == 1 then " album" else " albums")
            -- selected albums whose mark was that already, or keys clutter does not hold
            same = length (ordNub keys) - length [() | k <- ordNub keys, M.member k am] + M.size byAlbum - n
            rest = if same > 0 then " (" <> show same <> " as before or not in clutter)" else ""
        if null todo
          then pure $ answer True ("Nothing to change" <> rest)
          else do
            wrote <- liftIO . try $ collectionFile >>= \fn -> forM_ todo (\(_, a) -> appendMark fn now (lyMark ly (albumID a)) a m)
            case wrote :: Either SomeException () of
              -- lines written before the failure are in the log and count at the next start
              Left _ -> pure $ answer False "Could not write the collection log"
              Right () -> do
                envReloadLog
                liftIO $ hPutStrLn stderr ("keep mark: " <> show n <> " albums " <> fromMaybe "?" (toString <$> mv))
                pure $ answer True (said <> counted n <> rest)

  serveParamsq :: AppM ParamsJ
  serveParamsq = do
    now <- liftIO getZonedTime -- `debugId`
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
    ms <- envUpdateMenuParams
    let sj =
          ParamsJ
            { timeStamp = dtl
            , params = ms
            }
    pure sj

  serveReq :: Maybe Text -> AppM ReqJ
  serveReq r = do
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
    let sj =
          ReqJ
            { reqTime = dtl
            , reqInfo = fromMaybe "" r
            , reqResult = 1
            }
    -- each update runs through the refresh of its source (src/Refresh.hs): one at a time,
    -- never two of the same source; the answer says what came in or why it failed
    env <- ask
    let answer = \case
          Right m -> sj{reqInfo = m}
          Left e -> sj{reqInfo = e, reqResult = 0}
    case r of
      -- Discogs: the collection, folders and lists anew (about a minute)
      Just "update" -> answer <$> liftIO (refreshGuarded (runSource env) Discogs)
      -- Tidal: token, favourites, Save for later, the album store, new links
      Just "tidal" -> answer <$> liftIO (refreshGuarded (runSource env) Tidal)
      -- the file server: the new albums Jellyfin has
      Just "jellyfin" -> answer <$> liftIO (refreshGuarded (runSource env) Jellyfin)
      -- every album, not only the new ones: minutes (Jellyfin takes about 40 ms per album)
      Just "jellyfinfull" -> answer <$> liftIO (refreshGuarded (const (runApp env (refreshJellyfin ["--full"]))) Jellyfin)
      _ -> liftIO (hPutStrLn stderr ("req: unknown " <> show r)) >> pure sj

  -- "+ Tidal" on an album page: the album into the Tidal collection, then the update from
  -- Tidal, so the album comes back as a favourite with the date it was added
  -- op=remove takes the album off the Tidal favourites again (12-22: also the way to get
  -- rid of a favourite that is gone from Tidal, which Tidal's own pages make hard to find)
  serveTidaladd :: Int -> Maybe Text -> AppM ReqJ
  serveTidaladd tid mop = do
    now <- liftIO getZonedTime
    let sj = ReqJ{reqTime = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now, reqInfo = "", reqResult = 1}
        off = mop == Just "remove"
        done = if off then "Taken off the Tidal favourites" else "Added to the Tidal collection"
    ran <- liftIO . try $ readProcessWithExitCode "python3" (["scripts/tidal-favourite.py"] <> ["--remove" | off] <> [show tid]) ""
    case ran :: Either SomeException (ExitCode, String, String) of
      Left _ -> pure sj{reqInfo = "scripts/tidal-favourite.py could not be run", reqResult = 0}
      Right (ExitFailure _, _, err) -> do
        let e = fromMaybe "Tidal did not take the album" (viaNonEmpty last . filter (not . TX.null) . TX.lines $ toText err)
        liftIO $ hPutStrLn stderr (toString e)
        pure sj{reqInfo = e, reqResult = 0}
      Right (ExitSuccess, _, _) -> do
        -- noted in the store for this one album, and the store read again (12-25: before, the
        -- whole Tidal refresh, 3 to 44 s; the regular one compares with Tidal's list anyway).
        -- The store lock makes it wait for a refresh that is running, which may have read
        -- the favourites before this change: so this is written after it
        noted <- liftIO $ runScript "python3" ["scripts/update-tidal-albums.py", if off then "--unfavourite" else "--favourite", show tid]
        case noted of
          Right _ -> do
            _ <- envTidalReload
            liftIO listsChanged
            pure sj{reqInfo = done}
          Left _ -> do
            env <- ask
            refreshed <- liftIO $ refreshAfter (runSource env) Tidal
            pure $ case refreshed of
              Right _ -> sj{reqInfo = done}
              Left e -> sj{reqInfo = done <> ", but " <> e, reqResult = 0}

  serveNodeplay :: Int -> Maybe Text -> Maybe Text -> AppM ReqJ
  serveNodeplay tid mm mplayer = do
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
    base <- liftIO bluosBase
    (ok, info) <- liftIO $ case mplayer >>= lmsPlayer of
      -- a Lyrion player: its TIDAL plugin loads the whole album from one address
      Just mac -> dacEnsure mplayer >> lmsPlay mac ("tidal://album:" <> show tid) (fromMaybe "replace" mm)
      Nothing -> dacEnsure mplayer >> bluosAdd base tid (fromMaybe "replace" mm)
    liftIO $ hPutStrLn stderr ("nodeplay " <> show tid <> ": " <> toString info)
    pure ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}

  -- the files of an album on the Node: the file album's own title and artist are what the
  -- player has read from the same tags
  serveNodeplayfiles :: AlbumKey -> Maybe Text -> Maybe AlbumKey -> Maybe Text -> AppM ReqJ
  serveNodeplayfiles i0 mm mversion mplayer = do
    i <- keyOf i0
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        answer ok info = ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}
    am <- asks albumsR >>= readIORef
    ly <- asks layerR >>= readIORef
    -- the file album named, one of the album's; else the first of them that clutter holds
    let files = case (i, mversion) of
          (J _, _) -> M.lookup i am
          (_, Just v) -> guard (isFileKey v && v `elem` versionsOfKey ly i) >> M.lookup v am
          _ -> viaNonEmpty head [f | v@(J _) <- versionsOfKey ly i, Just f <- [M.lookup v am]]
    case files of
      Nothing -> pure $ answer False "No files of this album are known to clutter"
      -- a Lyrion player: the album's folder, as the server (on the files' own host) sees it
      Just f | Just mac <- mplayer >>= lmsPlayer -> do
        mfolder <- liftIO $ maybe (pure Nothing) lmsFolder (fileId f)
        (ok, info) <- liftIO $ case mfolder of
          Just folder -> dacEnsure mplayer >> lmsPlay mac folder (fromMaybe "replace" mm)
          Nothing -> pure (False, "clutter does not know the folder of these files")
        liftIO $ hPutStrLn stderr ("nodeplayfiles " <> show (albumID f) <> " on " <> toString mac <> maybe "" (\p -> " (" <> toString p <> ")") mfolder <> ": " <> toString info)
        pure $ answer ok info
      Just f -> do
        base <- liftIO bluosBase
        let mode = fromMaybe "replace" mm
        -- by folder where the player has the album's folder in one of its shares (exact);
        -- else by album and artist tag
        mfolder <- liftIO $ maybe (pure Nothing) nodeFolder (fileId f)
        liftIO $ dacEnsure mplayer
        (ok, info) <- liftIO $ case mfolder of
          Just folder -> bluosAddFolder base folder (albumTitle f) mode
          Nothing -> bluosAddLocal base (albumTitle f) (albumArtist f) mode
        liftIO $ hPutStrLn stderr ("nodeplayfiles " <> show (albumID f) <> maybe " (by tags)" (\p -> " (" <> toString p <> ")") mfolder <> ": " <> toString info)
        pure $ answer ok info

  serveNodectl :: Text -> Maybe Text -> Maybe Int -> AppM ReqJ
  serveNodectl cmd mplayer mto = do
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
    base <- liftIO bluosBase
    -- resuming a player that does not have its DAC: give it the DAC first, else it plays to nothing
    liftIO $ when (cmd `elem` ["toggle", "play", "jump", "optical", "queue"]) (dacEnsure mplayer)
    (ok, info) <- liftIO $ case mplayer >>= lmsPlayer of
      Just mac -> lmsCtl mac cmd mto
      Nothing -> bluosCtl base cmd mto
    liftIO $ hPutStrLn stderr ("nodectl " <> toString cmd <> ": " <> toString info)
    pure ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}

  -- the players ▶ can use: the Node where it answers, then the Lyrion server's players
  servePlayers :: AppM [PlayerJ]
  servePlayers = liftIO $ do
    (okN, nameN) <- bluosName
    lms <- lmsPlayers
    base <- lmsBase
    -- Lyrion's Material web UI, this player chosen, on its Now Playing: page= for the narrow
    -- (mobile) layout, the expandNowPlaying action for the wide one (Material 6.5 reads both)
    dac <- dacConfig
    let src n = dacName <$> mfilter (\d -> n `elem` dacSources d) dac
        web mac = (\b -> toText b <> "/material/?player=" <> mac <> "&page=now-playing&action=expandNowPlaying/true") <$> base
        found = [PlayerJ "node" nameN "BluOS" Nothing (src nameN) | okN] <> [PlayerJ ("lms:" <> mac) name "Lyrion" (web mac) (src name) | (mac, name) <- lms]
    names <- playerNames
    -- under their names of CLUTTER_NAMES and in its order; the others after them
    let place p = fromMaybe (length names) (M.lookup (plName p) (M.fromList (zip (map fst names) [0 ..])))
        ps = [p{plName = shownAs names (plName p)} | p <- sortOn place found]
    hPutStrLn stderr ("players: " <> toString (TX.intercalate ", " (map plName ps)))
    pure ps

  -- the DAC this player feeds: which source has it; take=1 gives it to this player (the
  -- source that had it paused, the USB source's power switched)
  serveDac :: Maybe Text -> Maybe Text -> AppM ReqJ
  serveDac mplayer mtake = do
    now <- liftIO getZonedTime
    let dtl = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
    r <- liftIO $ dacConfig >>= \case
      Nothing -> pure (Left "no DAC configured (CLUTTER_DAC in clutter.env)")
      Just d -> do
        name <- playerName mplayer
        if name `notElem` dacSources d
          then pure (Left (name <> " is not a source of the " <> dacName d))
          else if isJust mtake then dacTake d name else dacHolder d
    names <- liftIO playerNames
    let (ok, info) = either (\e -> (False, e)) ((True,) . shownAs names) r
    liftIO $ hPutStrLn stderr ("dac " <> maybe "" toString mplayer <> (if isJust mtake then " take" else "") <> ": " <> toString info)
    pure ReqJ{reqTime = dtl, reqInfo = info, reqResult = if ok then 1 else 0}

  serveNowplaying :: Maybe Text -> Maybe Text -> AppM NowJ
  serveNowplaying mplayer msince = ask >>= \env -> liftIO (nowPlaying env mplayer msince)

  serveNowart :: Maybe Text -> AppM RawHtml
  serveNowart mplayer =
    liftIO (nowArt mplayer) >>= maybe (lift (throwError err404)) (pure . RawHtml)

  -- the machine: its address without the port
  hostOf addr = TX.dropEnd 1 (TX.dropWhileEnd (/= ':') (show addr))

  serveSignal addr mpage midle mhad mlists = liftIO $ do
    s <- listen (fromMaybe "" mpage) (hostOf addr) (fromMaybe 0 midle) (fromMaybe 0 mhad) (fromMaybe "" mlists)
    pure SignalJ{sgNum = saNum s, sgShow = saShow s, sgLists = saLists s}

  serveShow addr k = do
    now <- liftIO getZonedTime
    ok <- liftIO $ showOn (hostOf addr) (show k)
    liftIO $ hPutStrLn stderr ("show " <> show k <> ": " <> (if ok then "on the open page" else "no page open there"))
    pure
      ReqJ
        { reqTime = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        , reqInfo = if ok then "Shown on the open page" else "No clutter page is open on this machine"
        , reqResult = if ok then 1 else 0
        }

  serveTrackalbum :: Int -> AppM ReqJ
  serveTrackalbum n = liftIO $ do
    now <- getZonedTime
    ran <- try $ readProcessWithExitCode "python3" ["scripts/update-tidal-albums.py", "--track-album", show n] ""
    let found = case ran :: Either SomeException (ExitCode, String, String) of
          Right (ExitSuccess, out, _) -> readMaybe out :: Maybe Int
          _ -> Nothing
    pure
      ReqJ
        { reqTime = toText $ formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
        , reqInfo = maybe ("Tidal gave no album for track " <> show n) (("T" <>) . show) found
        , reqResult = if isJust found then 1 else 0
        }

  serveAlbump :: AlbumKey -> AppM AlbumJ
  serveAlbump i0 = do
    i <- keyOf i0
    -- the album as clutter holds it: a play must not depend on Discogs answering. Only one
    -- it does not hold is asked for
    known <- heldVersion i
    ma <- maybe (envUpdateAlbum i) (pure . Just) known
    logged <- maybe (False <$ liftIO (hPutStrLn stderr ("ERROR played: no album " <> show i <> ", nothing logged"))) updateAlbumsPlayed ma
    -- the album again, now with this play in its dates; none if the play is not in the log
    ma' <- case ma of
      Just a | logged -> Just . fromMaybe a . M.lookup i <$> (asks albumsR >>= readIORef)
      _ -> pure Nothing
    entitle <- liftIO shownTitles
    let aj = case ma' of
          Just a -> AlbumJ{aid = i, album = Just (entitle a)}
          _ -> AlbumJ{aid = i, album = Nothing}
    pure aj

  serveApp :: AppM RawHtml
  serveApp = pure . RawHtml . L.renderBS $ renderApp "Clutter Prototype"

-- the Node's name from /SyncStatus, or why there is none
bluosName :: IO (Bool, Text)
bluosName = do
  base <- bluosBase
  r <- bluosGet base "/SyncStatus"
  pure $ case r of
    Left err -> (False, err)
    -- <SyncStatus … name="lblue" model="N130" modelName="NODE" …>
    Right b -> case T.stripPrefix " name=\"" . snd $ T.breakOn " name=\"" b of
      Just rest | T.takeWhile (/= '"') rest /= "" -> (True, T.takeWhile (/= '"') rest)
      _ -> (False, "Node: no name in /SyncStatus")

-- Lyrion Music Server (formerly Logitech Media Server), the second kind of player
-- (docs/roon-comparison-proposal.md › item 11, built 2026-12-13). Its players -- Squeezelite
-- on a Raspberry Pi, a Transporter -- are steered through the server's JSON-RPC:
-- POST /jsonrpc.js {"method":"slim.request","params":[<player mac>,[<command>…]]}.
-- The address: CLUTTER_LMS (clutter.env); unset or empty, there is no Lyrion server.
lmsBase :: IO (Maybe String)
lmsBase = (\m -> case m of Just "" -> Nothing; other -> other) <$> lookupEnv "CLUTTER_LMS"

-- "lms:<mac>" names a Lyrion player in ?player=; anything else is the Node
lmsPlayer :: Text -> Maybe Text
lmsPlayer p = T.stripPrefix "lms:" p >>= \mac -> if T.null mac then Nothing else Just mac

-- one command to the server ("" as player: the server itself); the reply's "result"
lmsRequest :: Text -> [Text] -> IO (Either Text Value)
lmsRequest mac cmd = do
  mgr <- HC.newManager HC.defaultManagerSettings{HC.managerResponseTimeout = HC.responseTimeoutMicro 8000000}
  lmsRequestOn mgr mac cmd

-- the same over connections that stay open (the watcher asks every second)
lmsRequestOn :: HC.Manager -> Text -> [Text] -> IO (Either Text Value)
lmsRequestOn mgr mac cmd =
  lmsBase >>= \case
    Nothing -> pure (Left "no Lyrion server configured (CLUTTER_LMS in clutter.env)")
    Just base -> do
      r <- try $ do
        req0 <- HC.parseRequest (base <> "/jsonrpc.js")
        let body = encode (object ["id" .= (1 :: Int), "method" .= ("slim.request" :: Text), "params" .= (toJSON mac, cmd)])
            req = req0{HC.method = "POST", HC.requestBody = HC.RequestBodyLBS body, HC.requestHeaders = [("Content-Type", "application/json")]}
        HC.responseBody <$> HC.httpLbs req mgr
      pure $ case r of
        Left (HC.HttpExceptionRequest _ c) -> Left ("Lyrion not reachable at " <> toText base <> ": " <> show c)
        Left e -> Left ("Lyrion: bad request " <> show e)
        Right b -> case eitherDecode b of
          Right (Object o) | Just v <- KM.lookup "result" o -> Right v
          _ -> Left ("Lyrion: unexpected answer " <> TX.take 200 (decodeUtf8 b))

-- the server's connected players: (mac, name); none when it is off or unreachable
lmsPlayers :: IO [(Text, Text)]
lmsPlayers =
  lmsRequest "" ["players", "0", "50"] <&> \case
    Right (Object o)
      | Just (Array ps) <- KM.lookup "players_loop" o ->
          [ (mac, name)
          | Object p <- toList ps
          , Just (String mac) <- [KM.lookup "playerid" p]
          , Just (String name) <- [KM.lookup "name" p]
          , KM.lookup "connected" p == Just (Number 1)
          ]
    _ -> []

-- a player's name and transport state ("play", "pause", "stop") after a command
lmsState :: Text -> IO (Text, Text)
lmsState mac =
  lmsRequest mac ["status", "-", "1"] <&> \case
    Right (Object o) -> (str "player_name" o, str "mode" o)
    _ -> ("Lyrion", "")
 where
  str k o = case KM.lookup k o of Just (String t) -> t; _ -> ""

-- Queue an album and play it: `item` is anything the server takes as a playlist item -- a
-- tidal://album:<id> address (its TIDAL plugin loads the tracks) or a folder of files.
-- The modes as on the Node: replace the queue; now = after the playing song and start it;
-- next = after the playing song; last = at the end.
lmsPlay :: Text -> Text -> Text -> IO (Bool, Text)
lmsPlay mac item mode = do
  let verb = case mode of
        "now" -> "insert"
        "next" -> "insert"
        "last" -> "add"
        _ -> "play"
  r <- lmsRequest mac ["playlist", verb, item]
  case r of
    Left err -> pure (False, err)
    Right _ -> do
      -- an inserted album is loaded in the background; give it a moment before the jump
      when (mode == "now") $ threadDelay 1500000 >> void (lmsRequest mac ["playlist", "index", "+1"])
      name <- shownAs <$> playerNames <*> (fst <$> lmsState mac)
      pure (True, (if name == "" then "Lyrion" else name) <> ": " <> (if mode `elem` ["next", "last"] then "queued" else "playing"))

-- transport: toggle (pause/resume), pause, play, stop, skip (the next track)
lmsCtl :: Text -> Text -> Maybe Int -> IO (Bool, Text)
lmsCtl mac cmd mto = case words' of
  Nothing -> pure (False, "Lyrion: unknown command " <> cmd)
  Just ws -> do
    r <- lmsRequest mac ws
    case r of
      Left err -> pure (False, err)
      Right _ -> do
        (real, mode) <- lmsState mac
        name <- (`shownAs` real) <$> playerNames
        pure (True, (if name == "" then "Lyrion" else name) <> ": " <> (if cmd == "skip" then "next track" else mode))
 where
  words' :: Maybe [Text]
  words' = case cmd of
    "toggle" -> Just ["pause"]
    "pause" -> Just ["pause", "1"]
    "play" -> Just ["play"]
    "stop" -> Just ["stop"]
    "skip" -> Just ["playlist", "index", "+1"]
    -- as a remote's ⏮: to the start of the song, or in its first seconds the one before
    "back" -> Just ["button", "jump_rew"]
    "jump" -> (\n -> ["playlist", "index", show n]) <$> to
    "seek" -> (\n -> ["time", show n]) <$> to
    _ -> Nothing
  to = mfilter (>= 0) mto

-- A DAC fed by several players (2026-12-20): one on USB, whose host can switch its USB
-- power, and others on inputs the DAC falls back to. The Chord Mojo 2 takes USB before coax
-- before optical, and USB wins while it has 5 V, playing or not; so the USB source has the
-- DAC while its power is on, and the (first) other source while it is off.
-- CLUTTER_DAC = "<name>: <USB player>=usb@<ssh host>, <other player>, …", the players by
-- their names (Lyrion's, the Node's); e.g. "Mojo: lmojo=usb@tc@lmojo.local, lblue". The ssh
-- host as ssh takes it, key login without a prompt; its user needs password-less sudo (as
-- piCorePlayer's tc has). Unset: no DAC.
data Dac = Dac {dacName :: Text, dacUsb :: Text, dacUsbHost :: String, dacOthers :: [Text]}

dacSources :: Dac -> [Text]
dacSources d = dacUsb d : dacOthers d

dacConfig :: IO (Maybe Dac)
dacConfig = (>>= parse . toText) <$> lookupEnv "CLUTTER_DAC"
 where
  parse v =
    let (n, rest) = breakOn ":" v
        items = filter (not . T.null) (map T.strip (TX.splitOn "," (TX.drop 1 rest)))
        usbs = [(T.strip p, toString h) | i <- items, let (p, r) = breakOn "=" i, Just h <- [stripPrefix "=usb@" r], not (T.null h)]
        others = [i | i <- items, not ("=" `isInfixOf` i)]
     in case usbs of
          [(p, h)] | not (T.null (T.strip n)) -> Just (Dac (T.strip n) p h others)
          _ -> Nothing

-- which source has the DAC: the USB source while its power is on, else the first other one
dacHolder :: Dac -> IO (Either Text Text)
dacHolder d = fmap (\on -> if on then dacUsb d else fromMaybe "other" (listToMaybe (dacOthers d))) <$> usbPower (dacUsbHost d) Nothing

-- give the DAC to a source: the one that had it paused first (else it plays on unheard -- the
-- Node also feeds the sub), then the USB power switched; the answer is the new holder
dacTake :: Dac -> Text -> IO (Either Text Text)
dacTake d name =
  dacHolder d >>= \case
    Left e -> pure (Left e)
    Right holder
      | holder == name -> pure (Right name)
      | otherwise -> do
          pausePlayer holder
          r <- usbPower (dacUsbHost d) (Just (name == dacUsb d))
          -- a moment for the DAC to lock onto its new input before anything plays
          when (isRight r) (threadDelay 1500000)
          pure (r $> name)

-- before ▶ or resume on a player: give it its DAC, if it is a source of one
dacEnsure :: Maybe Text -> IO ()
dacEnsure mplayer =
  dacConfig >>= \case
    Nothing -> pass
    Just d -> do
      name <- playerName mplayer
      when (name `elem` dacSources d) $
        dacTake d name >>= \r -> hPutStrLn stderr ("dac before play on " <> toString name <> ": " <> either toString toString r)

-- CLUTTER_NAMES = "<player>=<shown name>, …" (e.g. "lmez=Mez, lblue=Node, lmojo=RPi"): what
-- the page calls the players, in the chooser's order. CLUTTER_DAC and everything inside keep
-- the players' own names.
playerNames :: IO [(Text, Text)]
playerNames = maybe [] (parse . toText) <$> lookupEnv "CLUTTER_NAMES"
 where
  parse v = [(T.strip p, T.strip (TX.drop 1 r)) | i <- TX.splitOn "," v, let (p, r) = breakOn "=" i, not (T.null (T.strip (TX.drop 1 r)))]

shownAs :: [(Text, Text)] -> Text -> Text
shownAs names n = fromMaybe n (M.lookup n (M.fromList names))

-- a player's name from its id: a Lyrion player's from the server, else the Node's
playerName :: Maybe Text -> IO Text
playerName mplayer = case mplayer >>= lmsPlayer of
  Just mac -> fst <$> lmsState mac
  Nothing -> snd <$> bluosName

-- pause a player by its name: a Lyrion player, else the Node if it has that name
pausePlayer :: Text -> IO ()
pausePlayer name = do
  lms <- lmsPlayers
  case [mac | (mac, n) <- lms, n == name] of
    mac : _ -> void (lmsRequest mac ["pause", "1"])
    [] -> do
      (ok, nodeN) <- bluosName
      when (ok && nodeN == name) $ bluosBase >>= \b -> void (bluosCtl b "pause" Nothing)

-- The ports' disable files in sysfs (kernel ≥ 5.x): writing 1 turns a port off, its 5 V
-- too where the hub can switch power. On a Pi 4 the VL805's USB 2 ports (hub 1-1) and USB 3
-- ports (root hub 2) share one switched supply, so the power drops only when every one of
-- them is off. Tested on lmojo 2026-12-20: the Mojo 2 then takes the CD transport, and
-- Squeezelite plays on when the power is back. Nothing persists: a reboot powers them on.
usbPortFiles :: Text
usbPortFiles = "/sys/bus/usb/devices/1-1:1.0/1-1-port*/disable /sys/bus/usb/devices/2-0:1.0/usb2-port*/disable"

-- set the power (Just) or only ask (Nothing); the answer is the power afterwards: on while
-- any port is on. Only ports not already in the wanted state are written.
usbPower :: String -> Maybe Bool -> IO (Either Text Bool)
usbPower host mset = do
  let readAll = "cat " <> usbPortFiles
      remote = case mset of
        Nothing -> readAll
        Just wantOn ->
          let v = if wantOn then "0" else "1"
           in "sudo sh -c 'for p in " <> usbPortFiles <> "; do [ \"$(cat \"$p\")\" = " <> v <> " ] || echo " <> v <> " > \"$p\"; done; " <> readAll <> "'"
  r <- try . timeout 20000000 $ readProcessWithExitCode "ssh" ["-o", "BatchMode=yes", "-o", "ConnectTimeout=5", host, toString remote] ""
  pure $ case r of
    Left (e :: SomeException) -> Left ("ssh: " <> show e)
    Right Nothing -> Left ("ssh " <> toText host <> ": no answer")
    Right (Just (ExitSuccess, out, _)) ->
      let vs = T.words (toText out)
       in if null vs then Left ("ssh " <> toText host <> ": no ports") else Right ("0" `elem` vs)
    Right (Just (_, _, err)) -> Left ("ssh " <> toText host <> ": " <> T.strip (toText err))

-- Now Playing (docs/node-player-plan.md): a watcher per player keeps its newest state, and
-- /api/nowplaying answers from it. A watcher starts with the first page that asks and ends
-- when no page has asked for 90 s, so a player nobody looks at is left alone. The Node
-- answers a long poll (its etag) when something changes; a Lyrion player is asked every
-- second. The queue is fetched again only when the player says it is another one.
data Watch = Watch
  { waSlot :: TVar (Maybe Slot) -- Nothing: not answered yet
  , waAsked :: TVar UTCTime -- when a page last asked
  }

data Slot = Slot
  { slSeq :: Text
  , slAt :: UTCTime -- when the player gave slNow (its position is of then)
  , slNow :: Either Text Now -- Left: why the player does not answer
  , slQueue :: [QItem]
  , slKey :: Maybe AlbumKey
  , slCover :: Text
  }

{-# NOINLINE watches #-}
watches :: TVar (Map Text Watch)
watches = unsafePerformIO (newTVarIO mempty)

-- open connections to the players; the Node's long poll waits up to 60 s
{-# NOINLINE watchManager #-}
watchManager :: HC.Manager
watchManager = unsafePerformIO $ newTlsManagerWith tlsManagerSettings{HC.managerResponseTimeout = HC.responseTimeoutMicro 75000000}

playerId :: Maybe Text -> Text
playerId mplayer = maybe "node" ("lms:" <>) (mplayer >>= lmsPlayer)

nowPlaying :: Env -> Maybe Text -> Maybe Text -> IO NowJ
nowPlaying env mplayer msince = do
  let pid = playerId mplayer
  t <- getCurrentTime
  fresh <- Watch <$> newTVarIO Nothing <*> newTVarIO t
  (w, new) <- atomically $ do
    ws <- readTVar watches
    case M.lookup pid ws of
      Just w -> writeTVar (waAsked w) t $> (w, False)
      Nothing -> modifyTVar' watches (M.insert pid fresh) $> (fresh, True)
  when new . void . forkIO $ watchPlayer env pid w `finally` atomically (modifyTVar' watches (M.delete pid))
  -- newer than what the page has, or after 25 s what there is
  _ <- timeout 25000000 . atomically $ readTVar (waSlot w) >>= maybe empty (\s -> guard (Just (slSeq s) /= msince))
  ms <- readTVarIO (waSlot w)
  now <- getCurrentTime
  let off info = NowJ (maybe "" slSeq ms) "off" info "" "" "" "" 0 0 False "" Nothing "" 0 0 []
  pure $ case ms of
    Nothing -> off "no answer from the player yet"
    Just s -> case slNow s of
      Left e -> off e
      Right n ->
        NowJ
          { npSeq = slSeq s
          , npState = nwState n
          , npInfo = ""
          , npSource = nwSource n
          , npTitle = nwTitle n
          , npArtist = nwArtist n
          , npAlbum = nwAlbum n
          , npSecs = positionAt now s n
          , npLen = nwLen n
          , npSeek = nwCanSeek n
          , npQuality = nwQuality n
          , npKey = slKey s
          , npCover = slCover s
          , npIndex = nwIndex n
          , npTotal = max (nwTotal n) (length (slQueue s))
          , npQueue = slQueue s
          }

positionAt :: UTCTime -> Slot -> Now -> Double
positionAt t s n
  | nwState n == "play" = (if nwLen n > 0 then min (nwLen n) else id) (nwSecs n + realToFrac (diffUTCTime t (slAt s)))
  | otherwise = nwSecs n

watchPlayer :: Env -> Text -> Watch -> IO ()
watchPlayer env pid w = go ""
 where
  go etag = do
    asked <- readTVarIO (waAsked w)
    t <- getCurrentTime
    when (diffUTCTime t asked < 90) $ do
      (r, etag') <- ask1 etag
      publish r
      -- a player that is off is asked every 5 s
      threadDelay (either (const 5000000) (const (if isJust mmac then 1000000 else 300000)) r)
      go etag'
  mmac = lmsPlayer pid

  ask1 :: Text -> IO (Either Text Now, Text)
  ask1 etag = case mmac of
    Just mac -> (\r -> (r >>= lmsNow, "")) <$> lmsRequestOn watchManager mac ["status", "-", "1", lmsTags]
    Nothing -> do
      base <- bluosBase
      r <- bluosGetOn watchManager base ("/Status" <> (if T.null etag then "" else "?timeout=60&etag=" <> toString (urlEnc etag)))
      pure (r >>= bluosNow, either (const "") bluosEtag r)

  askQueue :: IO [QItem]
  askQueue = case mmac of
    Just mac -> either (const []) lmsQueue <$> lmsRequestOn watchManager mac ["status", "0", "500", lmsTags]
    Nothing -> bluosBase >>= \base -> either (const []) bluosQueue <$> bluosGetOn watchManager base "/Playlist?start=0&end=499"

  publish r = do
    t <- getCurrentTime
    old <- readTVarIO (waSlot w)
    let still n = n{nwSecs = 0}
        same = case (old, r) of
          (Just s, Right n) | Right n0 <- slNow s -> still n0 == still n && abs (positionAt t s n0 - nwSecs n) < 2
          (Just s, Left e) | Left e0 <- slNow s -> e0 == e
          _ -> False
    unless same $ do
      -- the queue again with another queue, and with each new entry: Lyrion learns a
      -- stream's titles only as it gets to them
      let about n = (nwQueueId n, nwIndex n, nwTitle n)
          kept = [slQueue s | Just s <- [old], Right n0 <- [slNow s], Right n <- [r], about n0 == about n]
      q <- case (r, kept) of
        (Left _, _) -> pure []
        (_, q0 : _) -> pure q0
        _ -> askQueue
      am <- readIORef (albumsR env)
      ly <- readIORef (layerR env)
      paths <- jellyfinPaths
      seqNo <- show . (round :: Double -> Integer) . (* 1000) . realToFrac <$> getPOSIXTime
      let key = either (const Nothing) (\n -> if T.null (nwTitle n) then Nothing else albumOfNow am paths n) r
          coverOf k = mfilter (not . T.null) (albumCover <$> M.lookup k am)
          own = key >>= \k -> coverOf k <|> coverOf (rowOf ly k)
          art = case r of
            Right n | not (T.null (nwArt n)) -> "/api/nowart?player=" <> pid <> "&n=" <> seqNo
            _ -> ""
          slot = Slot{slSeq = seqNo, slAt = t, slNow = r, slQueue = q, slKey = key, slCover = fromMaybe art own}
      -- worked out here, not by the first page that asks
      _ <- evaluateWHNF key
      atomically $ writeTVar (waSlot w) (Just slot)

-- the player's own picture of what it plays: only an address the player itself named
nowArt :: Maybe Text -> IO (Maybe BL.ByteString)
nowArt mplayer = do
  ws <- readTVarIO watches
  ms <- maybe (pure Nothing) (readTVarIO . waSlot) (M.lookup (playerId mplayer) ws)
  base <- if isJust (mplayer >>= lmsPlayer) then fromMaybe "" <$> lmsBase else bluosBase
  case ms >>= rightToMaybe . slNow of
    Just n | not (T.null (nwArt n)) -> do
      let art = nwArt n
          url
            | "http" `TX.isPrefixOf` art = toString art
            | "/" `TX.isPrefixOf` art = base <> toString art
            | otherwise = base <> "/" <> toString art
      r <- try . timeout 15000000 $ do
        req <- HC.parseUrlThrow url
        HC.responseBody <$> HC.httpLbs req watchManager
      pure $ case r of
        Left (_ :: SomeException) -> Nothing
        Right b -> b
    _ -> pure Nothing

-- The folder of a file album as the Lyrion server sees it. The server runs on the host that
-- holds the files (umini), as Jellyfin does, so Jellyfin's path is its path too; it plays a
-- folder whether or not it is in its own library.
lmsFolder :: Text -> IO (Maybe Text)
lmsFolder j = M.lookup j <$> jellyfinPaths

-- the Node's address: CLUTTER_BLUOS (clutter.env); "" = no Node (bluosGet answers so)
bluosBase :: IO String
bluosBase = fromMaybe "" <$> lookupEnv "CLUTTER_BLUOS"

-- BluOS: queue a Tidal album by its Tidal album id and play it. The parameters are
-- those of the "Play now" entry in the player's own /Services menu (Tidal-Album);
-- tested live on the Node 2026-11-21, see ~/Notes/Claude/2026-11-21-bluos-api-for-clutter.md
-- Returns (ok, message); never throws.
bluosAdd :: String -> Int -> Text -> IO (Bool, Text)
bluosAdd base tid = bluosAddWhat base ("service=Tidal&albumid=" <> show tid)

-- BluOS: queue an album of the player's own library (the network shares it has indexed)
-- and play it. The player knows such an album by its album and artist tags, not by an id
-- ("Play now" in /Services, LocalMusic-Album); tested live 2026-11-25. An album it does
-- not have is answered with <error>…Nothing here can be played…</error>.
bluosAddLocal :: String -> Text -> Text -> Text -> IO (Bool, Text)
bluosAddLocal base title artist mode = do
  (ok, info) <- bluosAddWhat base (toString ("service=LocalMusic&album=" <> urlEnc title <> "&artist=" <> urlEnc artist)) mode
  pure $
    if not ok && "Nothing here can be played" `T.isInfixOf` info
      then (False, "Not in the player's library: “" <> title <> "” by " <> artist <> " (its folder is not shared with the player, or it is tagged differently there)")
      else (ok, info)

-- BluOS: queue a folder of the player's library, with everything below it (the discs of a
-- box) -- "Play now" of the Folder context in /Services. The path is the share as the
-- player names it plus the folder below, "//host/share/…/Artist/Album".
bluosAddFolder :: String -> Text -> Text -> Text -> IO (Bool, Text)
bluosAddFolder base folder title mode = do
  (ok, info) <- bluosAddWhat base (toString ("service=LocalMusic&path=" <> urlEnc folder)) mode
  pure $
    if not ok && "Nothing here can be played" `TX.isInfixOf` info
      then (False, "The player finds nothing to play in the folder of “" <> title <> "” (still indexing, or files it cannot play)")
      else (ok, info)

-- percent-encoding of the UTF-8 bytes; letters, digits and -._~ stay
urlEnc :: Text -> Text
urlEnc = toText . concatMap enc . BS.unpack . encodeUtf8
 where
  enc w
    | w < 128 && (Ch.isAlphaNum c || c `elem` ("-._~" :: String)) = [c]
    | otherwise = '%' : (if w < 16 then "0" else "") <> map Ch.toUpper (showHex w "")
   where
    c = Ch.chr (fromIntegral w)

-- a file album's Jellyfin id
fileId :: Album -> Maybe Text
fileId a = case albumID a of
  J j -> Just j
  _ -> Nothing

-- the Tidal editions of the album a key belongs to (their ids), those gone from Tidal last
tidalEditions :: Layer -> Map AlbumKey Album -> AlbumKey -> [Int]
tidalEditions ly am k = sortOn gone [n | T n <- allVersionsOf ly k]
 where
  gone n = maybe False (("tidal.gone" `elem`) . albumTags) (M.lookup (T n) am)

-- The shares the player has indexed, as it names them ("//umini/media/music/Music"): the
-- top of its folder browse. Asked for at most every two minutes; an unreachable player
-- has none.
nodeShares :: IO [Text]
nodeShares = do
  now <- getCurrentTime
  cached <- readIORef nodeSharesCache
  case cached of
    Just (t, ss) | diffUTCTime now t < 120 -> pure ss
    _ -> do
      base <- bluosBase
      r <- bluosGet base "/library/v1/Folders?service=LocalMusic"
      let ss = case r of
            Right b -> map unescape (between b)
            Left _ -> []
      writeIORef nodeSharesCache (Just (now, ss))
      pure ss
 where
  between b = case TX.breakOn "<folder>" b of
    (_, rest) | not (TX.null rest) -> let (x, more) = TX.breakOn "</folder>" (TX.drop 8 rest) in x : between more
    _ -> []
  unescape = TX.replace "&amp;" "&" . TX.replace "&apos;" "'" . TX.replace "&quot;" "\"" . TX.replace "&gt;" ">" . TX.replace "&lt;" "<"

-- Slice 9 (album-layer-plan.md): the album page starts on the version of the best quality, so
-- the files' quality must be known before the page is opened. Ask Jellyfin for the tracks of
-- every file album that shares an album with another version and whose quality is not known
-- yet (neither in the tracks cache nor in the quality store), one album at a time, and keep
-- the answers in the quality store (Tracks.readFileQualities) -- the tracks alone: no review,
-- no Wikipedia, nothing written to the tracks cache. Run at start and after each server
-- update; a second run while one is going is skipped. An album that failed is asked again on
-- the next run; one that Jellyfin gives no quality for is stored as "" and not asked again.
fillFileQuality :: Env -> IO ()
fillFileQuality env = do
  go <- atomicModifyIORef' fillRunning (\r -> (True, r)) <&> not
  when go . (`finally` writeIORef fillRunning False) $ do
    am <- readIORef (albumsR env)
    ly <- readIORef (layerR env)
    store0 <- readFileQualities
    let shared = [j | k@(J j) <- M.keys am, length (versionsOfKey ly k) > 1]
        pending j = if M.member j store0 then pure False else isNothing <$> cachedFileQuality mempty j
    todo <- filterM pending shared
    hPutStrLn stderr ("file quality: " <> show (length todo) <> " of " <> show (length shared) <> " file albums with another version to ask Jellyfin for")
    -- st: this run's answers only (written merged into the store, Tracks.writeFileQualities)
    let step (st, n, failed) (i, j) = do
          r <- fetchFileQuality j
          threadDelay 200000
          -- failed: in a row (back to 0 with each answer)
          let (st', n', failed') = case r of
                Right q -> (M.insert j (fromMaybe "" q) st, n + 1, 0)
                Left _ -> (st, n, failed + 1)
          -- written every 50 albums, so a restart loses little
          when (i `mod` 50 == 0 && n' > n) (writeFileQualities st')
          pure (st', n', failed')
        -- ten failures in a row: Jellyfin is not reachable, the run stops (the next one
        -- goes on from there)
        loop acc [] = pure (acc, False)
        loop acc@(_, _, failed) (x : xs)
          | failed >= 10 = pure (acc, True)
          | otherwise = step acc x >>= \acc' -> loop acc' xs
    ((store, done, _), stopped) <- loop (mempty, 0 :: Int, 0 :: Int) (zip [1 :: Int ..] todo)
    when (done > 0) (writeFileQualities store)
    hPutStrLn stderr ("file quality: " <> show done <> " of " <> show (length todo) <> " asked" <> (if stopped then "; stopped after ten failures in a row (Jellyfin not reachable?)" else ""))

-- One version of an album as a list row names it: its key (the page opens it from that:
-- a Discogs release, the Tidal / Apple Music / Qobuz album, the files) and its label.
data VersionL = VersionL {vlKey :: AlbumKey, vlLabel :: Text}
  deriving (Eq, Show)

instance ToJSON VersionL where
  toJSON v = object ["k" .= vlKey v, "l" .= vlLabel v]

-- The versions of the album a row belongs to, named as the Versions block names them: a
-- record by its format ("Vinyl", "CD"), "Tidal", "Files · <storage>", "Apple Music",
-- "Qobuz"; in the order LATB chose (12-05): records, files, Tidal, Apple Music, Qobuz --
-- what he owns first. Every version, held or only
-- linked (since 12-05: an Apple Music or Qobuz album clutter has no details of is still a
-- version of the album, album-layer-plan › The model); not the stand-in releases, nor a
-- file album gone from Jellyfin. [] for an album of one version (the card shows no badge).
versionLabels :: Layer -> Map AlbumKey Album -> AlbumKey -> [VersionL]
versionLabels ly am k =
  let standIns = concat (M.elems (lyStandIns ly))
      vs = [v | v <- allVersionsOf ly k, v `notElem` standIns, M.member v am || isStream v]
      isStream = \case T _ -> True; A _ -> True; Q _ -> True; _ -> False
      rank = \case D _ -> 0 :: Int; J _ -> 1; T _ -> 2; A _ -> 3; Q _ -> 4; _ -> 5
      label v = case (v, M.lookup v am) of
        (D _, Just a) -> TX.strip (fromMaybe (albumFormat a) (viaNonEmpty head (TX.splitOn "," (albumFormat a))))
        (D _, Nothing) -> "Record"
        (T _, _) -> "Tidal"
        (J _, Just a) -> "Files" <> maybe "" (" · " <>) (viaNonEmpty head (mapMaybe (TX.stripPrefix "storage.") (albumTags a)))
        (J _, Nothing) -> "Files"
        (A _, _) -> "Apple Music"
        (Q _, _) -> "Qobuz"
        _ -> keyText v
  in if length vs < 2 then [] else map (\v -> VersionL v (label v)) (sortOn rank vs)

{-# NOINLINE fillRunning #-}
fillRunning :: IORef Bool
fillRunning = unsafePerformIO (newIORef False)

{-# NOINLINE nodeSharesCache #-}
nodeSharesCache :: IORef (Maybe (UTCTime, [Text]))
nodeSharesCache = unsafePerformIO (newIORef Nothing)

-- The folder of a file album as the player names it, if one of its shares holds it.
-- Jellyfin and the player see the same folders under different roots
-- ("/media/music/Music/…" and "//umini/media/music/Music/…"), so the share is laid over
-- the Jellyfin path where the end of the share's name occurs in it -- at least two folder
-- names, or everything but the host -- and the rest of the path is the folder below.
nodeFolder :: Text -> IO (Maybe Text)
nodeFolder j = do
  paths <- jellyfinPaths
  case M.lookup j paths of
    Nothing -> pure Nothing
    Just p -> (\ss -> folderOn ss p) <$> nodeShares

folderOn :: [Text] -> Text -> Maybe Text
folderOn shares path = viaNonEmpty head . map snd . sortOn (Down . fst) $ mapMaybe try1 shares
 where
  comps = filter (not . TX.null) . TX.splitOn "/"
  p = comps path
  try1 share =
    let s = comps share
        fits k =
          let suf = drop (length s - k) s
           in viaNonEmpty head [rest | i <- [0 .. length p - k], take k (drop i p) == suf, let rest = drop (i + k) p, not (null rest)]
     in viaNonEmpty head
          [ (k, TX.dropWhileEnd (== '/') share <> "/" <> TX.intercalate "/" rest)
          | k <- reverse [1 .. length s]
          , k >= 2 || k == length s - 1
          , Just rest <- [fits k]
          ]

-- the album to add ("service=…&albumid=…", "service=…&album=…&artist=…" or "service=…&path=…") and the mode
bluosAddWhat :: String -> String -> Text -> IO (Bool, Text)
bluosAddWhat base what mode = do
  let ps :: String
      ps = case mode of
        "now" -> "&playnow=1&clear=0&shuffle=0&where=nextAlbum" -- after the current album
        "next" -> "&playnow=-1&where=nextAlbum" -- queue, don't play
        "last" -> "&playnow=-1&where=last"
        _ -> "&playnow=1&clear=1&where=nextAlbum" -- replace the queue
  r <- bluosGet base ("/Add?" <> what <> ps)
  pure $ case r of
    Left err -> (False, err)
    Right b ->
      -- reply is <playlist length="6" id="362" …/> or <error …><message>…</message></error>
      let len = maybe "?" (T.takeWhile (/= '"')) . T.stripPrefix "length=\"" . snd $ T.breakOn "length=\"" b
       in if "<error" `T.isInfixOf` b || not ("<playlist" `T.isInfixOf` b)
            then (False, "Node refused: " <> b)
            else (True, "Node: " <> (if mode `elem` ["next", "last"] then "queued, " else "playing, ") <> len <> " tracks in queue")

-- BluOS transport: toggle (pause/resume), pause, play, stop.
-- The player answers <state>pause</state> (or play/stop/stream).
-- optical and queue: the queue stays as it is behind an input, but /Play then resumes the
-- input; /Stop leaves the input for the queue (tried on lblue 2026-12-28, BluOS 4.18).
bluosCtl :: String -> Text -> Maybe Int -> IO (Bool, Text)
bluosCtl base "queue" _ =
  bluosGet base "/Status" >>= \case
    Left err -> pure (False, err)
    Right b
      | "<service>Capture</service>" `T.isInfixOf` b -> bluosCtl base "stop" Nothing
      | otherwise -> pure (True, "Node: its queue")
bluosCtl base cmd mto = case cmdPath of
  Nothing -> pure (False, "Node: unknown command " <> cmd)
  Just p -> do
    r <- bluosGet base p
    pure $ case r of
      Left err -> (False, err)
      Right b ->
        let st = T.takeWhile (/= '<') . snd . T.breakOn ">" . snd $ T.breakOn "<state" b
         in if "<error" `T.isInfixOf` b
              then (False, "Node refused: " <> b)
              -- /Skip answers with the new track's id, not a state
              else (True, "Node: " <> (if st == "" then (case cmd of "skip" -> "next track"; "back" -> "back"; _ -> b) else fromMaybe st (T.stripPrefix ">" st)))
 where
  cmdPath :: Maybe String
  cmdPath = case cmd of
    "toggle" -> Just "/Pause?toggle=1"
    "pause" -> Just "/Pause"
    "play" -> Just "/Play"
    "stop" -> Just "/Stop"
    "optical" -> Just "/Play?inputTypeIndex=spdif-1" -- BluOS 4.2 and later
    "skip" -> Just "/Skip" -- the next track in the queue
    "back" -> Just "/Back" -- to the start of the song, or in its first seconds the one before
    "jump" -> (\n -> "/Play?id=" <> show n) <$> to
    "seek" -> (\n -> "/Play?seek=" <> show n) <$> to
    _ -> Nothing
  to = mfilter (>= 0) mto

-- one GET to the player; Left is a short, human-readable failure
bluosGet :: String -> String -> IO (Either Text Text)
bluosGet base path = do
  mgr <- HC.newManager HC.defaultManagerSettings{HC.managerResponseTimeout = HC.responseTimeoutMicro 15000000}
  bluosGetOn mgr base path

bluosGetOn :: HC.Manager -> String -> String -> IO (Either Text Text)
bluosGetOn _ "" _ = pure (Left "no Node configured (CLUTTER_BLUOS in clutter.env)")
bluosGetOn mgr base path = do
  r <- try $ do
    req <- HC.parseRequest (base <> path)
    HC.responseBody <$> HC.httpLbs req mgr
  pure $ case r of
    Left (HC.HttpExceptionRequest _ c) -> Left ("Node not reachable at " <> toText base <> ": " <> show c)
    Left e -> Left ("Node: bad request " <> show e)
    Right body -> Right (decodeUtf8 body)

-- True: the play is in clutter's log (the side effects may still fail; stderr says so)
updateAlbumsPlayed :: Album -> AppM Bool
updateAlbumsPlayed a = do
  now <- liftIO getZonedTime
  let key = albumID a
  --
  -- clutter's own play log comes first, for every kind of album
  ldir <- liftIO listenedDir
  let pe = playEvent now a
  logged <- liftIO . try $ appendPlay ldir pe
  liftIO . hPutStrLn stderr $ case logged of
    Right fn -> "listened: " <> show key <> " -> " <> fn
    Left (err :: SomeException) -> "ERROR listened: could not log " <> show key <> " in " <> ldir <> ": " <> show err
  -- and show up in the Listened lists and play counts without a restart
  when (isRight logged) $ do
    asks playsR >>= \r -> modifyIORef' r (<> [pe])
    envRefreshPlays
  --
  -- the two side effects beyond the log, each only where this host declares it
  -- (playedEffects; the server says at start which are on)
  (notesDir, journal) <- liftIO playedEffects
  --
  -- (their links: the version played and its own Apple Music album, then the album's others)
  ly <- asks layerR >>= readIORef
  am <- asks albumsR >>= readIORef
  let vs = ordNub (key : [k | T _ <- [key], Just k <- [albumLookup a]] <> map T (tidalEditions ly am key) <> allVersionsOf ly key)
  --
  -- a note in the notes folder (Obsidian)
  forM_ notesDir $ \dir -> do
    let ts = renderAlbumText vs a now
        fn = fromMaybe "!!error!!" $ viaNonEmpty head ts
        pathName = dir </> T.unpack fn <> ".md"
    wrote <- liftIO . try $ TIO.writeFile pathName (T.unlines $ drop 1 ts)
    liftIO . hPutStrLn stderr $ case wrote of
      Right () -> "played: note " <> pathName
      Left (err :: SomeException) -> "ERROR played: no note " <> pathName <> ": " <> show err
  --
  -- the cover for the Day One entry
  -- enable Day One CLI w/ `sudo bash /Applications/Day\ One.app/Contents/Resources/install_cli.sh`
  -- make sure the journal does already exist
  let js = map T.unpack $ renderAlbumJournal vs a
  let iurl = fromMaybe "!!error!!" $ viaNonEmpty head js
  -- The Day One CLI (symlinked from /usr/local/bin into the app bundle since
  -- 2026-09-18) runs App-Sandboxed and can only read its own containers, so
  -- the cover must be staged inside the Day One app-group container, not /tmp.
  home <- fromMaybe "/tmp" <$> lookupEnv "HOME"
  let itmp = home <> "/Library/Group Containers/5U8NS4GX82.dayoneapp2/__ac.jpg"
  -- -f: an HTTP error body (Discogs "You are making requests too quickly")
  -- must not be left behind masquerading as a JPEG.
  -- --retry: opening an album fires a burst of Discogs API calls just before
  -- this, and i.discogs.com then answers 429 (seen 2026-11-19); curl treats
  -- 429 as transient, backs off (honouring Retry-After) and tries again.
  haveCover <- case journal of
    Just (_, Nothing) -> do
      exitCode <- liftIO $ rawSystem "curl" ["-fsSL", "--retry", "5", "--retry-max-time", "60", iurl, "-o", itmp]
      unless (exitCode == ExitSuccess) $
        putTextLn $
          "ERROR getting cover img: curl failed with exit code: " <> show exitCode
      pure (exitCode == ExitSuccess)
    -- no entry, or one written on another host, which fetches the cover itself
    _ -> pure False
  --
  -- a journal entry in Day One; the cover only if the download succeeded
  forM_ journal $ \(jn, mhost) -> case mhost of
   Just host -> liftIO . void . forkIO $ dayoneOverSsh host jn js
   Nothing -> do
    let attachArgs = if haveCover then ["-a", itmp] else []
    let args = ["-j", jn] <> attachArgs <> ["--", "new"] <> drop 1 js
    ran <- liftIO . try $ rawSystem "dayone" args
    liftIO . hPutStrLn stderr $ case ran of
      Right ExitSuccess -> "played: Day One entry in " <> jn
      Right ec -> "ERROR played: dayone failed with exit code: " <> show ec
      Left (err :: SomeException) -> "ERROR played: dayone did not run: " <> show err
  pure (isRight logged)

-- The Day One entry written on the Mac that has Day One (CLUTTER_DAYONE_SSH): over ssh, by
-- scripts/dayone-entry.sh there, which fetches the cover too. js = renderAlbumJournal's
-- lines, the cover first. Runs beside the request, so a sleeping Mac does not hold up the
-- page. Not retried: the play is in clutter's log, the entry is then missing (stderr says so).
dayoneOverSsh :: String -> String -> [String] -> IO ()
dayoneOverSsh host jn js = do
  let (cover, txt) = (fromMaybe "" (viaNonEmpty head js), drop 1 js)
      input = intercalate "\n" [jn, cover, intercalate " " txt]
  -- the command's name is only for a key without a forced command
  r <- try . timeout 120000000 $ readProcessWithExitCode "ssh" ["-o", "BatchMode=yes", "-o", "ConnectTimeout=10", host, "dayone-entry.sh"] input
  hPutStrLn stderr $ case r of
    Right (Just (ExitSuccess, _, err)) -> "played: Day One entry in " <> jn <> " on " <> host <> note err
    Right (Just (ec, _, err)) -> "ERROR played: no Day One entry on " <> host <> ": " <> show ec <> note err
    Right Nothing -> "ERROR played: no Day One entry on " <> host <> ": no answer in 2 min"
    Left (err :: SomeException) -> "ERROR played: ssh did not run: " <> show err
 where
  note err = let e = T.strip (toText err) in if e == "" then "" else " (" <> toString e <> ")"

-- What "Album Played" does on this host beyond clutter's own play log. Declared per host,
-- since neither exists everywhere (Day One is a Mac app; the notes folder is LATB's):
--   CLUTTER_PLAYED_NOTES  the folder for the note; unset: ./AlbumsPlayed if it is there
--   CLUTTER_DAYONE        the Day One journal; unset: "Albums Played" if `dayone` is on PATH
--                         or CLUTTER_DAYONE_SSH is set
--   CLUTTER_DAYONE_SSH    the ssh host that writes the entry; unset: this one
-- "off" (or empty) turns one off. The answer is (notes folder, (journal, ssh host)).
playedEffects :: IO (Maybe FilePath, Maybe (String, Maybe String))
playedEffects = do
  notes <-
    lookupEnv "CLUTTER_PLAYED_NOTES" >>= \case
      Just v | off v -> pure Nothing
      Just v -> pure (Just v)
      Nothing -> bool Nothing (Just "AlbumsPlayed") <$> doesDirectoryExist "AlbumsPlayed"
  host <- (>>= \h -> if off h then Nothing else Just h) <$> lookupEnv "CLUTTER_DAYONE_SSH"
  journal <-
    lookupEnv "CLUTTER_DAYONE" >>= \case
      Just v | off v -> pure Nothing
      Just v -> pure (Just v)
      Nothing
        | isJust host -> pure (Just "Albums Played")
        | otherwise -> ("Albums Played" <$) <$> findExecutable "dayone"
  pure (notes, (,host) <$> journal)
 where
  off v = null v || v == "off"

-- The unsure matches of the Jellyfin inventory, read by the review view: CLUTTER_INVENTORY,
-- else ~/Sync/clutter/link-candidates.tsv (input to a view, so with the stores)
inventoryFile :: IO FilePath
inventoryFile =
  lookupEnv "CLUTTER_INVENTORY" >>= \case
    Just p | not (null p) -> pure p
    _ -> (\h -> h </> "Sync" </> "clutter" </> "link-candidates.tsv") . fromMaybe "." <$> lookupEnv "HOME"

-- init env from files (AppM not yet available) and run app
startApp :: Int -> Bool -> IO ()
startApp p offline = do
  sd <- resolveStaticDir
  ldir <- listenedDir
  hPutStrLn stderr $ "plays log: " <> ldir
  (notesDir, journal) <- playedEffects
  hPutStrLn stderr $
    "played: note " <> fromMaybe "off" notesDir <> ", Day One " <> maybe "off" (\(j, h) -> j <> maybe "" (" over ssh on " <>) h) journal
  -- the players as configured (clutter.env): an unset address is that kind switched off
  node <- bluosBase
  lms <- lmsBase
  dac <- dacConfig
  dacSet <- isJust <$> lookupEnv "CLUTTER_DAC"
  hPutStrLn stderr $
    "players: Node " <> (if null node then "off" else node) <> ", Lyrion " <> fromMaybe "off" lms
      <> ", DAC " <> case dac of
        Just d -> toString (dacName d) <> " (USB " <> toString (dacUsb d) <> " via " <> dacUsbHost d <> concatMap (\o -> ", " <> toString o) (dacOthers d) <> ")"
        Nothing -> if dacSet then "none -- CLUTTER_DAC not understood: \"<name>: <player>=usb@<ssh host>, <player>, …\"" else "none"
  -- the self-refreshing cache (src/Refresh.hs): serve from the snapshots at once; only a
  -- source with no snapshot at all is fetched before serving
  unless offline $ do
    missing <- missingSnapshots
    forM_ missing $ \s -> do
      hPutStrLn stderr $ "no " <> toString (sourceName s) <> " snapshot in cache/: fetching it before serving"
      runScript "./update-json" [sourceFlag s] >>= either (hPutStrLn stderr . toString) (const pass)
  env <- envInit
  -- the files' quality of the file albums that share an album with another version (Slice 9)
  _ <- forkIO $ threadDelay 20000000 >> fillFileQuality env
  if offline
    then hPutStrLn stderr "offline (-o): no refresh at start, no timer; the ⋯ menu still updates"
    else do
      _ <- forkIO $ refreshLoop (runSource env)
      void . forkIO $ laterLoop (usedWithin 300) laterChanged (runSource env)
  run p (appWith sd env)

-- The refresh of each source, for the timer and the ⋯ menu alike (src/Refresh.hs holds the
-- bookkeeping): Right what came in, Left why it failed.
runSource :: Env -> Source -> IO (Either Text Text)
runSource env = \case
  Discogs -> runApp env refreshDiscogs
  Tidal -> runApp env refreshTidal
  Jellyfin -> runApp env (refreshJellyfin [])

-- is Tidal's "Save for later" list another than the store has?
laterChanged :: IO (Either Text Bool)
laterChanged =
  fmap ((== Just "changed") . viaNonEmpty last . TX.words)
    <$> runScript "python3" ["scripts/update-tidal-albums.py", "--later-changed"]

-- an AppM action outside a request
runApp :: Env -> AppM (Either Text a) -> IO (Either Text a)
runApp env m = either (Left . show) id <$> runHandler (runReaderT m env)

sourceFlag :: Source -> String
sourceFlag = \case
  Discogs -> "--discogs"
  Tidal -> "--tidal"
  Jellyfin -> "--jellyfin" -- not an update-json source; missingSnapshots never names it

-- a store-writing script, under the store lock: Right its stderr, Left its last line (why).
-- At most 30 minutes (a full Jellyfin update takes minutes): a hung script would hold both
-- locks and stop every refresh; on the timeout the process is terminated.
runScript :: FilePath -> [String] -> IO (Either Text Text)
runScript cmd args = do
  ran <- try . withStoreLock . timeout (30 * 60 * 1000000) $ readProcessWithExitCode cmd args ""
  pure $ case ran :: Either SomeException (Maybe (ExitCode, String, String)) of
    Left _ -> Left (toText cmd <> " could not be run")
    Right Nothing -> Left (toText cmd <> " took more than 30 minutes and was stopped")
    Right (Just r) -> scriptResult r
 where
  lastLine = fromMaybe "no reason given" . viaNonEmpty last . filter (not . TX.null) . map TX.strip . TX.lines . toText
  scriptResult = \case
    (ExitSuccess, _, err) -> Right (toText err)
    (ExitFailure _, _, err) -> Left (lastLine err)

-- Discogs: update-json --discogs replaces the snapshot (collection, folders, lists),
-- which is taken in again; new releases get their Wikidata links and playing times
refreshDiscogs :: AppM (Either Text Text)
refreshDiscogs =
  liftIO (runScript "./update-json" ["--discogs"]) >>= \case
    Left e -> pure (Left ("Update from Discogs failed: " <> e))
    Right _ ->
      envDiscogsReload >>= \case
        Left e -> pure (Left ("Update from Discogs: " <> e))
        Right (new, gone) -> discogsDone new gone

-- after a Discogs reload: new releases get their links and playing times ("gone" counts
-- every Discogs album that left, also one fetched for a page and never in the collection)
discogsDone :: Int -> Int -> AppM (Either Text Text)
discogsDone new gone = do
  links <-
    if new == 0
      then pure ""
      else do
        l <- liftIO (runScript "./update-json" ["--links"])
        envLinksReload
        pure (either ("; links not updated: " <>) (const "") l)
  pure . Right $ "Discogs: " <> show new <> " new, " <> show gone <> " gone" <> links

-- Tidal: update-json --tidal refreshes the token and the favourites and brings the album
-- store up to date (the Save for later list too), then the store is taken in again. Taken
-- in also after a failure: the store may have changed before it.
refreshTidal :: AppM (Either Text Text)
refreshTidal = do
  ran <- liftIO $ runScript "./update-json" ["--tidal-only"]
  new <- envTidalReload
  liftIO listsChanged -- an open Inbox reads itself anew
  env <- ask
  when (isRight ran) . void . liftIO . forkIO $ lookUpNew env
  pure $ case ran of
    Left e -> Left ("Update from Tidal failed: " <> e)
    Right _ -> Right (show new <> (if new == 1 then " new album" else " new albums") <> " from Tidal")

-- What is looked up elsewhere for new albums, after a Tidal refresh and beside everything else
-- (LATB 2026-12-26: 40 new albums had made him wait two minutes): each one's Apple Music album
-- by its barcode, one question every four seconds; then the Apple Music store, the Wikipedia
-- links, lengths and years; then the stores are read again. The store lock is held for one
-- question at a time, so a click that writes a store does not wait. One run at a time: a
-- refresh meanwhile has its new albums taken by the run that is going, or by the next one.
lookUpNew :: Env -> IO ()
lookUpNew env = do
  go <- atomicModifyIORef' lookingUp (\r -> (True, r)) <&> not
  when go . (`finally` writeIORef lookingUp False) $ do
    n <- apples (0 :: Int)
    r <- runScript "./update-json" ["--lookups"]
    whenLeft_ r $ \e -> hPutStrLn stderr ("lookups: " <> toString e)
    done <- runApp env (Right <$> envTidalReload)
    hPutStrLn stderr $ "lookups: " <> show n <> " new albums asked for at Apple Music" <> either (const "; the stores could not be read again") (const "") done
 where
  -- (a limit only against a script that never gets to 0)
  apples n
    | n >= 1000 = pure n
    | otherwise =
        try (withStoreLock (readProcessWithExitCode "python3" ["scripts/update-tidal-albums.py", "--apple-next"] "")) >>= \case
          Right (ExitSuccess, out, _) -> case mapMaybe (readMaybe . toString) (TX.words (toText out)) of
            [asked, left]
              | left > 0 -> threadDelay 4000000 >> apples (n + asked)
              | otherwise -> pure (n + asked)
            _ -> pure n
          Right (_, _, err) -> hPutStrLn stderr ("lookups: " <> err) $> n
          Left (e :: SomeException) -> hPutStrLn stderr ("lookups: " <> show e) $> n

{-# NOINLINE lookingUp #-}
lookingUp :: IORef Bool
lookingUp = unsafePerformIO (newIORef False)

-- the file server: scripts/update-jellyfin-albums.py asks Jellyfin for its albums -- the
-- new ones, or with --full all of them -- and writes clutter's store; then the store is
-- taken in again, without a restart
refreshJellyfin :: [String] -> AppM (Either Text Text)
refreshJellyfin flags =
  liftIO (runScript "python3" ("scripts/update-jellyfin-albums.py" : flags)) >>= \case
    -- the script's last line says why (Jellyfin not reachable, no key)
    Left e -> pure (Left ("Update from the server failed: " <> e))
    Right err -> do
      (new, gone, moved, dangling) <- envJellyfinReload
      -- the files' quality of new file albums with another version (Slice 9)
      env <- ask
      _ <- liftIO . forkIO $ fillFileQuality env
      let n c sg pl = show c <> " " <> (if c == 1 then sg else pl)
          lastLine = viaNonEmpty last . filter (not . TX.null) . TX.lines
          -- the quick run saw by Jellyfin's album count that more than additions changed
          due = maybe False ("full update" `TX.isInfixOf`) (lastLine err)
      pure . Right $
        -- short: the top bar shows one line
        "Server: " <> show new <> " new"
          <> (if gone > 0 then ", " <> show gone <> " gone" else "")
          <> (if moved > 0 then ", " <> show moved <> " moved (links kept)" else "")
          <> (if dangling > 0 then ", " <> n dangling "link" "links" <> " without files" else "")
          <> (if due then " — albums left or moved: a full update is due" else "")

---
--- the static assets (index.js, style.css, icons) live next to the sources, not in
--- the installed package, and were looked up relative to the process working
--- directory -- so a restart from anywhere else served a page with no script and no
--- stylesheet, with nothing in the log to say why. Resolve the directory once at
--- startup, make it absolute so a later chdir cannot break it, allow an override,
--- and complain loudly if the bundle is not where we think it is.
---
resolveStaticDir :: IO FilePath
resolveStaticDir = do
  sd <- makeAbsolute . fromMaybe "static" =<< lookupEnv "CLUTTER_STATIC"
  haveBundle <- doesFileExist (sd </> "index.js")
  --- stderr, not stdout: stdout is block-buffered once redirected to a log file,
  --- so a warning printed there can sit unflushed for the life of the process.
  if haveBundle
    then hPutStrLn stderr $ "static: " <> sd
    else
      hPutStrLn stderr $
        "WARNING: no index.js under "
          <> sd
          <> " -- the web UI will not load. Start clutter from the clutter"
          <> " source directory, or point CLUTTER_STATIC at its static/ directory."
  pure sd
