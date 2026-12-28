module Types  ( Album
              , Player
              , NowJ
              , QItem
              , VersionRef
              , RowRef
              , rowRef
              , ArtistRef
              , VersionX
              , TidalArtist
              , AlbumRef
              , Related
              , AlbumXJ
              , RefJ
              , DiscogsRefJ
              , CandV
              , SearchJ
              , CatFindJ
              , CatHit
              , Curated
              , ReviewRow
              , ReviewJ
              , Track
              , Credit
              , AlbumTracks
              , AlbumTJ
              , AlbumJ
              , AlbumsJ
              , ListenedJ
              , SortOrder (..)
              , State
              , MenuState
              , MenuParams
              , AlbumList (..)
              , ParamsJ
              , Action (..)
              , View (..)
              , PlaceAt
              , MoveForm
              , pLocList
              , pageSize
              ) where

import Prelude (class Eq, class Show, (==))
import Halogen (ForkId)
import Data.Newtype
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple)
import Data.Set (Set)
import Data.DateTime (DateTime)
import Web.Event.Event (Event)
import Data.Generic.Rep (class Generic)
import Data.Show.Generic (genericShow)
import Data.String (take)

data SortOrder = Asc | Desc
derive instance eqSortOrder :: Eq SortOrder
derive instance genericSortOrder :: Generic SortOrder _
instance showSortOrder :: Show SortOrder where
  show = genericShow

-- a long list draws this many cards at first, and this many more each step
pageSize :: Int
pageSize = 2000

pLocList :: AlbumList -> Boolean -- lists with location info
pLocList (AlbumList xx) = maybe false (\n -> take 6 n == "Place ") xx -- its name is in MenuParams.mplaces

-- a list's row for an album drawn there
rowRef :: Album -> RowRef
rowRef a = fromMaybe { id: a.albumID, open: a.albumID, secs: Nothing, secsFrom: Nothing } a.albumRow

type Album =      { albumID :: String
                  , albumArtist :: String
                  , albumTitle :: String
                  , albumCover :: String
                  , albumURL :: String
                  , albumFormat :: String
                  , albumTags :: Array String
                  , albumPlays :: Int
                  , albumListenedDates :: Array String
                  , albumRating :: Int
                  , albumReleased :: String
                  -- Wikipedia/AllMusic links from wikidata.json (backend Wikidata.hs), where known
                  , albumWiki :: Maybe String
                  , albumAllMusic :: Maybe String
                  , albumArtists :: Array ArtistRef
                  , albumShelf :: Maybe (Tuple String String) -- a record's place (its list) and its position there as shown, "" for none
                  , albumPlayedAt :: Maybe String -- set in the Listened views: the time of this play
                  , albumVersions :: Maybe (Array VersionRef) -- not in the server's album: set from the list's lversions, the album's versions, key and label ("Vinyl", "Tidal", "Files · imspl"); [] for an album of one
                  , albumRow :: Maybe RowRef -- set from the list's lrows
                  }
-- a row of a list: the album's id (on a shelf the record's key), and what a click opens: the
-- same, or in the Tidal and Server lists the version the row stands for; and its length in
-- seconds, with whose it is where it stands in for a missing one ("on Tidal")
type RowRef = { id :: String, open :: String, secs :: Maybe Int, secsFrom :: Maybe String }
-- one version of an album as the list names it: its key (D…, T…, A…, Q…, J…) and label
type VersionRef = { k :: String, l :: String }
type ArtistRef =  { arName :: String -- without the Discogs "(n)" suffix
                  , arKey :: String
                  , arWiki :: Maybe String
                  , arAllMusic :: Maybe String
                  }
-- /api/nowplaying: what a player plays, and the first 500 entries of its queue
type NowJ = { npSeq :: String -- a new one with every change
            , npState :: String -- play | pause | stop | off (does not answer: npInfo says why)
            , npInfo :: String
            , npSource :: String
            , npTitle :: String
            , npArtist :: String
            , npAlbum :: String
            , npSecs :: Number -- position when the server answered
            , npLen :: Number -- 0: not known
            , npSeek :: Boolean
            , npQuality :: String
            , npKey :: Maybe String -- the version that plays, where clutter knows it
            , npCover :: String
            , npIndex :: Int
            , npTotal :: Int
            , npQueue :: Array QItem
            }
type QItem = { qiTitle :: String, qiArtist :: String, qiAlbum :: String, qiSecs :: Int }

-- /api/players: a player ▶ can use -- the Node, or one of the Lyrion server's
-- plWeb: the player's page in the server's web UI (Lyrion's Now Playing)
-- plDac: the DAC it is a source of ("Mojo"); /api/dac says which source has it
type Player = { plId :: String, plName :: String, plKind :: String, plWeb :: Maybe String, plDac :: Maybe String }

-- /api/albumxq: the album with every version it has (backend App.hs, Details.hs, Related.hs).
-- One version, held or only linked: every fact is its own; a length that stands in for a
-- missing one says whose it is (veSecsFrom: "on Tidal")
type VersionX =   { veKey :: String -- D…, T…, A…, Q…, J…
                  , veHeld :: Boolean -- clutter has details of it; false: a stream that is only linked
                  , veMember :: Boolean -- it can be taken off the album
                  , veTitle :: String
                  , veArtist :: String
                  , veFormat :: String
                  , veUrl :: String
                  , veCover :: String
                  , veReleased :: String -- the full date where known
                  , veAdded :: String
                  , veTracks :: Maybe Int
                  , veSecs :: Maybe Int
                  , veSecsFrom :: Maybe String
                  , veQuality :: Maybe String
                  , veRank :: Int -- how good: 3 Hi-Res, 2 lossless, 1 lossy, 0 not known
                  , veLabel :: Maybe String
                  , veKind :: Maybe String -- "EP", "Single"
                  , veExplicit :: Boolean
                  , veFav :: Boolean -- a Tidal favourite
                  , veGone :: Boolean -- off Tidal
                  , veGoneSince :: Maybe String
                  , veLater :: Boolean -- on Tidal's "Save for later" list
                  , vePlays :: Boolean -- the chosen player can play it
                  , vePlaces :: Array PlaceAt -- a record's place, then those of its parts (a DVD, a second copy)
                  , veStorage :: String -- a file album's storage location, "" if none
                  }
-- a name with its Tidal artist id
type TidalArtist = { taName :: String, taId :: Int }
type AlbumRef =   { rId :: String
                  , rTitle :: String
                  , rArtist :: String
                  , rCover :: String
                  , rYear :: String
                  , rFormat :: String
                  , rNote :: String
                  }
type Related =    { relByArtist :: Array AlbumRef
                  , relSimilar :: Array AlbumRef
                  , relSimilarName :: String
                  }
type AlbumXJ =    { xid :: String -- the album's row: its lead version
                  , xname :: String -- the album's id, C…
                  , xvers :: Array VersionX -- every version, the lead first
                  , xleadSet :: Boolean -- a lead line chose the lead, not the rule
                  , xyear :: Maybe Int -- the album's original year (Discogs master of its records); none if not known
                  , xstyles :: Array String -- the Discogs styles of its records
                  , xartists :: Array TidalArtist -- the artists of its Tidal editions
                  , xrelated :: Related
                  , xcandidates :: Array CandV -- albums it may be the same as
                  , xnotsame :: Array CandV -- suggestions marked "not the same album" (×)
                  , xrefs :: Array String -- Discogs entries that describe the album, not owned: "master/…", "release/…"
                  }
-- /api/albumrefq: one Discogs reference with what Discogs says (Nothing: rfError says why)
type RefJ =       { rfRef :: String
                  , rfUrl :: String
                  , rfData :: Maybe DiscogsRefJ
                  , rfError :: String
                  }
type DiscogsRefJ = { drRef :: String
                   , drUrl :: String
                   , drRelease :: Int -- the release the data is from (a master: its main release)
                   , drTitle :: String
                   , drArtist :: String
                   , drYear :: Maybe Int
                   , drMasterYear :: Maybe Int
                   , drLabel :: String
                   , drCatno :: String
                   , drCountry :: String
                   , drFormat :: String
                   , drTracks :: Array Track
                   , drCredits :: Array Credit
                   , drCover :: Maybe String -- the release's main image (an album with no cover of its own shows it)
                   }
-- an album a file album may be a version of
-- /api/tidalfind, /api/applefind: what Tidal's or Apple's catalogue has for an album, best first
type CatFindJ = { cfWords :: String -- the words asked for
                  , cfHits :: Array CatHit
                  , cfError :: String -- why there is no answer, "" if there is one
                  }
type CatHit =   { chKey :: String -- T<id>, A<id>
                  , chTitle :: String
                  , chArtist :: String
                  , chReleased :: String
                  , chTracks :: Int
                  , chSecs :: Int -- 0: not known
                  , chQuality :: String
                  , chCover :: String
                  , chExplicit :: Boolean
                  , chKind :: String -- special edition, radio edit, clean version; "" for the plain album
                  , chBarcode :: Boolean -- found by the barcode of a gone Tidal edition; at Apple, of any of its Tidal editions
                  , chHere :: Boolean -- a version of the album already
                  , chElse :: Boolean -- in clutter with another album
                  , chFrom :: String -- the album that has it by the barcode lookup (it moves here), "" if none
                  }
type CandV =      { cvKey :: String
                  , cvTitle :: String
                  , cvArtist :: String
                  , cvFormat :: String
                  , cvReleased :: String
                  , cvCover :: String
                  , cvHas :: String -- the release's present album of that service, "" if none
                  }
-- /api/search: what clutter has for the words; the first albums (cvKey: the album's id)
type SearchJ =    { srQ :: String
                  , srTotal :: Int
                  , srAlbums :: Array CandV
                  , srArtists :: Array { ahName :: String, ahAlbums :: Int }
                  , srArtistsTotal :: Int
                  }
-- /api/curated: a curated tag ("my.piano"), its name ("Piano"), and how many album rows have it
type Curated =    { ctTag :: String
                  , ctName :: String
                  , ctCount :: Int
                  , ctMenu :: Maybe Boolean -- in the lists' Music menu; else a list to work through, in the sidebar's To do
                  , ctNot :: Maybe String -- there too: the name of everything without the tag, "" if not offered
                  }
-- /api/reviewq: a file album the inventory could not link for sure, with the albums it may
-- be a version of (the inventory's choice first)
type ReviewRow =  { rrKey :: String
                  , rrTitle :: String
                  , rrArtist :: String
                  , rrYear :: String
                  , rrMins :: String
                  , rrStorage :: String
                  , rrFolder :: String -- its folder on the server, the last part
                  , rrUrl :: String -- the album in Jellyfin
                  , rrWhy :: String -- why it was not linked for sure
                  , rrCands :: Array CandV
                  }
type ReviewJ =    { rvRows :: Array ReviewRow
                  , rvDone :: Int -- already decided
                  , rvError :: String
                  }
-- /api/albumtq: tracks, credits and review, fetched on demand and cached per album (backend Tracks.hs)
type Track =      { tkDisc :: Int
                  , tkPos :: String
                  , tkWork :: Maybe String -- the work this track is a movement of
                  , tkTitle :: String
                  , tkSecs :: Maybe Int
                  , tkArtists :: Array String
                  }
type Credit =     { crRole :: String
                  , crNames :: Array String
                  , crIds :: Maybe (Array (Maybe Int)) -- Tidal's artist id of each name, where Tidal gave the credits
                  }
type AlbumTracks = { atSource :: String -- tidal | discogs
                   , atFetched :: String
                   , atTracks :: Array Track
                   , atCredits :: Array Credit
                   , atReview :: Maybe String
                   , atReviewSource :: Maybe String -- "TiVo" (via Tidal) or "Wikipedia"
                   , atReviewUrl :: Maybe String -- the Wikipedia article
                   , atReviewAbout :: Maybe String -- the artist the text is about; Nothing: the album
                   , atQuality :: Maybe String -- the files' format, "FLAC 24/96"; from Jellyfin only
                   }
type AlbumTJ =    { tjId :: String
                  , tjTracks :: Maybe AlbumTracks
                  , tjError :: String
                  }
type AlbumJ =     { aid :: String
                  , album :: Album
                  }

type AlbumsJ =    { listName :: String
                  , lalbums :: Array (Tuple Album (Maybe (Tuple String String)))
                  , lrows :: Array RowRef -- row by row
                  , lversions :: Array (Array VersionRef) -- row by row
                  }

-- /api/listenedq: AlbumsJ, one row per play, plus the time of each play
type ListenedJ =  { listName :: String
                  , lalbums :: Array (Tuple Album (Maybe (Tuple String String)))
                  , lplayed :: Array String
                  , lrows :: Array RowRef
                  , lversions :: Array (Array VersionRef)
                  }

newtype AlbumList = AlbumList (Maybe  String)
derive instance newtypeAlbumList :: Newtype AlbumList _

type State =      { apiUrl :: String
                  -- one view per browser history entry of this page, and which of them is shown;
                  -- the entry at pos is filled in when that view is left (Back, Forward, ‹ ›)
                  -- the frame: which click-open menu is open (focus | sort | more), the sidebar as a
                  -- drawer on a narrow screen, the search in the list on show, the filter of the tag picker
                  , menuOpen :: Maybe String
                  , confirmDrop :: Boolean -- "Remove from clutter" was clicked: ask once more
                  , notice :: Maybe String -- the answer to the last update, shown in the top bar
                  , sideOpen :: Boolean
                  , listenedOpen :: Boolean -- the sidebar's fold whose whole list is on show (Records, Files, a store sorted by work), or one of whose lists is (Streaming, Plays)
                  , groupsOpen :: Set String -- the groups of places open in the side bar (Cubes, CD boxes)
                  , todoOpen :: Boolean -- the sidebar's To do fold: only a click on its name opens or closes it
                  , search :: String
                  , searchR :: Maybe SearchJ -- what all of clutter has for the words, for the panel under the box
                  , searchOpen :: Boolean -- the top bar's loupe opened its box (a list: search it; anywhere: an id)
                  , tagFilter :: String
                  , mv :: MoveForm -- the menu "Move" of a record's place
                  , addQ :: String -- the box "Add a version": words, an id or a link
                  , addOwn :: Boolean -- LATB typed or changed it (else it is empty, or holds the words clutter asked with)
                  , refsX :: Maybe (Tuple String (Array RefJ)) -- album id, what its Discogs references say (/api/albumrefq)
                  , found :: Maybe (Array CandV) -- the albums found in clutter (/api/albumfind)
                  , catSvc :: String -- where was asked last: C clutter, T Tidal, A Apple Music, "" nowhere
                  , catGone :: String -- the gone edition whose "Find it again" was clicked, "" = none
                  , catF :: Maybe CatFindJ -- what it answered (/api/tidalfind, /api/applefind)
                  , catBusy :: Boolean -- asked, no answer yet
                  , catAll :: Boolean -- all hits, not the first five
                  , curated :: Array Curated -- the curated tags clutter offers (/api/curated): the Music menu, the sidebar's To do, the album page's picker
                  , views :: Array View
                  , pos :: Int
                  , album :: Maybe Album
                  , albumX :: Maybe AlbumXJ -- details of that album, loaded after it
                  , albumT :: Maybe AlbumTJ -- its tracks, credits and review, loaded last (may take a moment)
                  , aboutT :: Maybe AlbumTracks -- the last of them that came with a review: the album's, so it stays while another version's tracks load or cannot be had
                  , tracksLoading :: Boolean
                  , version :: String -- the album page's version on show, always by its key (D…, T…, J…); the facts, tracks, ▶ and ♪ follow it; "" only while no album is there
                  , aboutLong :: Boolean -- the review is longer than the lines shown, so "more" is offered
                  , aboutOpen :: Boolean -- the review is shown in full; folded again with each album
                  , tab :: String -- the album page's tab: tracks | credits | versions | plays; back to tracks with each album
                  , listName :: AlbumList
                  , albumList :: Array Album
                  , review :: Maybe ReviewJ -- the review of the unsure matches is on show
                  , selecting :: Boolean -- a list in select mode: a click on a cover selects it (bulk Keep)
                  , selected :: Set String -- the albums selected, by their rows' version keys (albumID): after a split elsewhere such a key still finds its own album; emptied whenever the list is loaded
                  , smallCards :: Boolean -- a list's covers small (kept in this browser)
                  , shownMax :: Int -- a long list draws this many cards; more as the page is scrolled down
                  , loading :: Boolean
                  , albumID :: String
                  , now :: DateTime
                  , result :: Maybe String
                  , nodeMsg :: Maybe String -- answer to the last ▶ Node
                  , nodeName :: String -- the chosen player's name, "Node" until known
                  , players :: Array Player -- every player ▶ can use (/api/players)
                  , player :: String -- the chosen one's id ("node", "lms:<mac>"; kept in this browser); "" = the Node
                  , np :: Maybe NowJ -- what the chosen player plays; Nothing = not asked yet, or no answer
                  , npOpen :: Boolean -- the Now Playing view fills the window
                  , npFork :: Maybe ForkId -- the loop that asks for np
                  , dacHolder :: Maybe String -- which player has the chosen player's DAC (a name); Nothing = no DAC or not known
                  , menu :: MenuState
                  , sortKept :: Maybe (Tuple String SortOrder) -- the other lists' sort, while a list with its own order (Listened, a shelf) is on show
                  }
type MenuState =  { params :: MenuParams
                  , ln :: String
                  , ffs :: Array (Tuple String Boolean)
                  , music :: Maybe (Tuple String Boolean) -- the one of ffs that the Music menu chose; the same tag chosen elsewhere is a tag like any other (Music.musicOf)
                  , sortName :: String
                  , sso :: SortOrder
                  }
-- where a record, or a part of it, is: the place's list, the position as shown there ("" for
-- none), the part ("" the record itself)
type PlaceAt = { list :: String, pos :: String, part :: String }
-- the same being chosen; newPart: the part's name is being typed
type MoveForm = { list :: String, pos :: String, part :: String, newPart :: Boolean }

type MenuParams = { msorts :: Array String
                  , msts :: Array String
                  , mlistNames :: Array String
                  , mlocNames :: Array String
                  , mjellyfin :: String -- Jellyfin as the browser reaches it; "" if there is none
                  , mstores :: Maybe (Array { name :: String, label :: String }) -- storage locations shown under another name; Nothing from an older server
                  , mplaces :: Maybe (Array { list :: String, name :: String, group :: String, count :: String }) -- the places of the records, in order
                  }
type ParamsJ =    { timeStamp :: String
                  , params :: MenuParams
                  }

-- a view to go back to: an album, or a list with its focus and sort, or the review
data View = VAlbum String String -- album, the version on show
          | VList AlbumList String (Array (Tuple String Boolean)) (Maybe (Tuple String Boolean)) String SortOrder -- the Maybe: MenuState.music
          | VReview

data Action = ToggleSortOrder
            | SetSort String
            | ToggleFocus String
            | SetFocus (Array (Tuple String Boolean))
            | MakeRequest Event
            | ShowList AlbumList
            | ShowListSort AlbumList String SortOrder
            | ShowAlbum String
            | ShowRow RowRef -- a click in a list
            | AlbumPlayed String
            | NodePlay String String -- Tidal album id, mode (replace|now|next|last): play it on the Bluesound Node
            | NodePlayFiles String String -- album id, mode: play its files on the Node from the player's own library
            | ShowFocus String -- a tag: show all albums that carry it
            | NodeCtl String -- toggle | play | pause | skip | back | stop; the Node's: optical | queue
            | NodeCtlTo String Int -- jump (entry of the queue) | seek (seconds)
            | NowWatch -- keep asking what the chosen player plays (again, for another player)
            | NowOpen Boolean -- the Now Playing view
            | NowKey -- a key in it that means nothing
            | NowAlbum String -- from Now Playing to the album's page
            | NowSeek String -- the position slider let go: seconds
            | LoadNodeName -- on start: ask the backend for the players
            | SetPlayer String -- the player ▶ and the transport buttons use
            | PickPlayer String -- chosen by hand, a player's id or "cd" (the Node's optical input): it gets its DAC too
            | DacAsk Boolean -- the chosen player's DAC: true = give it to this player, false = ask who has it
            | UpdateDiscogs
            | LinkStream String -- release id: link the stream named in the box
            | AddRef String String -- album id, a Discogs release or master (address or release/…): it describes the album
            | DropRef String String -- album id, reference ("release/…"): take it off
            | RefreshRefs -- fetch what the album's references say again
            | KeepAlbum String String -- album id; yes | no | unset: the keep mark (docs/jellyfin-plan.md)
            | TidalAdd String String -- album id, Tidal id: add the album to the Tidal collection (favourites)
            | TidalUnfav String String -- album id, Tidal id: take the album off the Tidal favourites
            | RemoveEdition String String -- album id, Tidal edition (T…): out of clutter; it stays the album's in the log, with its plays
            | ToggleSelect -- a list: select mode on or off
            | ToggleCardSize -- a list: small or large covers
            | SelectAlbum String -- in select mode: this album in or out of the selection
            | SelectShown -- everything the list shows (what the search box lets through)
            | ShowSent String -- an album sent to this page from outside ("Open in clutter" on the Mac)
            | ListsChanged -- the server took in new albums: an Inbox on show is read anew
            | ShowMore -- a long list: draw the next cards (scrolled near the end, or the button)
            | SelectNone
            | KeepSelected String -- yes | no | unset: the keep mark for the selection
            | ShowReview -- the review of the inventory's unsure matches
            | ReviewLink String String -- album id, file album id (J…): link them, the row goes
            | ReviewSkip String -- file album id (J…): none of the albums offered; the row goes
            | AskDrop Boolean -- "Remove from clutter": ask (true), or never mind (false)
            | DropAlbum String -- remove this stream album from clutter, then show the Tidal list
            | UpdateServerFull -- the same, asking Jellyfin for every album: finds what left or moved; minutes
            | UpdateServer -- take in what Jellyfin has now (new and gone file albums), then show the server list
            | UpdateTidal -- take in new favourites and the Save for later list, then show the Tidal list
            | UpdateAlbum String -- the album page: its versions asked for again at Jellyfin, Tidal, Discogs (seconds)
            | ToggleAbout -- the review: all of it, or its first lines
            | NotSame String String Boolean -- album, suggestion: not the same album (true), or bring it back (false)
            | JoinAlbum String String -- album, other album: one album now (album layer); then its row is shown
            | SplitVersion String String -- album, version: take that version off, an album of its own again
            | LeadVersion String String -- album, version: that version leads the album; "": back to the rule
            | TagAlbum String String Boolean -- album, curated tag: put it on (true) or take it off (false)
            | RateAlbum String Int -- album, stars 1–5; 0 takes the rating off
            | ShowSaved (Array (Tuple String Boolean)) -- a saved focus (Never-played vinyl, in Records): All, with that focus
            | SetMusic (Maybe (Tuple String Boolean)) -- the Music menu: a curated tag, or without it; Nothing: all music
            | LoadCurated -- fetch the curated tags and their counts again
            | SetAddQ String
            | CloseFind -- the hits away
            | FindAgain String String String -- service, album, its gone edition: ask for one to take its place
            | FindAlbums String -- album: search any album for "Same album as…"
            | FindCat String String String -- service (T, A), album: ask its catalogue for it; "", "own" = with the words in the box, "all" = also its other versions, where the barcode found it
            | MoreCat -- all the hits, not the first five
            | AddCat String String String -- album, Tidal or Apple Music album (T…, A…), a gone edition it takes the place of ("" = none)
            | ShowTab String -- the album page's tab: tracks | credits | versions | plays
            | ShowVersion String -- the album page shows this version of the album (its key)
            | RefreshTracks -- fetch the tracks, credits and review of the album again
            | TogglePop String -- open or close a menu: focus | sort | more
            | OpenMove String MoveForm -- the menu that moves a record or a part of it: its name (menuOpen), what it starts with
            | SetMove MoveForm
            | MoveRecord String String MoveForm -- album, record: put it there (place "": in none)
            | ClosePops -- a click beside the menus: close them and the drawer
            | StreamingClick -- the sidebar's "Streaming": show the service chosen last (Tidal at first) and open the fold; with one on show: open or close it
            | FoldClick (Array String) String -- a fold of the sidebar, by the lists it stands for: with one of them on show open or close it, else show the second argument and open it (Records: its whole list; Plays: the newest year)
            | GroupClick String -- a group of places in the side bar: open or close it
            | NewPlace (Maybe MoveForm) -- ask for a name and add a place; from the menu "Move": choose it there
            | EditPlace String -- a place's list: its name and group
            | RemovePlace String -- a place's list, empty
            | TodoClick -- the sidebar's "To do": open or close the fold
            | ToggleSide -- the sidebar as a drawer (narrow screens)
            | SetSearch String
            | ToggleSearch -- the loupe: open the box, or close and empty it
            | SearchSubmit Event -- Enter in the box: an id (D… T… C… J… A…) opens that album
            | SearchAll String -- every album with these words, as a list
            | SearchAlbum String -- an album of the panel
            | ShowArtist String -- the albums with this artist, as a list
            | SearchKey String -- a key in the box: Escape closes it
            | SetTagFilter String
            | Back -- the ‹ button: the same as the browser's Back
            | Forward -- the › button: the same as the browser's Forward
            | GoTo Int -- the browser moved to this history entry: show its view
