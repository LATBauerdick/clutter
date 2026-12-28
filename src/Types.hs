{-# LANGUAGE DeriveGeneric #-}
-- {-# LANGUAGE NoImplicitPrelude, OverloadedStrings #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}

module Types (
  Discogs (..),
  TagFolder (..),
  pLocList,
  Release (..),
  Album (..),
  ArtistRef (..),
  AlbumFacts (..),
  Facts (..),
  TidalArtist (..),
  AlbumKey (..),
  keyText,
  parseKey,
  PlayEvent (..),
  SortOrder (..),
  MenuParams (..),
  StoreName (..),
  PlaceName (..),
  PlaceAt (..),
  AppM,
  Env (..),
  EnvR (..),
  Layer (..),
  rowOf,
  rowOfName,
  nameOf,
  versionsOfKey,
  allVersionsOf,
  albumOfId,
  heldKey,
  envGetEnvr,
  envGetDiscogs,
) where

import Data.Char (isAlphaNum, isHexDigit, toLower)
import qualified Data.Map.Strict as M
import Data.Vector (Vector)
import Relude
import Servant (Handler)
import qualified Text.Show

import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), Value (String), defaultOptions, object, genericParseJSON, genericToEncoding, genericToJSON, withText, (.=))
import qualified Data.Text as T
import Servant (FromHttpApiData (..))

-- album identity, typed by catalogue: the same number means different albums in
-- Discogs, Tidal, Apple Music and Jellyfin. Written with a prefix, as in the Discogs
-- Location field ("T12571482 A206349046"): D6715388, T283130328, A1556465220, J…
-- A Jellyfin id is its item id, 32 hex digits (kept in lower case), not a number.
-- Q is a Qobuz album id (letters and digits): a stream a release can have, not an album clutter lists.
-- C is an album's own id, characters from 0-9 and a-z without i l o u: 6 of them for the
-- ids given to albums of two or more versions until 12-2026, 8 for an id computed from the
-- key of the album's first version (AlbumLayer.computedId; docs/slice-13-plan.md).
data AlbumKey = D Int | T Int | A Int | J Text | Q Text | C Text
  deriving (Eq, Ord, Generic)

keyText :: AlbumKey -> Text
keyText k = case k of
  D i -> "D" <> show i
  T i -> "T" <> show i
  A i -> "A" <> show i
  J i -> "J" <> i
  Q i -> "Q" <> i
  C i -> "C" <> i

-- "D123", "T123", "A123", "J<32 hex digits>", "C<6 or 8 id characters>"; a bare number is a
-- Discogs release (old links)
parseKey :: Text -> Maybe AlbumKey
parseKey t = case T.uncons t of
  Just ('C', n) | T.length n `elem` [6, 8] && T.all (`elem` ("0123456789abcdefghjkmnpqrstvwxyz" :: String)) n -> Just (C n)
  Just ('C', _) -> Nothing
  Just ('D', n) -> D <$> num n
  Just ('T', n) -> T <$> num n
  Just ('A', n) -> A <$> num n
  Just ('J', n) | T.length n == 32 && T.all isHexDigit n -> Just (J (T.toLower n))
  Just ('J', _) -> Nothing
  Just ('Q', n) | not (T.null n) && T.all (\c -> isAlphaNum c || c == '-' || c == '_') n -> Just (Q n)
  Just ('Q', _) -> Nothing
  _ -> D <$> num t
 where
  num = readMaybe . toString

instance Show AlbumKey where
  show = toString . keyText
instance ToJSON AlbumKey where
  toJSON = String . keyText
instance FromJSON AlbumKey where
  parseJSON = withText "AlbumKey" $ maybe (fail "not an album key") pure . parseKey
instance FromHttpApiData AlbumKey where
  parseUrlPiece t = maybe (Left ("not an album key: " <> t)) Right (parseKey t)

data Discogs = DiscogsFile FilePath | DiscogsSession Text Text
  deriving (Show)

data TagFolder = TDiscogs | TNotUsed | TTidal | TAll | TAMusic | TJellyfin
  deriving (Enum, Read, Show, Eq, Ord)

data SortOrder = Asc | Desc
  deriving (Enum, Read, Show, Eq, Ord)

data MenuParams = MenuParams
  { msorts :: Vector Text
  , msts :: [Text]
  , mlistNames :: [Text]
  , mlocNames :: [Text]
  , mjellyfin :: Text -- Jellyfin as a browser reaches it; "" if there is none
  , mstores :: [StoreName] -- the storage locations that are shown under another name
  , mplaces :: [PlaceName] -- the places of the records (Places): their lists, in the order of places.json
  }
  deriving (Eq, Show, Generic)
instance ToJSON MenuParams

-- what a storage location (tag storage.<name>, list "Server <name>") is shown as
data StoreName = StoreName {snName :: Text, snLabel :: Text}
  deriving (Eq, Show)
instance ToJSON StoreName where
  toJSON s = object ["name" .= snName s, "label" .= snLabel s]

-- a place's list ("Place cd3"), the name it is shown under, its group in the side bar
data PlaceName = PlaceName {pnList :: Text, pnName :: Text, pnGroup :: Text, pnCount :: Text}
  deriving (Eq, Show)
instance ToJSON PlaceName where
  toJSON p = object ["list" .= pnList p, "name" .= pnName p, "group" .= pnGroup p, "count" .= pnCount p]

-- where a record, or a part of it, is
data PlaceAt = PlaceAt
  { paList :: Text -- the place's list, "Place box-cd3"
  , paPos :: Text -- its position there as shown, "" for none
  , paPart :: Text -- "" the record itself, "DVD", "2nd copy"
  }
  deriving (Eq, Show)
instance ToJSON PlaceAt where
  toJSON p = object ["list" .= paList p, "pos" .= paPos p, "part" .= paPart p]

-- a place's list (Places.placeListName): its rows are records
pLocList :: Text -> Bool
pLocList = T.isPrefixOf "Place "

type AppM = ReaderT Env Handler
data Env = Env
  { albumsR :: IORef (Map AlbumKey Album)
  , listNamesR :: IORef (Map Text Int)
  , listsR :: IORef (Map Text (Int, Vector AlbumKey))
  , locsR :: IORef (Map AlbumKey [PlaceAt]) -- a record -> its place, then those of its parts
  , placeListsR :: IORef (Map Text (Vector AlbumKey)) -- a place's list -> its records in order
  , placesR :: IORef [PlaceName] -- the places, in the order of places.json
  , slotsR :: IORef [AlbumKey] -- the records in places with fixed numbers (the CDR box), in that order
  , playsR :: IORef [PlayEvent] -- the play log, oldest first
  , discogsR :: IORef Discogs
  , tagsR :: IORef (Map Text [AlbumKey])
  , sorts :: Vector Text
  , getList :: Text -> AppM (Vector AlbumKey)
  , getSort :: Map AlbumKey Album -> Text -> (SortOrder -> Vector AlbumKey -> Vector AlbumKey)
  , -- Wikidata.attachWiki and Details.factsOf with their stores as last read: at start, and
    -- again by "Update from Tidal" (Env.envTidalReload), which may have extended them
    wikiLinksR :: IORef (Map AlbumKey Album -> Map AlbumKey Album)
  , albumFactsR :: IORef Facts
  , jellyfinWeb :: Text -- Jellyfin as a browser reaches it (Jellyfin.jsWeb); "" if there is none
  , -- the albums as the readers give them (Discogs, Tidal, Apple Music, Jellyfin), before
    -- the album layer, the plays and the stores are put on: albumsR is computed from these
    -- (Env.rebuild), so a version that leaves an album leaves nothing behind
    baseR :: IORef (Map AlbumKey Album)
  , -- the Apple Music albums of the store (FromApple): versions with details, rows only where clutter holds nothing else of the album (Collection.appleOnly)
    appleR :: IORef (Map AlbumKey Album)
  , appleDroppedR :: IORef (Set AlbumKey) -- those removed from clutter by hand
  , layerR :: IORef Layer -- the album layer as the collection log and the albums held leave it
  , shelfTagsR :: IORef (Map Text [AlbumKey]) -- the tags index for a record's row in a shelf list (tagsR: an album's row)
  }

-- The album layer as the server uses it (Collection.buildLayer; docs/album-layer-plan.md).
-- Every album is named by its C id: the one in the log, or, for an album of one version the
-- log gives none, the computed one (AlbumLayer.idOfKey). Its row in every list but a shelf
-- is its lead version's key.
data Layer = Layer
  { lyFormat :: Bool -- the log is in the album format (it has the format line)
  , lyName :: Map AlbumKey AlbumKey -- every key clutter holds -> its album's name
  , lyRow :: Map AlbumKey AlbumKey -- a key clutter holds whose album's row is another key -> that key
  , lyVersions :: Map AlbumKey [AlbumKey] -- every album -> its versions, held or not (a stream only in the log); those held first, the lead first
  , lyKeep :: Map AlbumKey Bool -- an album's keep mark, by name
  , lyApple :: Map AlbumKey [AlbumKey] -- an album (by name) -> the Apple Music albums that its Tidal albums name through the store's lookup and that are no version in the log: versions all the same (LATB 12-24). Not one that Tidal albums of several albums name, nor one taken off by hand (a split line)
  , lyStandIns :: Map AlbumKey [AlbumKey] -- an album -> the stand-in releases clutter holds that the log reads as one of its versions
  , lyIds :: Set AlbumKey -- every C id in the log
  , lyFormer :: Map AlbumKey AlbumKey -- an id that names no album any more (merged, or the computed id of a version that joined another album) -> the album it leads to
  , lyIdOf :: AlbumKey -> AlbumKey -- the album of any version key, held or not
  , lyCanon :: AlbumKey -> AlbumKey -- the key a version is known by now (moves, aliases)
  , lyMark :: AlbumKey -> AlbumKey -- what a mark, tag or rating is written against: the version's key while it is the album's only one in the log (it follows that version if it is taken off later, LATB 11-27), else the album's id
  , lyPlay :: PlayEvent -> Maybe AlbumKey -- the album a play counts for, if clutter holds its version
  , lyLeadSet :: Set AlbumKey -- the albums (by name) whose lead a lead line names, not the rule
  , lyRated :: Bool -- the log has a rate line: ratings are clutter's, seeded from Discogs
  , lyRefs :: AlbumKey -> [Text] -- the Discogs references of the album a key belongs to ("master/…", "release/…")
  , lyNotSame :: Map AlbumKey [AlbumKey] -- an album (by name) -> the albums LATB said it is not the same as
  , lyRefIndex :: Map Text [AlbumKey] -- a Discogs reference -> the albums (by name) it describes
  }

-- the key of a held album's row: its lead version's
rowOf :: Layer -> AlbumKey -> AlbumKey
rowOf ly k = M.findWithDefault k k (lyRow ly)

-- the row of an album by its name (Layer.lyPlay gives names): its lead's key
rowOfName :: Layer -> AlbumKey -> AlbumKey
rowOfName ly n = case M.lookup (albumOfId ly n) (lyVersions ly) of
  Just (l : _) -> rowOf ly l
  _ -> rowOf ly n

-- the album an id names now (a former id: the album it leads to)
albumOfId :: Layer -> AlbumKey -> AlbumKey
albumOfId ly n
  | M.member n (lyVersions ly) = n
  | otherwise = M.findWithDefault n n (lyFormer ly)

-- what a request names, as a version key: an album's id is its row's key
heldKey :: Layer -> AlbumKey -> AlbumKey
heldKey ly = \case
  k@(C _) -> rowOfName ly k
  k -> k

-- an album's name (its C id) for a key clutter holds
nameOf :: Layer -> AlbumKey -> AlbumKey
nameOf ly k = M.findWithDefault k k (lyName ly)

-- the versions of the album a held key belongs to, as the log has them, lead first
versionsOfKey :: Layer -> AlbumKey -> [AlbumKey]
versionsOfKey ly k = M.findWithDefault [k] (nameOf ly k) (lyVersions ly)

-- the same with the Apple Music albums from the store's lookup
allVersionsOf :: Layer -> AlbumKey -> [AlbumKey]
allVersionsOf ly k = ordNub (versionsOfKey ly k <> M.findWithDefault [] (nameOf ly k) (lyApple ly))

instance Show Env where
  show :: Env -> String
  show _ = "This is an Env"

envGetDiscogs :: AppM Discogs
envGetDiscogs = asks discogsR >>= readIORef

envGetEnvr :: AppM EnvR
envGetEnvr = do
  env <- ask
  am <- readIORef (albumsR env)
  lcs <- readIORef (locsR env)
  lds <- readIORef (playsR env)
  lns <- readIORef (listNamesR env)
  tm <- readIORef (tagsR env)
  pure $ EnvR am lcs lds lns tm

data EnvR = EnvR
  { albums :: Map AlbumKey Album
  , locs :: Map AlbumKey [PlaceAt] -- Env.locsR
  , plays :: [PlayEvent] -- the play log, oldest first
  , listNames :: Map Text Int
  , tags :: Map Text [AlbumKey]
  }

data Release = Release
  { daid :: Int
  , dinst :: Int
  , dtitle :: !Text
  , dartists :: [Text]
  , dartistids :: [Text] -- Wikidata store keys, parallel to dartists: "da:<id>", "ta:<id>", "" if none
  , dmaster :: Maybe Int -- Discogs master id
  , dreleased :: !Text
  , dadded :: !Text
  , dcover :: !Text
  , dfolder :: Int
  , dformat :: Text
  , damid :: Maybe Text -- the Apple Music album: Tidal's by the store's lookup, an Apple library album's in the catalogue
  , dlocIdx :: Maybe Int
  , dlocation :: Maybe Text
  , dtags :: [Text]
  , drating :: Int
  , dplays :: Int
  }
  deriving (Show)

data Album = Album
  { albumID :: AlbumKey
  , albumInst :: Int
  , albumTitle :: Text
  , albumArtist :: Text
  , albumReleased :: Text
  , albumCover :: Text
  , albumAdded :: Text
  , albumFolder :: Int
  , albumURL :: Text
  , albumFormat :: Text
  , albumLookup :: Maybe AlbumKey -- the Apple Music album a store names for it: a Tidal album's by the Tidal store's lookup (a version of its album if Layer.lyApple says so), an Apple library album's own in the catalogue
  , albumLocIdx :: Maybe Int
  , albumLocation :: Maybe Text
  , albumTags :: [Text]
  , albumRating :: Int
  , albumPlays :: Int -- Discogs collection field 7 "Plays"
  , albumListenedDates :: [Text] -- play times from clutter's play log, newest first
  , albumWikiKeys :: [Text] -- Wikidata store keys of the album, best first: "dm:<id>", "t:<id>", "a:<id>"
  , albumWiki :: Maybe Text -- Wikipedia page (English, else German), from wikidata.json
  , albumAllMusic :: Maybe Text -- AllMusic page
  , albumArtists :: [ArtistRef] -- one per artist, with its links
  }
  deriving (Show, Generic)

-- an album's artist, with links from wikidata.json (Wikidata.attachWiki)
data ArtistRef = ArtistRef
  { arName :: Text -- display name, without the Discogs "(n)" suffix
  , arKey :: Text -- Wikidata store key, "da:<id>" or "ta:<id>", "" if none
  , arWiki :: Maybe Text
  , arAllMusic :: Maybe Text
  }
  deriving (Show, Generic)
instance ToJSON ArtistRef

-- What is on disk about versions but not in Album (Details.hs): each version's own facts, and
-- a length to stand in for one that is missing.
data Facts = Facts
  { ownFacts :: AlbumKey -> AlbumFacts
  , standIn :: (AlbumKey -> AlbumFacts) -> [AlbumKey] -> AlbumKey -> Maybe (Int, Text) -- the facts as known now, the album's versions, the one without a length -> seconds, and whose they are ("on Tidal", "in the files")
  }

-- facts about a version, its own only
data AlbumFacts = AlbumFacts
  { afLength :: Maybe Int -- seconds
  , afTracks :: Maybe Int
  , afQuality :: Maybe Text -- "Hi-Res lossless", "Lossless", "Dolby Atmos"
  , afLabel :: Maybe Text -- Discogs label and catalog number, or Tidal's copyright line
  , afReleased :: Maybe Text -- the full date, "2025-09-26"
  , afKind :: Maybe Text -- "EP", "Single"; Nothing for an album
  , afExplicit :: Bool
  , afStyles :: [Text] -- Discogs styles
  , afGone :: Maybe Text -- since when the album is known to be off Tidal, or Apple Music
  , afUpc :: Maybe Text -- a Tidal album's barcode
  , afOriginal :: Maybe Int -- a record: the year of its Discogs master, the album's first release
  , afArtists :: [TidalArtist] -- the artists of its Tidal album, for the links to their Tidal pages
  }
  deriving (Show, Generic)
instance ToJSON AlbumFacts

-- a name with its Tidal artist id
data TidalArtist = TidalArtist
  { taName :: Text
  , taId :: Int
  }
  deriving (Show, Eq, Generic)
instance ToJSON TidalArtist

instance Eq Album where
  (==) a b = albumID a == albumID b
instance ToJSON Album

-- one line of clutter's play log, listened/YYYY.jsonl (see Listened.hs)
data PlayEvent = PlayEvent
  { peTs :: Text -- local time with UTC offset, or a bare date for imported date-only plays
  , peSrc :: Text -- discogs|tidal|apple|qobuz|jellyfin
  , peDiscogs :: Maybe Int
  , peInst :: Maybe Int
  , peTidal :: Maybe Int
  , peApple :: Maybe Int
  , peApplelib :: Maybe Text -- Apple Music library id, for albums without a catalog id
  , peJellyfin :: Maybe Text -- Jellyfin item id; it changes when the files move, artist and title stay
  , peArtist :: Text
  , peTitle :: Text
  , peVia :: Text -- clutter | import:discogs-list | import:want | import:albumsplayed | manual
  , peNote :: Maybe Text
  }
  deriving (Eq, Show, Generic)

peOptions :: Options
peOptions =
  defaultOptions
    { fieldLabelModifier = map toLower . drop 2
    , omitNothingFields = True
    }
instance ToJSON PlayEvent where
  toJSON = genericToJSON peOptions
  toEncoding = genericToEncoding peOptions
instance FromJSON PlayEvent where
  parseJSON = genericParseJSON peOptions
