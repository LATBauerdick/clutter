{-# LANGUAGE LambdaCase #-}

-- Albums on the file server, as Jellyfin knows them (docs/jellyfin-plan.md).
--
-- scripts/update-jellyfin-albums.py fills ~/Sync/clutter/jellyfin-albums.json
-- (CLUTTER_JELLYFIN_ALBUMS overrides) from Jellyfin's API; the server only reads that
-- snapshot. Every album in it becomes a J<id> album with the tags provider.jellyfin and
-- storage.<name> (the storage location: the Jellyfin library, or a folder of it, as
-- ~/Sync/clutter/storage-map.json says). A missing or unreadable store means no Jellyfin
-- albums, no error.
--
-- The address a browser reaches Jellyfin at (covers, "Open in Jellyfin") is the store's
-- "web", or CLUTTER_JELLYFIN; empty means there are no such links.
module Jellyfin (
  JellyfinStore (..),
  readJellyfinStore,
  jellyfinAlbums,
  jellyfinSecs,
  jellyfinPaths,
  jellyfinApi,
  storePath,
  storeLabels,
  classicalStores,
  apartStores,
  workFiles,
  shownTitles,
) where

import Data.Aeson (FromJSON (..), Value, eitherDecode, withObject, (.!=), (.:?))
import Data.Aeson.Types (parseMaybe)
import Data.Char (isDigit)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Relude
import Data.Time (UTCTime)
import System.Directory (doesFileExist, getModificationTime)
import System.IO.Unsafe (unsafePerformIO)
import System.FilePath ((</>))
import System.IO (hPutStrLn)
import Types (Album (..), AlbumKey (..), ArtistRef (..), TagFolder (..))

data JAlbum = JAlbum
  { jaTitle :: Text
  , jaArtist :: Text
  , jaArtists :: [Text]
  , jaYear :: Int
  , jaAdded :: Text
  , jaSecs :: Int
  , jaStorage :: Text
  , jaImage :: Bool
  , jaPath :: Text -- the album's folder as Jellyfin sees it, "" if the store has none
  }

instance FromJSON JAlbum where
  parseJSON = withObject "Jellyfin album" $ \o ->
    JAlbum
      <$> o .:? "title" .!= ""
      <*> o .:? "artist" .!= ""
      <*> o .:? "artists" .!= []
      <*> o .:? "year" .!= 0
      <*> o .:? "added" .!= ""
      <*> o .:? "secs" .!= 0
      <*> o .:? "storage" .!= ""
      <*> o .:? "image" .!= False
      <*> o .:? "path" .!= ""

data JellyfinStore = JellyfinStore
  { jsWeb :: Text -- Jellyfin as a browser reaches it, no trailing slash; "" if not known
  , jsAlbums :: Map Text JAlbum -- by Jellyfin item id, 32 hex digits, lower case
  }

data StoreFile = StoreFile Text (Map Text JAlbum)
instance FromJSON StoreFile where
  parseJSON = withObject "Jellyfin album store" $ \o ->
    StoreFile <$> o .:? "web" .!= "" <*> o .:? "albums" .!= M.empty

storePath :: IO FilePath
storePath =
  lookupEnv "CLUTTER_JELLYFIN_ALBUMS" >>= \case
    Just f | not (null f) -> pure f
    _ -> do
      home <- fromMaybe "." <$> lookupEnv "HOME"
      pure $ home </> "Sync" </> "clutter" </> "jellyfin-albums.json"

readJellyfinStore :: IO JellyfinStore
readJellyfinStore = do
  fn <- storePath
  webEnv <- maybe "" toText <$> lookupEnv "CLUTTER_JELLYFIN"
  let web w = T.dropWhileEnd (== '/') (if T.null webEnv then w else webEnv)
  ok <- doesFileExist fn
  if not ok
    then hPutStrLn stderr ("no Jellyfin albums at " <> fn <> " -- run scripts/update-jellyfin-albums.py") $> JellyfinStore (web "") M.empty
    else
      eitherDecode <$> readFileLBS fn >>= \case
        Left err -> hPutStrLn stderr ("Jellyfin albums " <> fn <> ": " <> err) $> JellyfinStore (web "") M.empty
        Right (StoreFile w as) -> do
          let as' = M.mapKeys T.toLower as
          hPutStrLn stderr $ "jellyfin: " <> show (M.size as') <> " albums"
          pure (JellyfinStore (web w) as')

-- The names the storage locations are shown under: the "label" of an entry in the storage map
-- (CLUTTER_STORAGE_MAP), where it has one. Read each time the menu is asked for, so a
-- changed label shows after a reload of the page. Tags and list names keep the "name".
data StoreEntry = StoreEntry
  { seName :: Maybe Text
  , seLabel :: Maybe Text
  , seClassical :: Bool
  , sePrefix :: Text
  , seWorks :: Bool -- its folders are works, each a list of its own
  , seInbox :: Bool -- False: what is only there does not wait in the Inbox
  }
instance FromJSON StoreEntry where
  parseJSON = withObject "storage map entry" $ \o ->
    StoreEntry <$> o .:? "name" <*> (mfilter (not . T.null) <$> o .:? "label") <*> o .:? "classical" .!= False <*> o .:? "prefix" .!= "" <*> o .:? "works" .!= False <*> o .:? "inbox" .!= True

storeLabels :: IO [(Text, Text)]
storeLabels = storageMap <&> \es -> ordNub [(n, l) | e <- es, Just n <- [seName e], Just l <- [seLabel e]]

-- the storage locations that hold classical music only ("classical": true)
classicalStores :: IO [Text]
classicalStores = storageMap <&> \es -> ordNub [n | e <- es, seClassical e, Just n <- [seName e]]

-- the stores whose albums do not wait in the Inbox ("inbox": false; LATB 2026-12-27)
apartStores :: IO [Text]
apartStores = storageMap <&> \es -> ordNub [n | e <- es, not (seInbox e), Just n <- [seName e]]

-- The stores that are sorted by work ("works": true; LATB 2026-12-27): "<store>: <folder>" ->
-- the recordings in that folder, Jellyfin id and
-- its folder's name with the year first (recordingName), in the order of the numbers their own
-- folders begin with (there: by year), those without one last. The lists "Server <store>: <folder>".
workFiles :: IO (Map Text [(Text, Text)])
workFiles = do
  es <- filter (\e -> seWorks e && not (T.null (sePrefix e))) <$> storageMap
  if null es
    then pure M.empty
    else do
      ps <- jellyfinPaths
      pure . M.map (map snd . sortOn fst) $
        M.fromListWith
          (<>)
          [ (n <> ": " <> work, [((fromMaybe maxBound (readMaybe (toString (T.takeWhile isDigit rcd))) :: Int, rcd), (i, recordingName rcd))])
          | e <- es
          , Just n <- [seName e]
          , (i, p) <- M.toList ps
          , Just r <- [T.stripPrefix (T.dropWhileEnd (== '/') (sePrefix e) <> "/") p]
          , (work, rest) <- [T.breakOn "/" r]
          , let rcd = T.drop 1 rest
          , not (T.null rcd)
          ]

storageMap :: IO [StoreEntry]
storageMap = do
  fn <-
    lookupEnv "CLUTTER_STORAGE_MAP" >>= \case
      Just f | not (null f) -> pure f
      _ -> do
        home <- fromMaybe "." <$> lookupEnv "HOME"
        pure $ home </> "Sync" </> "clutter" </> "storage-map.json"
  ok <- doesFileExist fn
  if not ok
    then pure []
    else
      eitherDecode <$> readFileLBS fn >>= \case
        Left err -> hPutStrLn stderr ("storage map " <> fn <> ": " <> err) $> []
        Right es -> pure es

-- "97 Karajan, Berliner Philharmoniker (DG, 1979)" -> "1979 · Karajan, Berliner
-- Philharmoniker (DG)": without the number, the year first, since a card cuts a long title off
-- (LATB 2026-12-27); folders below it follow (" · Tosca CD1"). No year found: only the number goes.
recordingName :: Text -> Text
recordingName rcd = T.intercalate " · " (yearFirst (noNumber top) : rest)
 where
  (top, rest) = case T.splitOn "/" rcd of
    t : ts -> (t, ts)
    [] -> (rcd, [])
  noNumber t = case T.span isDigit t of
    (d, r) | not (T.null d), Just (' ', r') <- T.uncons r, not (T.null (T.strip r')) -> T.strip r'
    _ -> t
  yearFirst t = fromMaybe t (viaNonEmpty head (mapMaybe (yearAt t) [1 .. T.length t - 5]))
  -- "1979)" or a span, "1956-1975)", at i; not the end of a longer number or of a span
  yearAt t i =
    let (before, from) = T.splitAt i t
        y0 = T.take 4 from
        to = case T.stripPrefix "-" (T.drop 4 from) of
          Just r | d <- T.takeWhile isDigit r, T.length d `elem` [2, 4] -> "-" <> d
          _ -> ""
        y = y0 <> to
        about = "~" `T.isSuffixOf` before
        lead = T.dropWhileEnd (`elem` ("~, " :: String)) before
        after = T.drop (T.length y + 1) from
        sure = T.length y0 == 4 && T.all isDigit y0 && T.take 1 (T.drop (T.length y) from) == ")" && not (T.any (\c -> isDigit c || c == '-') (T.takeEnd 1 before))
        named = if "(" `T.isSuffixOf` lead then T.stripEnd (T.dropEnd 1 lead) <> after else lead <> (if "(" `T.isInfixOf` lead then ")" else "") <> after
     in if sure then Just ((if about then "~" else "") <> y <> " · " <> named) else Nothing

-- What an album that is a recording in a store sorted by work is called on the page: "Puccini -
-- Tosca · 1979 · Karajan, Berliner Philharmoniker (DG)" instead of its files' title, which is
-- the work's or "Unknown Album" (LATB 2026-12-27). For showing only: searches, matches and the
-- log keep the files' title. An album that is led by another version keeps that one's title.
shownTitles :: IO (Album -> Album)
shownTitles = do
  ws <- workFiles
  let names = M.fromList [(i, T.drop 2 (snd (T.breakOn ": " w)) <> " · " <> t) | (w, rs) <- M.toList ws, (i, t) <- rs]
  pure $ \a -> case albumID a of
    J i | Just t <- M.lookup i names -> a{albumTitle = t}
    _ -> a

-- playing times in seconds, where Jellyfin has one
jellyfinSecs :: JellyfinStore -> Map Text Int
jellyfinSecs = M.filter (> 0) . M.map jaSecs . jsAlbums

jellyfinAlbums :: JellyfinStore -> [Album]
jellyfinAlbums (JellyfinStore web as) = uncurry toAlbum <$> M.toList as
 where
  have = not (T.null web)
  toAlbum i a =
    Album
      { albumID = J i
      , albumInst = 0
      , albumTitle = jaTitle a
      , albumArtist = jaArtist a
      , albumReleased = if jaYear a > 0 then show (jaYear a) else ""
      , albumCover = if have && jaImage a then web <> "/Items/" <> i <> "/Images/Primary?fillWidth=320&fillHeight=320&quality=90" else ""
      , albumAdded = jaAdded a
      , albumFolder = fromEnum TJellyfin
      , albumURL = if have then web <> "/web/#/details?id=" <> i else ""
      , albumFormat = "Jellyfin"
      , albumLookup = Nothing
      , albumLocIdx = Nothing
      , albumLocation = Nothing
      , albumTags = "provider.jellyfin" : ["storage." <> jaStorage a | not (T.null (jaStorage a))]
      , albumRating = 0
      , albumPlays = 0
      , albumListenedDates = []
      , albumWikiKeys = []
      , albumWiki = Nothing
      , albumAllMusic = Nothing
      , albumArtists =
          [ ArtistRef{arName = n, arKey = "", arWiki = Nothing, arAllMusic = Nothing}
          | n <- if null (jaArtists a) then [jaArtist a | not (T.null (jaArtist a))] else jaArtists a
          ]
      }

-- Jellyfin as the server reaches its API: the store's "api" (what the update script used),
-- no trailing slash; "" if there is none
jellyfinApi :: IO Text
jellyfinApi = do
  fn <- storePath
  ok <- doesFileExist fn
  if not ok
    then pure ""
    else
      readFileLBS fn <&> \bs -> case eitherDecode bs :: Either String Value of
        Right v | Just a <- parseMaybe (withObject "store" (.:? "api")) v -> T.dropWhileEnd (== '/') (fromMaybe "" a)
        _ -> ""

-- The folder of every file album as Jellyfin sees it (item id -> "/media/music/…"), for
-- finding the same folder on a player that has the share (App: playing files on the Node).
-- Read from the store when first asked for and again when the file has changed.
jellyfinPaths :: IO (Map Text Text)
jellyfinPaths = do
  fn <- storePath
  ok <- doesFileExist fn
  if not ok
    then pure M.empty
    else do
      mt <- getModificationTime fn
      readIORef pathsCache >>= \case
        Just (t, ps) | t == mt -> pure ps
        _ ->
          eitherDecode <$> readFileLBS fn >>= \case
            Left _ -> pure M.empty
            Right (StoreFile _ as) -> do
              let ps = M.filter (not . T.null) (M.map jaPath (M.mapKeys T.toLower as))
              writeIORef pathsCache (Just (mt, ps))
              pure ps

{-# NOINLINE pathsCache #-}
pathsCache :: IORef (Maybe (UTCTime, Map Text Text))
pathsCache = unsafePerformIO (newIORef Nothing)
