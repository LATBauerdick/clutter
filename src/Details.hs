{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- Per-album facts that are on disk but not in the Album record: length, track count, audio
-- quality, label, full release date, kind, explicit flag, Discogs styles. Read once at server
-- start from the Discogs collection cache (cache/draw<N>.json) and the Tidal album store
-- (~/Sync/clutter/tidal-albums.json, CLUTTER_TIDAL_ALBUMS overrides). A missing or unreadable
-- file means no facts from it, no error; a malformed entry is skipped, not the whole file.
-- Phase 1 of docs/album-page-plan.md; the facts go out with /api/albumxq.
module Details (
  DetailStore,
  AlbumFacts (..),
  emptyDetailStore,
  readDetailStore,
  factsFor,
  attachLength,
) where

import Data.Aeson (FromJSON (..), Value, eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Relude
import Control.Exception (try)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO (hPutStrLn)
import Jellyfin (jellyfinSecs, readJellyfinStore)
import Tracks (cacheDir)
import Types (Album (..), AlbumFacts (..), AlbumKey (..), TidalArtist (..))
import Wikidata (displayName)

-- Discogs release facts
data DFacts = DFacts
  { dfLabel :: Maybe Text
  , dfStyles :: [Text]
  , dfMaster :: Maybe Int
  }

-- Tidal album facts
data TFacts = TFacts
  { tfLength :: Maybe Int
  , tfTracks :: Maybe Int
  , tfQuality :: Maybe Text
  , tfCopyright :: Maybe Text
  , tfReleased :: Maybe Text
  , tfKind :: Maybe Text
  , tfExplicit :: Bool
  , tfGone :: Maybe Text
  , tfArtists :: [TidalArtist] -- the album's artists with their Tidal ids
  }

-- a looked-up length: the release's own (from Discogs); and, where Discogs has none, that of
-- a Tidal album of the same album (its id, seconds, tracks)
data Looked = Looked {lkSecs :: Maybe Int, lkTracks :: Maybe Int, lkTidal :: Maybe (Int, Maybe Int, Maybe Int)}

data DetailStore = DetailStore
  { dsDiscogs :: Map Int DFacts -- by Discogs release id
  , dsTidal :: Map Int TFacts -- by Tidal album id
  , dsCached :: Map Int (Maybe Int, Maybe Int) -- by Discogs release id: seconds, summed from its cached tracks
  , dsLengths :: Map Int Looked -- by Discogs release id (album-lengths.json)
  , dsMasters :: Map Int Int -- by Discogs master id: the year of the first release (master-years.json)
  , dsJellyfin :: Map Text Int -- by Jellyfin album id: seconds (jellyfin-albums.json)
  }

emptyDetailStore :: DetailStore
emptyDetailStore = DetailStore M.empty M.empty M.empty M.empty M.empty M.empty

-- Discogs ---------------------------------------------------------------------------------

-- the "releases" array, kept as raw values so one odd release cannot spoil the file
newtype DPage = DPage [Value]
instance FromJSON DPage where
  parseJSON = withObject "discogs page" $ \o -> DPage <$> o .:? "releases" .!= []

data DLabel = DLabel {dlName :: Maybe Text, dlCatno :: Maybe Text}
instance FromJSON DLabel where
  parseJSON = withObject "discogs label" $ \o -> DLabel <$> o .:? "name" <*> o .:? "catno"

parseRelease :: Value -> Parser (Int, DFacts)
parseRelease = withObject "discogs release" $ \o -> do
  rid <- o .: "id"
  bi <- o .:? "basic_information"
  (labels, styles, master) <- case bi of
    Nothing -> pure ([], [], Nothing)
    Just b ->
      withObject
        "basic_information"
        (\bo -> (,,) <$> bo .:? "labels" .!= [] <*> bo .:? "styles" .!= [] <*> (mfilter (> 0) <$> bo .:? "master_id"))
        b
  pure (rid, DFacts (viaNonEmpty head labels >>= labelText) styles master)

-- "name · catno", just "name" without a catalogue number
labelText :: DLabel -> Maybe Text
labelText l = case T.strip . displayName <$> dlName l of
  Just n
    | not (T.null n) -> Just $ case T.strip <$> dlCatno l of
        Just c | not (T.null c), T.toLower c /= "none" -> n <> " · " <> c
        _ -> n
  _ -> Nothing

readDiscogs :: IO (Map Int DFacts)
readDiscogs = go 1 M.empty
 where
  go :: Int -> Map Int DFacts -> IO (Map Int DFacts)
  go n acc = do
    let fn = "cache" </> ("draw" <> show n <> ".json")
    ok <- doesFileExist fn
    if not ok
      then do
        when (n == 1) $ hPutStrLn stderr ("no Discogs cache at " <> fn <> " -- no labels/styles")
        when (n > 1) $
          hPutStrLn stderr $
            "details: discogs " <> show (M.size acc) <> " releases"
        pure acc
      else
        eitherDecode <$> readFileLBS fn >>= \case
          Left err -> hPutStrLn stderr ("Discogs cache " <> fn <> ": " <> err) >> go (n + 1) acc
          Right (DPage vs) ->
            -- left-biased: the first occurrence of a release wins
            go (n + 1) (M.union acc (M.fromList (reverse (mapMaybe (parseMaybe parseRelease) vs))))

-- Tidal -----------------------------------------------------------------------------------

-- the "albums" object, entries kept raw so an entry without "album" is just skipped
newtype TStore = TStore (Map Text Value)
instance FromJSON TStore where
  parseJSON = withObject "tidal store" $ \o -> TStore <$> o .:? "albums" .!= M.empty

newtype TMeta = TMeta [Text]
instance FromJSON TMeta where
  parseJSON = withObject "mediaMetadata" $ \o -> TMeta <$> o .:? "tags" .!= []

parseTidal :: Value -> Parser TFacts
parseTidal = withObject "tidal entry" $ \e -> do
  a <- e .: "album"
  gone <- e .:? "gone"
  withObject
    "tidal album"
    ( \o -> do
        tags <- maybe [] (\(TMeta ts) -> ts) <$> o .:? "mediaMetadata"
        aq <- o .:? "audioQuality"
        typ <- o .:? "type"
        arts <- o .:? "artists" .!= []
        TFacts
          <$> o .:? "duration"
          <*> o .:? "numberOfTracks"
          <*> pure (qualityText (if null tags then maybeToList aq else tags))
          <*> (mfilter (not . T.null) <$> o .:? "copyright")
          <*> (mfilter (not . T.null) <$> o .:? "releaseDate")
          <*> pure (typ >>= kindText)
          <*> o .:? "explicit" .!= False
          <*> pure gone
          <*> pure (mapMaybe (parseMaybe artist) (arts :: [Value]))
    )
    a

artist :: Value -> Parser TidalArtist
artist = withObject "tidal artist" $ \o -> TidalArtist <$> o .: "name" <*> o .: "id"

qualityText :: [Text] -> Maybe Text
qualityText tags = case (base, atmos) of
  (Just b, True) -> Just (b <> " · Dolby Atmos")
  (Just b, False) -> Just b
  (Nothing, True) -> Just "Dolby Atmos"
  (Nothing, False) -> Nothing
 where
  base
    | "HIRES_LOSSLESS" `elem` tags = Just "Hi-Res lossless"
    | "LOSSLESS" `elem` tags = Just "Lossless"
    | otherwise = Nothing
  atmos = "DOLBY_ATMOS" `elem` tags

kindText :: Text -> Maybe Text
kindText = \case
  "EP" -> Just "EP"
  "SINGLE" -> Just "Single"
  _ -> Nothing

tidalStorePath :: IO FilePath
tidalStorePath =
  lookupEnv "CLUTTER_TIDAL_ALBUMS" >>= \case
    Just f | not (null f) -> pure f
    _ -> do
      home <- fromMaybe "." <$> lookupEnv "HOME"
      pure $ home </> "Sync" </> "clutter" </> "tidal-albums.json"

readTidal :: IO (Map Int TFacts)
readTidal = do
  fn <- tidalStorePath
  ok <- doesFileExist fn
  if not ok
    then hPutStrLn stderr ("no Tidal album store at " <> fn <> " -- no Tidal details") $> M.empty
    else
      eitherDecode <$> readFileLBS fn >>= \case
        Left err -> hPutStrLn stderr ("Tidal album store " <> fn <> ": " <> err) $> M.empty
        Right (TStore m) -> do
          let facts =
                M.fromList
                  [ (i, f)
                  | (k, v) <- M.toList m
                  , Just i <- [readMaybe (toString k)]
                  , Just f <- [parseMaybe parseTidal v]
                  ]
          hPutStrLn stderr $
            "details: tidal " <> show (M.size facts) <> "/" <> show (M.size m)
          pure facts

-- store and lookup ------------------------------------------------------------------------

readDetailStore :: IO DetailStore
readDetailStore = DetailStore <$> readDiscogs <*> readTidal <*> readCached <*> readLengths <*> readMasterYears <*> (jellyfinSecs <$> readJellyfinStore)

-- Playing times of the Discogs releases that the Tidal album store does not cover, looked up
-- by scripts/update-lengths.py: ~/Sync/clutter/album-lengths.json (CLUTTER_ALBUM_LENGTHS
-- overrides), {"releases": {"<id>": {"secs": …, "tracks": …, "source": "discogs", "tidal": {…}}}}; secs is null where Discogs
-- has no durations. A missing or unreadable store means no lengths from it, no error.
readLengths :: IO (Map Int Looked)
readLengths = do
  fn <-
    lookupEnv "CLUTTER_ALBUM_LENGTHS" >>= \case
      Just f | not (null f) -> pure f
      _ -> do
        home <- fromMaybe "." <$> lookupEnv "HOME"
        pure $ home </> "Sync" </> "clutter" </> "album-lengths.json"
  ok <- doesFileExist fn
  if not ok
    then hPutStrLn stderr ("no album lengths at " <> fn <> " -- run scripts/update-lengths.py") $> M.empty
    else
      eitherDecode <$> readFileLBS fn >>= \case
        Left err -> hPutStrLn stderr ("album lengths " <> fn <> ": " <> err) $> M.empty
        Right v -> do
          let m =
                M.fromList
                  [ (i, e)
                  | (k, x) <- maybe [] M.toList (parseMaybe releases v)
                  , Just i <- [readMaybe (toString k)]
                  , Just e <- [parseMaybe entry x]
                  ]
          hPutStrLn stderr $
            "lengths: " <> show (M.size (M.filter (\l -> isJust (lkSecs l) || isJust (lkTidal l)) m)) <> "/" <> show (M.size m)
          pure m
 where
  releases :: Value -> Parser (Map Text Value)
  releases = withObject "album lengths" (\o -> o .:? "releases" .!= M.empty)
  entry :: Value -> Parser Looked
  entry = withObject "length" $ \o -> do
    secs <- mfilter (> 0) <$> o .:? "secs"
    tracks <- o .:? "tracks"
    source <- o .:? "source" .!= ""
    -- an entry from before 2026-12-24 can be the Tidal album's alone
    case T.stripPrefix "tidal:" source >>= readMaybe . toString of
      Just t -> pure (Looked Nothing Nothing (Just (t, secs, tracks)))
      Nothing -> Looked secs tracks <$> (o .:? "tidal" >>= traverse standIn)
  standIn = withObject "tidal length" $ \o -> (,,) <$> o .: "id" <*> (mfilter (> 0) <$> o .:? "secs") <*> o .:? "tracks"

-- The years of the Discogs masters, looked up by scripts/update-master-years.py:
-- ~/Sync/clutter/master-years.json (CLUTTER_MASTER_YEARS overrides). No file: no years.
readMasterYears :: IO (Map Int Int)
readMasterYears = do
  fn <-
    lookupEnv "CLUTTER_MASTER_YEARS" >>= \case
      Just f | not (null f) -> pure f
      _ -> do
        home <- fromMaybe "." <$> lookupEnv "HOME"
        pure $ home </> "Sync" </> "clutter" </> "master-years.json"
  ok <- doesFileExist fn
  if not ok
    then pure M.empty
    else
      eitherDecode <$> readFileLBS fn >>= \case
        Left err -> hPutStrLn stderr ("master years " <> fn <> ": " <> err) $> M.empty
        Right v -> do
          let m = M.fromList [(i, y) | (k, e) <- maybe [] M.toList (parseMaybe years v), Just i <- [readMaybe (toString k)], Just (Just y) <- [parseMaybe (withObject "master" (.:? "year")) e]]
          hPutStrLn stderr $ "master years: " <> show (M.size m)
          pure m
 where
  years :: Value -> Parser (Map Text Value)
  years = withObject "master years" (.: "masters")

-- The length and track count of a Discogs release from the page's details cache (Tracks,
-- album-details/D<id>.json); the length is the sum of its track durations, if Discogs gave one
-- for every track. Only releases opened once are there.
readCached :: IO (Map Int (Maybe Int, Maybe Int))
readCached = do
  dir <- cacheDir
  ok <- doesDirectoryExist dir
  fns <- if ok then listDirectory dir else pure []
  M.fromList . catMaybes <$> mapM (entry dir) fns
 where
  entry :: FilePath -> FilePath -> IO (Maybe (Int, (Maybe Int, Maybe Int)))
  entry dir fn = case T.stripSuffix ".json" (toText fn) >>= T.stripPrefix "D" >>= readMaybe . toString of
    Nothing -> pure Nothing -- other keys, and the "-tidal" versions
    Just n -> do
      r <- try (readFileLBS (dir </> fn)) :: IO (Either SomeException LByteString)
      pure $ case r of
        Right b | Just s <- rightToMaybe (eitherDecode b) >>= parseMaybe total -> Just (n, s)
        _ -> Nothing
  total :: Value -> Parser (Maybe Int, Maybe Int)
  total = withObject "album details" $ \o -> do
    ts <- o .:? "atTracks" .!= []
    secs <- mapM (withObject "track" (.:? "tkSecs")) (ts :: [Value])
    when (null ts) (fail "no tracks")
    pure (mfilter (> 0) (sum <$> sequence (secs :: [Maybe Int])), Just (length ts))

-- length.* tags, so that the focus can pick albums by playing time: length.<30min, <40min,
-- <50min, <60min, <70min (an album of 25 minutes has all five), length.>70min, or
-- length.unknown. "50 minutes and more" is the focus "without length.<50min". Idempotent.
attachLength :: (Album -> AlbumFacts) -> Map k Album -> Map k Album
attachLength facts = M.map $ \a ->
  a{albumTags = filter (not . ("length." `T.isPrefixOf`)) (albumTags a) <> lengthTags (afLength (facts a))}

lengthTags :: Maybe Int -> [Text]
lengthTags = \case
  Just s
    | s > 0 ->
        ["length.<" <> show m <> "min" | m <- [30, 40, 50, 60, 70 :: Int], s < m * 60]
          <> ["length.>70min" | s >= 70 * 60]
  _ -> ["length.unknown"]

factsFor :: DetailStore -> Album -> AlbumFacts
factsFor ds a =
  AlbumFacts
    { afLength = ownSecs <|> (if sameTracks then tidalSecs else Nothing) <|> files
    , afTracks = ownTracks <|> (if isJust ownSecs then Nothing else tidalTracks)
    , afQuality = tf >>= tfQuality
    , afLabel = (df >>= dfLabel) <|> (tf >>= tfCopyright)
    , afReleased = tf >>= tfReleased
    , afKind = tf >>= tfKind
    , afExplicit = maybe False tfExplicit tf
    , afStyles = maybe [] dfStyles df
    , afGone = tf >>= tfGone
    , afOriginal = df >>= dfMaster >>= (`M.lookup` dsMasters ds)
    , afArtists = maybe [] tfArtists tf
    }
 where
  tidalId = case albumID a of
    T n -> Just n
    _ -> albumTidal a >>= readMaybe . toString . T.strip
  tf = tidalId >>= (`M.lookup` dsTidal ds)
  df = case albumID a of
    D n -> M.lookup n (dsDiscogs ds)
    _ -> Nothing
  -- a record's or a file album's own playing time and track count come first: its Tidal album
  -- may be another edition (Gainsbourg's "Live": 20 tracks on vinyl, 29 on Tidal)
  (ownSecs, ownTracks) = case albumID a of
    D n ->
      let cached = M.lookup n (dsCached ds)
       in ((cached >>= fst) <|> (looked >>= lkSecs), (cached >>= snd) <|> (looked >>= lkTracks))
    J i -> (M.lookup i (dsJellyfin ds), Nothing)
    _ -> (Nothing, Nothing)
  looked = case albumID a of
    D n -> M.lookup n (dsLengths ds)
    _ -> Nothing
  -- its Tidal album's, from the album store or as looked up: they stand in for missing ones,
  -- but the playing time not where the track counts differ
  -- (as looked up: only if that is still the album's Tidal album)
  tidalLooked = mfilter (\(t, _, _) -> Just t == tidalId) (looked >>= lkTidal)
  tidalSecs = (tf >>= tfLength) <|> (tidalLooked >>= \(_, s, _) -> s)
  tidalTracks = (tf >>= tfTracks) <|> (tidalLooked >>= \(_, _, n) -> n)
  sameTracks = isNothing ownTracks || ownTracks == tidalTracks
  -- the files' playing time: the album's own, or that of the file album a release names
  files = case albumID a of
    J i -> M.lookup i (dsJellyfin ds)
    _ -> albumJellyfin a >>= (`M.lookup` dsJellyfin ds) . T.toLower
