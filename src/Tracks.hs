{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- Track list, credits and review for the album page, fetched on demand the first time a page
-- is opened and then kept per album in ~/Sync/clutter/album-details/<key>.json
-- (CLUTTER_ALBUM_DETAILS overrides). Tidal when the album has a Tidal id (tracks, credits,
-- review), else Discogs for a Discogs release (tracks, credits); a file album's from Jellyfin
-- (tracks and the files' quality; no credits: asking Jellyfin for people triples its time),
-- with the review of its Tidal album if it has one. Where Tidal has no review, the
-- lead of the Wikipedia article takes its place: the album's page if it has one, else that of
-- its first artist with one. Tokens come from tok.json in
-- the working directory, read at fetch time because the Tidal token lives only 4 hours; no
-- part of a token is ever logged or returned.
module Tracks (Track (..), Credit (..), AlbumTracks (..), DiscogsRef (..), albumReview, albumTracks, discogsRef, cacheDir, jellyfinItems, fileQuality, cachedFileQuality, cachedLength, readFileQualities, writeFileQualities, fetchFileQuality, cachedRefCover, TSession, newTidal, tidalGet, tidalGetUrl, Query, httpGet, plainManager) where

import Control.Exception (SomeAsyncException, onException, throwIO, try)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, eitherDecode, encode, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Key (Key)
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.ByteString as B
import qualified Data.Char as Ch
import Data.List (elemIndex, zipWith3)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import Network.HTTP.Client (
  HttpException (..),
  HttpExceptionContent (..),
  Manager,
  checkResponse,
  httpLbs,
  managerResponseTimeout,
  parseRequest,
  requestHeaders,
  responseBody,
  responseStatus,
  responseTimeoutMicro,
  setQueryString,
 )
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Relude
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import qualified Data.Map.Strict as M
import Control.Concurrent.MVar (withMVar)
import System.IO.Unsafe (unsafePerformIO)
import System.IO (hClose, hPutStrLn, openTempFileWithDefaultPermissions)
import System.Process (readProcessWithExitCode)
import Jellyfin (jellyfinApi)
import Types (Album (..), AlbumKey (..), ArtistRef (..), keyText)
import Wikidata (displayName)

data Track = Track
  { tkDisc :: Int -- volume / disc number, 1 if unknown
  , tkPos :: Text -- position as shown: "1", "2" … (Tidal) or Discogs' "A1", "B2"
  , tkWork :: Maybe Text -- the work this track is a movement of (classical)
  , tkTitle :: Text -- the track title; the movement part only when tkWork is set
  , tkSecs :: Maybe Int -- duration in seconds
  , tkArtists :: [Text] -- Tidal track artists; [] for Discogs
  }
  deriving (Show, Generic)
instance ToJSON Track
instance FromJSON Track

data Credit = Credit
  { crRole :: Text -- "Producer", "Composer", "Piano" …
  , crNames :: [Text]
  , crIds :: Maybe [Maybe Int] -- Tidal's artist id of each name, where Tidal gave the credits; else Nothing
  }
  deriving (Show, Generic)
instance ToJSON Credit
instance FromJSON Credit

data AlbumTracks = AlbumTracks
  { atSource :: Text -- "tidal" | "discogs" | "files" | "Apple Music"
  , atFetched :: Text -- local time of the fetch, "2026-11-22T14:05"
  , atTracks :: [Track]
  , atCredits :: [Credit]
  , atReview :: Maybe Text -- plain text, paragraphs separated by "\n\n"
  , atReviewSource :: Maybe Text -- e.g. "TiVo"; "Wikipedia" for an article's lead
  , atReviewUrl :: Maybe Text -- the Wikipedia article the text is from
  , atReviewAbout :: Maybe Text -- the artist the text is about; Nothing: about the album
  , atAboutChecked :: Maybe Bool -- Wikipedia was asked (found or not): not again until a refresh
  , atQuality :: Maybe Text -- the files' format, "FLAC 24/96", "DSD64", "MP3 320"; Jellyfin only
  }
  deriving (Show, Generic)
instance ToJSON AlbumTracks
instance FromJSON AlbumTracks

-- entry point ---------------------------------------------------------------------------

-- a version shows its own tracks: a record those of its release, from Discogs; a stream
-- Tidal's or Apple Music's; a file album its own, from Jellyfin
data Source = FromTidal Int | FromDiscogs Int | FromJellyfin Text | FromApple Int

sourceOf :: AlbumKey -> Maybe Source
sourceOf = \case
  T n -> Just (FromTidal n)
  D n -> Just (FromDiscogs n)
  J j -> Just (FromJellyfin j)
  A n -> Just (FromApple n)
  _ -> Nothing

-- refresh = True skips the cache. Left is a short human-readable reason. Never throws
-- (asynchronous exceptions excepted: a cancelled request thread must stay cancellable).
-- editions: the album's Tidal editions (their ids), for the review: it is about the album,
-- whatever the pressing.
albumTracks :: Bool -> [Int] -> Album -> IO (Either Text AlbumTracks)
albumTracks refresh editions a =
  tryAll (albumTracks' refresh editions a) >>= \case
    Right r -> pure r
    Left e
      | isAsync e -> throwIO e
      | otherwise -> do
          -- the exception text may carry a URL or path, so it is not passed on
          logLine (keyText (albumID a) <> ": failed unexpectedly")
          pure (Left "tracks: unexpected error")

albumTracks' :: Bool -> [Int] -> Album -> IO (Either Text AlbumTracks)
albumTracks' refresh editions a = do
  dir <- cacheDir
  let key = keyText (albumID a)
      msrc = sourceOf (albumID a)
      fn = dir </> (toString key <> ".json")
  cached <- if refresh then pure Nothing else readCache fn
  case cached of
    Just at -> Right <$> withAbout dir fn a at
    Nothing -> case msrc of
      Nothing -> pure (Left "no source for tracks")
      Just src -> do
        mgr <- newTlsManagerWith tlsManagerSettings{managerResponseTimeout = responseTimeoutMicro 20000000}
        let srcName = case src of
              FromTidal _ -> "tidal"
              FromDiscogs _ -> "discogs"
              FromJellyfin _ -> "files"
              FromApple _ -> "Apple Music"
            -- none of its own: from the album's (other) Tidal editions
            withReview = \case
              Right ((ts, cs, Nothing, _), q) -> do
                rv <- fetchTidalReview mgr [n | n <- editions, T n /= albumID a]
                pure (Right ((ts, cs, fst <$> rv, rv >>= snd), q))
              other -> pure other
        r <- case src of
          FromTidal n -> fetchTidal mgr n >>= withReview . fmap (,Nothing)
          FromDiscogs n -> fetchDiscogs mgr n >>= withReview . fmap (,Nothing)
          FromJellyfin j -> fetchJellyfin j >>= withReview
          FromApple n -> fetchApple mgr n >>= withReview . fmap (,Nothing)
        case r of
          Left err -> do
            logLine (key <> ": " <> srcName <> " failed: " <> err)
            pure (Left err)
          Right ((ts, cs, rv, rvs), q) -> do
            now <- toText . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" <$> getZonedTime
            let at = AlbumTracks srcName now ts cs rv rvs Nothing Nothing Nothing q
            logLine (key <> ": " <> srcName <> ", " <> show (length ts) <> " tracks" <> maybe "" (", " <>) q)
            writeCache dir fn at
            Right <$> withAbout dir fn a at

type Fetched = ([Track], [Credit], Maybe Text, Maybe Text)

logLine :: Text -> IO ()
logLine t = hPutStrLn stderr ("album tracks " <> toString t)

tryAll :: IO a -> IO (Either SomeException a)
tryAll = try

isAsync :: SomeException -> Bool
isAsync e = isJust (fromException e :: Maybe SomeAsyncException)

-- cache -----------------------------------------------------------------------------------

-- The files' quality of a file album (album-layer-plan.md › Slice 9: the album page starts on
-- the version of the best quality): from its tracks in the cache (J<id>.json), else from the
-- quality store, ~/Sync/clutter/file-quality.json ($CLUTTER_FILE_QUALITY), which the server
-- fills ahead of time with Jellyfin's tracks alone -- no review, no Wikipedia, nothing in the
-- tracks cache -- so that a page opened later still looks those up as before. A store
-- entry "" means Jellyfin gave no quality (not asked again).
cachedFileQuality :: Map Text Text -> Text -> IO (Maybe Text)
cachedFileQuality store j = do
  dir <- cacheDir
  at <- readCache (dir </> (toString (keyText (J j)) <> ".json"))
  pure ((at >>= atQuality) <|> mfilter (not . T.null) (M.lookup j store))

-- The review is the album's, not the version's (concepts.md 2): of what the tracks cache has
-- for its versions (the lead first), a review of the album (Tidal's) before a Wikipedia article
-- about it before one about an artist. t: the version on show, whose own review stays where the
-- others have none.
albumReview :: [AlbumKey] -> AlbumTracks -> IO AlbumTracks
albumReview ks t = do
  dir <- cacheDir
  ats <- catMaybes <$> mapM (\k -> readCache (dir </> (toString (keyText k) <> ".json"))) ks
  let rank at
        | atReviewSource at /= Just "Wikipedia" = 0 :: Int
        | isNothing (atReviewAbout at) = 1
        | otherwise = 2
  pure $ case sortOn rank (filter (isJust . atReview) (ats <> [t])) of
    r : _ -> t{atReview = atReview r, atReviewSource = atReviewSource r, atReviewUrl = atReviewUrl r, atReviewAbout = atReviewAbout r}
    [] -> t

-- the length (if every track has one) and the number of tracks of a record or file album, once
-- its tracks are in the cache: known from then on, without a restart
cachedLength :: AlbumKey -> IO (Maybe (Maybe Int, Int))
cachedLength k = do
  dir <- cacheDir
  at <- readCache (dir </> (toString (keyText k) <> ".json"))
  pure $ case atTracks <$> at of
    Just ts | not (null ts) -> Just (mfilter (> 0) (sum <$> traverse tkSecs ts), length ts)
    _ -> Nothing

-- the image of a Discogs reference ("master/456", "release/123") as its cached entry has it;
-- nothing is fetched (the album page fetches references when it opens)
cachedRefCover :: Text -> IO (Maybe Text)
cachedRefCover ref = case T.splitOn "/" ref of
  [k, n] | k == "release" || k == "master", T.all Ch.isDigit n -> do
    dir <- cacheDir
    d <- readCache (dir </> toString ("discogs-" <> k <> "-" <> n <> ".json"))
    pure (d >>= drCover)
  _ -> pure Nothing

qualityStorePath :: IO FilePath
qualityStorePath =
  lookupEnv "CLUTTER_FILE_QUALITY" >>= \case
    Just p | not (null p) -> pure p
    _ -> do
      home <- fromMaybe "." <$> lookupEnv "HOME"
      pure $ home </> "Sync" </> "clutter" </> "file-quality.json"

-- unreadable or absent: empty
readFileQualities :: IO (Map Text Text)
readFileQualities = qualityStorePath >>= fmap (fromMaybe mempty) . readCache

-- new answers merged into the store as it is now (they win), under one lock: the background
-- fill and "Update this album" both write it, each only what it asked for
writeFileQualities :: Map Text Text -> IO ()
writeFileQualities new = withMVar qualityLock . const $ do
  fn <- qualityStorePath
  cur <- readFileQualities
  writeCache (takeDirectory fn) fn (new `M.union` cur)

{-# NOINLINE qualityLock #-}
qualityLock :: MVar ()
qualityLock = unsafePerformIO (newMVar ())

-- one file album's quality from Jellyfin (its tracks, nothing else); Left: it failed
fetchFileQuality :: Text -> IO (Either Text (Maybe Text))
fetchFileQuality j =
  tryAll (fetchJellyfin j) >>= \case
    Right r -> pure (snd <$> r)
    Left e
      | isAsync e -> throwIO e
      | otherwise -> pure (Left "failed unexpectedly")

cacheDir :: IO FilePath
cacheDir =
  lookupEnv "CLUTTER_ALBUM_DETAILS" >>= \case
    Just d | not (null d) -> pure d
    _ -> do
      home <- fromMaybe "." <$> lookupEnv "HOME"
      pure $ home </> "Sync" </> "clutter" </> "album-details"

-- unreadable or undecodable means absent: it is refetched and overwritten
readCache :: FromJSON a => FilePath -> IO (Maybe a)
readCache fn = do
  r <- tryAll $ doesFileExist fn >>= \ok -> if ok then Just <$> readFileBS fn else pure Nothing
  pure $ case r of
    Right (Just bs) -> rightToMaybe (eitherDecode (fromStrict bs))
    _ -> Nothing

-- temp file in the same directory, then rename, so a reader never sees half a file; a failed
-- write is logged, the fetched data is still returned
writeCache :: ToJSON a => FilePath -> FilePath -> a -> IO ()
writeCache dir fn at = do
  r <- tryAll $ do
    createDirectoryIfMissing True dir
    (tmp, h) <- openTempFileWithDefaultPermissions dir (takeFileName fn <> ".tmp")
    hClose h
    (writeFileLBS tmp (encode at) >> renameFile tmp fn)
      `onException` tryAll (removeFile tmp)
  whenLeft_ r $ \_ -> hPutStrLn stderr ("album tracks: could not write cache " <> fn)

-- credentials -----------------------------------------------------------------------------

-- a key of tok.json, read fresh each time; nothing about the file is ever reported
readToken :: Key -> IO (Maybe Text)
readToken k = do
  r <- tryAll (readFileBS "tok.json")
  pure $ case r of
    Right bs
      | Right v <- eitherDecode (fromStrict bs) ->
          mfilter (not . T.null) (parseMaybe (withObject "tok.json" (.: k)) (v :: Value))
    _ -> Nothing

-- ./tidalauth refreshes tok.json; its output can echo tokens, so it is discarded unread
runTidalAuth :: IO Bool
runTidalAuth =
  tryAll (readProcessWithExitCode "./tidalauth" [] "") <&> \case
    Right (ExitSuccess, _, _) -> True
    _ -> False

-- HTTP ------------------------------------------------------------------------------------

type Query = [(ByteString, Maybe ByteString)]

-- status and body; a non-2xx status is a normal result, only transport failures are Left
httpGet :: Manager -> Text -> String -> Query -> [(ByteString, ByteString)] -> IO (Either Text (Int, LByteString))
httpGet mgr svc url q hs = do
  r <- try $ do
    req0 <- parseRequest url
    let req =
          setQueryString
            q
            req0
              { requestHeaders = first fromString' <$> hs
              , checkResponse = \_ _ -> pure ()
              }
    resp <- httpLbs req mgr
    pure (fromEnum (responseStatus resp), responseBody resp)
  pure (first (httpErr svc) r)
 where
  fromString' = fromString . decodeUtf8

-- named by service only: the exception's own text includes the request with its headers
httpErr :: Text -> HttpException -> Text
httpErr svc = \case
  HttpExceptionRequest _ ResponseTimeout -> svc <> ": timed out"
  HttpExceptionRequest _ ConnectionTimeout -> svc <> ": timed out"
  HttpExceptionRequest _ (ConnectionFailure _) -> svc <> ": connection failed"
  _ -> svc <> ": request failed"

-- Tidal -----------------------------------------------------------------------------------

data TSession = TSession
  { tsMgr :: Manager
  , tsToken :: IORef (Maybe Text)
  , tsRefreshed :: IORef Bool -- ./tidalauth runs at most once per fetch
  }

notAuthorised :: Either Text a
notAuthorised = Left "Tidal: not authorised (token refresh failed)"

plainManager :: IO Manager
plainManager = newTlsManagerWith tlsManagerSettings{managerResponseTimeout = responseTimeoutMicro 20000000}

-- a session of its own, for a module that asks Tidal for something else (TidalSearch)
newTidal :: IO TSession
newTidal = do
  mgr <- plainManager
  TSession mgr <$> (readToken "tdt" >>= newIORef) <*> newIORef False

-- GET below https://api.tidal.com/v1/
tidalGet :: TSession -> String -> Query -> IO (Either Text (Int, LByteString))
tidalGet s path = tidalGetUrl s ("https://api.tidal.com/v1/" <> path)

-- GET at Tidal; a 401 refreshes the token and retries once
tidalGetUrl :: TSession -> String -> Query -> IO (Either Text (Int, LByteString))
tidalGetUrl s url q =
  readIORef (tsToken s) >>= \case
    Nothing -> pure (Left "Tidal: no token in tok.json")
    Just tok ->
      send tok >>= \case
        Right (401, _) -> do
          done <- readIORef (tsRefreshed s)
          writeIORef (tsRefreshed s) True
          ok <- if done then pure False else runTidalAuth
          tok' <- if ok then readToken "tdt" else pure Nothing
          writeIORef (tsToken s) tok'
          case tok' of
            Nothing -> pure notAuthorised
            Just t ->
              send t <&> \case
                Right (200, b) -> Right (200, b)
                Right _ -> notAuthorised
                Left e -> Left e
        other -> pure other
 where
  send :: Text -> IO (Either Text (Int, LByteString))
  send tok =
    httpGet
      (tsMgr s)
      "Tidal"
      url
      q
      [("Authorization", "Bearer " <> encodeUtf8 tok)]

fetchTidal :: Manager -> Int -> IO (Either Text Fetched)
fetchTidal mgr n = do
  s <- TSession mgr <$> (readToken "tdt" >>= newIORef) <*> newIORef False
  let albumPath = "albums/" <> show n
      -- offset over raw items (videos included), since the total counts them too
      pages :: Int -> Int -> [(Track, [Credit])] -> IO (Either Text [(Track, [Credit])])
      pages k off acc =
        tidalGet
          s
          (albumPath <> "/items/credits")
          [ ("limit", Just "100")
          , ("offset", Just (show off))
          , ("includeContributors", Just "true")
          , ("replace", Just "true")
          , ("countryCode", Just "US")
          ]
          >>= \case
            Left e -> pure (Left e)
            Right (200, b) -> case rightToMaybe (eitherDecode b) >>= tidalPage of
              Nothing -> pure (Left "Tidal: unexpected response")
              Just (total, got, ts) ->
                let acc' = acc <> ts
                    off' = off + got
                 in if got == 0 || off' >= total || k >= 50
                      then pure (Right acc')
                      else pages (k + 1) off' acc'
            Right (404, _) -> pure (Left "Tidal: album not found")
            Right (st, _) -> pure (Left ("Tidal: HTTP " <> show st))
  pages (1 :: Int) 0 [] >>= \case
    Left e -> pure (Left e)
    Right items -> do
      rv <- tidalReviewOf s n
      pure $
        Right
          ( groupWorks (fst <$> items)
          , mergeCredits (concatMap snd items)
          , fst <$> rv
          , rv >>= snd
          )

-- Apple Music ---------------------------------------------------------------------------

-- An Apple Music album's tracks, from Apple's public lookup (no login; one request, only
-- when a page shows that version, then cached). It gives no credits and no quality, and at
-- most 200 tracks: a longer album would show a wrong length, so it is refused.
fetchApple :: Manager -> Int -> IO (Either Text Fetched)
fetchApple mgr n =
  httpGet mgr "Apple Music" "https://itunes.apple.com/lookup" [("id", Just (show n)), ("entity", Just "song"), ("limit", Just "200"), ("country", Just "US")] []
    <&> \case
      Left e -> Left e
      Right (200, b) -> case rightToMaybe (eitherDecode b) >>= appleSongs of
        Nothing -> Left "Apple Music: unexpected response"
        Just (Nothing, _) -> Left "Apple Music: album not found"
        Just (Just _, []) -> Left "Apple Music: no tracks given"
        Just (Just total, ts)
          | length ts >= 200 && total > length ts -> Left ("Apple Music: gives only the first 200 of " <> show total <> " tracks")
          | otherwise -> Right (groupWorks ts, [], Nothing, Nothing)
      Right (st, _)
        | st == 403 || st == 429 -> Left "Apple Music: asked too often, try again in a few minutes"
        | otherwise -> Left ("Apple Music: HTTP " <> show st)

-- (the album's track count if the album is there, its songs by disc and number)
appleSongs :: Value -> Maybe (Maybe Int, [Track])
appleSongs = parseMaybe $ withObject "apple lookup" $ \o -> do
  rs <- o .:? "results" .!= []
  let kind = fromMaybe "" . parseMaybe (withObject "result" (.: "wrapperType")) :: Value -> Text
      count = parseMaybe (withObject "album" (\a -> a .:? "trackCount" .!= 0))
      song = withObject "song" $ \s -> do
        ty <- s .:? "kind" .!= ("" :: Text)
        guard (ty == "song")
        disc <- s .:? "discNumber" .!= 1
        num <- s .:? "trackNumber" .!= 0
        title <- s .: "trackName"
        ms <- s .:? "trackTimeMillis"
        artist <- s .:? "artistName"
        pure ((disc, num :: Int), Track disc (if num == 0 then "" else show num) Nothing title ((\m -> ((m :: Int) + 500) `div` 1000) <$> ms) (maybeToList artist))
  pure (viaNonEmpty head (mapMaybe count (filter ((== "collection") . kind) rs)), map snd (sortOn fst (mapMaybe (parseMaybe song) rs)))

-- Jellyfin ------------------------------------------------------------------------------

-- A file album's tracks: the album item's children, with their audio streams. About 50 ms a
-- track (a 296-track box: 16 s), three times that with People, which is why there are no
-- credits from here. Address from the store ("api"), key "jky" from tok.json.
fetchJellyfin :: Text -> IO (Either Text (Fetched, Maybe Text))
fetchJellyfin j = do
  api <- jellyfinApi
  key <- readToken "jky"
  case (api, key) of
    ("", _) -> pure (Left "Jellyfin: no address in the album store")
    (_, Nothing) -> pure (Left "Jellyfin: no key (jky) in tok.json")
    (_, Just k) -> do
      -- a big box takes long; the rest of the page does not wait for this
      mgr <- newTlsManagerWith tlsManagerSettings{managerResponseTimeout = responseTimeoutMicro 120000000}
      let request extra =
            httpGet
              mgr
              "Jellyfin"
              (toString api <> "/Items")
              ( [ ("ParentId", Just (encodeUtf8 j))
                , ("Fields", Just "MediaStreams,Path")
                , ("EnableImages", Just "false")
                , ("EnableUserData", Just "false")
                , ("EnableTotalRecordCount", Just "false")
                ]
                  <> extra
              )
              [("Authorization", "MediaBrowser Token=\"" <> encodeUtf8 k <> "\"")]
          answer = \case
            Left e -> Left e
            Right (200, b) -> case rightToMaybe (eitherDecode b) of
              Just v | Just ts <- jellyfinItems v -> Right (ts, hasFolders v)
              _ -> Left "Jellyfin: unexpected response"
            Right (401, _) -> Left "Jellyfin: key refused"
            Right (st, _) -> Left ("Jellyfin: HTTP " <> show st)
      -- the album's children; where they are disc folders ("CD 1", "CD 2" -- Jellyfin
      -- does not always fold them into the album), everything below them
      once <- answer <$> request []
      got <- case once of
        Right ([], True) -> fmap fst . answer <$> request [("Recursive", Just "true"), ("IncludeItemTypes", Just "Audio")]
        other -> pure (fst <$> other)
      pure $ case got of
        Left e -> Left e
        Right [] -> Left "Jellyfin: no tracks (the folder may have moved: update from the server)"
        Right ts -> Right ((groupFileWorks (fst <$> ts), [], Nothing, Nothing), albumQuality (snd <$> ts))
 where
  hasFolders = fromMaybe False . parseMaybe (withObject "jellyfin items" $ \o -> do
    items <- o .:? "Items" .!= []
    pure (any (fromMaybe False . parseMaybe (withObject "item" (\i -> i .:? "IsFolder" .!= False))) (items :: [Value])))

-- the tracks in order (disc, number, file), each with its file's quality; anything that is
-- not a track is dropped. A track without a number is numbered by its place. Where no
-- track has a disc number but they lie in several folders ("CD 1", "CD 2" …), each folder
-- is a disc, in the folders' natural order.
jellyfinItems :: Value -> Maybe [(Track, Maybe Text)]
jellyfinItems = parseMaybe $ withObject "jellyfin items" $ \o -> do
  items <- o .:? "Items" .!= []
  let track = withObject "item" $ \i -> do
        ty <- i .:? "Type" .!= ("" :: Text)
        guard (ty == "Audio")
        name <- i .:? "Name" .!= ""
        disc <- i .:? "ParentIndexNumber"
        idx <- i .:? "IndexNumber"
        ticks <- i .:? "RunTimeTicks"
        artists <- i .:? "Artists" .!= []
        path <- i .:? "Path" .!= ("" :: Text)
        top <- i .:? "MediaStreams"
        sources <- i .:? "MediaSources" .!= []
        inner <- case sources of
          (s : _) -> withObject "source" (\so -> so .:? "MediaStreams" .!= []) s
          [] -> pure []
        let streams = fromMaybe inner top :: [Value]
            q = viaNonEmpty head (mapMaybe (parseMaybe audioQuality) streams)
            secs = (\t -> (t :: Integer) `div` 10000000) <$> ticks
        pure ((disc :: Maybe Int, fromMaybe maxBound (idx :: Maybe Int), path), Track (fromMaybe 1 disc) "" Nothing name (fromInteger <$> secs) artists, q)
      raw = mapMaybe (parseMaybe track) items
      dirOf p = T.dropWhileEnd (/= '/') p
      dirs = sortOn natKey (ordNub [dirOf p | ((_, _, p), _, _) <- raw])
      byFolder = all (\((d, _, _), _, _) -> isNothing d) raw && length dirs > 1
      discOf ((d, _, p), _, _)
        | byFolder = maybe 1 (+ 1) (elemIndex (dirOf p) dirs)
        | otherwise = fromMaybe 1 d
      withDisc = [((discOf r, i, natKey p), t{tkDisc = discOf r}, q) | r@((_, i, p), t, q) <- raw]
      ts = sortOn (\(k, _, _) -> k) withDisc
      numbered = zipWith (\n ((_, i, _), t, q) -> (t{tkPos = show (if i == maxBound then n else i)}, q)) [1 :: Int ..] ts
  pure numbered
 where
  audioQuality = withObject "stream" $ \s -> do
    ty <- s .: "Type"
    guard (ty == ("Audio" :: Text))
    codec <- s .:? "Codec" .!= ""
    rate <- s .:? "SampleRate"
    bits <- s .:? "BitDepth"
    br <- s .:? "BitRate"
    ch <- s .:? "Channels"
    pure (fileQuality codec rate bits br ch)

-- a sort key in which "CD 2" comes before "CD 10": runs of digits as numbers
natKey :: Text -> [Either Int Text]
natKey = map (\g -> maybe (Right (T.toLower g)) Left (if T.all Ch.isDigit g then readMaybe (toString g) else Nothing)) . T.groupBy (\x y -> Ch.isDigit x == Ch.isDigit y)

-- "FLAC 24/96", "ALAC 16/44.1", "DSD64", "MP3 320"
fileQuality :: Text -> Maybe Int -> Maybe Int -> Maybe Int -> Maybe Int -> Text
fileQuality codec rate bits br ch
  | "dsd" `T.isPrefixOf` c = "DSD" <> maybe "" show dsdRate
  | c `elem` ["mp3", "aac", "vorbis", "opus", "wmav2"] = T.toUpper (if c == "vorbis" then "ogg" else c) <> maybe "" (\b -> " " <> show ((b + 500) `div` 1000)) br
  | otherwise = name <> maybe "" (" " <>) res
 where
  c = T.toLower codec
  -- the bit rate per channel over 44.1 kHz: 2.8224 Mbit/s = DSD64
  dsdRate = do
    b <- br
    n <- mfilter (> 0) ch <|> Just 2
    let m = b `div` n `div` 44100
    pure (if m >= 48 then m else 64)
  name
    | "pcm" `T.isPrefixOf` c = "PCM"
    | c == "wavpack" = "WavPack"
    | T.null c = "?"
    | otherwise = T.toUpper c
  res = do
    r <- rate
    let khz = if r `mod` 1000 == 0 then show (r `div` 1000) else show (fromIntegral r / 1000 :: Double)
    pure (maybe "" (\b -> show b <> "/") (mfilter (> 0) bits) <> khz)

-- the album's: one value, or the different ones in track order
albumQuality :: [Maybe Text] -> Maybe Text
albumQuality qs = case ordNub (catMaybes qs) of
  [] -> Nothing
  ds -> Just (T.intercalate " · " (take 3 ds) <> if length ds > 3 then " …" else "")

-- 404 is the normal "no review"; any other failure here costs only the review
tidalReviewOf :: TSession -> Int -> IO (Maybe (Text, Maybe Text))
tidalReviewOf s n =
  tidalGet s ("albums/" <> show n <> "/review") [("countryCode", Just "US")] <&> \case
    Right (200, b) -> rightToMaybe (eitherDecode b) >>= tidalReview
    _ -> Nothing

-- the review alone, from the first of some Tidal albums that has one (three asked at most)
fetchTidalReview :: Manager -> [Int] -> IO (Maybe (Text, Maybe Text))
fetchTidalReview _ [] = pure Nothing
fetchTidalReview mgr ns = do
  s <- TSession mgr <$> (readToken "tdt" >>= newIORef) <*> newIORef False
  let go [] = pure Nothing
      go (n : more) = tidalReviewOf s n >>= maybe (go more) (pure . Just)
  go (take 3 ns)

-- (totalNumberOfItems, items on this page, the tracks among them with their credits);
-- videos and malformed items are dropped one by one
tidalPage :: Value -> Maybe (Int, Int, [(Track, [Credit])])
tidalPage = parseMaybe $ withObject "tidal items" $ \o -> do
  items <- o .:? "items" .!= []
  total <- o .:? "totalNumberOfItems" .!= length items
  pure (total, length items, mapMaybe (parseMaybe tidalItem) (items :: [Value]))

tidalItem :: Value -> Parser (Track, [Credit])
tidalItem = withObject "tidal item" $ \o -> do
  typ <- o .: "type"
  guard (typ == ("track" :: Text))
  i <- o .: "item"
  t <- withObject "tidal track" track i
  cs <- o .:? "credits" .!= []
  pure (t, mapMaybe (parseMaybe tidalCredit) (cs :: [Value]))
 where
  track t = do
    title <- t .:? "title" .!= ""
    version <- t .:? "version"
    secs <- t .:? "duration"
    pos <- t .:? "trackNumber"
    disc <- t .:? "volumeNumber" .!= 1
    artists <- t .:? "artists" .!= []
    pure
      Track
        { tkDisc = disc
        , tkPos = maybe "" (show :: Int -> Text) pos
        , tkWork = Nothing
        , tkTitle = withVersion title version
        , tkSecs = secs
        , tkArtists = mapMaybe (parseMaybe nameOf) (artists :: [Value])
        }
  withVersion title = \case
    Just v | not (T.null (T.strip v)) -> title <> " (" <> T.strip v <> ")"
    _ -> title

nameOf :: Value -> Parser Text
nameOf = withObject "named" (.: "name")

tidalCredit :: Value -> Parser Credit
tidalCredit = withObject "tidal credit" $ \o -> do
  role <- o .: "type"
  cs <- o .:? "contributors" .!= []
  let ps = mapMaybe (parseMaybe person) (cs :: [Value])
  pure (Credit role (map fst ps) (Just (map snd ps)))
 where
  person :: Value -> Parser (Text, Maybe Int)
  person = withObject "contributor" $ \p -> (,) <$> p .: "name" <*> p .:? "id"

-- (text, source)
tidalReview :: Value -> Maybe (Text, Maybe Text)
tidalReview v = do
  (txt, src) <- parseMaybe (withObject "tidal review" $ \o -> (,) <$> o .:? "text" .!= "" <*> o .:? "source") v
  let clean = cleanReview txt
  guard (not (T.null clean))
  pure (clean, mfilter (not . T.null) src)

-- drop [wimpLink …]…[/wimpLink] tags keeping the linked text; runs of <br/> become paragraphs
cleanReview :: Text -> Text
cleanReview =
  T.intercalate "\n\n"
    . filter (not . T.null)
    . fmap T.strip
    . T.splitOn "<br/>"
    . T.replace "<br>" "<br/>"
    . T.replace "<br />" "<br/>"
    . stripLinks

stripLinks :: Text -> Text
stripLinks s = case T.breakOn "[" s of
  (pre, rest)
    | T.null rest -> pre
    | "[wimpLink" `T.isPrefixOf` rest || "[/wimpLink" `T.isPrefixOf` rest ->
        pre <> stripLinks (T.drop 1 (T.dropWhile (/= ']') rest))
    | otherwise -> pre <> "[" <> stripLinks (T.drop 1 rest)

-- "Piano Sonata No. 20 …, D. 959: I. Allegro" -> work and movement, but only where two or
-- more consecutive tracks share the work, so a lone title with a colon stays whole
groupWorks :: [Track] -> [Track]
groupWorks = groupWorksBy workSplit

-- file names and tags use " - " too: "La Primavera - Allegro"
groupFileWorks :: [Track] -> [Track]
groupFileWorks = groupWorksBy (\t -> workSplit t <|> workSplitOn " - " t)

groupWorksBy :: (Text -> Maybe (Text, Text)) -> [Track] -> [Track]
groupWorksBy split ts = zipWith3 pick (Nothing : ws) ts (drop 1 ws <> [Nothing])
 where
  ws = fmap fst . split . tkTitle <$> ts
  pick prev t next = case split (tkTitle t) of
    Just (w, rest) | prev == Just w || next == Just w -> t{tkWork = Just w, tkTitle = rest}
    _ -> t

workSplit :: Text -> Maybe (Text, Text)
workSplit = workSplitOn ": "

workSplitOn :: Text -> Text -> Maybe (Text, Text)
workSplitOn sep title = case T.breakOn sep title of
  (w, rest)
    | not (T.null rest)
    , not (T.null (T.strip w))
    , m <- T.strip (T.drop (T.length sep) rest)
    , not (T.null m) ->
        Just (T.strip w, m)
  _ -> Nothing

-- per-track credits as album credits: roles in first-seen order, names likewise, no repeats
mergeCredits :: [Credit] -> [Credit]
mergeCredits cs =
  [ Credit r names (if null known then Nothing else Just (map (`M.lookup` known) names))
  | r <- ordNub (filter (not . T.null) (crRole <$> cs))
  , let names = ordNub (filter (not . T.null) (concat [crNames c | c <- cs, crRole c == r]))
  , not (null names)
  ]
 where
  -- a name's Tidal artist id, wherever one of the credits has it
  known = M.fromList [(n, i) | c <- cs, Just is <- [crIds c], (n, Just i) <- zip (crNames c) is]

-- Wikipedia -------------------------------------------------------------------------------

-- the article to take the about text from, and the artist it is about (Nothing: the album)
-- Among the artists a performer comes before a composer (LATB, 2026-11-23): on a classical
-- release the composer is usually listed first, and the page should be about who plays.
-- Composers are those the credits name as such ("Composed By" on Discogs, "Composer" on Tidal);
-- if every linked artist is one (a band playing its own songs), the first is taken.
wikiTarget :: [Credit] -> Album -> Maybe (Text, Maybe Text)
wikiTarget credits a =
  ((\u -> (u, Nothing)) <$> albumWiki a)
    <|> listToMaybe (filter (not . isComposer . snd) linked <> linked)
 where
  linked = [(u, Just (displayName (arName r))) | r <- albumArtists a, Just u <- [arWiki r]]
  composers =
    [T.toCaseFold n | c <- credits, "compos" `T.isInfixOf` T.toLower (crRole c), n <- crNames c]
  isComposer = maybe False ((`elem` composers) . T.toCaseFold)

-- An album without a review gets the lead of its Wikipedia article, or of its first artist's
-- that has one (links from wikidata.json, already on the Album). Asked once per cache file,
-- also for files written before this existed; a transport failure is tried again next time.
withAbout :: FilePath -> FilePath -> Album -> AlbumTracks -> IO AlbumTracks
withAbout dir fn a at
  | isJust (atReview at) || atAboutChecked at == Just True = pure at
  | otherwise = case wikiTarget (atCredits at) a of
      Nothing -> pure at
      Just (url, about) -> do
        mgr <- newTlsManagerWith tlsManagerSettings{managerResponseTimeout = responseTimeoutMicro 10000000}
        fetchWikiLead mgr url >>= \case
          Left err -> logLine (keyText (albumID a) <> ": " <> err) $> at
          Right mtxt -> do
            let at' =
                  at
                    { atReview = mtxt
                    , atReviewSource = "Wikipedia" <$ mtxt
                    , atReviewUrl = url <$ mtxt
                    , atReviewAbout = mtxt *> about
                    , atAboutChecked = Just True
                    }
            logLine (keyText (albumID a) <> ": Wikipedia lead " <> maybe "not usable" (const "found") mtxt)
            writeCache dir fn at'
            pure at'

-- The lead section of a Wikipedia article as plain text, paragraphs separated by "\n\n".
-- Right Nothing: no such page, a disambiguation page, or too little text to be worth showing.
fetchWikiLead :: Manager -> Text -> IO (Either Text (Maybe Text))
fetchWikiLead mgr url = case wikiHostTitle url of
  Nothing -> pure (Right Nothing)
  Just (host, title) ->
    httpGet
      mgr
      "Wikipedia"
      ("https://" <> toString host <> "/w/api.php")
      [ ("action", Just "query")
      , ("prop", Just "extracts|pageprops")
      , ("ppprop", Just "disambiguation")
      , ("exintro", Just "1")
      , ("explaintext", Just "1")
      , ("redirects", Just "1")
      , ("format", Just "json")
      , ("formatversion", Just "2")
      , ("titles", Just title)
      ]
      [("User-Agent", "clutter/0.1 (personal music library)")]
      <&> \case
        Left e -> Left e
        Right (200, b) -> Right (rightToMaybe (eitherDecode b) >>= wikiLead)
        Right (st, _) -> Left ("Wikipedia: HTTP " <> show st)

-- "https://en.wikipedia.org/wiki/Attack_%26_Release" -> host and the title's bytes; only
-- Wikipedia hosts, so a stray link in the store cannot send the server elsewhere
wikiHostTitle :: Text -> Maybe (Text, ByteString)
wikiHostTitle url = do
  rest <- T.stripPrefix "https://" url
  let (host, path) = T.breakOn "/" rest
  guard (".wikipedia.org" `T.isSuffixOf` host && T.all (\c -> Ch.isAlphaNum c || c == '.' || c == '-') host)
  title <- T.stripPrefix "/wiki/" path
  let t = pctDecode (encodeUtf8 (T.takeWhile (/= '#') title))
  guard (not (B.null t))
  pure (host, t)

pctDecode :: ByteString -> ByteString
pctDecode = B.pack . go . B.unpack
 where
  go (37 : h : l : r) | Just x <- hex h, Just y <- hex l = (x * 16 + y) : go r
  go (c : r) = c : go r
  go [] = []
  hex w
    | w >= 48 && w <= 57 = Just (w - 48)
    | w >= 65 && w <= 70 = Just (w - 55)
    | w >= 97 && w <= 102 = Just (w - 87)
    | otherwise = Nothing

wikiLead :: Value -> Maybe Text
wikiLead v = do
  (missing, disambig, extract) <- flip parseMaybe v $ withObject "wikipedia" $ \o -> do
    q <- o .: "query"
    ps <- q .: "pages"
    case (ps :: [Value]) of
      p : _ -> flip (withObject "page") p $ \pg -> do
        missing <- pg .:? "missing" .!= False
        props <- pg .:? "pageprops"
        dis <- maybe (pure Nothing) (.:? "disambiguation") props
        extract <- pg .:? "extract" .!= ""
        pure (missing, isJust (dis :: Maybe Text), extract)
      [] -> fail "no page"
  guard (not missing && not disambig)
  let clean = T.intercalate "\n\n" (filter (not . T.null) (T.strip <$> T.lines extract))
  guard (T.length clean >= 80)
  pure (tidyLead clean)

-- An article about a person opens with "Name ( VAHG-nər; German: [ˈvɪlhɛlm …]; 22 May 1813 –
-- 13 February 1883) was …": of that first bracket keep only the parts with dates or a birth
-- name, since plain text has lost the pronunciation markup. Anything else is left as it is.
tidyLead :: Text -> Text
tidyLead t = case T.breakOn "(" t of
  (pre, rest)
    | not (T.null rest)
    , T.length pre < 120
    , Just (inner, post) <- closing (0 :: Int) "" (toString (T.drop 1 rest)) ->
        let segs = T.strip <$> T.splitOn ";" inner
            keep = filter (\s -> T.any Ch.isDigit s || "born" `T.isPrefixOf` s) segs
         in if length keep == length segs
              then t
              else
                if null keep
                  then T.stripEnd pre <> post
                  else pre <> "(" <> T.intercalate "; " keep <> ")" <> post
  _ -> t
 where
  -- the text up to the bracket that closes the first one, and what follows it
  closing _ _ [] = Nothing
  closing d acc (c : cs)
    | c == ')' && d == 0 = Just (toText (reverse acc), toText cs)
    | c == ')' = closing (d - 1) (c : acc) cs
    | c == '(' = closing (d + 1) (c : acc) cs
    | otherwise = closing d (c : acc) cs

-- Discogs ---------------------------------------------------------------------------------

fetchDiscogs :: Manager -> Int -> IO (Either Text Fetched)
fetchDiscogs mgr n = do
  tok <- readToken "tok"
  -- releases are public, so a missing token only costs the higher rate limit
  let auth = maybe [] (\t -> [("Authorization", "Discogs token=" <> encodeUtf8 t)]) tok
  httpGet mgr "Discogs" ("https://api.discogs.com/releases/" <> show n) [] (("User-Agent", "clutter/0.1") : auth)
    <&> \case
      Left e -> Left e
      Right (200, b) -> case rightToMaybe (eitherDecode b) >>= discogsRelease of
        Just (ts, cs) -> Right (ts, cs, Nothing, Nothing)
        Nothing -> Left "Discogs: unexpected response"
      Right (404, _) -> Left "Discogs: release not found"
      Right (401, _) -> Left "Discogs: not authorised"
      Right (429, _) -> Left "Discogs: rate limited, try again in a minute"
      Right (st, _) -> Left ("Discogs: HTTP " <> show st)

-- Discogs references (docs/album-layer-plan.md › Discogs references) ------------------------

-- What a Discogs release or master says about an album that clutter does not own: credits
-- (an opera's cast with roles), label, catalogue number, year, country; for a master, those of
-- its main release with the master's year. Cached per reference in the details directory
-- (discogs-release-123.json, discogs-master-456.json), shared by every album naming it.
data DiscogsRef = DiscogsRef
  { drRef :: Text -- "release/123", "master/456"
  , drUrl :: Text -- the entry on discogs.com
  , drFetched :: Text -- local time of the fetch
  , drRelease :: Int -- the release the data is from (a master: its main release)
  , drTitle :: Text
  , drArtist :: Text
  , drYear :: Maybe Int -- the release's
  , drMasterYear :: Maybe Int -- a master's: the year of its first release
  , drLabel :: Text
  , drCatno :: Text
  , drCountry :: Text
  , drFormat :: Text -- "CD, Album", "Vinyl, LP, Stereo"
  , drTracks :: [Track]
  , drCredits :: [Credit]
  , drCover :: Maybe Text -- the release's main image (its primary one), for an album with no cover of its own
  , drCoverChecked :: Maybe Bool -- the fetch looked for the image (an entry cached before 2026-11-27 did not: fetched again once)
  }
  deriving (Show, Generic)
instance ToJSON DiscogsRef
instance FromJSON DiscogsRef

-- refresh = True skips the cache. Left is a short human-readable reason; never throws
-- (asynchronous exceptions excepted).
discogsRef :: Bool -> Text -> IO (Either Text DiscogsRef)
discogsRef refresh ref =
  tryAll go >>= \case
    Right r -> pure r
    Left e
      | isAsync e -> throwIO e
      | otherwise -> do
          logLine (ref <> ": failed unexpectedly")
          pure (Left "Discogs: unexpected error")
 where
  go = case T.splitOn "/" ref of
    [k, n]
      | k == "release" || k == "master"
      , T.all Ch.isDigit n
      , Just i <- readMaybe (toString n) -> do
          dir <- cacheDir
          let fn = dir </> toString ("discogs-" <> k <> "-" <> n <> ".json")
          cached <- if refresh then pure Nothing else readCache fn
          case cached of
            Just d | isJust (drCoverChecked d) -> pure (Right d)
            _ -> do
              mgr <- newTlsManagerWith tlsManagerSettings{managerResponseTimeout = responseTimeoutMicro 20000000}
              r <- if k == "master" then fetchMaster mgr i else fetchRelease mgr i
              case r of
                Left err -> do
                  logLine (ref <> ": discogs failed: " <> err)
                  pure (Left err)
                Right d0 -> do
                  now <- toText . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" <$> getZonedTime
                  let d = d0{drRef = ref, drUrl = "https://www.discogs.com/" <> ref, drFetched = now}
                  logLine (ref <> ": discogs, " <> show (length (drCredits d)) <> " credits")
                  writeCache dir fn d
                  pure (Right d)
    _ -> pure (Left "not a Discogs reference")

-- GET api.discogs.com/<path>, decoded; the token only raises the rate limit
discogsGet :: Manager -> Text -> String -> IO (Either Text Value)
discogsGet mgr what path = do
  tok <- readToken "tok"
  let auth = maybe [] (\t -> [("Authorization", "Discogs token=" <> encodeUtf8 t)]) tok
  httpGet mgr "Discogs" ("https://api.discogs.com/" <> path) [] (("User-Agent", "clutter/0.1") : auth)
    <&> \case
      Left e -> Left e
      Right (200, b) -> first (const "Discogs: unexpected response") (eitherDecode b)
      Right (404, _) -> Left ("Discogs: " <> what <> " not found")
      Right (401, _) -> Left "Discogs: not authorised"
      Right (429, _) -> Left "Discogs: rate limited, try again in a minute"
      Right (st, _) -> Left ("Discogs: HTTP " <> show st)

fetchRelease :: Manager -> Int -> IO (Either Text DiscogsRef)
fetchRelease mgr n =
  discogsGet mgr "release" ("releases/" <> show n) <&> \case
    Left e -> Left e
    Right v -> maybe (Left "Discogs: unexpected response") Right (discogsRefOf n v)

-- a master: its main release's data, with the master's year
fetchMaster :: Manager -> Int -> IO (Either Text DiscogsRef)
fetchMaster mgr n =
  discogsGet mgr "master" ("masters/" <> show n) >>= \case
    Left e -> pure (Left e)
    Right v -> case parseMaybe (withObject "discogs master" $ \o -> (,) <$> o .: "main_release" <*> o .:? "year") v of
      Nothing -> pure (Left "Discogs: unexpected response")
      Just (mainRel, yr) ->
        fetchRelease mgr mainRel <&> fmap (\d -> d{drMasterYear = mfilter (> 0) yr})

discogsRefOf :: Int -> Value -> Maybe DiscogsRef
discogsRefOf n v = do
  (ts, cs) <- discogsRelease v
  flip parseMaybe v $ withObject "discogs release" $ \o -> do
    title <- o .:? "title" .!= ""
    artists <- o .:? "artists" .!= []
    yr <- o .:? "year"
    labels <- o .:? "labels" .!= []
    country <- o .:? "country" .!= ""
    formats <- o .:? "formats" .!= []
    images <- o .:? "images" .!= []
    let imgs = mapMaybe (parseMaybe (withObject "image" $ \im -> (,) <$> im .:? "type" .!= ("" :: Text) <*> im .: "uri")) (images :: [Value])
        cover = viaNonEmpty head ([u | (t, u) <- imgs, t == "primary"] <> map snd imgs)
        names = mapMaybe (parseMaybe (withObject "artist" (.: "name"))) (artists :: [Value])
        lab = viaNonEmpty head (mapMaybe (parseMaybe (withObject "label" $ \l -> (,) <$> l .: "name" <*> l .:? "catno" .!= "")) (labels :: [Value]))
        fmt = viaNonEmpty head (mapMaybe (parseMaybe (withObject "format" $ \f -> (:) <$> f .: "name" <*> f .:? "descriptions" .!= [])) (formats :: [Value]))
    pure
      DiscogsRef
        { drRef = ""
        , drUrl = ""
        , drFetched = ""
        , drRelease = n
        , drTitle = T.strip title
        , drArtist = T.intercalate ", " (map (T.strip . displayName . T.strip) names)
        , drYear = mfilter (> 0) yr
        , drMasterYear = Nothing
        , drLabel = maybe "" (T.strip . displayName . fst) lab
        , drCatno = maybe "" (T.strip . snd) lab
        , drCountry = T.strip country
        , drFormat = maybe "" (T.intercalate ", " . filter (not . T.null) . map T.strip) fmt
        , drTracks = ts
        , drCredits = cs
        , drCover = mfilter (not . T.null) cover
        , drCoverChecked = Just True
        }

data DEntry = DEntry
  { deType :: Text
  , dePos :: Text
  , deTitle :: Text
  , deDur :: Text
  , deExtra :: [Value]
  , deSubs :: [DEntry]
  }

dEntry :: Value -> Parser DEntry
dEntry = withObject "discogs track" $ \o -> do
  subs <- o .:? "sub_tracks" .!= []
  DEntry
    <$> o .:? "type_" .!= "track"
    <*> (T.strip <$> o .:? "position" .!= "")
    <*> (T.strip <$> o .:? "title" .!= "")
    <*> (T.strip <$> o .:? "duration" .!= "")
    <*> o .:? "extraartists" .!= []
    <*> pure (mapMaybe (parseMaybe dEntry) (subs :: [Value]))

discogsRelease :: Value -> Maybe ([Track], [Credit])
discogsRelease = parseMaybe $ withObject "discogs release" $ \o -> do
  tl <- o .:? "tracklist" .!= []
  ex <- o .:? "extraartists" .!= []
  let entries = mapMaybe (parseMaybe dEntry) (tl :: [Value])
      allExtra e = deExtra e <> concatMap allExtra (deSubs e)
  pure (dTracks Nothing entries, mergeCredits (concatMap dCredits (ex <> concatMap allExtra entries)))

-- a heading names the work of the tracks after it, an index carries its movements as
-- sub_tracks; either ends the previous heading's reach
dTracks :: Maybe Text -> [DEntry] -> [Track]
dTracks _ [] = []
dTracks w (e : es) = case deType e of
  "heading" -> dTracks (nonEmpty' (deTitle e)) es
  "index" -> [dTrack (nonEmpty' (deTitle e)) s | s <- deSubs e, deType s == "track"] <> dTracks Nothing es
  "track" -> dTrack w e : dTracks w es
  _ -> dTracks w es
 where
  nonEmpty' t = if T.null t then Nothing else Just t

dTrack :: Maybe Text -> DEntry -> Track
dTrack w e =
  let (disc, pos) = discPos (dePos e)
   in Track disc pos w (deTitle e) (duration (deDur e)) []

-- "2-3" / "2.3" is disc 2, track 3; "A1" and plain "3" are disc 1 as written
discPos :: Text -> (Int, Text)
discPos p = case T.findIndex (\c -> c == '-' || c == '.') p of
  Just i
    | (d, rest) <- T.splitAt i p
    , not (T.null d)
    , T.all Ch.isDigit d
    , pos <- T.drop 1 rest
    , not (T.null pos)
    , Just n <- readMaybe (toString d) ->
        (n, pos)
  _ -> (1, p)

-- "3:44" or "1:02:03" to seconds; "" or anything odd is unknown
duration :: Text -> Maybe Int
duration t = case T.splitOn ":" t of
  parts
    | length parts >= 2 && length parts <= 3 ->
        foldl' (\acc x -> acc * 60 + x) 0 <$> traverse (readMaybe . toString . T.strip) parts
  _ -> Nothing

-- one {name, role} entry; role may hold several roles, "Other [Contributor], Vocals [Additional]"
dCredits :: Value -> [Credit]
dCredits v = case parseMaybe (withObject "discogs credit" $ \o -> (,) <$> o .: "name" <*> o .:? "role" .!= "") v of
  Just (name, roles)
    | n <- T.strip (displayName (T.strip name))
    , not (T.null n) ->
        [Credit r [n] Nothing | r <- splitRoles roles]
  _ -> []

-- split on commas outside brackets; the bracketed detail stays with its role
splitRoles :: Text -> [Text]
splitRoles = filter (not . T.null) . fmap T.strip . go (0 :: Int) [] . toString
 where
  go _ acc [] = [toText (reverse acc)]
  go d acc (c : cs)
    | c == '[' = go (d + 1) (c : acc) cs
    | c == ']' = go (max 0 (d - 1)) (c : acc) cs
    | c == ',' && d == 0 = toText (reverse acc) : go d [] cs
    | otherwise = go d (c : acc) cs
