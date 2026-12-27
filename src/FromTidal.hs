{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module FromTidal (
  readTidalReleasesCache,
  tidalStorePath,
  readTidalStore,
  readTidalDropped,
  readTidalLater,
) where

import Relude

import Data.Aeson (FromJSON (..), eitherDecode, withObject, (.!=), (.:), (.:?))
import qualified Data.Map.Strict as M
import System.FilePath ((</>))

import Types (Release (..), TagFolder (..))

data WTidal = WTidal
  { limit :: Int
  , totalNumberOfItems :: Int
  , items :: [WTItem]
  }
  deriving (Show, Generic)
instance FromJSON WTidal
data WTItem = WTItem
  { created :: !Text
  , item :: WTIItem
  }
  deriving (Show, Generic)
instance FromJSON WTItem
data WTIItem = WTIItem
  { id :: Int
  , title :: !Text
  , releaseDate :: !Text
  , url :: !Text
  , cover :: !Text
  , artists :: [WTArtist]
  }
  deriving (Show, Generic)
instance FromJSON WTIItem where
  parseJSON = withObject "wtiitem" $ \o -> do
    id_ <- o .: "id"
    title_ <- o .: "title"
    releaseDate_ <- o .:? "releaseDate" .!= ""
    url_ <- o .: "url"
    cover_ <- o .:? "cover" .!= ""
    artists_ <- o .: "artists"
    pure $ WTIItem id_ title_ releaseDate_ url_ cover_ artists_

data WTArtist = WTArtist
  { id :: Int
  , name :: !Text
  }
  deriving (Show, Generic)
instance FromJSON WTArtist

readTidalReleasesCache :: FilePath -> IO [Release]
readTidalReleasesCache fn = do
  res <- releasesFromCacheFile fn
  case res of
    Left err -> putTextLn $ "tidal error: " <> show err
    Right _ -> pure ()

  let rs = case res of
        Left _ -> []
        Right t -> getReleases t

  pure rs

releasesFromCacheFile :: FilePath -> IO (Either String WTidal)
releasesFromCacheFile fn = do
  pass
  (eitherDecode <$> readFileLBS fn) :: IO (Either String WTidal)

getReleases :: WTidal -> [Release]
getReleases t = getRelease <$> tis
 where
  WTidal{items = tis} = t
  getRelease :: WTItem -> Release
  getRelease ti = r
   where
    WTItem{created = tcreated, item = tii} = ti
    WTIItem
      { id = tid
      , title = ttitle
      , releaseDate = treleased
      , url = _turl
      , cover = tcover
      , artists = tartists
      } = tii
    as = (\WTArtist{name = n} -> n) <$> tartists
    r =
      Release
        { daid = tid
        , dinst = 0
        , dtitle = ttitle
        , dartists = as
        , dartistids = (\WTArtist{id = i} -> "ta:" <> show i) <$> tartists
        , dmaster = Nothing
        , dreleased = treleased
        , dadded = tcreated
        , dcover = tcover
        , dfolder = fromEnum TTidal
        , dformat = "Streaming"
        , damid = Nothing
        , dlocIdx = Nothing
        , dlocation = Nothing
        , dtags = ["provider.tidal"]
        , drating = 0
        , dplays = 0
        }

--
-- clutter's Tidal album store (scripts/update-tidal-albums.py): every album that was ever
-- a favourite or was played, with favourite since/until and genre classical or popular
--
data TStore = TStore {storeAlbums :: Map Text TStoreEntry}
instance FromJSON TStore where
  parseJSON = withObject "tidal store" $ \o -> TStore <$> o .: "albums"

data TStoreEntry = TStoreEntry
  { seAlbum :: Maybe WTIItem
  , seFavorite :: Maybe TFavorite
  , seLater :: Maybe TFavorite -- on Tidal's "Save for later" list: since, until
  , seArrived :: Maybe Text -- opened in clutter by its id or link before clutter had it: when
  , seAdded :: Maybe Text -- the date added of the gone edition it took the place of
  , seGone :: Maybe Text -- since when the album is known to be off Tidal
  , seDropped :: Maybe Text -- removed from clutter by hand: when
  , seGenre :: Maybe Text
  , seApple :: Maybe Int -- Apple Music album id, found by UPC
  }
instance FromJSON TStoreEntry where
  parseJSON = withObject "tidal store entry" $ \o -> do
    apple <- o .:? "apple"
    appleId <- maybe (pure Nothing) (withObject "apple" (.:? "id")) apple
    TStoreEntry <$> o .:? "album" <*> o .:? "favorite" <*> o .:? "later" <*> o .:? "arrived" <*> o .:? "added" <*> o .:? "gone" <*> o .:? "dropped"
      <*> o .:? "genre" <*> pure appleId

data TFavorite = TFavorite {favSince :: Text, favUntil :: Maybe Text}
instance FromJSON TFavorite where
  parseJSON = withObject "favorite" $ \o -> TFavorite <$> o .: "since" <*> o .:? "until"

-- CLUTTER_TIDAL_ALBUMS, else ~/Sync/clutter/tidal-albums.json
tidalStorePath :: IO FilePath
tidalStorePath =
  lookupEnv "CLUTTER_TIDAL_ALBUMS" >>= \case
    Just f | not (null f) -> pure f
    _ -> do
      home <- fromMaybe "." <$> lookupEnv "HOME"
      pure $ home </> "Sync" </> "clutter" </> "tidal-albums.json"

-- the Tidal album ids that were removed from clutter by hand, each with the Apple Music album
-- its barcode had found, if any
readTidalDropped :: FilePath -> IO [(Int, Maybe Int)]
readTidalDropped fn =
  eitherDecode <$> readFileLBS fn <&> \case
    Left _ -> []
    Right st -> [(i, seApple e) | (k, e) <- M.toList (storeAlbums st), isJust (seDropped e), Just i <- [readMaybe (toString k)]]

-- the albums on Tidal's "Save for later" list now, with the date they were saved
readTidalLater :: FilePath -> IO [(Int, Text)]
readTidalLater fn =
  eitherDecode <$> readFileLBS fn <&> \case
    Left _ -> []
    Right st -> [(i, favSince l) | (k, e) <- M.toList (storeAlbums st), Just l <- [seLater e], isNothing (favUntil l), Just i <- [readMaybe (toString k)]]

readTidalStore :: FilePath -> IO [Release]
readTidalStore fn = do
  res <- eitherDecode <$> readFileLBS fn
  case res of
    Left err -> putTextLn ("tidal store " <> toText fn <> ": " <> toText err) >> pure []
    Right st -> pure . mapMaybe toRelease . M.elems $ storeAlbums st
 where
  toRelease e = do
    guard (isNothing (seDropped e)) -- removed from clutter: left out
    WTIItem{id = tid, title = ttitle, releaseDate = treleased, cover = tcover, artists = tartists} <- seAlbum e
    let fav = seFavorite e
        isFav = maybe False (isNothing . favUntil) fav
        -- saved for later: clutter's inbox, not (yet) a favourite
        later = seLater e
        isLater = maybe False (isNothing . favUntil) later
    pure
      Release
        { daid = tid
        , dinst = 0
        , dtitle = ttitle
        , dartists = (\WTArtist{name = n} -> n) <$> tartists
        , dartistids = (\WTArtist{id = i} -> "ta:" <> show i) <$> tartists
        , dmaster = Nothing
        , dreleased = treleased
        , -- saved for later and not (any more) a favourite: the date saved, so it is new in the Inbox.
          -- One that took a gone edition's place keeps that one's date, also when it becomes a favourite
          dadded = fromMaybe "" ((if isLater && not isFav then favSince <$> later else Nothing) <|> seAdded e <|> (favSince <$> fav) <|> (favSince <$> later) <|> seArrived e)
        , dcover = tcover
        , dfolder = fromEnum TTidal
        , dformat = "Streaming"
        , damid = show <$> seApple e
        , dlocIdx = Nothing
        , dlocation = Nothing
        , dtags = ["provider.tidal"] <> ["provider.applemusic" | isJust (seApple e)] <> ["tidal.collection" | isFav]
            <> ["tidal.later" | isLater]
            <> ["tidal.arrived" | isJust (seArrived e)]
            <> ["tidal.gone" | isJust (seGone e)]
            <> ["tidal.removed" | isJust (favUntil =<< fav)] <> maybe [] (\g -> ["genre." <> g]) (seGenre e)
        , drating = 0
        , dplays = 0
        }
