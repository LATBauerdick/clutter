{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoImplicitPrelude #-}

module FromTidal (
  readTidalReleases,
  readTidalReleasesCache,
  tidalStorePath,
  readTidalStore,
  readTidalDropped,
  readTidalLater,
) where

import Relude

-- import Relude.File

import Network.HTTP.Client (newManager)
import Network.HTTP.Client.TLS (tlsManagerSettings)

import Data.Aeson (FromJSON (..), eitherDecode, withObject, (.!=), (.:), (.:?))
import qualified Data.Map.Strict as M
import System.FilePath ((</>))

-- import GHC.Generics

-- import Data.Proxy
import Servant

-- import Servant.API
import Servant.Client

import Types (Release (..), TagFolder (..), TidalInfo (..))

{-
https://github.com/yaronzz/Tidal-Media-Downloader/blob/master/TIDALDL-PY/tidal_dl/tidal.py

__URL_PRE__ = 'https://api.tidalhifi.com/v1/'
__AUTH_URL__ = 'https://auth.tidal.com/v1/oauth2'
# known API key for Fire Stick HD(MQA, Dolby Vision enabled)
__API_KEY__ = {'clientId': 'aR7gUaTK1ihpXOEP', 'clientSecret': 'eVWBEkuL2FCjxgjOkR3yK0RYZEbcrMXRc2l8fU3ZCdE='}

    def getDeviceCode(self):
        data = {
            'client_id': __API_KEY__['clientId'],
            'scope': 'r_usr+w_usr+w_sub'
        }
        e, result = self.__post__(__AUTH_URL__ + '/device_authorization', data)
        if e is not None:
            return str(e), False

        if 'status' in result and result['status'] != 200:
            return "Device authorization failed. Please try again.", False

        self.key.deviceCode = result['deviceCode']
        self.key.userCode = result['userCode']
        self.key.verificationUrl = result['verificationUri']
        self.key.authCheckTimeout = result['expiresIn']
        self.key.authCheckInterval = result['interval']
        return None, True
 - -}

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

type UserAgent = Text
type TidalSessionId = Text
type TidalAccessToken = Text
type TidalUserId = Int
type TidalCountryCode = Text
type TidalLimit = Int
type TidalOffset = Int
type TidalAPI =
  -- GET Tidal favorites
  -- https://api.tidalhifi.com/v1/users/<userId>/favorites/albums?sessionId=<session-id>&countryCode=US&limit=2999&offset=0
  "users"
    :> Capture "uid" TidalUserId
    :> "favorites"
    :> "albums"
    :> QueryParam "sessionId" TidalSessionId
    :> QueryParam "countryCode" TidalCountryCode
    :> QueryParam "limit" TidalLimit
    :> QueryParam "offset" TidalOffset
    :> Header "User-Agent" UserAgent
    :> Header "Authorization" TidalAccessToken
    :> Get '[JSON] WTidal
tidalAPI :: Proxy TidalAPI
tidalAPI = Proxy
getTidal ::
  TidalUserId ->
  Maybe TidalSessionId ->
  Maybe TidalCountryCode ->
  Maybe TidalLimit ->
  Maybe TidalOffset ->
  Maybe UserAgent ->
  Maybe TidalAccessToken ->
  ClientM WTidal
getTidal = client tidalAPI

data TEnv = TEnv
  { userId :: TidalUserId
  , sessionId :: TidalSessionId
  , countryCode :: TidalCountryCode
  , accessToken :: TidalAccessToken
  , tlimit :: TidalLimit
  , toffset :: TidalOffset
  , tclient :: ClientEnv
  }
readTidalReleases :: TidalInfo -> IO [Release]
readTidalReleases tinf = do
  m <- newManager tlsManagerSettings -- defaultManagerSettings
  let (uid, sid, cc, at) = case tinf of
        TidalSession uid_ sid_ cc_ at_ -> (uid_, sid_, cc_, at_)
        _ -> (0, "", "", "") -- this cannot happen, I think...
      tenv :: TEnv
      tenv =
        TEnv
          { userId = uid
          , sessionId = sid
          , countryCode = cc
          , accessToken = "Bearer " <> at
          , tlimit = 3999 -- 5
          , toffset = 0 -- 1563 -- error at 1565
          , tclient = mkClientEnv m (BaseUrl Https "api.tidalhifi.com" 443 "v1")
          }
      tquery :: ClientM WTidal
      tquery =
        getTidal
          (userId tenv)
          (Just (sessionId tenv))
          (Just (countryCode tenv))
          (Just (tlimit tenv))
          (Just (toffset tenv))
          (Just "ClutterApp/0.1")
          (Just (accessToken tenv))
  putTextLn "tidal: getting favourite albums"
  res <- runClientM tquery (tclient tenv)
  case res of
    Left err -> putTextLn $ "tidal error: " <> show err
    Right _ -> pure ()

  let rs = case res of
        Left _ -> []
        Right t -> getReleases t
  -- F.for_ (take 5 rs) (\r -> print $ show (FJ.dtitle r) <> show (FJ.dartists r))

  pure rs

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
        , dtidalid = Just (show tid)
        , damid = Nothing
        , dqobuzid = Nothing
        , djellyfinid = Nothing
        , dlocIdx = Nothing
        , dlocation = Nothing
        , dtags = ["provider.tidal"]
        , drating = 0
        , dplays = 0
        , dfavuntil = Nothing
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
  , seGone :: Maybe Text -- since when the album is known to be off Tidal
  , seDropped :: Maybe Text -- removed from clutter by hand: when
  , seGenre :: Maybe Text
  , seApple :: Maybe Int -- Apple Music album id, found by UPC
  }
instance FromJSON TStoreEntry where
  parseJSON = withObject "tidal store entry" $ \o -> do
    apple <- o .:? "apple"
    appleId <- maybe (pure Nothing) (withObject "apple" (.:? "id")) apple
    TStoreEntry <$> o .:? "album" <*> o .:? "favorite" <*> o .:? "later" <*> o .:? "arrived" <*> o .:? "gone" <*> o .:? "dropped"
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

-- the Tidal album ids that were removed from clutter by hand
readTidalDropped :: FilePath -> IO [Int]
readTidalDropped fn =
  eitherDecode <$> readFileLBS fn <&> \case
    Left _ -> []
    Right st -> [i | (k, e) <- M.toList (storeAlbums st), isJust (seDropped e), Just i <- [readMaybe (toString k)]]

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
        , -- saved for later and not (any more) a favourite: the date saved, so it is new in the Inbox
          dadded = fromMaybe "" ((if isLater && not isFav then favSince <$> later else Nothing) <|> (favSince <$> fav) <|> (favSince <$> later) <|> seArrived e)
        , dcover = tcover
        , dfolder = fromEnum TTidal
        , dformat = "Streaming"
        , dtidalid = Just (show tid)
        , damid = show <$> seApple e
        , dqobuzid = Nothing
        , djellyfinid = Nothing
        , dlocIdx = Nothing
        , dlocation = Nothing
        , dtags = ["provider.tidal"] <> ["provider.applemusic" | isJust (seApple e)] <> ["tidal.collection" | isFav]
            <> ["tidal.later" | isLater]
            <> ["tidal.arrived" | isJust (seArrived e)]
            <> ["tidal.gone" | isJust (seGone e)]
            <> ["tidal.removed" | isJust (favUntil =<< fav)] <> maybe [] (\g -> ["genre." <> g]) (seGenre e)
        , drating = 0
        , dplays = 0
        , dfavuntil = favUntil =<< fav
        }
