-- {-# LANGUAGE NoImplicitPrelude #-}
-- {-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeOperators #-}

module FromDiscogs
  ( readDiscogsListAids,
    readDiscogsReleasesCache,
    readDiscogsRelease,
    readDiscogsLists,
    readDiscogsFolders,
    readDiscogsFoldersCache,
  )
where

import Data.Aeson (FromJSON (..), eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Char as Ch (isDigit)
import qualified Data.Map as M
import qualified Data.Text as T
  ( filter,
    intercalate,
    null,
    strip,
    stripPrefix,
    stripSuffix,
    take,
    toCaseFold,
    unpack,
  )
import qualified Data.Text.Read as TR (decimal)
import Data.Vector (Vector)
import qualified Data.Vector as V (empty, fromList)
import GHC.Generics ()
import Network.HTTP.Client (newManager)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Relude
import System.Directory (listDirectory)
import Servant
import Servant.Client
import Types
  ( Discogs (..),
    Release (..),
  )

data WLists = WLists
  { pagination :: WPagination,
    lists :: [WList]
  }
  deriving (Show, Generic)

data WPagination = WPagination
  { pages :: Int,
    items :: Int
  }
  deriving (Show, Generic)

data WList = WList
  { id :: Int,
    name :: !Text
  }
  deriving (Show, Generic)

newtype WFolders = WFolders
  { folders :: [WList]
  }
  deriving (Show, Generic)

data WReleases = WReleases
  { pagination :: WPagination,
    releases :: [WRelease]
  }
  deriving (Show, Generic)

data WRelease = WRelease
  { id :: Int,
    instance_id :: Int,
    date_added :: !Text,
    folder_id :: Int,
    rating :: Int,
    basic_information :: WBasicInfo,
    notes :: [WNote]
  }
  deriving (Show, Generic)

instance FromJSON WRelease where
  parseJSON = withObject "release" $ \o -> do
    daid_ <- o .: "id"
    dinst_ <- o .: "instance_id"
    dadded_ <- o .: "date_added"
    fid_ <- o .: "folder_id"
    rating_ <- o .: "rating"
    bi_ <- o .: "basic_information"
    notes_ <- o .:? "notes" .!= []
    pure $ WRelease daid_ dinst_ dadded_ fid_ rating_ bi_ notes_

data WBasicInfo = WBasicInfo
  { title :: !Text,
    year :: Int,
    cover_image :: !Text,
    artists :: [WArtist],
    master_id :: Maybe Int,
    formats :: [WFormat],
    genres :: [Text],
    styles :: [Text]
  }
  deriving (Show, Generic)

data WNote = WNote
  { field_id :: Int,
    value :: !Text
  }
  deriving (Show, Generic)

data WArtist = WArtist
  { name :: !Text,
    id :: Int
  }
  deriving (Show, Generic)

data WFormat = WFormat
  { name :: !Text,
    qty :: !Text,
    descriptions :: Maybe [Text],
    text :: Maybe Text
  }
  deriving (Show, Generic)

-- List Items
newtype WLItems = WLItems {wlitems :: [WLAid]} deriving (Show, Generic)

instance FromJSON WLItems where
  parseJSON = withObject "wlitems" $ \o -> do
    d_ <- o .: "items"
    pure $ WLItems d_

data WLAid = WLAid
  { wlaid :: Int,
    wlcomment :: Maybe Text
  }
  deriving (Show)

instance FromJSON WLAid where
  parseJSON = withObject "wlaid" $ \o -> do
    d_ <- o .: "id"
    c_ <- o .:? "comment"
    pure $ WLAid d_ c_

instance FromJSON WLists

instance FromJSON WFolders

instance FromJSON WList

instance FromJSON WPagination

instance FromJSON WReleases

-- instance FromJSON WRelease
instance FromJSON WBasicInfo

instance FromJSON WNote

instance FromJSON WArtist

instance FromJSON WFormat

type Token = Text

type UserName = Text

type UserAgent = Text

userAgent :: Maybe Text
userAgent = Just "ClutterApp/0.1 +http://bauerdick.org/clutter"

discogsBaseUrl :: BaseUrl
discogsBaseUrl = BaseUrl Https "api.discogs.com" 443 []

type DiscogsAPI =
  -- GET folders
  "users"
    :> Capture "name" UserName
    :> "collection"
    :> "folders"
    :> QueryParam "token" Token
    :> Header "User-Agent" UserAgent
    :> Get '[JSON] WFolders
    -- GET lists
    :<|> "users"
      :> Capture "name" UserName
      :> "lists"
      :> QueryParam "token" Token
      :> Header "User-Agent" UserAgent
      :> Get '[JSON] WLists
    -- Get list items
    :<|> "lists"
      :> Capture "listid" Int
      :> QueryParam "token" Token
      :> Header "User-Agent" UserAgent
      :> Get '[JSON] WLItems
    -- Get release item
    :<|> "users"
      :> Capture "name" UserName
      :> "collection"
      :> "releases"
      :> Capture "releaseid" Int
      :> QueryParam "token" Token
      :> Header "User-Agent" UserAgent
      :> Get '[JSON] WReleases

discogsGetFolders ::
  UserName ->
  Maybe Token ->
  Maybe UserAgent ->
  ClientM WFolders
discogsGetLists ::
  UserName ->
  Maybe Token ->
  Maybe UserAgent ->
  ClientM WLists
discogsGetList ::
  Int ->
  Maybe Token ->
  Maybe UserAgent ->
  ClientM WLItems
discogsGetRelease ::
  UserName ->
  Int ->
  Maybe Token ->
  Maybe UserAgent ->
  ClientM WReleases
discogsAPI :: Proxy DiscogsAPI
discogsAPI = Proxy
discogsGetFolders :<|> discogsGetLists :<|> discogsGetList :<|> discogsGetRelease = client discogsAPI

getWr :: WReleases -> [WRelease]
getWr wr = rs
  where
    WReleases
      { pagination =
          WPagination
            { pages = _,
              items = _
            },
        releases = rs
      } = wr

lookupName :: Map Text Int -> Int -> Maybe Text
lookupName lns i = fmap fst . find (\(_, li) -> li == i) $ M.toList lns

getR :: Map Text Int -> WRelease -> Release
getR lns dr = r
  where
    WRelease
      { id = did,
        instance_id,
        date_added,
        folder_id,
        rating,
        basic_information =
          WBasicInfo {title, year, cover_image, artists, master_id, formats, genres, styles},
        notes
      } = dr
    as = (\WArtist {name = n} -> n) <$> artists
    -- Wikidata store keys; Various, Unknown Artist, No Artist have none
    aids = (\WArtist {id = i} -> if i `elem` [0, 194, 355, 118760] then "" else "da:" <> show i) <$> artists
    nts :: Maybe Text -- Notes field
    nts = case listToMaybe . mapMaybe (\WNote {field_id = i, value = v} -> if i /= 3 then Nothing else Just v) $ notes of
      Just a -> if a /= "" then Just a else Nothing
      _ -> Nothing
    tags :: [Text]
    tags =
      mapMaybe (T.stripPrefix "#")
        . words
        $ fromMaybe "" nts
    -- parse location text (field 4), look for C<Box position>
    loct :: Maybe Text
    loct = case listToMaybe . mapMaybe (\WNote {field_id = i, value = v} -> if i /= 4 then Nothing else Just v) $ notes of
      Just a -> if a /= "" then Just a else Nothing
      _ -> Nothing
    -- (the streams and file albums of a release are in clutter's collection log since 2026-11-25;
    -- the T/A/Q/J ids in the Location field are not read. Discogs is left as it is)
    cdboxid :: Maybe Int
    cdboxid =
      viaNonEmpty head
        $ mapMaybe (T.stripPrefix "C" >=> (readMaybe . T.unpack))
        $ words (fromMaybe "" loct)
    -- remove A/T/Q/J<id> and C<id>etc tokens -- probably should use attoparsec instead
    loc :: Maybe Text
    loc = case listToMaybe . mapMaybe (\WNote {field_id = i, value = v} -> if i /= 4 then Nothing else Just v) $ notes of
      Just a ->
        if a /= ""
          then
            Just
              ( unwords
                  . mapMaybe (\t -> maybe (Just t) (const Nothing) . T.stripPrefix "https://music.apple.com/us/album/" $ t)
                  . mapMaybe (\t -> maybe (Just t) (const Nothing) . T.stripPrefix "https://tidal.com/" $ t)
                  . mapMaybe (\t -> maybe (Just t) (const Nothing) . T.stripPrefix "https://play.qobuz.com/album/" $ t)
                  . mapMaybe
                    ( \t -> case T.stripPrefix "T" t of
                        Nothing -> Just t
                        Just ta ->
                          if T.null (T.filter (not . Ch.isDigit) ta)
                            then Nothing
                            else Just t
                    )
                  . mapMaybe
                    ( \t -> case T.stripPrefix "A" t of
                        Nothing -> Just t
                        Just ta ->
                          if T.null (T.filter (not . Ch.isDigit) ta) || (T.take 2 ta == "l.")
                            then Nothing
                            else Just t
                    )
                  . mapMaybe
                    ( \t -> case T.stripPrefix "Q" t of
                        Nothing -> Just t
                        Just _ -> Nothing
                    )
                  . mapMaybe
                    ( \t -> case T.stripPrefix "C" t of
                        Nothing -> Just t
                        Just t' -> Just ("Box CDs" <> t')
                    )
                  . mapMaybe
                    ( \t -> case T.stripPrefix "J" t of
                        Nothing -> Just t
                        Just _ -> Nothing
                    )
                  -- an old file-server path ("/Music/Metallica/Metallica - Metallica (1991)"),
                  -- always the end of the field: no longer of use
                  . takeWhile ((/= "/") . T.take 1)
                  . words
                  $ a
              )
          else Nothing
      _ -> Nothing

    -- field 7 "Play Count" is a dropdown: 1..6, Many
    plays :: Int
    plays = case listToMaybe . mapMaybe (\WNote {field_id = i, value = v} -> if i /= 7 then Nothing else Just v) $ notes of
      Just "Many" -> 7
      Just a -> fromMaybe 0 (readMaybe . toString $ a)
      _ -> 0
    -- format is special for certain folders
    -- should maybe rather go through the "Streaming" and "File" lists and change the format?
    -- xx = \WFormat{name = n, qty = q, descriptions = md, text = mt} -> [n] <> fromMaybe [] md <> maybeToList mt
    _fs :: WFormat -> [Text]
    _fs WFormat {name = n, qty = q, descriptions = md, text = _mt} =
      (if q /= "1" then [n, n <> " x " <> q] else [n]) <> fromMaybe [] md -- <> maybeToList _mt
    fs :: [Text]
    fs = case lookupName lns folder_id of
      -- in case of Straeming, Files, or CDR, ignore Discogs formats
      Just "Streaming" -> one "Streaming"
      Just "Files" -> one "Files"
      Just "CDR" -> one "CDR"
      _ -> concatMap _fs formats
    gs :: [Text]
    gs =
      genres
        -- add genre Piano or Opera if in the corresponding folder, or if Style
        <> case lookupName lns folder_id of
          Just "Piano" -> one "Piano"
          Just "Opera&Vocal" -> one "Opera"
          _ -> []
        <> (maybe [] one . find (("opera" ==) . T.toCaseFold) $ styles)
        <> (maybe [] one . find (("piano" ==) . T.toCaseFold) $ styles)
    -- tags from notes, genres, styles, formats, order#, if there is a tidal or apple music version, discogs
    tagsFormats :: [Text] -> [Text]
    tagsFormats = map (("format." <>) . T.toCaseFold)
    tagsFolder :: Int -> [Text]
    tagsFolder = one . T.toCaseFold . ("folder." <>) . fromMaybe "???" . lookupName lns
    -- add opera if style is opera, and piano if folder is Piano
    tagsGenres :: [Text] -> [Text]
    tagsGenres = map (("genre." <>) . T.toCaseFold)
    tagsRated :: Int -> [Text]
    tagsRated i = case i of
      0 -> one "rated.not"
      1 -> ["rated.", "rated.*", "rated.dislike"]
      2 -> ["rated.", "rated.**", "rated.dislike"]
      3 -> ["rated.", "rated.***"]
      4 -> ["rated.", "rated.****", "rated.like"]
      _ -> ["rated.", "rated.*****", "rated.like"]
    tagsProvider = ["provider.discogs"] <> maybe [] (const ["provider.cdbox"]) cdboxid <> maybe [] (const ["provider.local"]) (if loc == Just "" then Nothing else loc)

    tagsList :: [Text]
    tagsList = sortNub $ tagsProvider <> tagsFormats fs <> tags <> tagsGenres gs <> map T.toCaseFold styles <> tagsRated rating <> tagsFolder folder_id
    r =
      Release
        { daid = did,
          dinst = instance_id,
          dtitle = title,
          dartists = as,
          dartistids = aids,
          dmaster = mfilter (> 0) master_id,
          dreleased = show year,
          dadded = date_added,
          dcover = cover_image,
          dfolder = folder_id,
          dformat = T.intercalate ", " fs,
          damid = Nothing,
          dlocIdx = cdboxid,
          dlocation = if loc == Just "" then Nothing else loc,
          dtags = tagsList,
          drating = rating,
          dplays = plays
        }

getToken :: Discogs -> (Text, Text)
getToken di = case di of
  DiscogsSession tok un -> (tok, un)
  _ -> ("", "")

releasesFromCacheFile :: FilePath -> IO (Either String [WRelease])
releasesFromCacheFile fn = do
  -- every collection page update-json left, draw1.json, draw2.json, ... in order: as many
  -- as Discogs had pages of 500 (4 at 1,770 releases, 5 above 2,000)
  names <- listDirectory fn
  let pageNo n = T.stripPrefix "draw" (toText n) >>= T.stripSuffix ".json" >>= readMaybe . toString :: Maybe Int
      pages = sort (mapMaybe pageNo names)
  res <- forM pages $ \p -> (eitherDecode <$> readFileLBS (fn <> "draw" <> show p <> ".json")) :: IO (Either String WReleases)
  forM_ (lefts res) $ \e -> putTextLn ("a collection page could not be read: " <> toText e)
  pure . Right . concatMap getWr . rights $ res

readDiscogsReleasesCache :: FilePath -> Map Text Int -> IO [Release]
readDiscogsReleasesCache fn lns = do
  res <- liftIO $ releasesFromCacheFile fn
  case res of
    Left err -> putTextLn $ "discogs error: " <> show err
    Right _ -> pure ()
  let rs = case res of
        Left _ -> []
        Right d -> getR lns <$> d
  pure rs

readDiscogsRelease :: Discogs -> Map Text Int -> Int -> IO (Maybe Release)
readDiscogsRelease di lns rid = do
  res <- liftIO $ releaseFromDiscogsApi di rid
  case res of
    Left err -> putTextLn $ "Error in readDiscogsRelease: " <> show err
    Right _ -> pure ()
  pure $ case res of
    Left _ -> Nothing
    Right d -> Just (getR lns d)

releaseFromDiscogsApi :: Discogs -> Int -> IO (Either String WRelease)
releaseFromDiscogsApi di aid = do
  m <- newManager tlsManagerSettings -- defaultManagerSettings
  let (tok, un) = getToken di
  let dc = mkClientEnv m discogsBaseUrl
      query :: ClientM WReleases
      query = do
        discogsGetRelease un aid (Just tok) userAgent
  putTextLn $ "discogs: getting release " <> show aid
  res <- runClientM query dc
  case res of
    Left err -> pure $ Left (show err)
    Right rs -> pure $ case viaNonEmpty head (getWr rs) of
      Nothing -> Left $ "No Release Found for " <> show aid
      Just r -> Right r

listsFromDiscogsApi :: Discogs -> IO (Either String WLists)
listsFromDiscogsApi di = do
  m <- newManager tlsManagerSettings -- defaultManagerSettings
  let (tok, un) = getToken di
  let dc = mkClientEnv m discogsBaseUrl
  -- get list and folder names and ids
  let query :: ClientM WLists
      query = discogsGetLists un (Just tok) userAgent
  res <- runClientM query dc
  pure $ case res of
    Left err -> Left (show err)
    Right r -> Right r

readDiscogsLists :: Discogs -> IO (Map Text (Int, Vector Int))
readDiscogsLists di = do
  res <- case di of
    DiscogsFile fn -> do
      listsFromCacheFile fn
    _ -> do
      putTextLn "discogs: getting lists"
      listsFromDiscogsApi di

  case res of
    Left err -> putTextLn $ "discogs error: " <> show err
    Right _ -> pure ()
  let ls :: [WList]
      ls = case res of
        Left _ -> []
        Right wls -> lists wls
  let getAids :: Discogs -> WList -> IO (Text, (Int, Vector Int))
      getAids dd WList {id = i, name = n} = do
        -- lists are returend empty and read when used, unless cached...
        is <- case dd of
          DiscogsFile _ -> readDiscogsListAids dd i
          _ -> pure V.empty
        pure (n, (i, is))
  lm <- traverse (getAids di) ls

  -- ...except Box CDs
  wl' <- readBoxListAids di

  pure . M.fromList $ lm <> one ("Box CDs", (1627102, wl'))

listsFromCacheFile :: FilePath -> IO (Either String WLists)
listsFromCacheFile fn = eitherDecode <$> readFileLBS (fn <> "lists-raw.json") :: IO (Either String WLists)

foldersFromDiscogsApi :: Discogs -> IO (Either String WFolders)
foldersFromDiscogsApi di = do
  m <- newManager tlsManagerSettings
  let (tok, un) = getToken di
      dc = mkClientEnv m discogsBaseUrl
  -- get list and folder names and ids
  res <- runClientM (discogsGetFolders un (Just tok) userAgent) dc
  pure $ case res of
    Left err -> Left (show err)
    Right r -> Right r

foldersFromCacheFile :: FilePath -> IO (Either String WFolders)
foldersFromCacheFile fn =
  (eitherDecode <$> readFileLBS (fn <> "folders-raw.json")) :: IO (Either String WFolders)

readDiscogsFolders :: Discogs -> IO (Map Text Int)
readDiscogsFolders di = do
  -- get list and folder names and ids
  putTextLn "discogs: getting folders"
  res <- foldersFromDiscogsApi di
  case res of
    Left err -> putTextLn $ "discogs error: " <> show err
    Right _ -> do pure ()
  let fs :: [WList]
      fs = case res of
        Left _ -> []
        Right wfs -> folders wfs
  let fm :: [(Text, Int)]
      fm = (\WList {id = i, name = n} -> (n, i)) <$> fs
  pure $ M.fromList fm

readDiscogsFoldersCache :: FilePath -> IO (Map Text Int)
readDiscogsFoldersCache fn = do
  -- get list and folder names and ids
  res <- foldersFromCacheFile fn
  case res of
    Left err -> putTextLn $ "discogs error: " <> show err
    Right _ -> do pure ()
  let fs :: [WList]
      fs = case res of
        Left _ -> []
        Right wfs -> folders wfs
  let fm :: [(Text, Int)]
      fm = (\WList {id = i, name = n} -> (n, i)) <$> fs
  pure $ M.fromList fm

-- for each Discog list, read the lists of album ids from JSON
-- we're treating Discog folders like lists,
-- also assuming that their IDs are unique
-- NB: the JSON required to extract album id info is different between them
readWLItemsCache :: FilePath -> IO (Either String WLItems)
readWLItemsCache fn = (eitherDecode <$> readFileLBS fn) :: IO (Either String WLItems)

readWLItems :: Text -> Int -> IO (Either String WLItems)
readWLItems tok i = do
  m <- newManager tlsManagerSettings
  let dc = mkClientEnv m discogsBaseUrl
  res <- runClientM (discogsGetList i (Just tok) userAgent) dc
  pure $ case res of
    Left err -> Left ("Error: " <> show err)
    Right x -> Right x

readDiscogsListAids :: Discogs -> Int -> IO (Vector Int)
readDiscogsListAids di i = do
  case i of
    1627102 -> readBoxListAids di
    _ -> do
      res <- case di of
        DiscogsFile fn -> do
          let fn' = fn <> "l" <> show i <> "-raw.json"
          readWLItemsCache fn'
        DiscogsSession tok _ -> readWLItems tok i
      case res of
        Left err -> putTextLn $ "discogs error: " <> show err
        Right _ -> pure ()

      let aids = wlaid <$> V.fromList (wlitems (fromRight (WLItems []) res))
      pure aids

sortByNums :: [] Int -> [Maybe Text] -> [] Int
sortByNums aids nums = fst <$> sortOn snd pairs
  where
    pairs :: [(Int, Int)]
    pairs =
      concatMap
        ( \(aid, maybeNums) ->
            case maybeNums of
              Just numsText
                | not (T.null numsText) ->
                    -- let individualNums = mapMaybe (either (const Nothing) (Just . fst) . TR.decimal . T.strip) . T.splitOn "," $ numsText
                    let individualNums = mapMaybe (either (const Nothing) (Just . fst) . TR.decimal . T.strip) [numsText]
                     in map (\d -> (aid, d)) individualNums
              -- _ -> [] -- Nothing or empty text or not a number -> exclude this ID
              _ -> [(aid, 0)]
        )
        (zip aids nums)

readBoxListAids :: Discogs -> IO (Vector Int)
readBoxListAids di = do
  let i = 1627102
  res <- case di of
    DiscogsFile fn -> do
      let fn' = fn <> "l" <> show i <> "-raw.json"
      readWLItemsCache fn'
    DiscogsSession tok _ -> do
      putTextLn "discogs: getting box list"
      readWLItems tok i

  case res of
    Left err -> putTextLn $ "Reading BoxList: " <> show err
    Right _ -> pure ()
  let wls :: [WLAid]
      wls = case res of
        Left _ -> []
        Right wl -> wlitems wl
  let aids = wlaid <$> wls
  let cs = wlcomment <$> wls
  pure . V.fromList $ sortByNums aids cs
