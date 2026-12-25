{-# LANGUAGE LambdaCase #-}
-- {-# LANGUAGE OverloadedStrings #-}
-- {-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -fno-warn-warnings-deprecations #-}

module Provider (
  -- AppM
  readDiscogsListAids,
  readAlbum,
  readAlbumFrom,
  readFolders,
  -- readLists,
  -- IO
  readDiscogsAlbums,
  readDiscogsLists,
  readDiscogsFolders,
  readTidalAlbums,
  readTidalDropped,
  readAMusicAlbums,
  -- Else
  readFolderAids,
  updateTidalFolderAids,
  updateAMusicFolderAids,
  memberList,
  arrivalsList,
  readTidalLater,
  serverList,
  tidalList,
  allList,
)
where

-- import Data.Text.Encoding ( decodeUtf8 )
import qualified Data.Char as Ch
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import qualified FromAMusic as FA (readAMusicReleases)
import qualified FromDiscogs as FD (
  readDiscogsFolders,
  readDiscogsFoldersCache,
  readDiscogsListAids,
  readDiscogsLists,
  readDiscogsRelease,
  readDiscogsReleases,
  readDiscogsReleasesCache,
 )
import qualified FromTidal as FT (readTidalDropped, readTidalLater, readTidalReleases, readTidalReleasesCache, readTidalStore, tidalStorePath)
import Data.Time (UTCTime)
import System.Directory (doesFileExist, getModificationTime)
import System.IO.Unsafe (unsafePerformIO)
import qualified Wikidata as W (displayName)
import Relude
import Types (
  AMusic (..),
  Album (..),
  ArtistRef (..),
  AlbumKey (..),
  AppM,
  Discogs (..),
  Env (..),
  Layer,
  allVersionsOf,
  Release (..),
  TagFolder (..),
  rowOf,
  Tidal (..),
  TidalInfo (..),
  envGetDiscogs,
  getAMusic,
  getTidal,
 )

-- import Relude.Debug ( trace )
-- debug :: a -> Text -> a
-- debug a b = trace (toString b) a

dToAlbum :: Release -> Album
dToAlbum r =
  Album
    (D (daid r))
    (dinst r)
    (dtitle r)
    (T.intercalate ", " $ dartists r)
    (dreleased r)
    (dcover r)
    (dadded r)
    (dfolder r)
    (makeDiscogsURL (daid r))
    (dformat r)
    (dtidalid r)
    (damid r)
    (dqobuzid r)
    (djellyfinid r)
    (dlocIdx r)
    (dlocation r)
    (dtags r)
    (drating r)
    (dplays r)
    [] -- albumListenedDates, from the play log (Listened.attachPlays)
    Nothing -- albumFavoriteUntil
    (wikiKeys r) -- albumWikiKeys
    Nothing -- albumWiki, from wikidata.json (Wikidata.attachWiki)
    Nothing -- albumAllMusic
    (artistRefs r) -- albumArtists
    (maybe [] (one . T.toLower) (mfilter (not . T.null) (djellyfinid r))) -- albumFiles
 where

  makeDiscogsURL a = T.pack $ "https://www.discogs.com/release/" ++ show a

-- Wikidata store keys of a release, best first (docs/wikidata-plan.md): Discogs master, Tidal, Apple
wikiKeys :: Release -> [Text]
wikiKeys r =
  catMaybes
    [ ("dm:" <>) . show <$> dmaster r
    , ("t:" <>) <$> mfilter (not . T.null) (dtidalid r)
    , ("a:" <>) <$> mfilter (T.all Ch.isDigit) (mfilter (not . T.null) (damid r))
    ]

-- the release's artists, links still empty
artistRefs :: Release -> [ArtistRef]
artistRefs r = zipWith ref (dartists r) (dartistids r <> repeat "")
 where
  ref n k = ArtistRef{arName = W.displayName n, arKey = k, arWiki = Nothing, arAllMusic = Nothing}

-- Discogs lists hold Discogs releases
readDiscogsLists :: Discogs -> IO (Map Text (Int, Vector AlbumKey))
readDiscogsLists = fmap (M.map (second (V.map D))) . FD.readDiscogsLists

readAlbum :: Int -> AppM (Maybe Album)
readAlbum aid = envGetDiscogs >>= \p -> readAlbumFrom p aid

-- the same from a given Discogs session (the page-open check in cache mode: Env.envRefreshAlbum)
readAlbumFrom :: Discogs -> Int -> AppM (Maybe Album)
readAlbumFrom p aid = do
  lns <- asks listNamesR >>= readIORef
  -- let getFolderName :: Int -> Maybe Text
  --     getFolderName fid = fmap fst . find (\(_, li) -> li == fid) $ M.toList lns
  d <- case p of
    DiscogsSession _ _ -> liftIO $ FD.readDiscogsRelease p lns aid
    _ -> pure Nothing
  let a = dToAlbum <$> d
  putTextLn $ "discogs: release " <> maybe "not found" albumTitle a
  pure a

readDiscogsAlbums :: Discogs -> Map Text Int -> IO (Vector Album)
readDiscogsAlbums di lns = do
  ds <- case di of
    DiscogsFile fn -> FD.readDiscogsReleasesCache fn lns
    _ -> FD.readDiscogsReleases di lns 0
  let as = dToAlbum <$> ds
  putTextLn $ "discogs: " <> show (length as) <> " releases"
  pure $ V.fromList as

readDiscogsListAids :: Int -> AppM (Vector AlbumKey)
readDiscogsListAids i = do
  di <- envGetDiscogs
  liftIO $ V.map D <$> FD.readDiscogsListAids di i

readFolders :: AppM (Map Text Int)
readFolders = do
  di <- envGetDiscogs
  case di of
    DiscogsFile fn -> liftIO $ FD.readDiscogsFoldersCache fn
    _ -> liftIO $ FD.readDiscogsFolders di

readDiscogsFolders :: Discogs -> IO (Map Text Int)
readDiscogsFolders (DiscogsFile fn) = FD.readDiscogsFoldersCache fn
readDiscogsFolders di = FD.readDiscogsFolders di

-- the entry "Tidal" among the lists; what the list shows is worked out when it is asked for
-- (tidalList)
updateTidalFolderAids :: Map AlbumKey Album -> Map Text (Int, Vector AlbumKey) -> Map Text (Int, Vector AlbumKey)
updateTidalFolderAids am = M.insert "Tidal" (fromEnum TTidal, allTidal)
 where
  allTidal = sAdded (V.fromList [k | (k, a) <- M.toList am, isJust (tidalId a)])
  sAdded :: Vector AlbumKey -> Vector AlbumKey
  sAdded aids = V.fromList (fst <$> sortBy (\(_, a) (_, b) -> comparing (fmap albumAdded) b a) asi)
   where
    asi :: [(AlbumKey, Maybe Album)]
    asi = map (\aid -> (aid, M.lookup aid am)) $ V.toList aids

tidalId :: Album -> Maybe Int
tidalId a = readMaybe . toString =<< albumTidal a

-- the rows of some albums, newest first (by the row's date added: the lead's): each key
-- as its album's row (Layer.lyRow), each album once
rowsByAdded :: Layer -> Map AlbumKey Album -> [AlbumKey] -> Vector AlbumKey
rowsByAdded ly am = V.fromList . map albumID . sortOn (Down . albumAdded) . mapMaybe (`M.lookup` am) . ordNub . map (rowOf ly)

-- the albums with a tag: the lists "Collection" (collection.in) and "Inbox"
-- (collection.inbox), read off the tags when asked for, so they follow a play or a keep
-- mark at once
memberList :: Layer -> Text -> Map AlbumKey Album -> Vector AlbumKey
memberList ly tag am = rowsByAdded ly am [k | (k, a) <- M.toList am, tag `elem` albumTags a]

-- "New Arrivals" (LATB, 2026-12-23): what came in from Tidal and the new records, newest
-- first by the version's own date (its row may be a record bought long ago). An album stays
-- from the day since on, played or not, in the collection or not; one on Tidal's "Save for
-- later" list stays as long as it is there. Only "not for me" takes it off before.
-- Not the server's files: a re-index gives thousands of them a new date.
arrivalsList :: Map AlbumKey Text -> Text -> Layer -> Map AlbumKey Album -> Vector AlbumKey
arrivalsList later since ly am =
  V.fromList . ordNub . map albumID . mapMaybe ((`M.lookup` am) . rowOf ly . albumID) . sortOn (Down . date) . filter new $ M.elems am
 where
  new a = arrives (albumID a) && "collection.out" `notElem` albumTags a && (M.member (albumID a) later || date a >= since)
  arrives = \case
    T _ -> True
    D _ -> True
    _ -> False
  date a = M.findWithDefault (albumAdded a) (albumID a) later

-- "All": every album
allList :: Layer -> Map AlbumKey Album -> Vector AlbumKey
allList ly am = rowsByAdded ly am (M.keys am)

-- the albums on Tidal: every album with a Tidal version, held or only linked
tidalList :: Layer -> Map AlbumKey Album -> Vector AlbumKey
tidalList ly am = rowsByAdded ly am [k | k <- M.keys am, any isTidal (allVersionsOf ly k)]
 where
  isTidal = \case
    T _ -> True
    _ -> False

-- the albums on the file server: every album with a file version, or with one in a
-- storage location (tag storage.<name>, on every version of the album)
serverList :: Layer -> Maybe Text -> Map AlbumKey Album -> Vector AlbumKey
serverList ly mstorage am = rowsByAdded ly am [k | (k, a) <- M.toList am, wanted a]
 where
  wanted a = case mstorage of
    Just s -> ("storage." <> s) `elem` albumTags a
    Nothing -> any ("storage." `T.isPrefixOf`) (albumTags a)

-- Tidal's "Save for later" list as the album store has it: album, date saved (the album
-- itself may carry the date it became a favourite)
readTidalLater :: IO (Map AlbumKey Text)
readTidalLater = do
  store <- FT.tidalStorePath
  haveStore <- doesFileExist store
  if haveStore then M.fromList . map (first T) <$> FT.readTidalLater store else pure mempty

-- the Tidal albums that were removed from clutter by hand (the album store's "dropped");
-- the store is read again only when the file has changed (every rebuild asks)
{-# NOINLINE droppedCache #-}
droppedCache :: IORef (Maybe (UTCTime, Set AlbumKey))
droppedCache = unsafePerformIO (newIORef Nothing)

readTidalDropped :: IO (Set AlbumKey)
readTidalDropped = do
  store <- FT.tidalStorePath
  haveStore <- doesFileExist store
  if not haveStore
    then pure mempty
    else do
      mt <- getModificationTime store
      readIORef droppedCache >>= \case
        Just (t, s) | t == mt -> pure s
        _ -> do
          s <- fromList . map T <$> FT.readTidalDropped store
          writeIORef droppedCache (Just (mt, s))
          pure s

-- populate the aids for folders from the folder+id in each Album
updateAMusicFolderAids :: Map AlbumKey Album -> Map Text (Int, Vector AlbumKey) -> Map Text (Int, Vector AlbumKey)
updateAMusicFolderAids am = M.insert "Apple Music" (fromEnum TAMusic, allAMusic)
 where
  -- for "AppleMusic" folder, replace anything that's also on Discogs
  aMusicToDiscogs :: Map AlbumKey AlbumKey
  aMusicToDiscogs =
    M.fromList
      . mapMaybe
        ( \a ->
            case readMaybe . toString =<< albumAMusic a of
              Just i -> if A i == albumID a then Nothing else Just (A i, albumID a)
              Nothing -> Nothing
        )
      . M.elems
      $ am
  allAMusic =
    V.map (\i -> fromMaybe i (i `M.lookup` aMusicToDiscogs))
      . sAdded
      . V.map fst
      . V.filter (\(_, f) -> f == fromEnum TAMusic)
      . V.map (\a -> (albumID a, albumFolder a))
      . V.fromList
      $ M.elems am
  sAdded :: Vector AlbumKey -> Vector AlbumKey
  sAdded aids = V.fromList (fst <$> sortBy (\(_, a) (_, b) -> comparing (fmap albumAdded) b a) asi)
   where
    asi :: [(AlbumKey, Maybe Album)]
    asi = map (\aid -> (aid, M.lookup aid am)) $ V.toList aids

readFolderAids :: Map Text Int -> Map AlbumKey Album -> Map Text (Int, Vector AlbumKey)
readFolderAids fm am = fam
 where
  fam' = M.map getFolder fm
  fam =
    updateTidalFolderAids am
      . updateAMusicFolderAids am
      . M.insert "Discogs" (fromEnum TDiscogs, allDiscogs)
      . M.insert "All" (fromEnum TAll, allAlbums)
      $ fam'
  allAlbums =
    sAdded
      . V.map albumID
      . V.fromList
      $ M.elems am
  allDiscogs =
    sAdded
      . V.map fst
      . V.filter (\(_, f) -> f /= fromEnum TTidal && f /= fromEnum TAMusic && f /= fromEnum TJellyfin)
      . V.map (\a -> (albumID a, albumFolder a))
      . V.fromList
      $ M.elems am
  getFolder :: Int -> (Int, Vector AlbumKey)
  getFolder i = (i, filtFolder i)
  filtFolder :: Int -> Vector AlbumKey
  filtFolder fid =
    sAdded
      . V.map fst
      . V.filter (\(_, f) -> f == fid)
      . V.map (\a -> (albumID a, albumFolder a))
      . V.fromList
      $ M.elems am
  sAdded :: Vector AlbumKey -> Vector AlbumKey
  sAdded aids = V.fromList (fst <$> sortBy (\(_, a) (_, b) -> comparing (fmap albumAdded) b a) asi)
   where
    asi :: [(AlbumKey, Maybe Album)]
    asi = map (\aid -> (aid, M.lookup aid am)) $ V.toList aids

-- items[].item.type
-- "SINGLE"
-- "ALBUM"
-- "EP"

-- link : http://www.tidal.com/album/aid
--             https://listen.tidal.com/album/
--             https://www.discogs.com/release/

-- items[].item.audioQuality
-- LOSSLESS
-- HI_RES
-- HIGH

readTidalAlbums :: Tidal -> IO (Vector Album)
readTidalAlbums p = do
  let
    ttoCoverURL r =
      T.concat
        [ T.pack "https://resources.tidal.com/images/"
        , T.intercalate "/" $ T.splitOn "-" (dcover r)
        , T.pack "/320x320.jpg"
        ]
    -- tgetAlbumURL :: Album -> Text
    -- tgetAlbumURL a = makeTidalURL (albumID a)
    makeTidalURL :: Int -> Text
    makeTidalURL tid =
      -- T.pack $ "https://listen.tidal.com/album/" ++ show tid
      T.pack $ "tidal://album/" ++ show tid

    toAlbum r =
      Album
        (T (daid r))
        (dinst r)
        (dtitle r)
        (T.intercalate ", " $ dartists r)
        (dreleased r)
        (ttoCoverURL r)
        (dadded r)
        (fromEnum TTidal)
        (makeTidalURL (daid r))
        "Tidal"
        (Just (show (daid r)))
        (damid r) -- Apple Music id, from the Tidal album store
        Nothing
        Nothing
        Nothing
        Nothing
        (dtags r)
        0
        0
        [] -- albumListenedDates, from the play log
        (dfavuntil r) -- albumFavoriteUntil
        (wikiKeys r) -- albumWikiKeys
        Nothing -- albumWiki, from wikidata.json (Wikidata.attachWiki)
        Nothing -- albumAllMusic
        (artistRefs r) -- albumArtists
        [] -- albumFiles, from the collection log
  -- clutter's Tidal album store holds every album that was ever a favourite or was played;
  -- without it, the favourites dump as before
  store <- FT.tidalStorePath
  haveStore <- doesFileExist store
  ds <- case getTidal p of
    TidalFile _ | haveStore -> FT.readTidalStore store
    TidalFile fn -> FT.readTidalReleasesCache fn
    _ -> FT.readTidalReleases (getTidal p)
  let as = toAlbum <$> ds
  putTextLn $ "tidal: " <> show (length as) <> " albums"
  -- print $ drop (length as - 4) as
  pure $ V.fromList as

readAMusicAlbums :: AMusic -> IO (Vector Album)
readAMusicAlbums p = do
  let
    atoCoverURL r = T.replace "{h}" "320" $ T.replace "{w}" "320" (dcover r)
    makeAMusicURL cid = "https://beta.music.apple.com/library/albums/" <> cid
    toAlbum r =
      Album
        (A (daid r))
        (dinst r)
        (dtitle r)
        (T.intercalate ", " $ dartists r)
        (dreleased r)
        (atoCoverURL r)
        (dadded r)
        (fromEnum TAMusic)
        (makeAMusicURL $ fromMaybe "" (dlocation r))
        "AppleMusic"
        Nothing
        (damid r)
        Nothing
        Nothing
        Nothing
        (dlocation r)
        (dtags r)
        0
        0
        [] -- albumListenedDates, from the play log
        (dfavuntil r) -- albumFavoriteUntil
        (wikiKeys r) -- albumWikiKeys
        Nothing -- albumWiki, from wikidata.json (Wikidata.attachWiki)
        Nothing -- albumAllMusic
        (artistRefs r) -- albumArtists
        [] -- albumFiles, from the collection log
  ds <- FA.readAMusicReleases (getAMusic p)
  let as = toAlbum <$> ds
  -- print as
  unless (null as) $ putTextLn $ "apple music: " <> show (length as) <> " albums"
  pure $ V.fromList as
