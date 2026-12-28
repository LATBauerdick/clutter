{-# LANGUAGE LambdaCase #-}
-- {-# LANGUAGE OverloadedStrings #-}
-- {-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -fno-warn-warnings-deprecations #-}

module Provider (
  readDiscogsListAids,
  readAlbum,
  readAlbumFrom,
  readFolders,
  -- IO
  readDiscogsAlbums,
  readDiscogsLists,
  readDiscogsFolders,
  readTidalAlbums,
  readTidalDropped,
  readDroppedLookups,
  -- Else
  readFolderAids,
  memberList,
  arrivalsList,
  readTidalLater,
  serverList,
  tidalList,
  appleList,
  allList,
  storeOnly,
)
where

import qualified Data.Char as Ch
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import qualified FromDiscogs as FD (
  readDiscogsFolders,
  readDiscogsFoldersCache,
  readDiscogsListAids,
  readDiscogsLists,
  readDiscogsRelease,
  readDiscogsReleasesCache,
 )
import qualified FromTidal as FT (readTidalDropped, readTidalLater, readTidalReleasesCache, readTidalStore, tidalStorePath)
import Data.Time (UTCTime)
import System.Directory (doesFileExist, getModificationTime)
import System.IO.Unsafe (unsafePerformIO)
import qualified Wikidata as W (displayName)
import Relude
import Types (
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
  envGetDiscogs,
 )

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
    Nothing -- albumLookup
    (dlocIdx r)
    (dlocation r)
    (dtags r)
    (drating r)
    (dplays r)
    [] -- albumListenedDates, from the play log (Listened.attachPlays)
    (wikiKeys r) -- albumWikiKeys
    Nothing -- albumWiki, from wikidata.json (Wikidata.attachWiki)
    Nothing -- albumAllMusic
    (artistRefs r) -- albumArtists
 where

  makeDiscogsURL a = T.pack $ "https://www.discogs.com/release/" ++ show a

-- Wikidata store keys of a release, best first (docs/wikidata-plan.md): Discogs master, Apple
-- (a Tidal album's own key comes before these: readTidalAlbums)
wikiKeys :: Release -> [Text]
wikiKeys r =
  catMaybes
    [ ("dm:" <>) . show <$> dmaster r
    , ("a:" <>) <$> mfilter (T.all Ch.isDigit) (mfilter (not . T.null) (damid r))
    ]

-- the catalogue id of an Apple Music album as a key (a library id is none)
appleKey :: Release -> Maybe AlbumKey
appleKey r = A <$> (readMaybe . toString =<< damid r)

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
  d <- case p of
    DiscogsSession _ _ -> liftIO $ FD.readDiscogsRelease p lns aid
    _ -> pure Nothing
  let a = dToAlbum <$> d
  putTextLn $ "discogs: release " <> maybe "not found" albumTitle a
  pure a

-- the collection as the snapshot in that folder has it
readDiscogsAlbums :: FilePath -> Map Text Int -> IO (Vector Album)
readDiscogsAlbums dir lns = do
  ds <- FD.readDiscogsReleasesCache dir lns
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

-- "All": every album but those that are only in a store kept apart (collection.store:
-- Manzoni). A play or Keep brings them in; the store's own lists and the search always have
-- them (LATB 2026-12-27)
allList :: Layer -> Map AlbumKey Album -> Vector AlbumKey
allList ly am = rowsByAdded ly am [k | (k, a) <- M.toList am, not (storeOnly a)]

storeOnly :: Album -> Bool
storeOnly a = "collection.store" `elem` albumTags a

-- the albums on Tidal: every album with a Tidal version, held or only linked
tidalList :: Layer -> Map AlbumKey Album -> Vector AlbumKey
tidalList ly am = rowsByAdded ly am [k | k <- M.keys am, any isTidal (allVersionsOf ly k)]
 where
  isTidal = \case
    T _ -> True
    _ -> False

-- the albums on Apple Music: every album with an Apple Music version, linked or from the
-- Tidal store's lookup
appleList :: Layer -> Map AlbumKey Album -> Vector AlbumKey
appleList ly am = rowsByAdded ly am [k | k <- M.keys am, any isApple (allVersionsOf ly k)]
 where
  isApple = \case
    A _ -> True
    _ -> False

-- the albums on the file server: every album with a file version in a store that is not kept
-- apart (Manzoni has a fold of its own; LATB 2026-12-27), or with one in a storage location
-- (tag storage.<name>, on every version of the album)
serverList :: [Text] -> Layer -> Maybe Text -> Map AlbumKey Album -> Vector AlbumKey
serverList apart ly mstorage am = rowsByAdded ly am [k | (k, a) <- M.toList am, wanted a]
 where
  wanted a = case mstorage of
    Just s -> ("storage." <> s) `elem` albumTags a
    Nothing -> any (\t -> "storage." `T.isPrefixOf` t && T.drop 8 t `notElem` apart) (albumTags a)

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
droppedCache :: IORef (Maybe (UTCTime, Map AlbumKey (Maybe AlbumKey)))
droppedCache = unsafePerformIO (newIORef Nothing)

readTidalDropped :: IO (Set AlbumKey)
readTidalDropped = M.keysSet <$> readDropped

-- the Apple Music albums that removed Tidal albums had by their barcode
readDroppedLookups :: IO (Map AlbumKey AlbumKey)
readDroppedLookups = M.mapMaybe id <$> readDropped

readDropped :: IO (Map AlbumKey (Maybe AlbumKey))
readDropped = do
  store <- FT.tidalStorePath
  haveStore <- doesFileExist store
  if not haveStore
    then pure mempty
    else do
      mt <- getModificationTime store
      readIORef droppedCache >>= \case
        Just (t, s) | t == mt -> pure s
        _ -> do
          s <- M.fromList . map (bimap T (fmap A)) <$> FT.readTidalDropped store
          writeIORef droppedCache (Just (mt, s))
          pure s

-- The Discogs folders as lists, from the folder of each record, and the built-in lists. What
-- "All", "Tidal" and "Apple Music" show is worked out when they are asked for (allList,
-- tidalList, appleList); here they have only their names.
readFolderAids :: Map Text Int -> Map AlbumKey Album -> Map Text (Int, Vector AlbumKey)
readFolderAids fm am = fam
 where
  fam' = M.map getFolder fm
  fam =
    M.insert "Tidal" (fromEnum TTidal, V.empty)
      . M.insert "Apple Music" (fromEnum TAMusic, V.empty)
      . M.insert "Discogs" (fromEnum TDiscogs, allDiscogs)
      . M.insert "All" (fromEnum TAll, V.empty)
      $ fam'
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

readTidalAlbums :: IO (Vector Album)
readTidalAlbums = do
  let
    ttoCoverURL r =
      T.concat
        [ T.pack "https://resources.tidal.com/images/"
        , T.intercalate "/" $ T.splitOn "-" (dcover r)
        , T.pack "/320x320.jpg"
        ]
    makeTidalURL :: Int -> Text
    makeTidalURL tid =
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
        (appleKey r) -- albumLookup, from the Tidal album store
        Nothing
        Nothing
        (dtags r)
        0
        0
        [] -- albumListenedDates, from the play log
        (("t:" <> show (daid r)) : wikiKeys r) -- albumWikiKeys
        Nothing -- albumWiki, from wikidata.json (Wikidata.attachWiki)
        Nothing -- albumAllMusic
        (artistRefs r) -- albumArtists
  -- clutter's Tidal album store holds every album that was ever a favourite or was played;
  -- without it, the favourites dump as before
  store <- FT.tidalStorePath
  haveStore <- doesFileExist store
  ds <- if haveStore then FT.readTidalStore store else FT.readTidalReleasesCache "cache/traw.json"
  let as = toAlbum <$> ds
  putTextLn $ "tidal: " <> show (length as) <> " albums"
  pure $ V.fromList as
