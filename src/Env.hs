{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DeriveGeneric #-}
-- {-# LANGUAGE OverloadedStrings #-}
-- {-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-missing-fields #-}

module Env (
  envInit,
  envUpdateAlbum,
  envGetAlbum,
  envRefreshAlbum,
  envTidalReload,
  envAppleReload,
  envJellyfinReload,
  envDiscogsReload,
  envLinksReload,
  envRefreshAlbumE,
  envGetTag,
  envUpdateMenuParams,
  envRefreshPlays,
  envReloadLog,
  envReloadPlaces,
  rebuild,
)
where

import Data.Aeson (FromJSON (..), decode)
import qualified Data.Map.Strict as M
import qualified Data.Text as T (all, find, length, stripPrefix)
import Data.Vector (Vector)
import qualified Data.Vector as V (
  empty,
  fromList,
  null,
  reverse,
  toList,
 )
import Provider (
  readAlbum,
  readAlbumFrom,
  readDiscogsAlbums,
  readDiscogsFolders,
  readDiscogsListAids,
  readDiscogsLists,
  readFolderAids,
  readFolders,
  readTidalAlbums,
  readTidalDropped,
  readDroppedLookups,
  memberList,
  arrivalsList,
  readTidalLater,
  serverList,
  tidalList,
  appleList,
  allList,
 )

import Wikidata (attachWiki, readWikiStore)
import Details (attachLength, factsOf, readDetailStore)
import Tracks (cachedRefCover)
import qualified Data.Text as TX
import Control.Exception (try)
import qualified AlbumLayer as AL
import Collection (appleOnly, attachAlbumPlays, attachAlbums, attachAppleGone, attachCollection, attachClassical, attachCurated, attachFrom, ClassicalRule, readClassicalRule, buildLayer, collectionFile, followMove, readAlbumLog, readMoves, settleLookups, shelfIndexTags, spreadAlbumTags)
import FromApple (appleAlbums, appleDropped, readAppleStore)
import Jellyfin (JellyfinStore (..), apartStores, jellyfinAlbums, readJellyfinStore, shownTitles, storeLabels, workFiles)
import Places (Counted (..), Place (..), countName, countOf, inPlaces, placeListName, readPlaces, readPuts)
import Search (artistAlbums, searchAlbums)
import Listened (listenedDir, listenedName, listenedRows, listenedYears, readPlays)
import Data.Time (addUTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import Relude
import System.IO (hPutStrLn)
import Types (
  Album (..),
  AlbumFacts (..),
  Facts (..),
  AlbumKey (..),
  AppM,
  Discogs (..),
  Env (..),
  EnvR (..),
  Layer (..),
  MenuParams (..),
  StoreName (..),
  PlaceName (..),
  PlaceAt (..),
  PlayEvent (..),
  SortOrder (..),
  rowOfName,
  envGetEnvr,
  pLocList,
 )

-- what the server itself reads of tok.json (the scripts read the rest)
data TokJ = TokJ
  { tok :: Text
  , usr :: Text
  }
  deriving (Generic)
instance FromJSON TokJ

-- the Discogs snapshot (update-json --discogs)
discogsCache :: FilePath
discogsCache = "cache/"

envUpdateMenuParams :: AppM MenuParams
envUpdateMenuParams = do
  -- a page loaded: places.json may have been edited by hand (the order in the side bar)
  envReloadPlaces
  envr <- envGetEnvr
  env <- ask
  labels <- liftIO storeLabels
  works <- M.keys <$> liftIO workFiles
  places <- readIORef (placesR env)

  let ss = sorts env -- sort criteria
      sts :: [Text] -- sorted tags
      sts =
        -- sorted tags
        filter (isJust . T.find ('.' ==)) (M.keys (tags envr))
          <> filter (isNothing . T.find ('.' ==)) (M.keys (tags envr))

      sli =
        -- the play log's lists first, then the sorted lists. The Discogs
        -- "YYYY Listened" lists stay loaded (reachable by URL) but are left out
        -- of the menu: "Listened YYYY" from the play log covers them.
        ("Listened" : map ("Listened " <>) (listenedYears (plays envr)))
          -- read off the collection.* tags (Provider.memberList), not stored lists
          <> ["Collection", "New Arrivals", "Inbox"]
          -- the records that are in no place list (LATB 2026-12-27)
          <> ["No place" | M.member "Discogs" (listNames envr)]
          -- the file server: everything, and one list per storage location
          <> (if null storages then [] else "Server" : map ("Server " <>) storages)
          -- a store sorted by work: a list per work ("Server <store>: <work>")
          <> map ("Server " <>) works
          -- (the location lists on Discogs are given up: the places are clutter's, Places)
          <> filter (\n -> not (discogsPlaceList n || discogsListenedList n)) (M.keys (listNames envr))

      storages = mapMaybe (T.stripPrefix "storage.") (M.keys (tags envr))

      discogsListenedList :: Text -> Bool
      discogsListenedList n = case words n of
        [y, "Listened"] -> T.length y == 4 && T.all (`elem` ['0' .. '9']) y
        _ -> False

      discogsPlaceList :: Text -> Bool
      discogsPlaceList n = maybe False (`elem` ["Basement", "Box", "Cube", "Shelf"]) (viaNonEmpty head (words n))

  let ms =
        MenuParams
          { msorts = ss
          , msts = sts
          , mlistNames = sli
          , mlocNames = map pnList places
          , mjellyfin = jellyfinWeb env
          , mstores = map (uncurry StoreName) labels
          , mplaces = places
          }
  pure ms

-- "Update from Tidal": take in the Tidal album store again after update-json --tidal has
-- brought it up to date (new favourites, the Save for later list), without a restart.
-- Tidal albums are replaced by the store's, so their tags follow; the Wikidata links and
-- the album facts are read again, since the update may have added to them. Discogs is not
-- asked. Returns how many albums are new.
envTidalReload :: AppM Int
envTidalReload = do
  env <- ask
  vta <- liftIO readTidalAlbums
  liftIO readWikiStore >>= writeIORef (wikiLinksR env) . attachWiki
  liftIO readDetailStore >>= writeIORef (albumFactsR env) . factsOf
  readApple
  let tidalAlbums = M.fromList $ (\a -> (albumID a, a)) <$> V.toList vta
  -- an album removed from clutter is in the store, marked, and no longer among its albums
  dropped <- liftIO readTidalDropped
  -- read, then one atomic step from the albums held to the albums written (envDiscogsReload)
  new <- atomicModifyIORef' (baseR env) $ \oldAlbums ->
    (tidalAlbums <> foldr M.delete oldAlbums (toList dropped), M.size (tidalAlbums `M.difference` oldAlbums))
  rebuild
  pure new

-- the Apple Music album store read again (update-json --tidal brings it up to date too)
readApple :: AppM ()
readApple = do
  env <- ask
  st <- liftIO readAppleStore
  writeIORef (appleR env) (appleAlbums st)
  writeIORef (appleDroppedR env) (appleDropped st)

-- the same with the facts, after scripts/update-apple-albums.py changed a few of its albums
envAppleReload :: AppM ()
envAppleReload = do
  env <- ask
  readApple
  liftIO readDetailStore >>= writeIORef (albumFactsR env) . factsOf
  rebuild

-- Take clutter's Jellyfin album store in again (after scripts/update-jellyfin-albums.py),
-- without a restart: the file albums are replaced by the store's; those no longer in it
-- leave, also as versions of their albums; playing times are read again. Jellyfin gives a
-- moved folder a new id: where the script found the album again it wrote a "moved" line to
-- the collection log, which is read again too (rebuild), so the versions, marks and plays
-- of the old id are the new one's. A file album that is a version in the log, is gone and
-- was not found again is counted as dangling. Returns (new, gone, moved, dangling).
envJellyfinReload :: AppM (Int, Int, Int, Int)
envJellyfinReload = do
  env <- ask
  jstore <- liftIO readJellyfinStore
  liftIO readDetailStore >>= writeIORef (albumFactsR env) . factsOf
  moves <- liftIO $ collectionFile >>= readMoves
  let isFile a = case albumID a of
        J _ -> True
        _ -> False
      files = M.fromList [(albumID a, a) | a <- jellyfinAlbums jstore]
      there j = M.member (J j) files
  -- read, then one atomic step from the albums held to the albums written (envDiscogsReload)
  (new, gone, moved) <- atomicModifyIORef' (baseR env) $ \old ->
    let (oldFiles, others) = M.partition isFile old
        goneIds = [j | J j <- M.keys (oldFiles `M.difference` files)]
        -- the albums that left and are here again under a new id
        moved' = length [j | j <- goneIds, let j' = followMove moves j, j' /= j, there j']
     in (files <> others, (M.size (files `M.difference` oldFiles), length goneIds, moved'))
  rebuild
  ly <- readIORef (layerR env)
  let dangling = length (ordNub [j | vs <- M.elems (lyVersions ly), J j <- vs, not (there j)])
  pure (new, gone, moved, dangling)

-- Take the Discogs snapshot in again after update-json --discogs replaced it, without a
-- restart (the self-refreshing cache, src/Refresh.hs): the collection as Discogs has it now
-- -- a release sold or removed leaves, as at a restart -- then folders and lists. Refused (Left, the albums stay as they are) when the snapshot reads as empty or
-- as more than a tenth smaller than the collection held now: that is a page that could not
-- be read, not a sale. Returns (new, gone).
envDiscogsReload :: AppM (Either Text (Int, Int))
envDiscogsReload = do
  env <- ask
  fns <- liftIO $ readDiscogsFolders (DiscogsFile discogsCache)
  vda <- liftIO $ readDiscogsAlbums discogsCache fns
  lm <- liftIO $ readDiscogsLists (DiscogsFile discogsCache)
  let isD a = case albumID a of
        D _ -> True
        _ -> False
      newD = M.fromList [(albumID a, a) | a <- V.toList vda]
  -- one step from the albums read to the albums written: a reload elsewhere (Tidal, the
  -- server, "Update this album") cannot slip in between and be lost, or undo this one
  verdict <- atomicModifyIORef' (baseR env) $ \old ->
    let (oldD, others) = M.partition isD old
        nOld = M.size oldD
        nNew = M.size newD
     in if nNew == 0 || nNew * 10 < nOld * 9
          then (old, Left ("the snapshot has " <> show nNew <> " releases, " <> show nOld <> " are held: not taken in"))
          else (newD <> others, Right (M.size (newD `M.difference` oldD), M.size (oldD `M.difference` newD)))
  case verdict of
    Left e -> pure (Left e)
    Right counts -> do
      rebuild
      allAlbums <- readIORef (albumsR env)
      let allLists = lm <> readFolderAids fns allAlbums
      writeIORef (listsR env) allLists
      writeIORef (listNamesR env) $ M.fromList [(ln, lid) | (ln, (lid, _)) <- M.toList allLists]
      pure (Right counts)

-- the Wikidata links and the album facts read again (after update-json --links)
envLinksReload :: AppM ()
envLinksReload = do
  env <- ask
  liftIO readWikiStore >>= writeIORef (wikiLinksR env) . attachWiki
  liftIO readDetailStore >>= writeIORef (albumFactsR env) . factsOf
  rebuild

-- the places and which record is where, from places.json and the collection log (Places)
putPlaces :: Env -> Map AlbumKey Album -> IO ()
putPlaces env am = do
  fn <- collectionFile
  read0 <- readPlaces fn
  before <- readIORef (placesR env)
  -- (a file that cannot be read, a comma missing after an edit: the places stay as they were)
  let ps = if null read0 then [Place (fromMaybe (pnList b) (T.stripPrefix (placeListName "") (pnList b))) (pnName b) (pnGroup b) (countOf (pnCount b)) | b <- before] else read0
  puts <- readPuts fn
  let ins = inPlaces (`M.member` am) ps puts
      ln = placeListName . plId
  writeIORef (placesR env) [PlaceName (ln p) (plName p) (plGroup p) (countName (plCount p)) | p <- ps]
  writeIORef (placeListsR env) $ M.fromList [(ln p, V.fromList (ordNub (map (fst . fst) ks))) | (p, ks) <- ins]
  -- (the record itself before its parts: "" sorts first)
  writeIORef (locsR env) . M.map (sortOn paPart) $ M.fromListWith (flip (<>)) [(k, [PlaceAt (ln p) pos part]) | (p, ks) <- ins, ((k, part), pos) <- ks]
  writeIORef (slotsR env) [k | (p, ks) <- ins, plCount p == Slots, ((k, _), _) <- ks]

-- the tags index for all albums in one pass; inserting album by album with L.union costs
-- n^2 per tag, deferred to the tag's first use, which made a focus on a big tag
-- (tidal.collection, provider.applemusic) take a minute
buildTags :: [Album] -> Map Text [AlbumKey]
buildTags as = M.map (ordNub . reverse) $ M.fromListWith (<>) [(t, [albumID a]) | a <- as, t <- albumTags a]

-- the same with the tags of some keys put in place of theirs (a record's row in a shelf
-- list: Collection.shelfIndexTags)
buildTagsWith :: Map AlbumKey [Text] -> Map AlbumKey Album -> Map Text [AlbumKey]
buildTagsWith over am = M.map (ordNub . reverse) $ M.fromListWith (<>) [(t, [k]) | (k, a) <- M.toList am, t <- M.findWithDefault (albumTags a) k over]

-- The albums as the server shows them, from the albums as the readers give them: the album
-- layer (which versions make an album, its row), the plays by album, the Wikipedia links,
-- the playing time and rating by album, the collection rule. Also the tags of the records
-- that lead an album, as they are matched in a shelf list.
derive ::
  ClassicalRule ->
  Set AlbumKey ->
  Map AlbumKey AlbumKey -> -- removed Tidal editions -> their Apple Music albums
  Map AlbumKey Album -> -- the Apple Music albums of the store
  AL.AlbumLog ->
  [PlayEvent] ->
  (Map AlbumKey Album -> Map AlbumKey Album) ->
  Facts ->
  Map AlbumKey Album ->
  (Layer, Map AlbumKey Album, Map AlbumKey [Text])
derive cr dropped former apple alog es wl fa read0 =
  let base0 = read0 <> appleOnly alog apple read0
      ly = buildLayer dropped (M.filter (`M.member` apple) former) alog base0
      base = settleLookups ly base0
      am =
        attachCollection cr ly base
          . attachFrom cr alog ly
          . attachClassical cr alog ly
          . attachCurated alog ly
          . spreadAlbumTags ly
          . attachLength ly fa
          . wl
          . attachAlbumPlays ly es
          . attachAppleGone ly (isJust . afGone . ownFacts fa)
          . attachAlbums ly
          $ base
   in (ly, am, shelfIndexTags ly base am)

-- compute the albums the server shows again: the collection log is read again (a line
-- written by the server, or by a script), then the album layer, the plays, the tags
-- indexes. Each change of a version, a mark or a play ends here.
rebuild :: AppM ()
rebuild = do
  env <- ask
  alog <- liftIO $ collectionFile >>= readAlbumLog
  base <- readIORef (baseR env)
  es <- readIORef (playsR env)
  wl <- readIORef (wikiLinksR env)
  fa <- readIORef (albumFactsR env)
  dropped <- (<>) <$> liftIO readTidalDropped <*> readIORef (appleDroppedR env)
  apple <- readIORef (appleR env)
  former <- liftIO readDroppedLookups
  cr <- liftIO readClassicalRule
  let (ly, am0, shelf) = derive cr dropped former apple alog es wl fa base
  -- no cover of its own (a file album Jellyfin has no image for): the image of the album's
  -- first Discogs reference that has one, from the cached entries (album-layer slice 11).
  -- A cover of its own always wins, so a Jellyfin image found later takes over.
  refCovers <- liftIO . fmap M.fromList . forM [k | (k, a) <- M.toList am0, TX.null (albumCover a), not (null (lyRefs ly k))] $ \k ->
    (\c -> (k, c)) <$> (viaNonEmpty head . catMaybes <$> mapM cachedRefCover (lyRefs ly k))
  let am = M.mapWithKey (\k a -> maybe a (\c -> a{albumCover = c}) (join (M.lookup k refCovers))) am0
  writeIORef (layerR env) ly
  writeIORef (albumsR env) am
  writeIORef (tagsR env) (buildTags (M.elems am))
  writeIORef (shelfTagsR env) (buildTagsWith shelf am)
  liftIO $ putPlaces env am

-- initialize Env from the snapshots in cache/ (the server refreshes them itself, src/Refresh.hs)
-- we do not yet have the App Monad, so this is in the IO Monad instead
--
initInit :: IO (Discogs, Map AlbumKey Album, Map Text Int, Map Text (Int, Vector AlbumKey), Text)
initInit = do
  let dc = DiscogsFile discogsCache
  -- for the live calls left: a release that is not held, or that Discogs changed
  dci <- discogsFromTok
  when (isNothing dci) $ hPutStrLn stderr "WARNING: no Discogs token and user in tok.json: what is asked of Discogs will fail"

  -- read the map of Discogs folder names and ids
  -- fns :: Map Text Int
  fns <- readDiscogsFolders dc

  -- vda/vta :: Vector of Album
  vta <- readTidalAlbums
  vda <- readDiscogsAlbums discogsCache fns
  -- the albums on the file server, from clutter's Jellyfin album store
  jstore <- readJellyfinStore
  let vja = V.fromList (jellyfinAlbums jstore)

  let albums' :: Map AlbumKey Album
      albums' =
        M.fromList $
          (\a -> (albumID a, a)) <$> V.toList (vda <> vta <> vja)

  -- read the map of Discogs lists (still empty album ids if from API)
  lm <- readDiscogsLists dc

  pure (fromMaybe (DiscogsSession "" "") dci, albums', fns, lm, jsWeb jstore)

envInit :: IO Env
envInit = do
  -- set up the sort functions
  -- and populate the initial env maps from cache files
  --
  -- get Map of all albums from Providers:
  -- retrieve database from files
  --
  -- at this point, we do not have the AppM monad yet, so are working in IO
  -- get initial database info from providers and/or cached JSON
  --  dc :: Discogs                     -- discogs credentials
  --  albums' :: Map AlbumKey Album          -- map of Albums indexed with their IDs
  --  fns :: Map Text Int               -- map of folder names with their IDs
  --  lm :: Map Text (Int, Vector AlbumKey)  -- map of list names with IDs and contents
  (dc, albums'', fns, lm, jweb) <- initInit

  -- clutter's play log, attached to the albums before the tags index is built
  ldir <- listenedDir
  plays0 <- readPlays ldir
  hPutStrLn stderr $ "plays: " <> show (length plays0)
  -- Wikipedia/AllMusic links (docs/wikidata-plan.md), also re-attached by withPlays
  wstore <- readWikiStore
  -- facts for the album page (docs/album-page-plan.md, phase 1)
  dstore <- readDetailStore
  -- the album layer and the keep marks (docs/album-layer-plan.md)
  cfn <- collectionFile
  alog <- readAlbumLog cfn
  unless (AL.alFormat alog) $
    hPutStrLn stderr $
      "WARNING: " <> cfn <> " has no format line: it is not in the album format yet "
        <> "(scripts/album-layer-migrate.py --write), so no album here has two versions"
  apple <- readAppleStore
  dropped <- (<> appleDropped apple) <$> readTidalDropped
  former <- readDroppedLookups
  cr <- readClassicalRule
  let (layer', albums', shelfTags') = derive cr dropped former (appleAlbums apple) alog plays0 (attachWiki wstore) (factsOf dstore) albums''
  hPutStrLn stderr $ "album layer: " <> show (M.size (lyVersions layer')) <> " albums, " <> show (M.size (lyRow layer')) <> " versions under another row"

  -- create the Tags index
  let tagsMap :: Map Text [AlbumKey]
      tagsMap = buildTags (M.elems albums')
  hPutStrLn stderr $ "tags: " <> show (M.size tagsMap)

  let fm :: Map Text (Int, Vector AlbumKey)
      fm = readFolderAids fns albums'

  let lists' = lm <> fm
  let listNames' :: Map Text Int
      listNames' = M.fromList . map (\(ln, (lid, _)) -> (ln, lid)) $ M.toList lists'

  dr <- newIORef dc
  ar <- newIORef albums'
  lr <- newIORef lists'
  lcs <- newIORef M.empty
  plr <- newIORef M.empty
  pnr <- newIORef []
  slr <- newIORef []
  lds <- newIORef plays0
  lnr <- newIORef listNames'
  tr <- newIORef tagsMap
  wlr <- newIORef (attachWiki wstore)
  afr <- newIORef (factsOf dstore)
  bsr <- newIORef albums''
  apr <- newIORef (appleAlbums apple)
  apd <- newIORef (appleDropped apple)
  lyr <- newIORef layer'
  str <- newIORef (buildTagsWith shelfTags' albums')
  -- define sort functions and map to names
  let sDef :: Map AlbumKey Album -> SortOrder -> Vector AlbumKey -> Vector AlbumKey
      sDef _ s l = case s of
        Asc -> l
        _ -> V.reverse l
  let sortAsi :: Map AlbumKey Album -> Vector AlbumKey -> [(AlbumKey, Maybe Album)]
      sortAsi am = map (\aid -> (aid, M.lookup aid am)) . V.toList
      compareAsc f (_, a) (_, b) = comparing f a b
      compareDesc f (_, a) (_, b) = comparing f b a
  let sTitle :: Map AlbumKey Album -> SortOrder -> Vector AlbumKey -> Vector AlbumKey
      sTitle am s aids = V.fromList (fst <$> sortBy (comp s) (sortAsi am aids))
       where
        comp o = case o of
          Asc -> compareAsc (fmap albumTitle)
          Desc -> compareDesc (fmap albumTitle)
  let sArtist :: Map AlbumKey Album -> SortOrder -> Vector AlbumKey -> Vector AlbumKey
      sArtist am s aids = V.fromList (fst <$> sortBy (comp s) (sortAsi am aids))
       where
        comp o = case o of
          Asc -> compareAsc (fmap albumArtist)
          Desc -> compareDesc (fmap albumArtist)
  let sAdded :: Map AlbumKey Album -> SortOrder -> Vector AlbumKey -> Vector AlbumKey
      sAdded am s aids = V.fromList (fst <$> sortBy (comp s) (sortAsi am aids))
       where
        comp o = case o of
          Asc -> compareDesc (fmap albumAdded)
          Desc -> compareAsc (fmap albumAdded)
  let sfs :: Map Text (Map AlbumKey Album -> SortOrder -> Vector AlbumKey -> Vector AlbumKey) -- sort functions
      sfs =
        M.fromList
          [ ("Default", sDef)
          , ("Artist", sArtist)
          , ("Title", sTitle)
          , ("Added", sAdded)
          ]
  let env =
          Env
          { discogsR = dr
          , albumsR = ar
          , listsR = lr
          , locsR = lcs
          , placeListsR = plr
          , placesR = pnr
          , slotsR = slr
          , playsR = lds
          , listNamesR = lnr
          , tagsR = tr
          , getList = getList'
          , sorts = V.fromList $ M.keys sfs
          , getSort = \am sn -> fromMaybe sDef (M.lookup sn sfs) am
          , wikiLinksR = wlr
          , albumFactsR = afr
          , jellyfinWeb = jweb
          , baseR = bsr
          , appleR = apr
          , appleDroppedR = apd
          , layerR = lyr
          , shelfTagsR = str
          }
  putPlaces env albums'
  pure env

--
-- define the function for (env getList) :: Text -> AppM ( Vector Int )
-- that will evaluate the list of Album IDs for List name
--  if list in Env is empty, try to get from provider
getList' :: Text -> AppM (Vector AlbumKey)
getList' ln = case listenedName ln of
  -- one entry per play, newest first: an album played twice is listed twice
  Just my -> do
    env <- ask
    es <- readIORef (playsR env)
    am <- readIORef (albumsR env)
    ly <- readIORef (layerR env)
    pure . V.fromList . mapMaybe (fmap albumID . snd) $ listenedRows my es (fmap (rowOfName ly) . lyPlay ly) am
  Nothing
    | ln == "Collection" -> withLayer (\ly -> memberList ly "collection.in")
    | ln == "Inbox" -> withLayer (\ly -> memberList ly "collection.inbox")
    | ln == "New Arrivals" -> do
        now <- liftIO getCurrentTime
        later <- liftIO readTidalLater
        withLayer (arrivalsList later (toText (formatTime defaultTimeLocale "%Y-%m-%d" (addUTCTime (negate (60 * 86400)) now))))
    | ln == "No place" -> do
        rs <- getDiscogsList "Discogs"
        lcs <- asks locsR >>= readIORef
        -- newest first
        withLayer (\_ am -> V.fromList . sortOn (Down . fmap albumAdded . (`M.lookup` am)) . filter (\k -> M.member k am && M.notMember k lcs) $ V.toList rs)
    | pLocList ln -> M.findWithDefault V.empty ln <$> (asks placeListsR >>= readIORef)
    | ln == "All" -> withLayer allList
    -- what the search box finds, best first; an artist's albums, by year (Search)
    | Just q <- T.stripPrefix "Search " ln -> do
        entitle <- liftIO shownTitles
        withLayer (\ly am -> V.fromList (searchAlbums ly am entitle q))
    | Just n <- T.stripPrefix "Artist " ln -> do
        facts <- asks albumFactsR >>= readIORef
        withLayer (\ly am -> V.fromList (artistAlbums ly am facts n))
    | ln == "Tidal" -> withLayer tidalList
    | ln == "Apple Music" -> withLayer appleList
    | ln == "Server" -> liftIO apartStores >>= \apart -> withLayer (\ly -> serverList apart ly Nothing)
    | Just s <- T.stripPrefix "Server " ln, ": " `TX.isInfixOf` s -> do
        js <- M.findWithDefault [] s <$> liftIO workFiles
        withLayer (\_ am -> V.fromList (filter (`M.member` am) (map (J . fst) js)))
    | Just s <- T.stripPrefix "Server " ln -> withLayer (\ly -> serverList [] ly (Just s))
    | otherwise -> getDiscogsList ln
 where
  withLayer :: (Layer -> Map AlbumKey Album -> b) -> AppM b
  withLayer f = f <$> (asks layerR >>= readIORef) <*> (asks albumsR >>= readIORef)

getDiscogsList :: Text -> AppM (Vector AlbumKey)
getDiscogsList ln = do
  env <- ask
  ls' <- readIORef (listsR env)
  let (lid, aids') = fromMaybe (0, V.empty) (M.lookup ln ls')
  if V.null aids'
    then do
      aids <- readDiscogsListAids lid
      -- write back modified lists
      _ <- writeIORef (listsR env) $ M.insert ln (lid, aids) ls'
      pure aids
    else pure aids'

-- The album page's album, at once: as clutter holds it (slice 18 — no Discogs call, no
-- recomputation). Only a Discogs release clutter does not hold yet is fetched.
envGetAlbum :: AlbumKey -> AppM (Maybe Album)
envGetAlbum aid =
  (M.lookup aid <$> (asks albumsR >>= readIORef)) >>= \case
    Just a -> pure (Just a)
    Nothing -> case aid of
      D _ -> envUpdateAlbum aid
      _ -> pure Nothing

-- After the page is drawn: ask Discogs whether a release has changed (rating, folder,
-- notes, title …). Just the album as it is now if it has -- taken in with envUpdateAlbum's
-- full update --, Nothing if not, or if it is no Discogs release or Discogs cannot be asked.
envRefreshAlbum :: AlbumKey -> AppM (Maybe Album)
envRefreshAlbum aid = either (const Nothing) id <$> envRefreshAlbumE aid

-- the same, saying why nothing came back: Left "Discogs did not answer" / "no Discogs
-- session" / "not a record", Right Nothing for an unchanged release (Slice 10's answer)
envRefreshAlbumE :: AlbumKey -> AppM (Either Text (Maybe Album))
envRefreshAlbumE aid = do
  live <- liftIO discogsFromTok
  -- the release as Discogs gave it last (baseR): albumsR carries the album's union tags
  held <- M.lookup aid <$> (asks baseR >>= readIORef)
  case (aid, live) of
    (D i, Just s) ->
      readAlbumFrom s i >>= \case
        Just fresh | maybe True (\h -> discogsView h /= discogsView fresh) held -> do
          liftIO $ hPutStrLn stderr ("albumrefresh " <> show i <> ": changed on Discogs, updating")
          envPutAlbum fresh
          Right . M.lookup aid <$> (asks albumsR >>= readIORef)
        Just _ -> liftIO (hPutStrLn stderr ("albumrefresh " <> show i <> ": unchanged")) $> Right Nothing
        Nothing -> liftIO (hPutStrLn stderr ("albumrefresh " <> show i <> ": Discogs did not answer")) $> Left "Discogs did not answer"
    (D _, Nothing) -> pure (Left "no Discogs session in tok.json")
    _ -> pure (Left "not a record")

-- the Discogs session in tok.json (read each time: it is never cached here), if the file
-- reads and names a token and a user
discogsFromTok :: IO (Maybe Discogs)
discogsFromTok = do
  r <- try (readFileLBS "tok.json")
  pure $ case r :: Either SomeException LByteString of
    Right bs
      | Just ts <- decode bs :: Maybe TokJ
      , not (TX.null (tok ts))
      , not (TX.null (usr ts)) ->
          Just (DiscogsSession (tok ts) (usr ts))
    _ -> Nothing

-- what a Discogs release brings with it, without what clutter attaches (plays, links,
-- collection, lengths, …: tags with those prefixes, and the other fields)
discogsView :: Album -> (Text, Text, Text, Text, Text, Int, Text, Maybe Int, Maybe Text, Int, Int, [Text])
discogsView a =
  ( albumTitle a
  , albumArtist a
  , albumReleased a
  , albumCover a
  , albumAdded a
  , albumFolder a
  , albumFormat a
  , albumLocIdx a
  , albumLocation a
  , albumRating a
  , albumPlays a
  , sort (filter own (albumTags a))
  )
 where
  own t = not (any (`TX.isPrefixOf` t) ["played.", "collection.", "keep.", "length.", "provider.", "storage.", "tidal.", "apple."])

-- A Discogs release, fetched again from Discogs, taken in: the album map, all tags, the
-- Discogs folders and lists (several Discogs calls). Used for a release clutter does not
-- hold, and when Discogs has changed one.
envUpdateAlbum :: AlbumKey -> AppM (Maybe Album)
envUpdateAlbum aid = do
  env <- ask
  dc <- readIORef (discogsR env)
  am' <- readIORef (albumsR env)
  -- check if this release id is already known / in the Map
  let ma' :: Maybe Album
      ma' = M.lookup aid am'
  -- a Discogs release is updated from Discogs; Tidal, Apple Music, Jellyfin albums are taken as held
  ma <- case (aid, dc) of
    (D i, DiscogsSession _ _) -> readAlbum i
    (D _, _) -> pure Nothing -- we only have the caching files
    _ -> pure ma'
  whenJust ma envPutAlbum
  -- the stored album, which carries its play dates
  ma'' <- case ma of
    Just a -> Just . fromMaybe a . M.lookup aid <$> readIORef (albumsR env)
    Nothing -> pure Nothing
  pure ma''

envPutAlbum :: Album -> AppM ()
envPutAlbum a = do
  env <- ask
  dc <- readIORef (discogsR env)
  let aid = albumID a
  -- the release as Discogs gives it, then everything computed again (tags indexes too)
  modifyIORef' (baseR env) (M.insert aid a)
  rebuild
  am <- readIORef (albumsR env)
  -- update lists and folders
  newFolders <- readFolders
  -- reread Discogs lists info
  lm <- liftIO $ readDiscogsLists dc
  -- reread folder album ids
  let fm :: Map Text (Int, Vector AlbumKey)
      fm = readFolderAids newFolders am
  let allLists = lm <> fm

  _ <- writeIORef (listsR env) allLists
  writeIORef (listNamesR env) $ M.fromList . map (\(ln, (lid, _)) -> (ln, lid)) $ M.toList allLists

envGetTag :: Text -> AppM [AlbumKey]
envGetTag t = do
  tm <- asks tagsR >>= readIORef
  pure $ fromMaybe [] (M.lookup t tm)

-- after a line was written to the collection log (a keep mark, a version joined or split):
-- read it again and compute the albums again
envReloadLog :: AppM ()
envReloadLog = rebuild

-- after places.json was written: the places again, the albums stay
envReloadPlaces :: AppM ()
envReloadPlaces = do
  env <- ask
  readIORef (albumsR env) >>= liftIO . putPlaces env

-- re-attach the play dates to all albums, after a play was logged
envRefreshPlays :: AppM ()
envRefreshPlays = rebuild
