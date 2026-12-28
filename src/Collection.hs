{-# LANGUAGE LambdaCase #-}

-- What is in the collection, and which versions make an album (docs/jellyfin-plan.md ›
-- Membership; docs/album-layer-plan.md).
--
-- clutter's own log, ~/Sync/clutter/collection.jsonl (CLUTTER_COLLECTION overrides): one
-- line per change, appended, never rewritten. Since the album layer (slice 2) the server
-- reads it through AlbumLayer: which versions make an album (version, split, merge, alias),
-- the keep mark of an album, moves of file albums. The lines, in short:
--
--   {"op":"format","format":2}                      the log is in the album format
--   {"op":"version","album":"C…","key":"D123"}      key is a version of that album
--   {"op":"split","key":"D123"}                     key is its own album again
--   {"op":"merge","from":"C…","into":"C…"}          album from is now into
--   {"op":"alias","from":"D9340172","to":"T1847"}   a stand-in release, read as the stream
--   {"op":"keep","key":…,"value":"yes|no|unset"}    keep mark of the album (C id or a key)
--   {"op":"moved","from":"J…","to":"J…"}            a file album's folder moved
--
-- The old link and unlink lines are not read once the log has its format line (written
-- by scripts/album-layer-migrate.py --write); a log without one has no albums of two
-- versions for this server, which says so at start.
--
-- A file album that the review of the inventory's unsure matches passed over (none of the
-- albums offered is it) gets a "skip" line, so that it is not offered again:
--
--   {"ts":"…","op":"skip","version":"J32aa…","artist":"…","title":"…"}
--
-- One suggestion under an album page's "Same album as…" that is not the same album (× on
-- the page): that album is not suggested for this one again, nor this one for that. "undo" (↺) brings it back;
-- the last line for the two albums counts.
--
--   {"ts":"…","op":"notsame","version":"J097b…","key":"D1234","artist":"…","title":"…"}
--   {"ts":"…","op":"notsame","version":"J097b…","key":"D1234","undo":true}
--
-- Each side names an album as the other marks do (Layer.lyMark): by its one version's key, or
-- its id. What the line says is of the two albums, both ways (slice 13d), whichever version
-- leads. (Lines from before 13d name the version that led then.)
--
-- Jellyfin gives a folder that was moved or renamed a new id. When a full update from the
-- server (scripts/update-jellyfin-albums.py) finds that a file album clutter refers to has
-- gone and one new album is the same one, it notes the move:
--
--   {"ts":"…","op":"moved","from":"J32aa…","to":"J7f01…","via":"update-jellyfin-albums",
--    "artist":"…","title":"…","from_path":"…","to_path":"…"}
--
-- Every file album id in the log, and in the play log, is read through these lines.
--
-- The rule, on the album: in the collection if it is marked yes; or it is not marked and
-- has a record (a Discogs release) or has been played; out if
-- marked no; inbox otherwise. Tags collection.in / collection.inbox / collection.out and
-- keep.yes / keep.no, on every version of the album.
module Collection (
  Moves,
  followMove,
  sameKind,
  parseStreamRef,
  collectionFile,
  readAlbumLog,
  buildLayer,
  appleOnly,
  settleLookups,
  attachAlbums,
  attachAppleGone,
  attachAlbumPlays,
  spreadAlbumTags,
  attachCurated,
  attachClassical,
  attachFrom,
  Curated (..),
  ClassicalRule (..),
  readClassicalRule,
  ratedTags,
  readCurated,
  appendTag,
  appendRate,
  appendPlace,
  appendRef,
  parseDiscogsRef,
  attachCollection,
  shelfIndexTags,
  appendMark,
  appendVersion,
  appendSplit,
  appendLead,
  appendMerge,
  appendSkip,
  appendNotSame,
  reviewedFiles,
  readMoves,
) where

import qualified AlbumLayer as AL
import Data.Aeson (Value, eitherDecodeStrict, encode, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Pair, Parser, parseEither, parseMaybe)
import HandList (handList)
import Jellyfin (apartStores, classicalStores)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Time (ZonedTime, defaultTimeLocale, formatTime)
import Listened (playedTags)
import Relude
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, (</>))
import System.IO (SeekMode (..), hFileSize, hPutStrLn, hSeek)
import Types (Album (..), AlbumKey (..), Layer (..), PlayEvent (..), allVersionsOf, nameOf, parseKey, rowOf)

collectionFile :: IO FilePath
collectionFile =
  lookupEnv "CLUTTER_COLLECTION" >>= \case
    Just f | not (null f) -> pure f
    _ -> do
      home <- fromMaybe "." <$> lookupEnv "HOME"
      pure $ home </> "Sync" </> "clutter" </> "collection.jsonl"

-- a file album's old Jellyfin id -> the id its folder has since it moved
type Moves = Map Text Text

-- the id a file album has now: the moves followed to the end (a loop stops where it closes)
followMove :: Moves -> Text -> Text
followMove = AL.followChain

-- both Tidal albums, both Apple albums, or both Qobuz albums
sameKind :: AlbumKey -> AlbumKey -> Bool
sameKind (T _) (T _) = True
sameKind (A _) (A _) = True
sameKind (Q _) (Q _) = True
sameKind _ _ = False

-- What LATB pastes to name a stream album: "T5201052", "A399275146", or a share link --
-- https://tidal.com/album/5201052?u, https://listen.tidal.com/album/5201052,
-- tidal://album/5201052, https://music.apple.com/us/album/before-the-flood/399275146?i=…
parseStreamRef :: Text -> Maybe AlbumKey
parseStreamRef raw
  | Just k@(T _) <- parseKey t = Just k
  | Just k@(A _) <- parseKey t = Just k
  | Just k@(Q _) <- parseKey t = Just k
  | "qobuz.com" `T.isInfixOf` low = viaNonEmpty last (filter (not . T.null) (T.splitOn "/" path)) >>= parseKey . ("Q" <>)
  -- by the host: an Apple Music link can have "tidal" in the album's name
  | "tidal.com" `T.isInfixOf` low || "tidal://" `T.isPrefixOf` low = T <$> (after "album/" >>= number)
  | "music.apple.com" `T.isInfixOf` low || "music://" `T.isPrefixOf` low || "itunes.apple.com" `T.isInfixOf` low =
      A <$> (viaNonEmpty last (filter isId (T.splitOn "/" path)) >>= number . T.dropWhile (not . isDigit))
  | otherwise = Nothing
 where
  t = T.strip raw
  low = T.toLower t
  path = T.takeWhile (\c -> c /= '?' && c /= '#') t
  after marker = case T.breakOnEnd marker path of
    (pre, rest) | not (T.null pre) -> Just rest
    _ -> Nothing
  isDigit c = c >= '0' && c <= '9'
  number x = let ds = T.takeWhile isDigit x in if T.null ds then Nothing else readMaybe (toString ds)
  -- an Apple album id is the last path piece: digits, or "id" + digits
  isId p = let q = fromMaybe p (T.stripPrefix "id" p) in not (T.null q) && T.all isDigit q

-- a move line, for the readers here that only need the moves
movedLine :: Value -> Parser (Maybe (Text, Text))
movedLine = withObject "collection event" $ \o -> do
  op <- o .: "op"
  if op /= ("moved" :: Text)
    then pure Nothing
    else do
      f <- o .: "from"
      t <- o .: "to"
      case (parseKey f, parseKey t) of
        (Just (J a), Just (J b)) -> pure (Just (a, b))
        _ -> fail "not a move of a file album"

movesOf :: [Value] -> Moves
movesOf vs = AL.foldChain [m | v <- vs, Right (Just m) <- [parseEither movedLine v]]

-- the album layer as the log leaves it (AlbumLayer): versions, merges, aliases, keep
-- marks, tags, ratings, lead lines, moves. A line this reader knows but cannot read is
-- skipped with a warning; lines it does not know (skip, …) are left to the others.
readAlbumLog :: FilePath -> IO AL.AlbumLog
readAlbumLog fn = do
  exists <- doesFileExist fn
  ls <- if exists then BS8.lines <$> readFileBS fn else pure []
  es <- fmap catMaybes . forM (zip [1 :: Int ..] ls) $ \(n, l) ->
    if BS8.all (`elem` [' ', '\t', '\r']) l
      then pure Nothing
      else case eitherDecodeStrict l >>= parseEither AL.logEvent of
        Right e -> pure e
        Left err -> do
          hPutStrLn stderr $ "WARNING: album layer skips " <> fn <> ":" <> show n <> ": " <> err
          pure Nothing
  pure (AL.foldLog es)

--
-- The album layer on the albums clutter holds (docs/album-layer-plan.md › Spec)
--

-- Which album each key clutter holds belongs to, by its id, and the key of that album's row: its
-- lead version among the versions held (AlbumLayer.leadAmong; records by the date they
-- were added). Besides:
--  - a key the log reads as another (a stand-in release with an alias, an old file album
--    id) is no version: its row is that other key's album's;
--  - an Apple Music album that a Tidal album names through the store lookup, and that is
--    no version of an album, has the Tidal album's row (an "also on Apple Music" fact of
--    that stream, docs/album-layer-plan.md › Migration, 6);
--  - a play counts for the album of the first of its keys clutter holds (the one its src
--    names, then discogs, tidal, apple, jellyfin), read through moves and aliases.
--  - a Tidal or Apple Music edition removed from clutter (dropped: the store's mark) and not held is no
--    version here; the log still has it, so its plays stay with the album (lyPlay).
--  - a removed Tidal edition still names the Apple Music album its barcode had found (former),
--    where its album has no other: "Replace" had taken the Apple Music version along
--    (LATB 2026-12-26).
buildLayer :: S.Set AlbumKey -> Map AlbumKey AlbumKey -> AL.AlbumLog -> Map AlbumKey Album -> Layer
buildLayer dropped former al am =
  Layer
    { lyFormat = AL.alFormat al
    , lyName = names
    , lyRow = rows
    , lyVersions = versions
    , lyApple = apple
    , lyKeep = byId (AL.alKeep al)
    , lyRated = AL.alRated al
    , lyRefs = map AL.refText . AL.refsOf al . untwin
    , lyRefIndex = M.fromListWith (flip (<>)) [(AL.refText d, [AL.idOfName al n]) | (n, ds) <- M.toList (AL.alRefs al), d <- S.toList ds]
    , lyNotSame = M.map (map (AL.idOfName al)) (byId (AL.alNotSame al))
    , lyLeadSet = S.fromList [n | (n, k) <- M.toList (byId (AL.alLead al)), k `elem` M.findWithDefault [] n heldOrdered]
    , lyStandIns = M.fromListWith (flip (<>)) [(n, [k]) | (k, n) <- M.toList aliased]
    , lyIds = S.fromList (M.keys (AL.albumsWithIds al)) <> S.fromList (map C (M.keys (AL.alMerges al) <> M.elems (AL.alMerges al)))
    , lyFormer = M.filterWithKey (\c _ -> M.notMember c versions) (AL.formerIds al (M.keys am))
    , lyIdOf = AL.idOfKey al
    , lyCanon = canon . untwin
    , lyMark = (\k -> case AL.versionsOf al k of [v] -> v; _ -> AL.albumOfKey al k) . untwin
    , -- a play counts if clutter holds its version, or its version is one of an album
      -- clutter shows (a Tidal album that is no favourite, of a record)
      lyPlay = \e -> (\k -> M.findWithDefault (twinName (AL.idOfKey al k)) k appleOf) <$> AL.playVersion counts al (playKeys e)
    }
 where
  held k = M.member k am
  counts k = held k || M.member (AL.idOfKey al k) heldOf || M.member k appleOf
  -- what the log says by album name, by the album's id
  byId :: Map AlbumKey a -> Map AlbumKey a
  byId = M.mapKeys (AL.idOfName al)
  gone k = case k of T _ -> maybe False (("tidal.gone" `elem`) . albumTags) (M.lookup k am); _ -> False
  canon = AL.canonical al
  own = [k | k <- M.keys am, canon k == k]
  added k = case k of D _ -> mfilter (not . T.null) (albumAdded <$> M.lookup k am); _ -> Nothing
  -- every album with an id -> its versions held, lead first, in the order they joined.
  -- An album none of whose versions clutter holds (a Tidal and an Apple album that are no
  -- favourites) is shown by the stand-in release read as one of them, as before the
  -- migration: that stand-in is its row, though no version.
  heldOwn = M.fromListWith (flip (<>)) [(n, [k]) | (k, n) <- M.toList ownNames]
  -- (a second stand-in of the same album has that first one's row: aliasRows)
  heldOf = M.unionWith (\o _ -> o) heldOwn (M.map (take 1) (M.fromListWith (flip (<>)) [(n, [k]) | (k, n) <- M.toList aliased, not (M.member n heldOwn)]))
  ordered n ks = case AL.leadAmong (`elem` ks) gone added al n of
    Just l -> l : filter (/= l) (inLog n ks)
    Nothing -> inLog n ks
  inLog n ks = let vs = AL.versionsOf al n in filter (`elem` ks) vs <> filter (`notElem` vs) ks
  heldOrdered = M.mapWithKey ordered heldOf
  -- every album: the versions held (lead first), then the others in the log
  -- (and an album of one version clutter does not hold, shown by a stand-in: the stand-in,
  -- then that version)
  versions =
    M.mapWithKey (\n vs -> let hs = M.findWithDefault [] n heldOrdered in hs <> filter (\k -> k `notElem` hs && not (S.member k dropped)) vs) $
      M.fromList [(n, AL.versionsOf al n) | n <- M.keys (AL.albumsWithIds al)]
        <> M.fromList [(n, [canon k]) | (k, n) <- M.toList aliased, not (M.member n heldOwn)]
        <> M.fromList [(n, []) | n <- M.keys heldOwn]
  -- the lookup's Apple Music albums that no line places: not in the log as a version, not
  -- taken off by hand; one that Tidal albums of several albums name is nobody's (a version
  -- belongs to one album: mostly the same album twice in clutter, to be joined; or a wrong
  -- lookup)
  appleOf = one named <> one (M.filterWithKey (\i _ -> M.notMember i named) formerly)
  one = M.mapMaybe (\ns -> case ordNub ns of [n] -> Just n; _ -> Nothing)
  -- (only of an album clutter still shows, and that has no Apple Music album otherwise)
  formerly =
    M.fromListWith (flip (<>)) $
      [ (i, [n])
      | (t, i) <- M.toList former
      , let n = AL.idOfKey al t
      , M.member n heldOf
      , not (S.member n withApple)
      , not (M.member i (AL.alMember al))
      , not (S.member i (AL.alApart al))
      , not (S.member i dropped)
      ]
  withApple = S.fromList (concat (M.elems named) <> [AL.idOfKey al k | k@(A _) <- M.keys (AL.alMember al), not (S.member k dropped)])
  named =
    M.fromListWith (flip (<>)) $
      [ (i, [n])
      | (k@(T _), n) <- M.toList ownNames
      , Just i <- [albumLookup =<< M.lookup k am]
      , not (M.member i (AL.alMember al))
      , not (S.member i (AL.alApart al))
      ]
  apple = M.fromListWith (flip (<>)) [(n, [a]) | (a, n) <- M.toList appleOf, not (S.member a dropped)]
  leadOfName n = M.lookup n heldOrdered >>= viaNonEmpty head
  ownNames = M.fromList [(k, AL.idOfKey al k) | k <- own]
  -- a key read as another: the album of the key it is read as
  aliased = M.fromList [(k, AL.idOfKey al k) | k <- M.keys am, canon k /= k]
  ownRows = M.fromList [(k, l) | (k, n) <- M.toList ownNames, Just l <- [leadOfName n], l /= k]
  aliasRows = M.fromList [(k, l) | (k, n) <- M.toList aliased, Just l <- [leadOfName n], l /= k]
  -- the Apple Music album of a Tidal album (store lookup), where it stands alone: shown as
  -- the Tidal album's row and counted as its album (plays, keep mark, collection), as the
  -- old server hid it behind the Tidal album
  twins =
    [ (i, k)
    | (k@(T _), a) <- M.toList am
    , Just i <- [albumLookup a]
    , held i
    , M.member i appleOf
    ]
  twinOf = M.fromList [(AL.idOfKey al t, M.findWithDefault k k ownNames) | (t, k) <- twins]
  -- the log knows a twin by its Tidal album
  untwin k = M.findWithDefault k k (M.fromList twins)
  twinName n = M.findWithDefault n n twinOf
  appleRows = M.fromList [(t, M.findWithDefault k k ownRows) | (t, k) <- twins]
  names = M.map twinName ownNames <> aliased
  rows = ownRows <> aliasRows <> appleRows

-- The Apple Music albums that are all clutter has of an album (LATB 2026-12-25): versions in the
-- log none of whose album's versions is held (a Tidal edition that is gone, say), and one that
-- was a version in the log and was taken off by hand: an album of its own, its plays with it
-- (one that was only the Tidal store's lookup and taken off was a wrong lookup, no album). They are held like the others then (Env.derive); they have no date added.
appleOnly :: AL.AlbumLog -> Map AlbumKey Album -> Map AlbumKey Album -> Map AlbumKey Album
appleOnly al apple base = M.filterWithKey (\k _ -> alone k) apple
 where
  heldNames = S.fromList [AL.albumOfKey al k | k <- M.keys base]
  alone k
    | M.member k (AL.alMember al) = not (S.member (AL.albumOfKey al k) heldNames)
    | otherwise = S.member k (AL.alApart al) && S.member k (AL.alLinked al)

-- the keys of a play: the one its src names, then the others in the order discogs, tidal,
-- apple, jellyfin
playKeys :: PlayEvent -> [AlbumKey]
playKeys e = ordNub (catMaybes [src, D <$> peDiscogs e, T <$> peTidal e, A <$> peApple e, J . T.toLower <$> peJellyfin e])
 where
  src = case peSrc e of
    "discogs" -> D <$> peDiscogs e
    "tidal" -> T <$> peTidal e
    "apple" -> A <$> peApple e
    "jellyfin" -> J . T.toLower <$> peJellyfin e
    _ -> Nothing

-- tags of an album that are about the album, not about one version: on every version
albumLevel :: Text -> Bool
albumLevel t = any (`T.isPrefixOf` t) ["played.", "collection.", "keep.", "length.", "rated.", "my."]

-- tags a version shows of what else its album is available as (provider.*, storage.*,
-- and Tidal's own: in the collection, gone)
borrowed :: Text -> Bool
borrowed t = any (`T.isPrefixOf` t) ["provider.", "storage.", "tidal.", "apple."]

-- A Tidal album whose Apple Music album from the lookup is no version of its album (the log
-- has it in another album or it was taken off, or several albums name it: Layer.lyApple)
-- does not name it either
settleLookups :: Layer -> Map AlbumKey Album -> Map AlbumKey Album
settleLookups ly = M.mapWithKey $ \k a -> case (k, albumLookup a) of
  (T _, Just i) | i `notElem` allVersionsOf ly k -> a{albumLookup = Nothing, albumTags = filter (/= "provider.applemusic") (albumTags a)}
  _ -> a

-- Put each album's versions on the albums clutter holds. The lead version is the album's
-- row: it gets the union of its versions' own tags (an album with a vinyl and a CD is found under both formats), plus
-- provider.* for the streams clutter does not hold, and the Wikidata store keys of all
-- versions, the lead's first. Every other version keeps its own tags, with the album's
-- provider.*, storage.* and tidal.* tags. Which versions the album has is the layer's to say.
-- Works on the albums as the readers give them (Env.baseR).
attachAlbums :: Layer -> Map AlbumKey Album -> Map AlbumKey Album
attachAlbums ly am = foldl' putAlbum am (M.elems (lyVersions ly))
 where
  putAlbum m vs =
    let hs = filter (`M.member` m) vs
     in case hs of
          [] -> m
          [_] | length vs == 1 -> m -- an album of one version: as it was read
          (l : rest) ->
            let la = m M.! l
                others = [m M.! k | k <- rest]
                unheld = filter (`notElem` hs) vs
                streamTags = ["provider.tidal" | T _ <- unheld] <> ["provider.applemusic" | A _ <- unheld] <> ["provider.qobuz" | Q _ <- unheld]
                streamWiki = ["t:" <> show n | T n <- unheld] <> ["a:" <> show n | A n <- unheld]
                -- album-level tags (rated.*, …) come from one version (spreadAlbumTags), not the union
                rowTags = ordNub (albumTags la <> filter (not . albumLevel) (concatMap albumTags others) <> streamTags)
                lead =
                  la
                    { albumTags = rowTags
                    , albumWikiKeys = ordNub (albumWikiKeys la <> concatMap albumWikiKeys others <> streamWiki)
                    }
                other a = a{albumTags = ordNub (albumTags a <> filter borrowed rowTags)}
             in foldl' (\m' a -> M.insert (albumID a) (other a) m') (M.insert l lead m) others

-- The tag apple.gone (LATB 2026-12-25), like tidal.gone: on every version of an album that has
-- an Apple Music version Apple does not have any more (gone), until it is back or removed.
-- An Apple Music version is mostly no row, so it cannot carry the tag itself.
attachAppleGone :: Layer -> (AlbumKey -> Bool) -> Map AlbumKey Album -> Map AlbumKey Album
attachAppleGone ly gone = M.mapWithKey $ \k a ->
  if or [gone v | v@(A _) <- allVersionsOf ly k] then a{albumTags = albumTags a <> ["apple.gone"]} else a

-- albumListenedDates and the played.* tags, by album: a play counts for the album its
-- version belongs to (Layer.lyPlay), and every version of the album shows the album's
-- plays. played.early: the Discogs field 7 mark of any of its records.
attachAlbumPlays :: Layer -> [PlayEvent] -> Map AlbumKey Album -> Map AlbumKey Album
attachAlbumPlays ly es am = M.mapWithKey attach am
 where
  dates = M.fromListWith (<>) [(n, [peTs e]) | e <- sortOn peTs es, Just n <- [lyPlay ly e]]
  early = M.fromListWith max [(nameOf ly k, albumPlays a) | (k, a) <- M.toList am]
  attach k a =
    let n = nameOf ly k
        ds = M.findWithDefault [] n dates
     in a
          { albumListenedDates = ds
          , albumTags = filter (not . ("played." `T.isPrefixOf`)) (albumTags a) <> playedTags (length ds) (M.findWithDefault 0 n early)
          }

-- The curated tags (my.*) and clutter's own rating, from the collection log, on every
-- version of an album (and on its stand-ins). The rating replaces the rated.* tags from
-- Discogs once the log has a rate line (seeded by scripts/import-discogs-curation.py),
-- and albumRating with it (the list cards' stars); before that the Discogs ones stay
-- (spreadAlbumTags). Run after spreadAlbumTags.
attachCurated :: AL.AlbumLog -> Layer -> Map AlbumKey Album -> Map AlbumKey Album
attachCurated alog ly = M.mapWithKey putCurated
 where
  tagsBy = M.mapKeys (AL.idOfName alog) (AL.alTags alog)
  starsBy = M.mapKeys (AL.idOfName alog) (AL.alRate alog)
  putCurated k a =
    let n = nameOf ly k
        mine = S.toList (M.findWithDefault S.empty n tagsBy)
        stars = M.findWithDefault 0 n starsBy
        rated = if AL.alRated alog then ratedTags stars else []
        keep t = not ("my." `T.isPrefixOf` t) && not (AL.alRated alog && "rated." `T.isPrefixOf` t)
     in a
          { albumTags = filter keep (albumTags a) <> mine <> rated
          , albumRating = if AL.alRated alog then stars else albumRating a
          }

-- Classical music or not (LATB 2026-12-27): the tag my.classical is worked out for every
-- album, so a new one has it at once; only what LATB sets or takes off by hand is in the log.
-- The first that applies:
--  1. my.classical put on or taken off by hand;
--  2. a curated tag that says so ("classical": "no" / "yes" in curated-tags.json);
--  3. files in a store of classical music ("classical": true in storage-map.json);
--  4. the genres its versions have: classical or opera, or only others;
--  5. no genre: a curated tag that hints at it ("classical": "if no genre"), else not.
-- Names and titles are not looked at: a rule on them was wrong for every second file album.
data ClassicalRule = ClassicalRule
  { crYes :: Set Text -- curated tags
  , crNo :: Set Text
  , crHint :: Set Text
  , crStores :: Set Text -- storage.* tags
  , crApart :: Set Text -- storage.* tags of the stores that are kept out of the Inbox
  , crFrom :: [(Text, Set Text)] -- a curated tag -> the tags that give it ("from")
  }

-- by album, from the tags of all its versions, the same on each. Run after attachCurated.
attachClassical :: ClassicalRule -> AL.AlbumLog -> Layer -> Map AlbumKey Album -> Map AlbumKey Album
attachClassical cr alog ly am = M.mapWithKey put am
 where
  tag = "my.classical"
  tagsBy = M.fromListWith S.union [(nameOf ly k, S.fromList (albumTags a)) | (k, a) <- M.toList am]
  offBy = M.mapKeys (AL.idOfName alog) (AL.alTagsOff alog)
  classical = M.mapWithKey isClassical tagsBy
  put k a = a{albumTags = filter (/= tag) (albumTags a) <> [tag | M.findWithDefault False (nameOf ly k) classical]}
  isClassical n ts
    | tag `S.member` ts = True
    | tag `S.member` M.findWithDefault S.empty n offBy = False
    | has (crNo cr) = False
    | has (crYes cr) || has (crStores cr) = True
    | not (S.null genres) = has (S.fromList ["genre.classical", "genre.opera"])
    | otherwise = has (crHint cr)
   where
    has = not . S.null . S.intersection ts
    genres = S.filter ("genre." `T.isPrefixOf`) ts

-- The curated tags that other tags give ("from" in curated-tags.json: my.jazz from genre.jazz
-- and storage.jazz): an album has them if one of its versions has one of those, unless the tag
-- was taken off by hand. Run after attachClassical, which goes by the tags put on by hand.
attachFrom :: ClassicalRule -> AL.AlbumLog -> Layer -> Map AlbumKey Album -> Map AlbumKey Album
attachFrom cr alog ly am = if null (crFrom cr) then am else M.mapWithKey put am
 where
  tagsBy = M.fromListWith S.union [(nameOf ly k, S.fromList (albumTags a)) | (k, a) <- M.toList am]
  offBy = M.mapKeys (AL.idOfName alog) (AL.alTagsOff alog)
  given = M.mapWithKey (\n ts -> [t | (t, src) <- crFrom cr, not (S.null (S.intersection src ts)), t `S.notMember` M.findWithDefault S.empty n offBy]) tagsBy
  put k a = a{albumTags = albumTags a <> filter (`notElem` albumTags a) (M.findWithDefault [] (nameOf ly k) given)}

-- the rule's curated tags and stores, from the two files; nothing there: the genres decide
readClassicalRule :: IO ClassicalRule
readClassicalRule = do
  (_, vs) <- handList <$> curatedFile
  stores <- classicalStores
  apart <- apartStores
  let from = catMaybes $ mapMaybe (parseMaybe (withObject "curated" (\o -> (\t f -> (,) (T.toLower t) . S.fromList . map T.toLower <$> f) <$> o .: "tag" <*> o .:? "from"))) vs
      says :: [(Text, Text)]
      says = catMaybes $ mapMaybe (parseMaybe (withObject "curated" (\o -> (\t c -> (,) (T.toLower t) <$> c) <$> o .: "tag" <*> o .:? "classical"))) vs
      those w = S.fromList [t | (t, c) <- says, c == w]
  pure ClassicalRule{crYes = those "yes", crNo = those "no", crHint = those "if no genre", crStores = S.fromList (map ("storage." <>) stores), crApart = S.fromList (map ("storage." <>) apart), crFrom = from}

-- the rated.* tags of a rating (0: none), as FromDiscogs gives them for a Discogs rating
ratedTags :: Int -> [Text]
ratedTags = \case
  0 -> ["rated.not"]
  1 -> ["rated.", "rated.*", "rated.dislike"]
  2 -> ["rated.", "rated.**", "rated.dislike"]
  3 -> ["rated.", "rated.***"]
  4 -> ["rated.", "rated.****", "rated.like"]
  _ -> ["rated.", "rated.*****", "rated.like"]

-- a curated tag as clutter offers it; "menu": it is in the lists' Music menu, "not": and so
-- is everything without it, under this name ("Non-classical")
data Curated = Curated {cuTag :: Text, cuName :: Text, cuMenu :: Bool, cuNot :: Text}

-- what curated-tags.json holds ("[]" if it is not there)
curatedFile :: IO ByteString
curatedFile = do
  fn <-
    lookupEnv "CLUTTER_CURATED_TAGS" >>= \case
      Just f | not (null f) -> pure f
      _ -> (\h -> h </> "Sync" </> "clutter" </> "curated-tags.json") . fromMaybe "." <$> lookupEnv "HOME"
  ok <- doesFileExist fn
  if ok then readFileBS fn else pure "[]"

-- The curated tags clutter offers (~/Sync/clutter/curated-tags.json, $CLUTTER_CURATED_TAGS:
-- [{"tag":"my.piano","name":"Piano"}, …], in the sidebar's order), then any my.* tag in use
-- that the file does not name (its name: the tag without "my."). One entry a line, with or
-- without commas (HandList); a line that cannot be read is left out, with a warning.
readCurated :: [Text] -> IO [Curated]
readCurated inUse = do
  bs <- curatedFile
  let (bad, vs) = handList bs
      (odd', listed) = partitionEithers (map (parseEither (withObject "curated" (\o -> Curated <$> (T.toLower <$> o .: "tag") <*> o .: "name" <*> o .:? "menu" .!= False <*> o .:? "not" .!= ""))) vs)
  unless (null bad && null odd') $
    hPutStrLn stderr ("WARNING: curated-tags.json, left out: " <> toString (T.intercalate "; " (bad <> map toText odd')))
  let known = S.fromList (map cuTag listed)
      extra = [Curated t (T.drop 3 t) False "" | t <- ordNub (sort inUse), "my." `T.isPrefixOf` t, not (S.member t known)]
  pure (listed <> extra)

-- The album-level tags that come from one version: length.* (the lead's) and rated.* (from
-- Discogs until clutter has its own rating: the first record of the album that is rated,
-- lead first), the same on every version of an album. Run after Details.attachLength.
spreadAlbumTags :: Layer -> Map AlbumKey Album -> Map AlbumKey Album
spreadAlbumTags ly am = foldl' spread am albums
 where
  pre p t = p `T.isPrefixOf` t
  -- every album with an id or a stand-in: its held versions (lead first) and its stand-ins
  albums =
    [ (filter (`M.member` am) vs, M.findWithDefault [] n (lyStandIns ly))
    | n <- ordNub (M.keys (lyVersions ly) <> M.keys (lyStandIns ly))
    , let vs = M.findWithDefault [n] n (lyVersions ly)
    ]
  spread m (hs, sis) = case hs of
    l : _ | length hs + length sis >= 2 ->
      let tagsOf k = maybe [] albumTags (M.lookup k m)
          lengthTags = filter (pre "length.") (tagsOf l)
          -- the first version (lead first), then stand-in, that is rated
          rated = filter (pre "rated.") <$> map tagsOf (hs <> sis)
          ratedFirst = fromMaybe (fromMaybe [] (viaNonEmpty head (filter (not . null) rated))) (find (\ts -> not (null ts) && "rated.not" `notElem` ts) rated)
          setTags a = a{albumTags = filter (\t -> not (pre "length." t || pre "rated." t)) (albumTags a) <> lengthTags <> ratedFirst}
       in foldl' (flip (M.adjust setTags)) m (hs <> sis)
    _ -> m

-- set the collection.* and keep.* tags, by album (Layer.lyKeep, the rule above). Needs the
-- played.* tags (attachAlbumPlays) and the albums as the readers give them. Every Discogs
-- release is a record: the stand-in folders Streaming and Files are gone (2026-11-27), and a
-- release the log reads as another (an alias) has that other's album, not its own.
-- An album that is only in a store with "inbox": false (Manzoni: thousands of recordings of a
-- few works) does not wait in the Inbox (collection.store): a play or Keep takes it into the
-- collection, and it stays in its store's lists either way (LATB 2026-12-27).
attachCollection :: ClassicalRule -> Layer -> Map AlbumKey Album -> Map AlbumKey Album -> Map AlbumKey Album
attachCollection cr ly base am = M.mapWithKey setTags am
 where
  aliased = S.fromList (concat (M.elems (lyStandIns ly)))
  isRecord k = case k of
    D _ -> not (S.member k aliased)
    _ -> False
  withRecord = S.fromList [nameOf ly k | k <- M.keys base, isRecord k]
  -- the albums with a version that is not only in such a store
  elsewhere = S.fromList [nameOf ly k | (k, a) <- M.toList base, not (any (`S.member` crApart cr) (albumTags a))]
  setTags k a =
    let n = nameOf ly k
        tags = filter (\t -> not ("collection." `T.isPrefixOf` t || "keep." `T.isPrefixOf` t)) (albumTags a)
        played = "played.never" `notElem` tags
        new = case M.lookup n (lyKeep ly) of
          Just True -> ["keep.yes", "collection.in"]
          Just False -> ["keep.no", "collection.out"]
          Nothing -> [if S.member n withRecord || played then "collection.in" else if S.member n elsewhere then "collection.inbox" else "collection.store"]
     in a{albumTags = tags <> new}

-- The tags a record matches in a shelf list, where it differ from its album's row: a
-- record that leads an album of several versions matches on its own tags (format,
-- folder, …), the album-level ones, and what else the album is available as (provider.*,
-- storage.*, tidal.*) — not on another record's format. Every other key matches in a
-- shelf list as it does in the others.
shelfIndexTags :: Layer -> Map AlbumKey Album -> Map AlbumKey Album -> Map AlbumKey [Text]
shelfIndexTags ly base am =
  M.fromList
    -- the record's own tags without its album-level ones (its Discogs rated.*, its own
    -- played.*): those are the album's, from a
    [ (l, ordNub (filter (not . albumLevel) (albumTags b) <> filter (\t -> albumLevel t || borrowed t) (albumTags a)))
    | vs <- M.elems (lyVersions ly)
    , l@(D _) : _ : _ <- [filter (`M.member` am) vs]
    , rowOf ly l == l
    , Just b <- [M.lookup l base]
    , Just a <- [M.lookup l am]
    ]

--
-- Writing the log
--

-- append one line; never rewrites what is already there
appendLine :: FilePath -> Value -> IO ()
appendLine fn line = do
  createDirectoryIfMissing True (takeDirectory fn)
  -- a torn last line from a crash must not swallow this event too
  torn <- endsTorn
  withFile fn AppendMode $ \h ->
    BL.hPut h $ (if torn then "\n" else "") <> encode line <> "\n"
 where
  endsTorn = do
    exists <- doesFileExist fn
    if not exists
      then pure False
      else withFile fn ReadMode $ \h -> do
        size <- hFileSize h
        if size == 0
          then pure False
          else do
            hSeek h AbsoluteSeek (size - 1)
            (/= "\n") <$> BS.hGet h 1

stamp :: ZonedTime -> Text
stamp = toText . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Ez"

-- for a human reader of the log; never read back
named :: Album -> [Pair]
named a = ["artist" .= albumArtist a, "title" .= albumTitle a]

-- append one keep mark, against the album (Layer.lyMark: its C id, or its one version's key)
appendMark :: FilePath -> ZonedTime -> AlbumKey -> Album -> Maybe Bool -> IO ()
appendMark fn now n a mark =
  appendLine fn . object $
    [ "ts" .= stamp now
    , "op" .= ("keep" :: Text)
    , "key" .= n
    , "value" .= (case mark of Just True -> "yes"; Just False -> "no"; Nothing -> "unset" :: Text)
    ]
      <> named a

-- a version joins an album with an id
appendVersion :: FilePath -> ZonedTime -> AlbumKey -> AlbumKey -> Album -> IO ()
appendVersion fn now c k a =
  appendLine fn . object $
    ["ts" .= stamp now, "op" .= ("version" :: Text), "album" .= c, "key" .= k, "via" .= ("clutter" :: Text)] <> named a

-- the version that leads an album (named by its C id); Nothing: back to the rule
appendLead :: FilePath -> ZonedTime -> AlbumKey -> Maybe AlbumKey -> Album -> IO ()
appendLead fn now n mk a =
  appendLine fn . object $
    ["ts" .= stamp now, "op" .= ("lead" :: Text), "album" .= n] <> maybe [] (\k -> ["key" .= k]) mk <> ["via" .= ("clutter" :: Text)] <> named a

-- a curated tag on the album, or taken off (value false)
appendTag :: FilePath -> ZonedTime -> AlbumKey -> Text -> Bool -> Album -> IO ()
appendTag fn now n t v a =
  appendLine fn . object $
    ["ts" .= stamp now, "op" .= ("tag" :: Text), "album" .= n, "tag" .= t, "value" .= v, "via" .= ("clutter" :: Text)] <> named a

-- a record, or a part of it ("DVD"), put in a place (Places) at a position; Nothing: in none
appendPlace :: FilePath -> ZonedTime -> AlbumKey -> Text -> Maybe Text -> Text -> Album -> IO ()
appendPlace fn now k part mp pos a =
  appendLine fn . object $
    ["ts" .= stamp now, "op" .= ("place" :: Text), "key" .= k]
      <> ["part" .= part | not (T.null part)]
      <> ["place" .= mp]
      <> ["pos" .= pos | isJust mp, not (T.null pos)]
      <> ["via" .= ("clutter" :: Text)]
      <> named a

-- the album's rating, 1–5; 0 takes it off
appendRate :: FilePath -> ZonedTime -> AlbumKey -> Int -> Album -> IO ()
appendRate fn now n s a =
  appendLine fn . object $
    ["ts" .= stamp now, "op" .= ("rate" :: Text), "album" .= n, "stars" .= s, "via" .= ("clutter" :: Text)] <> named a

-- a Discogs release or master that describes the album (not owned), or taken off
appendRef :: FilePath -> ZonedTime -> AlbumKey -> AL.DRef -> Bool -> Album -> IO ()
appendRef fn now n d v a =
  appendLine fn . object $
    ["ts" .= stamp now, "op" .= ("ref" :: Text), "album" .= n, "discogs" .= AL.refText d]
      <> ["value" .= False | not v]
      <> ["via" .= ("clutter" :: Text)]
      <> named a

-- a Discogs release or master from what the page's box was given: a discogs.com URL
-- ("https://www.discogs.com/release/123-Artist-Title", "/de/master/456", "/sell/release/123"),
-- or "release/123", "master/456", "D123" (a release, as clutter names a record), "r123", "m456",
-- and the code Discogs shows on a release's or master's page, "[r123]" / "[m456]", also as
-- "D[r123]"
parseDiscogsRef :: Text -> Maybe AL.DRef
parseDiscogsRef raw
  | Just d <- AL.parseRef low = Just d
  | Just n <- T.stripPrefix "r" code >>= whole = Just (AL.DRelease n)
  | Just n <- T.stripPrefix "d" code >>= whole = Just (AL.DRelease n)
  | Just n <- T.stripPrefix "m" code >>= whole = Just (AL.DMaster n)
  | "discogs.com" `T.isInfixOf` low = viaNonEmpty head (mapMaybe pair (zip segs (drop 1 segs)))
  | otherwise = Nothing
 where
  t = T.strip raw
  low = T.toLower t
  -- "[r123]", "D[r123]", "d r123" -> "r123"
  bare = T.filter (\c -> c /= '[' && c /= ']' && c /= ' ') low
  code = case T.uncons bare of
    Just ('d', rest) | Just (c, _) <- T.uncons rest, c == 'r' || c == 'm' -> rest
    _ -> bare
  path = T.takeWhile (\c -> c /= '?' && c /= '#') low
  -- (old addresses: /master/view/456)
  segs = filter (\x -> not (T.null x) && x /= "view") (T.splitOn "/" path)
  isDigit c = c >= '0' && c <= '9'
  whole x = if not (T.null x) && T.all isDigit x then mfilter (> 0) (readMaybe (toString x)) else Nothing
  lead x = let ds = T.takeWhile isDigit x in if T.null ds then Nothing else mfilter (> 0) (readMaybe (toString ds))
  pair (k, x) = case k of
    "release" -> AL.DRelease <$> lead x
    "master" -> AL.DMaster <$> lead x
    _ -> Nothing

-- a version is its own album again
appendSplit ::FilePath -> ZonedTime -> AlbumKey -> Album -> IO ()
appendSplit fn now k a =
  appendLine fn . object $
    ["ts" .= stamp now, "op" .= ("split" :: Text), "key" .= k, "via" .= ("clutter" :: Text)] <> named a

-- album from is now album into (both with ids)
appendMerge :: FilePath -> ZonedTime -> AlbumKey -> AlbumKey -> Album -> IO ()
appendMerge fn now from into a =
  appendLine fn . object $
    ["ts" .= stamp now, "op" .= ("merge" :: Text), "from" .= from, "into" .= into, "via" .= ("clutter" :: Text)] <> named a

-- append a skip: the review of the unsure matches found none of the albums offered to be
-- this file album (the album given is the file album itself)
appendSkip :: FilePath -> ZonedTime -> Album -> IO ()
appendSkip fn now a = case albumID a of
  J j -> appendLine fn . object $ ["ts" .= stamp now, "op" .= ("skip" :: Text), "version" .= J j] <> named a
  _ -> pure ()

-- the moves alone, for a reader that has the old ids (the inventory's TSV)
readMoves :: FilePath -> IO Moves
readMoves fn = do
  exists <- doesFileExist fn
  if not exists
    then pure M.empty
    else do
      ls <- BS8.lines <$> readFileBS fn
      pure $ movesOf [v | l <- ls, "\"moved\"" `BS.isInfixOf` l, Right v <- [eitherDecodeStrict l]]

-- append that a suggestion is not the same album as this one (True), or take that back
-- (this, that: the albums as Layer.lyMark names them; cand: that one, for its title)
appendNotSame :: FilePath -> ZonedTime -> AlbumKey -> AlbumKey -> Album -> Bool -> IO ()
appendNotSame fn now this that cand excluded =
  appendLine fn . object $
    [ "ts" .= stamp now
    , "op" .= ("notsame" :: Text)
    , "version" .= this
    , "key" .= that
    ]
      <> (if excluded then named cand else ["undo" .= True])

-- the file albums (Jellyfin ids, as they are now) that the log has decided: a link, unlink
-- or skip line ("version"), or a version or split line ("key") for it — by hand or by the
-- import — not offered for review again
reviewedFiles :: FilePath -> IO (Set Text)
reviewedFiles fn = do
  exists <- doesFileExist fn
  if not exists
    then pure S.empty
    else do
      ls <- BS8.lines <$> readFileBS fn
      let vs = [v | l <- ls, Right v <- [eitherDecodeStrict l]]
          moves = movesOf vs
      pure . S.fromList $
        [ followMove moves (T.toLower j)
        | v <- vs
        , Right (op, ver, key) <- [parseEither opVersion v]
        , Just (J j) <- [parseKey =<< if op `elem` ["link", "unlink", "skip" :: Text] then ver else if op `elem` ["version", "split"] then key else Nothing]
        ]
 where
  opVersion :: Value -> Parser (Text, Maybe Text, Maybe Text)
  opVersion = withObject "collection event" $ \o -> (,,) <$> o .: "op" <*> o .:? "version" <*> o .:? "key"
