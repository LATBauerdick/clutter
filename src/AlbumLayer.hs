{-# LANGUAGE LambdaCase #-}

-- The album layer, read from the collection log (docs/album-layer-plan.md › Spec): which
-- versions make an album, what is recorded against an album, and which version leads.
-- Pure: the lines come in as JSON values (Collection.readAlbumLog reads the file), and
-- scripts/collection_log.py gives the same answers for the scripts.
--
-- In the log an album with one version has no id: its lines name it by that version's key,
-- and its id is computed from that key (idOfKey, computedId). An album with two or more has
-- its C id in the log. Lines that speak about an album name it
-- by its C id or by any version key; every name is resolved through the membership as
-- the whole log leaves it, not as it was when the line was written.
--
--   {"op":"format","format":2}                      link/unlink lines are no longer read
--   {"op":"version","album":"C…","key":"D123"}      key is a version of that album
--   {"op":"split","key":"D123"}                     key is its own album again
--   {"op":"merge","from":"C…","into":"C…"}          album from is now into
--   {"op":"lead","album":…,"key":"D123"}            that version leads; no key: the rule
--   {"op":"alias","from":"D9340172","to":"T1847"}   from is read as to (a stand-in gone)
--   {"op":"keep","key":…,"value":"yes|no|unset"}    keep mark of the album
--   {"op":"tag","album":…,"tag":"my.piano","value":true}
--   {"op":"rate","album":…,"stars":4}               0 takes the rating off
--   {"op":"moved","from":"J…","to":"J…"}            a file album's new Jellyfin id
--   {"op":"ref","album":…,"discogs":"release/123"}  a Discogs release or master that
--                                                   describes the album (not owned); "value":false takes it off
--   {"op":"notsame","version":"J…","key":"C…"}  two albums that are not the same one (nor
--                                                   the other way round); "undo":true takes it back
--
-- Last line wins for version/split (per key), keep, rate and lead (per album, after
-- resolving); tags are folded in order. Moves, aliases and merges are chains, followed to
-- the end; a loop stops where it closes. References are folded in order, after those an
-- alias from a Discogs release gives (a stand-in describes what it stood for). For moves a line to an id takes off a line from
-- it (foldChain); for merges and aliases only the exact reverse line (b → a after a → b)
-- takes the earlier one off, so merge b → c then a → b ends with a in c (foldLinks).
-- Where a version key is meant (version, split, the key of lead, both ends of alias) a C
-- id is not read.
module AlbumLayer (
  AlbumLog (..),
  Event (..),
  logEvent,
  foldLog,
  canonical,
  albumOfKey,
  resolveName,
  idOfKey,
  idOfName,
  computedId,
  formerIds,
  versionsOf,
  albumsWithIds,
  keepOf,
  tagsOf,
  ratingOf,
  refsOf,
  DRef (..),
  refText,
  parseRef,
  leadOf,
  leadAmong,
  kindRank,
  playVersion,
  foldChain,
  followChain,
) where

import Data.Aeson (Value (Bool), withObject, (.:), (.:!), (.:?))
import Data.Aeson.Types (Parser)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Relude
import Types (AlbumKey (..), keyText, parseKey)

data Event
  = Format
  | Version Text AlbumKey -- C id (without the C), key
  | Split AlbumKey
  | Merge Text Text -- from, into (C ids without the C)
  | Lead AlbumKey (Maybe AlbumKey) -- album name, version
  | Alias AlbumKey AlbumKey -- from, to
  | KeepMark AlbumKey (Maybe Bool)
  | Tag AlbumKey Text Bool
  | Rate AlbumKey Int
  | Moved Text Text -- Jellyfin ids, lower case
  | Ref AlbumKey DRef Bool
  | NotSame AlbumKey AlbumKey Bool -- two albums' names; False: taken back
  deriving (Eq, Show)

-- a Discogs entry that describes an album without being owned (docs/album-layer-plan.md ›
-- Discogs references): masters order before releases
data DRef = DMaster Int | DRelease Int
  deriving (Eq, Ord, Show)

refText :: DRef -> Text
refText = \case DMaster n -> "master/" <> show n; DRelease n -> "release/" <> show n

-- "release/123" or "master/456" (as the log writes it)
parseRef :: Text -> Maybe DRef
parseRef t = case T.splitOn "/" (T.strip t) of
  [k, n] | not (T.null n), T.all isDigit n, Just i <- readMaybe (toString n), i > 0 -> case k of
    "release" -> Just (DRelease i)
    "master" -> Just (DMaster i)
    _ -> Nothing
  _ -> Nothing

-- Nothing for a line this reader leaves to others (link, unlink, skip, …)
logEvent :: Value -> Parser (Maybe Event)
logEvent = withObject "collection event" $ \o -> do
  op <- o .: "op"
  let key f = o .: f >>= \t -> maybe (fail ("not an album key: " <> toString t)) pure (parseKey t)
      cid f = key f >>= \case C c -> pure c; _ -> fail "not an album id (C…)"
      -- a version key: an album id where a version is meant would make an album a version
      vkey f = key f >>= \case C _ -> fail "an album id where a version key is meant"; k -> pure k
  case op :: Text of
    "format" -> pure (Just Format)
    "version" -> Just <$> (Version <$> cid "album" <*> vkey "key")
    "split" -> Just . Split <$> vkey "key"
    "merge" -> Just <$> (Merge <$> cid "from" <*> cid "into")
    "lead" -> do
      a <- key "album"
      mk <- o .:? "key"
      v <- traverse (\t -> case parseKey t of Just (C _) -> fail "an album id where a version key is meant"; Just k -> pure k; Nothing -> fail "not a version key") mk
      pure (Just (Lead a v))
    "alias" -> Just <$> (Alias <$> vkey "from" <*> vkey "to")
    "keep" -> do
      k <- key "key"
      v <- o .: "value"
      case v :: Text of
        "yes" -> pure (Just (KeepMark k (Just True)))
        "no" -> pure (Just (KeepMark k (Just False)))
        "unset" -> pure (Just (KeepMark k Nothing))
        _ -> fail "not a keep mark"
    "tag" -> do
      a <- key "album"
      t <- o .: "tag"
      v <- o .: "value"
      pure (Just (Tag a (T.toLower t) v))
    "rate" -> do
      a <- key "album"
      s <- o .: "stars"
      if s < 0 || s > 5 then fail "stars out of 0–5" else pure (Just (Rate a s))
    "moved" ->
      key "from" >>= \f ->
        key "to" >>= \t -> case (f, t) of
          (J a, J b) -> pure (Just (Moved a b))
          _ -> fail "not a move of a file album"
    "ref" -> do
      a <- key "album"
      d <- o .: "discogs" >>= maybe (fail "not a Discogs reference (release/… or master/…)") pure . parseRef
      -- absent: true; present, it must be a Bool (null is not read, as in collection_log)
      v <- o .:! "value" >>= \case
        Nothing -> pure True
        Just (Bool b) -> pure b
        Just _ -> fail "value: true or false"
      pure (Just (Ref a d v))
    "notsame" -> do
      a <- key "version"
      b <- key "key"
      undo <- o .:? "undo" >>= \case
        Nothing -> pure False
        Just (Bool u) -> pure u
        Just _ -> fail "undo: true or false"
      pure (Just (NotSame a b (not undo)))
    _ -> pure Nothing

-- the moves as the lines leave them: a line to an id takes off a line from it (a folder
-- moved back, or moved on), so that following ends
foldChain :: Ord a => [(a, a)] -> Map a a
foldChain = foldl' (\m (a, b) -> M.insert a b (M.delete b m)) M.empty

-- merges and aliases as the lines leave them: a later line from an id replaces the earlier
-- one; only the exact reverse (b → a after a → b) takes the earlier one off. A chain
-- a → b → c stays (merge b into c, then a into b: all of a's versions end in c);
-- followChain ends any cycle.
foldLinks :: Ord a => [(a, a)] -> Map a a
foldLinks = foldl' (\m (a, b) -> M.insert a b (if M.lookup b m == Just a then M.delete b m else m)) M.empty

-- followed to the end; a loop stops where it closes
followChain :: Ord a => Map a a -> a -> a
followChain m = go S.empty
 where
  go seen x = case M.lookup x m of
    Just y | y /= x, not (S.member y seen) -> go (S.insert x seen) y
    _ -> x

data AlbumLog = AlbumLog
  { alFormat :: Bool -- a format line: the log is in the album format
  , alMoves :: Map Text Text
  , alAliases :: Map AlbumKey AlbumKey -- from (moves applied) -> to
  , alMerges :: Map Text Text -- C id -> the one it was merged into
  , alMember :: Map AlbumKey (Text, Int) -- canonical version key -> its album's C id (as written) and the line that made it a member
  , alAlbums :: Map AlbumKey [(AlbumKey, Int)] -- every album with an id -> its versions in the order they joined (computed once)
  , alKeep :: Map AlbumKey Bool -- by album
  , alTags :: Map AlbumKey (Set Text) -- by album
  , alRate :: Map AlbumKey Int -- by album
  , alLead :: Map AlbumKey AlbumKey -- by album: the version a lead line names
  , alRated :: Bool -- a rate line in the log: ratings are clutter's (seeded from Discogs), not Discogs's
  , alRefs :: Map AlbumKey (Set DRef) -- by album: the Discogs entries that describe it
  , alNotSame :: Map AlbumKey [AlbumKey] -- by album: the albums LATB said it is not the same as (both ways), in the order he did
  , alUsed :: Set Text -- every C id a version or merge line names
  , alFirst :: Map Text Text -- a moved folder's Jellyfin id -> its first one, in the order of the log
  , alApart :: Set AlbumKey -- the keys last taken off an album (a split line)
  , alLinked :: Set AlbumKey -- the keys a version line ever named
  , alTagsOff :: Map AlbumKey (Set Text) -- by album: the tags last taken off by hand (a computed tag stays off, Collection.attachClassical)
  }

-- the key a version is known by now: moves and aliases followed (a loop stops)
canonical :: AlbumLog -> AlbumKey -> AlbumKey
canonical al = go S.empty
 where
  go seen k =
    let k1 = case k of J j -> J (followChain (alMoves al) j); _ -> k
     in if S.member k1 seen
          then k1
          else case M.lookup k1 (alAliases al) of
            Just k2 | k2 /= k1 -> go (S.insert k1 seen) k2
            _ -> k1

-- the album a version key belongs to: its C id, or the key itself if it stands alone
albumOfKey :: AlbumLog -> AlbumKey -> AlbumKey
albumOfKey al k =
  let k' = canonical al k
   in maybe k' (\(c, _) -> C (followChain (alMerges al) c)) (M.lookup k' (alMember al))

-- An album's id (docs/slice-13-plan.md › 1): the one in the log, else computed from the key
-- of its one version, so that every album has one without a line for it. An id the log uses
-- already is another album's (its first version was taken off it): then the next is taken.
-- The log only grows, so the answer stays the same. A moved folder's id is computed from its
-- first Jellyfin id, as long as that id is read as this one.
idOfKey :: AlbumLog -> AlbumKey -> AlbumKey
idOfKey al = idOfName al . albumOfKey al

-- the same for an album as the log names it (albumOfKey, resolveName)
idOfName :: AlbumLog -> AlbumKey -> AlbumKey
idOfName al = \case
  c@(C _) -> c
  k ->
    let first' = case k of
          J j | Just f <- M.lookup j (alFirst al), canonical al (J f) == k -> J f
          _ -> k
     in C (fromMaybe "" (find (`S.notMember` alUsed al) (map (computedId first') [0 ..])))

-- the n-th id computed from a version's key: 8 characters, so none of the 6-character ids.
-- FNV-1a over the key (n > 0: "<key>#<n>") and the splitmix64 finalizer; the same in
-- scripts/collection_log.py. Never to be changed: ids are not written down.
computedId :: AlbumKey -> Int -> Text
computedId k n = toText [T.index alphabet (fromIntegral ((h `shiftR` (5 * i)) .&. 31)) | i <- [0 .. 7]]
 where
  alphabet = "0123456789abcdefghjkmnpqrstvwxyz" :: Text
  fnv = BS.foldl' (\x b -> (x `xor` fromIntegral b) * 0x100000001b3) 0xcbf29ce484222325 (encodeUtf8 (keyText k <> (if n == 0 then "" else "#" <> show n))) :: Word64
  mix s m x = (x `xor` (x `shiftR` s)) * m
  h = (\x -> x `xor` (x `shiftR` 31)) . mix 27 0x94d049bb133111eb . mix 30 0xbf58476d1ce4e5b9 $ fnv

-- the ids that were computed from these keys, or from a key the log names, or were merged
-- into another album, and that name no album now -> the album each leads to
formerIds :: AlbumLog -> [AlbumKey] -> Map AlbumKey AlbumKey
formerIds al held =
  M.fromList $
    [(C c, i) | k <- ordNub (held <> logged), let i = idOfKey al k, c <- mine k, C c /= i]
      <> [(C c, C (followChain (alMerges al) c)) | c <- M.keys (alMerges al)]
 where
  logged = M.keys (alMember al) <> M.keys (alAliases al) <> map J (M.keys (alMoves al) <> M.keys (alFirst al))
  -- (an id the log uses is the log's to explain, not this key's)
  mine k = take 1 (filter (`S.notMember` alUsed al) (map (computedId k) [0 ..]))

-- the album a line names, by C id or by version key
resolveName :: AlbumLog -> AlbumKey -> AlbumKey
resolveName al = \case
  C c -> C (followChain (alMerges al) c)
  k -> albumOfKey al k

-- every album with an id -> its versions with the line that made each a member, in that order
albumsWithIds :: AlbumLog -> Map AlbumKey [(AlbumKey, Int)]
albumsWithIds = alAlbums

-- an album's versions in the order they joined; an album without an id is its one key
versionsOf :: AlbumLog -> AlbumKey -> [AlbumKey]
versionsOf al name = case resolveName al name of
  a@(C _) -> map fst (M.findWithDefault [] a (alAlbums al))
  k -> [k]

keepOf :: AlbumLog -> AlbumKey -> Maybe Bool
keepOf al n = M.lookup (resolveName al n) (alKeep al)

tagsOf :: AlbumLog -> AlbumKey -> Set Text
tagsOf al n = M.findWithDefault S.empty (resolveName al n) (alTags al)

ratingOf :: AlbumLog -> AlbumKey -> Maybe Int
ratingOf al n = M.lookup (resolveName al n) (alRate al)

-- the Discogs references of an album, masters first, then releases, each by id
refsOf :: AlbumLog -> AlbumKey -> [DRef]
refsOf al n = S.toList (M.findWithDefault S.empty (resolveName al n) (alRefs al))

-- the lead rule: a record, then Tidal, files, Apple Music, Qobuz
kindRank :: AlbumKey -> Int
kindRank = \case D _ -> 0; T _ -> 1; J _ -> 2; A _ -> 3; Q _ -> 4; C _ -> 5

-- The version that leads an album: the one a lead line names if it is still a version;
-- else by kindRank, records by the date they were added to the collection (the earliest;
-- no date last), the others by when they became a version.
leadOf :: Ord d => (AlbumKey -> Maybe d) -> AlbumLog -> AlbumKey -> Maybe AlbumKey
leadOf = leadAmong (const True) (const False)

-- the same among the versions clutter holds: a Tidal album that is no favourite, a Qobuz
-- album, a file album gone from the server cannot lead a row (the server's choice). One
-- that is gone from Tidal leads by the rule only when there is nothing else (LATB 12-24).
leadAmong :: Ord d => (AlbumKey -> Bool) -> (AlbumKey -> Bool) -> (AlbumKey -> Maybe d) -> AlbumLog -> AlbumKey -> Maybe AlbumKey
leadAmong holds gone added al name =
  let a = resolveName al name
      vs = filter (holds . fst) $ case a of
        C _ -> M.findWithDefault [] a (alAlbums al)
        k -> [(k, 0)]
      named = M.lookup a (alLead al) >>= \k -> find ((== k) . fst) vs
      order (k, n) = (gone k, kindRank k, if kindRank k == 0 then maybe (1 :: Int, Nothing) (\d -> (0, Just d)) (added k) else (0, Nothing), n)
   in fst <$> (named <|> viaNonEmpty head (sortOn order vs))

-- A play's version: the first of its keys (the one its src names, then the others in the
-- order discogs, tidal, apple, jellyfin) that clutter holds, read through moves and aliases.
playVersion :: (AlbumKey -> Bool) -> AlbumLog -> [AlbumKey] -> Maybe AlbumKey
playVersion holds al = find holds . map (canonical al)

-- the album layer as the whole log leaves it; the events in the order of the log
foldLog :: [Event] -> AlbumLog
foldLog es =
  let moves = foldChain [(a, b) | Moved a b <- es]
      mv = \case J j -> J (followChain moves j); k -> k
      aliases = foldLinks [(mv a, mv b) | Alias a b <- es]
      merges = foldLinks [(a, b) | Merge a b <- es]
      base = AlbumLog True moves aliases merges M.empty M.empty M.empty M.empty M.empty M.empty False M.empty M.empty used firsts S.empty S.empty M.empty
      used = S.fromList (concat [case e of Version c _ -> [c]; Merge a b -> [a, b]; _ -> [] | e <- es])
      -- a -> b: b's first id is a's, unless b had one or is that first id (moved back)
      firsts = foldl' (\m (a, b) -> let f = M.findWithDefault a a m in if f == b || M.member b m then m else M.insert b f m) M.empty [(a, b) | Moved a b <- es]
      apart = foldl' (\s e -> case e of Version _ k -> S.delete (canonical base k) s; Split k -> S.insert (canonical base k) s; _ -> s) S.empty es
      member =
        foldl'
          ( \m (n, e) -> case e of
              Version c k -> M.insert (canonical base k) (c, n) m
              Split k -> M.delete (canonical base k) m
              _ -> m
          )
          M.empty
          (zip [0 ..] es)
      table =
        M.map (sortOn snd) $
          M.fromListWith (<>) [(C (followChain merges c), [(k, n)]) | (k, (c, n)) <- M.toList member]
      al0 = base{alFormat = Format `elem` es, alMember = member, alAlbums = table, alApart = apart, alLinked = S.fromList [canonical base k | Version _ k <- es], alRated = any (\case Rate _ _ -> True; _ -> False) es}
      r = resolveName al0
      -- a stand-in release describes the album it is read as
      standIns = M.fromListWith (<>) [(albumOfKey al0 d, S.singleton (DRelease n)) | d@(D n) <- M.keys aliases]
      setApart v a b = M.filter (not . null) . M.alter (\cs -> Just (filter (/= b) (fromMaybe [] cs) <> [b | v])) a
      setRef v d = Just . (if v then S.insert d else S.delete d) . fromMaybe S.empty
      setTag v n t = M.filter (not . S.null) . M.alter (Just . (if v then S.insert t else S.delete t) . fromMaybe S.empty) (r n)
      step al = \case
        KeepMark n v -> al{alKeep = M.alter (const v) (r n) (alKeep al)}
        Tag n t v -> al{alTags = setTag v n t (alTags al), alTagsOff = setTag (not v) n t (alTagsOff al)}
        Rate n s -> al{alRate = M.alter (const (if s == 0 then Nothing else Just s)) (r n) (alRate al)}
        Lead n mk -> al{alLead = M.alter (const (canonical al0 <$> mk)) (r n) (alLead al)}
        Ref n d v -> al{alRefs = M.filter (not . S.null) (M.alter (setRef v d) (r n) (alRefs al))}
        -- of two albums, so on both; two that are one album by now have nothing to say
        NotSame a b v | r a /= r b -> al{alNotSame = setApart v (r a) (r b) (setApart v (r b) (r a) (alNotSame al))}
        _ -> al
   in foldl' step al0{alRefs = standIns} es
