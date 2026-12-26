{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- "Find on Apple Music" on the album page (~/aiws/clutter/docs/apple-music-plan.md, step 3):
-- Apple's public search and lookup (no login), asked only on a click. The words and the order
-- are those of "Find on Tidal" (TidalSearch); what differs is Apple's:
--
--  - no barcode in its answers, but the lookup takes one: where the album has no Apple Music
--    version that is still there, the barcodes of its Tidal editions are asked for first;
--  - no album length: one lookup more gives the songs of the first five hits;
--  - it answers with something else rather than with nothing: hits that cannot be the album
--    (TidalSearch.related) are left out;
--  - about 20 questions a minute are allowed: one after the other, the words only until a
--    good hit is there, six questions at most, and no second try after a refusal.
module AppleSearch (
  findOnApple,
  -- pure, for the test
  appleHits,
  songSecs,
) where

import Data.Aeson (Value, eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (parseMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Network.HTTP.Client (Manager)
import Relude
import TidalSearch (Hit (..), Kind (..), Want (..), below, kindOfHit, queries, related, score, uniqHits)
import Tracks (Query, httpGet, plainManager)

-- As TidalSearch.findOnTidal: the words asked for, and the hits best first (with: found by a
-- barcode), or why there are none. Own words are asked as they are and keep Apple's order.
-- everything: also the words where the barcode found it.
findOnApple :: Bool -> Maybe Text -> Want -> IO (Text, Either Text [(Hit, Bool, Kind)])
findOnApple everything mown w = do
  mgr <- plainManager
  let own = mfilter (not . T.null) (T.strip <$> mown)
      qs = maybe (take 3 (queries w)) pure own
      -- (not the single of the same name)
      good h = score w h >= 2.5 && kindOfHit [] h == Plain && related w h && maybe True (\n -> 2 * hiTracks h >= n) (waTracks w)
      askAll acc [] = pure (Right acc)
      askAll acc (q : rest) =
        search mgr q >>= \case
          Right hs
            | any good hs -> pure (Right (acc <> hs))
            | otherwise -> askAll (acc <> hs) rest
          Left e
            | null acc -> pure (Left e)
            | otherwise -> pure (Right acc)
  -- (a barcode that gets no answer is left out: the words are still asked)
  coded <- if isJust own then pure [] else uniqHits . concat <$> mapM (fmap (fromRight []) . byBarcode mgr) (take 2 (waBarcodes w))
  found <-
    if not (null coded) && not everything
      then pure (Right [])
      else askAll [] qs <&> \case
        Left _ | not (null coded) -> Right []
        r -> r
  let isCoded h = hiId h `elem` map hiId coded
      out secs hs =
        let every = map (withSecs secs) (uniqHits (coded <> (if isJust own then hs else filter (related w) hs)))
            words' = filter (not . isCoded) every
            ranked
              | isJust own = words'
              | otherwise = sortOn (\h -> Down (score w h - below w (kindOfHit every h))) words'
         in take 20 [(h, c, kindOfHit every h) | (h, c) <- map (,True) (filter isCoded every) <> map (,False) ranked]
  case found of
    Left e -> pure (first' qs, Left e)
    Right hs -> do
      secs <- lengths mgr [hiId h | (h, _, _) <- take 5 (out M.empty hs)]
      pure (first' qs, Right (out secs hs))
 where
  first' = fromMaybe "" . viaNonEmpty head
  withSecs m h = maybe h (\(n, s) -> h{hiTracks = n, hiSecs = s}) (M.lookup (hiId h) m)

-- asking ----------------------------------------------------------------------------------

askApple :: Manager -> String -> Query -> IO (Either Text Value)
askApple mgr what q =
  httpGet mgr "Apple Music" ("https://itunes.apple.com/" <> what) (q <> [("country", Just "US")]) [] <&> \case
    Right (200, b) -> maybeToRight "Apple Music: unexpected response" (rightToMaybe (eitherDecode b))
    Right (st, _)
      | st == 403 || st == 429 -> Left "Apple Music: asked too often, try again in a few minutes"
      | otherwise -> Left ("Apple Music: HTTP " <> show st)
    Left e -> Left e

search :: Manager -> Text -> IO (Either Text [Hit])
search mgr q = fmap appleHits <$> askApple mgr "search" [("term", Just (encodeUtf8 q)), ("media", Just "music"), ("entity", Just "album"), ("limit", Just "50")]

byBarcode :: Manager -> Text -> IO (Either Text [Hit])
byBarcode mgr code = fmap appleHits <$> askApple mgr "lookup" [("upc", Just (encodeUtf8 code)), ("entity", Just "album")]

-- Not known (no answer): the hits show no length
lengths :: Manager -> [Int] -> IO (Map Int (Int, Int))
lengths _ [] = pure M.empty
lengths mgr is = either (const M.empty) songSecs <$> askApple mgr "lookup" [("id", Just (encodeUtf8 (T.intercalate "," (map show is)))), ("entity", Just "song"), ("limit", Just "200")]

-- reading its answers ---------------------------------------------------------------------

results :: Value -> [Value]
results = fromMaybe [] . parseMaybe (withObject "answer" (.: "results"))

appleHits :: Value -> [Hit]
appleHits = mapMaybe (parseMaybe hit) . results
 where
  hit = withObject "apple album" $ \o -> do
    ty <- o .:? "wrapperType" .!= ""
    guard (ty == ("collection" :: Text))
    explicit <- o .:? "collectionExplicitness" .!= ("" :: Text)
    artist <- o .:? "artistName" .!= ""
    released <- o .:? "releaseDate" .!= ""
    art <- o .:? "artworkUrl100"
    i <- o .: "collectionId"
    title <- o .: "collectionName"
    tracks <- o .:? "trackCount" .!= 0
    pure
      Hit
        { hiId = i
        , hiTitle = title
        , hiArtists = [artist]
        , hiReleased = T.take 10 released
        , hiTracks = tracks
        , hiSecs = 0
        , hiQuality = Nothing
        , hiCover = T.replace "/100x100bb." "/320x320bb." <$> art
        , hiExplicit = explicit == "explicit"
        , hiCleaned = explicit == "cleaned"
        , hiUpc = ""
        , hiStreams = True
        }

-- tracks and length of each album all of whose songs are in the answer (at most 200 of an
-- album are given). By the songs' own word on their disc: the album's track count also has
-- its booklet or a film in it.
songSecs :: Value -> Map Int (Int, Int)
songSecs v = M.mapMaybe whole (M.fromListWith (<>) (mapMaybe (parseMaybe song) (results v)))
 where
  whole ss =
    let discs = M.fromListWith (<>) [(d, [n]) | (_, d, n, _) <- ss]
        total = viaNonEmpty head [c | (c, _, _, _) <- ss]
        full ns = all (== length ns) ns
     in if Just (M.size discs) == total && all full discs then Just (length ss, (sum [ms | (_, _, _, ms) <- ss] + 500) `div` 1000) else Nothing
  song = withObject "song" $ \o -> do
    ty <- o .: "kind"
    guard (ty == ("song" :: Text))
    i <- o .: "collectionId"
    one <- (,,,) <$> o .:? "discCount" .!= 1 <*> o .:? "discNumber" .!= 1 <*> o .: "trackCount" <*> o .: "trackTimeMillis"
    pure (i :: Int, [one :: (Int, Int, Int, Int)])
