{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- Where the records are (~/aiws/clutter/docs/places-plan.md, 2026-12-28): clutter's own, no
-- longer the location lists on Discogs. The places are in places.json beside the collection
-- log; which record is where is in the log, one "place" line per move, the last one counts:
--
--   {"op":"place","key":"D363846","place":"box-cd3","pos":"C11"}   place null: no place
--   {"op":"place","key":"D4950291","part":"DVD","place":"box-cds","pos":"C562"}
--
-- The key is the record (D…), not its album. "part" is for a part of it that stands elsewhere
-- (the DVD of an LP set, a second copy): it has a place of its own beside the record's (LATB
-- 12-28). "pos" says the order; the number shown is counted from it, so a gap closes by itself
-- (Counted).
module Places (
  Place (..),
  Counted (..),
  Put (..),
  Thing,
  readPlaces,
  readPuts,
  placeLine,
  inPlaces,
  placeListName,
) where

import Data.Aeson (FromJSON (..), Value, eitherDecodeStrict, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit, isUpper)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Relude
import System.Directory (doesFileExist)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn)
import Types (AlbumKey (..), parseKey)

-- how a place is numbered
data Counted
  = Row -- 1, 2, 3 … as the records stand
  | Stacks -- a letter per stack, counted within it: B14
  | Slots -- fixed numbers with gaps: C551
  | Uncounted
  deriving (Eq, Show)

data Place = Place
  { plId :: Text -- never changes; the log names it
  , plName :: Text -- what is shown; a rename changes only this
  , plGroup :: Text -- Cubes, Shelves, CD boxes, Elsewhere
  , plCount :: Counted
  }
  deriving (Eq, Show)

instance FromJSON Place where
  parseJSON = withObject "place" $ \o -> do
    i <- o .: "id"
    Place i <$> o .:? "name" .!= i <*> o .:? "group" .!= "Elsewhere" <*> (o .:? "count" .!= "row" >>= counted)
   where
    counted :: Text -> Parser Counted
    counted = \case
      "row" -> pure Row
      "stacks" -> pure Stacks
      "slots" -> pure Slots
      "none" -> pure Uncounted
      c -> fail ("count: row, stacks, slots or none, not " <> toString c)

-- a record put somewhere
data Put = Put
  { puPlace :: Text
  , puPos :: Text -- "" if not said: at the end
  }
  deriving (Eq, Show)

-- the name a place's list has inside; the page shows plName
placeListName :: Text -> Text
placeListName = ("Place " <>)

-- the places, in the order of the file; given the collection log's path. A file that cannot be
-- read gives none, with a warning: the records are then under "No place", nothing is lost
readPlaces :: FilePath -> IO [Place]
readPlaces logFn = do
  own <- lookupEnv "CLUTTER_PLACES"
  let fn = case own of Just f | not (null f) -> f; _ -> takeDirectory logFn </> "places.json"
  exists <- doesFileExist fn
  if not exists
    then hPutStrLn stderr ("WARNING: no " <> fn <> ": no record has a place") $> []
    else
      eitherDecodeStrict <$> readFileBS fn >>= \case
        Left e -> hPutStrLn stderr ("WARNING: " <> fn <> ": " <> e <> ": no record has a place") $> []
        Right ps -> pure (ordNubOn plId ps)

-- a record or a part of it: "" the record itself, "DVD", "2nd copy"
type Thing = (AlbumKey, Text)

-- where each of them is, as the log leaves it, with the line that said so
readPuts :: FilePath -> IO (Map Thing (Int, Put))
readPuts fn = do
  exists <- doesFileExist fn
  ls <- if exists then BS8.lines <$> readFileBS fn else pure []
  -- (only the lines that can be one are parsed: the log has thousands of others)
  foldlM step M.empty [(n, l) | (n, l) <- zip [1 ..] ls, "\"place\"" `BS8.isInfixOf` l]
 where
  step m (n, l) = case eitherDecodeStrict l >>= parseEither placeLine of
    Right (Just (k, Just p)) -> pure (M.insert k (n, p) m)
    Right (Just (k, Nothing)) -> pure (M.delete k m)
    Right Nothing -> pure m
    Left e -> hPutStrLn stderr ("WARNING: places skip " <> fn <> ":" <> show n <> ": " <> e) $> m

-- Nothing for a line that is no place line
placeLine :: Value -> Parser (Maybe (Thing, Maybe Put))
placeLine = withObject "collection event" $ \o -> do
  op <- o .: "op"
  if op /= ("place" :: Text)
    then pure Nothing
    else do
      k <-
        (parseKey <$> o .: "key") >>= \case
          Just d@(D _) -> pure d
          _ -> fail "key: only a record (D…) has a place"
      mp <- o .: "place"
      pos <- o .:? "pos" .!= ""
      part <- o .:? "part" .!= ""
      pure (Just ((k, T.strip part), (\p -> Put p (T.strip pos)) <$> mp))

-- Every place with its records in order, each with its position as it is shown ("" for none;
-- a part says which: "C562 (DVD)").
-- Only records clutter holds; one put in a place that is not in places.json has none.
--  - a number (B14: a stack and a number) orders; 14.5 stands between 14 and 15
--  - a word ("top", "back") is shown as it is, after the counted ones
--  - without a position: at the end, in the order they were put there
inPlaces :: (AlbumKey -> Bool) -> [Place] -> Map Thing (Int, Put) -> [(Place, [(Thing, Text)])]
inPlaces held ps puts = [(p, map named (shownIn (plCount p) (sortOn (order p) (M.findWithDefault [] (plId p) byPlace)))) | p <- ps]
 where
  byPlace = M.fromListWith (flip (<>)) [(puPlace p, [(t, n, puPos p)]) | (t, (n, p)) <- M.toList puts, held (fst t)]
  named (t, pos) = (t, T.strip (pos <> (if T.null (snd t) then "" else " (" <> snd t <> ")")))
  order p (_, n, pos) = case posOf (plCount p) pos of
    At s x -> (0 :: Int, s, x, n)
    End -> (1, "", 0, n)
    Word w -> (2, w, 0, n)
  shownIn c rows = case c of
    Uncounted -> [(k, "") | (k, _, _) <- rows]
    Slots -> [(k, pos) | (k, _, pos) <- rows]
    _ -> snd (mapAccumL (count c) M.empty rows)
  count c seen (k, _, pos) =
    let next s = M.findWithDefault (0 :: Int) s seen + 1
        at s = (M.insert s (next s) seen, (k, (if T.null s then "#" else s) <> show (next s)))
     in case posOf c pos of
          At s _ -> at s
          End | c == Row -> at ""
              | otherwise -> (seen, (k, ""))
          Word w -> (seen, (k, w))

data Pos = At Text Double | End | Word Text

posOf :: Counted -> Text -> Pos
posOf c t
  | T.null t = End
  | Just x <- number n, T.all isUpper s, T.null s || c /= Row = At s x
  | otherwise = Word t
 where
  (s, n) = T.span isUpper t
  number d = if maybe False (isDigit . fst) (T.uncons d) then readMaybe (toString d) else Nothing
