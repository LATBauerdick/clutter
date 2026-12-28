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
  countName,
  countOf,
  Put (..),
  Thing,
  readPlaces,
  readPuts,
  placeLine,
  inPlaces,
  posFor,
  placeListName,
  PlaceEdit (..),
  editPlaces,
  writePlaces,
) where

import Data.Aeson (FromJSON (..), Value, eitherDecodeStrict, pairs, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isDigit, isUpper)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import HandList (handList)
import Relude
import System.Directory (doesFileExist, renameFile)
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

-- as places.json has it
countName :: Counted -> Text
countName = \case Row -> "row"; Stacks -> "stacks"; Slots -> "slots"; Uncounted -> "none"

countOf :: Text -> Counted
countOf c = fromMaybe Row (find ((== c) . countName) [Row, Stacks, Slots, Uncounted])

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

placesFile :: FilePath -> IO FilePath
placesFile logFn =
  lookupEnv "CLUTTER_PLACES" <&> \case
    Just f | not (null f) -> f
    _ -> takeDirectory logFn </> "places.json"

-- the places, in the order of the file; given the collection log's path. A file that cannot be
-- read gives none, with a warning: the records are then under "No place", nothing is lost
readPlaces :: FilePath -> IO [Place]
readPlaces logFn = do
  fn <- placesFile logFn
  exists <- doesFileExist fn
  if not exists
    then hPutStrLn stderr ("WARNING: no " <> fn <> ": no record has a place") $> []
    else
      -- all of it or nothing: a place left out would be lost at the next writePlaces
      handList <$> readFileBS fn >>= \case
        (bad@(_ : _), _) -> broken fn (T.intercalate "; " bad)
        ([], vs) -> either (broken fn . toText) (pure . ordNubOn plId) (parseEither (mapM parseJSON) vs)
 where
  broken fn e = hPutStrLn stderr ("WARNING: " <> fn <> " not read: " <> toString e) $> []

-- a record or a part of it: "" the record itself, "DVD", "2nd copy"
type Thing = (AlbumKey, Text)

-- the file written again, a place a line without commas (HandList); never over one that cannot be read
writePlaces :: FilePath -> [Place] -> IO ()
writePlaces logFn ps = do
  fn <- placesFile logFn
  BL.writeFile (fn <> ".tmp") (BL.concat (map line ps))
  renameFile (fn <> ".tmp") fn
 where
  line p = encodingToLazyByteString (pairs ("id" .= plId p <> "name" .= plName p <> "group" .= plGroup p <> "count" .= countName (plCount p))) <> "\n"

data PlaceEdit
  = AddPlace Text Text -- name, group
  | RenamePlace Text Text Text -- id, name, group
  | RemovePlace Text

-- the places after an edit, and the one it was about; taken: ids the log names (an id is never
-- given twice), full: the places with records in them
editPlaces :: Set Text -> Set Text -> PlaceEdit -> [Place] -> Either Text (Place, [Place])
editPlaces taken full e ps = case e of
  AddPlace n0 g -> do
    n <- named Nothing n0
    let base = case T.intercalate "-" (T.words (T.map (\c -> if isAsciiLower c || isDigit c then c else ' ') (T.toLower n))) of "" -> "place"; b -> b
        i = fromMaybe base (find (\x -> x `notElem` map plId ps && not (S.member x taken)) (base : [base <> "-" <> show k | k <- [2 :: Int ..]]))
        p = Place i n (groupOf g) Row
    pure (p, place p ps)
  RenamePlace i n0 g -> do
    p <- known i
    n <- named (Just i) n0
    let p' = p{plName = n, plGroup = groupOf g}
    pure (p', if plGroup p' == plGroup p then map (\q -> if plId q == i then p' else q) ps else place p' (filter ((/= i) . plId) ps))
  RemovePlace i -> do
    p <- known i
    when (S.member i full) . Left $ "“" <> plName p <> "” has records in it: move them first"
    pure (p, filter ((/= i) . plId) ps)
 where
  known i = maybe (Left "No such place") Right (find ((== i) . plId) ps)
  groupOf g = if T.null (T.strip g) then "Elsewhere" else T.strip g
  named self n0
    | T.null n = Left "A place needs a name"
    | T.length n > 60 = Left "That name is too long"
    | any (\q -> T.toLower (plName q) == T.toLower n && Just (plId q) /= self) ps || T.toLower n == "no place" = Left ("There is a place “" <> n <> "” already")
    | otherwise = Right n
   where
    n = T.unwords (T.words n0)
  -- behind the last of its group
  place p qs = case break ((== plGroup p) . plGroup) (reverse qs) of
    (_, []) -> qs <> [p]
    (after, upTo) -> reverse upTo <> [p] <> reverse after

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

-- Every place with its records in order, each with its position as it is shown ("" for none).
-- Only records clutter holds; one put in a place that is not in places.json has none.
--  - a number (B14: a stack and a number) orders; 14.5 stands between 14 and 15
--  - a word ("top", "back") is shown as it is, after the counted ones
--  - without a position: at the end, in the order they were put there
inPlaces :: (AlbumKey -> Bool) -> [Place] -> Map Thing (Int, Put) -> [(Place, [(Thing, Text)])]
inPlaces held ps puts = [(p, shownIn (plCount p) (sortOn (order p) (M.findWithDefault [] (plId p) byPlace))) | p <- ps]
 where
  byPlace = M.fromListWith (flip (<>)) [(puPlace p, [(t, n, puPos p)]) | (t, (n, p)) <- M.toList puts, held (fst t)]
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

-- The "pos" to write for a record that is to stand at a position as it is shown there: "14" or
-- "#14" (a row), "B14" (a stack; "B": at its end), "C551" or "551" (a fixed number), "top", ""
-- (at the end). The one that is 14 now, and those behind it, move on by one: the value written
-- lies between the 13th's and the 14th's. The other things in the place are given as the log
-- has them, without the one that moves.
posFor :: Counted -> [Put] -> Text -> Text
posFor c others want0 = case c of
  Uncounted -> ""
  Slots
    | T.null want -> ""
    | T.all isDigit want -> "C" <> want
    | otherwise -> upper
  Stacks
    | not (T.null want), T.all isAsciiLetter want, T.length want == 1 -> place upper Nothing
    | At s x <- posOf c upper, not (T.null s) -> place s (Just x)
    | otherwise -> want
  Row
    | T.null want -> place "" Nothing
    | At s x <- posOf c want -> place s (Just x)
    | otherwise -> want
 where
  want = T.strip (fromMaybe (T.strip want0) (T.stripPrefix "#" (T.strip want0)))
  upper = T.toUpper want
  isAsciiLetter ch = ch `elem` (['a' .. 'z'] <> ['A' .. 'Z'])
  place :: Text -> Maybe Double -> Text
  place s mx =
    let xs = sort [x | p <- others, At s' x <- [posOf c (puPos p)], s' == s]
        n = maybe (length xs + 1) (max 1 . round) mx :: Int
        (before, behind) = splitAt (n - 1) xs
        x' = case (viaNonEmpty last before, viaNonEmpty head behind) of
          (Nothing, Nothing) -> 1
          (Just b, Nothing) -> fromIntegral (floor b + 1 :: Int)
          (Nothing, Just a) -> a / 2
          (Just b, Just a) -> (a + b) / 2
     in s <> number x'
  number x = if x == fromIntegral (round x :: Int) then show (round x :: Int) else show (x :: Double)

data Pos = At Text Double | End | Word Text

posOf :: Counted -> Text -> Pos
posOf c t
  | T.null t = End
  | Just x <- number n, T.all isUpper s, T.null s || c /= Row = At s x
  | otherwise = Word t
 where
  (s, n) = T.span isUpper t
  number d = if maybe False (isDigit . fst) (T.uncons d) then readMaybe (toString d) else Nothing
