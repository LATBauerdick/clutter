module Main (main) where

import qualified Data.ByteString as BS
import Data.Time (TimeZone (..), ZonedTime (..), LocalTime (..), TimeOfDay (..), fromGregorian)
import Listened
import Relude
import System.Directory (doesDirectoryExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import Data.Aeson (Value (Null), encode, object, (.=))
import Data.Aeson.Types (parseMaybe)
import qualified Data.Map.Strict as M
import HandList (handList)
import Places (Counted (..), Place (..), PlaceEdit (..), Put (..), Thing, editPlaces, inPlaces, posFor, placeLine)
import SearchWords (searchFor)
import qualified Data.Text as T
import Types (Album (..), AlbumKey (..), TagFolder (..), keyText, parseKey)

album :: Album
album =
  Album
    { albumID = D 6715388
    , albumInst = 2200131655
    , albumTitle = "The Legacy Of Maria Yudina - Volume 6"
    , albumArtist = "Maria Yudina, \"Franz\" Schubert \\ Schumann"
    , albumReleased = ""
    , albumCover = ""
    , albumAdded = ""
    , albumFolder = 3292597
    , albumURL = ""
    , albumFormat = "CD"
    , albumLookup = Nothing
    , albumLocIdx = Nothing
    , albumLocation = Nothing
    , albumTags = []
    , albumRating = 0
    , albumPlays = 2
    , albumListenedDates = []
    , albumWikiKeys = []
    , albumWiki = Nothing
    , albumAllMusic = Nothing
    , albumArtists = []
    }

tidalAlbum :: Album
tidalAlbum =
  album
    { albumID = T 187293380
    , albumInst = 0
    , albumFolder = fromEnum TTidal
    , albumFormat = "Tidal"
    , albumLookup = Just (A 1556465220)
    }

now :: ZonedTime
now =
  ZonedTime
    (LocalTime (fromGregorian 2026 11 1) (TimeOfDay 10 58 0))
    (TimeZone (-360) False "CST")

check :: String -> Bool -> IO Bool
check name ok = do
  putStrLn $ (if ok then "ok   " else "FAIL ") <> name
  pure ok

-- records (release, "pos") in one place, in the order they were put there
puts :: [(Int, Text)] -> Map Thing (Int, Put)
puts ks = M.fromList [((D k, ""), (n, Put "x" p)) | (n, (k, p)) <- zip [1 ..] ks]

ent :: Text -> Value
ent i = object ["id" .= i]

edit :: PlaceEdit -> Either Text (Place, [Place])
edit e = editPlaces (fromList ["box-cd7"]) (fromList ["cube"]) e [Place "cube" "Cube" "Cubes" Row, Place "box-cd1" "Box CD1" "CD boxes" Stacks, Place "elsa" "Elsa" "Elsewhere" Row]

stand :: [Text] -> [Put]
stand = map (Put "x")

at :: Counted -> [(Int, Text)] -> [(Place, [(AlbumKey, Text)])]
at c = map (second (map (first fst))) . inPlaces (const True) [Place "x" "X" "G" c] . puts

main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "clutter-listened-test"
  whenM (doesDirectoryExist dir) $ removeDirectoryRecursive dir
  let e1 = playEvent now album
      e2 = playEvent now tidalAlbum
      file = "0123456789abcdef0123456789abcdef"
      e3 = playEvent now album{albumID = J file, albumInst = 0}
  fn <- appendPlay dir e1
  _ <- appendPlay dir e2
  r1 <- readPlays dir
  -- simulate a crash mid-write, then append once more
  appendFileBS fn "{\"ts\":\"2026-11-01T11:"
  r2 <- readPlays dir
  _ <- appendPlay dir e2
  r3 <- readPlays dir
  raw <- readFileBS fn
  oks <-
    sequence
      [ check "file is listened/2026.jsonl" (fn == dir </> "2026.jsonl")
      , check "ts carries the UTC offset" (peTs e1 == "2026-11-01T10:58:00-06:00")
      , check "a record: its release and copy alone" (eventKey e1 == Just (D 6715388) && peDiscogs e1 == Just 6715388 && peInst e1 == Just 2200131655 && isNothing (peTidal e1) && isNothing (peApple e1) && isNothing (peJellyfin e1))
      , check "a file album: its Jellyfin id alone" (eventKey e3 == Just (J file) && isNothing (peDiscogs e3) && isNothing (peTidal e3) && isNothing (peApple e3))
      , check "a Tidal album: its id alone, not the Apple album of the lookup" (eventKey e2 == Just (T 187293380) && peSrc e2 == "tidal" && isNothing (peApple e2) && isNothing (peJellyfin e2) && isNothing (peDiscogs e2) && isNothing (peInst e2))
      , check "round trip" (r1 == [e1, e2])
      , check "torn last line skipped" (r2 == [e1, e2])
      , check "append after torn line survives" (r3 == [e1, e2, e2])
      , check "one event per line" (length (BS.split 10 raw) == 5)
      , check "Nothing fields omitted" (not ("\"note\"" `BS.isInfixOf` raw))
      , check "keys parse with prefix" (map parseKey ["D1", "T283130328", "A2", "J32AA55195F1BBDC563AD5F452FCEDB0F", "J3"] == [Just (D 1), Just (T 283130328), Just (A 2), Just (J "32aa55195f1bbdc563ad5f452fcedb0f"), Nothing])
      , check "a bare number is a Discogs release" (parseKey "6715388" == Just (D 6715388))
      , check "bad keys are rejected" (all (isNothing . parseKey) ["", "X12", "T", "Tabc"])
      , check "key text round trip" (parseKey (keyText (T 187293380)) == Just (T 187293380))
      , check "key as JSON" (encode (T 187293380) == "\"T187293380\"")
      , check "a row counts from its order, words last" (map (map snd . snd) (at Row [(1, "2"), (2, "top"), (3, "1"), (4, "1.5"), (5, "")]) == [["#1", "#2", "#3", "#4", "top"]])
      , check "a row's order" (map (map fst . snd) (at Row [(1, "2"), (2, "top"), (3, "1"), (4, "1.5"), (5, "")]) == [[D 3, D 4, D 1, D 5, D 2]])
      , check "stacks count each by itself" (map snd (at Stacks [(1, "B7"), (2, "A1"), (3, "B2"), (4, "C10"), (5, "C9")]) == [[(D 2, "A1"), (D 3, "B1"), (D 1, "B2"), (D 5, "C1"), (D 4, "C2")]])
      , check "slots keep their numbers" (map snd (at Slots [(1, "C551"), (2, "C99"), (3, "")]) == [[(D 2, "C99"), (D 1, "C551"), (D 3, "")]])
      , check "a record not held leaves its place" (map (map snd . snd) (inPlaces (/= D 1) [Place "x" "X" "G" Row] (puts [(1, "1"), (2, "2")])) == [["#1"]])
      , check "a place line" (parseMaybe placeLine (object ["op" .= ("place" :: Text), "key" .= ("D5" :: Text), "place" .= ("cd3" :: Text), "pos" .= ("B14" :: Text)]) == Just (Just ((D 5, ""), Just (Put "cd3" "B14"))))
      , check "a place line that takes it away" (parseMaybe placeLine (object ["op" .= ("place" :: Text), "key" .= ("D5" :: Text), "place" .= Null]) == Just (Just ((D 5, ""), Nothing)))
      , check "a part has a place of its own" (map snd (inPlaces (const True) [Place "x" "X" "G" Slots, Place "y" "Y" "G" Uncounted] (M.fromList [((D 5, ""), (1, Put "y" "")), ((D 5, "DVD"), (2, Put "x" "C562"))])) == [[((D 5, "DVD"), "C562")], [((D 5, ""), "")]])
      , check "put at the end" (posFor Row (stand ["1", "2", "7.5"]) "" == "8" && posFor Row [] "" == "1" && posFor Row (stand ["top"]) "" == "1")
      , check "put between two, as counted" (posFor Row (stand ["1", "2", "7", "9"]) "#3" == "4.5" && posFor Row (stand ["1", "2"]) "1" == "0.5")
      , check "put past the end, or at a word" (posFor Row (stand ["1", "2"]) "99" == "3" && posFor Row (stand ["1"]) "top" == "top")
      , check "put in a stack" (map (posFor Stacks (stand ["A1", "B1", "B2"])) ["b2", "B", "B9", "C1"] == ["B1.5", "B3", "B3", "C1"])
      , check "a fixed number" (map (posFor Slots (stand ["C1"])) ["551", "c551", ""] == ["C551", "C551", ""])
      , check "again and again before the first" (let go ps n = if n == (0 :: Int) then ps else go (posFor Row (stand ps) "1" : ps) (n - 1) in map (map snd . snd) (at Row (zip [1 ..] (go ["1"] 30))) == [map (("#" <>) . show) [1 .. 31 :: Int]])
      , check "a new place stands behind its group, with an id of its own" (fmap (second (map plId)) (edit (AddPlace " Box  CD7 " "CD boxes")) == Right (Place "box-cd7-2" "Box CD7" "CD boxes" Row, ["cube", "box-cd1", "box-cd7-2", "elsa"]))
      , check "a renamed place keeps its id" (fmap fst (edit (RenamePlace "box-cd1" "Pop" "CD boxes")) == Right (Place "box-cd1" "Pop" "CD boxes" Stacks))
      , check "a place moves to another group" (fmap (map plId . snd) (edit (RenamePlace "cube" "Cube" "Elsewhere")) == Right ["box-cd1", "elsa", "cube"])
      , check "no two places of one name, none without" (all (isLeft . edit) [AddPlace "elsa" "", AddPlace " " "", RenamePlace "cube" "Elsa" "Cubes", RenamePlace "none" "X" ""])
      , check "only an empty place is removed" (isLeft (edit (RemovePlace "cube")) && fmap (map plId . snd) (edit (RemovePlace "elsa")) == Right ["cube", "box-cd1"])
      , check "a hand-edited list, with or without commas and brackets" (all (== ([], [ent "a", ent "b"])) (map handList ["[{\"id\":\"a\"},{\"id\":\"b\"}]", "[\n {\"id\":\"a\"}\n {\"id\":\"b\"},\n]\n", "{\"id\":\"a\"}\r\n\n# note\n{\"id\":\"b\"}", "[{\"id\":\"a\"}\n{\"id\":\"b\"}]", "[\n{\"id\":\n\"a\"},{\"id\":\"b\"}]"]))
      , check "a line that cannot be read is named" (first length (handList "{\"id\":\"a\"}\n{\"id\" \"b\"}") == (1, [ent "a"]) && fst (handList "{\"id\":\"a\"}\n{\"id\"}") == ["line 2: {\"id\"}"])
      , check "only a record has a place" (isNothing (parseMaybe placeLine (object ["op" .= ("place" :: Text), "key" .= ("T5" :: Text), "place" .= ("cd3" :: Text)])))
      , check "never played" (playedTags 0 0 == ["played.never"])
      , check "played only before the log" (playedTags 0 3 == ["played.", "played.early"])
      , check "log count, marked on Discogs" (playedTags 2 1 == ["played.", "played.twice"])
      , check "log count plus earlier plays" (playedTags 1 7 == ["played.", "played.once", "played.early"])
      , check "often" (playedTags 5 0 == ["played.", "played.often"])
      ]
  removeDirectoryRecursive dir
  -- what a search for words finds, the cases the lists' search is held to as well
  table <- decodeUtf8 <$> readFileBS "test/search-words.tsv"
  found <-
    sequence
      [ check (toString ("search \"" <> q <> "\" in \"" <> text <> "\": " <> want)) (maybe False ($ text) (searchFor q) == (want == "yes"))
      | [q, text, want] <- map (T.splitOn "\t") (lines table)
      ]
  if and oks && not (null found) && and found then exitSuccess else exitFailure
