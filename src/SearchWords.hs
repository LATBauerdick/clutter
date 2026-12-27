{-# LANGUAGE OverloadedStrings #-}

-- What a search for words finds (~/aiws/clutter/docs/search-plan.md, step 1): every word typed
-- begins a word of the text, in any order. Accents do not count; ö is o or oe; "R.E.M." is
-- "rem" and "AC/DC" is "acdc"; a number is a whole one ("mahler 1" is not "1995"); composers
-- written in several ways are found by each. The lists filter in the browser with the same rule:
-- frontend/src/SearchWords.js. test/search-words.tsv holds both to it.
module SearchWords (
  searchFor,
) where

import qualified Data.Char as Ch
import qualified Data.Text as T
import Relude
import TidalSearch (folded)

-- Nothing: there is no word in it
searchFor :: Text -> Maybe (Text -> Bool)
searchFor q = case mapMaybe wanted (T.words (T.toLower q)) of
  [] -> Nothing
  cs -> Just $ \text -> let ts = tokens text in all (any (all (`hits` ts))) cs

-- one typed piece: the readings of it, each the words that must all be there. Initials
-- ("r.e.m.") only as one word: r, e and m each begin something in most titles.
wanted :: Text -> Maybe [[Text]]
wanted c
  | null ws = Nothing
  | length ws > 1 && all (\w -> T.length w == 1 && T.all Ch.isAlpha w) ws = Just [joined c]
  | otherwise = Just (ordNub [ws, umlauts c, joined c])
 where
  ws = T.words (folded c)

-- the words of a text, in all the readings
tokens :: Text -> [Text]
tokens t0 = ordNub (T.words (folded t) <> umlauts t <> joined t)
 where
  t = T.toLower t0

umlauts, joined :: Text -> [Text]
umlauts = T.words . folded . T.replace "ä" "ae" . T.replace "ö" "oe" . T.replace "ü" "ue"
joined = T.words . folded . T.filter (`notElem` ("./'’-" :: String))

hits :: Text -> [Text] -> Bool
hits w ts
  | T.all Ch.isDigit w = any (maybe False (not . startsWithDigit) . T.stripPrefix w) ts
  | otherwise = any (w `T.isPrefixOf`) ts || any (`elem` ts) others
 where
  startsWithDigit = maybe False (Ch.isDigit . fst) . T.uncons
  others = if T.length w < 5 then [] else concat (filter (any (w `T.isPrefixOf`)) spellings)

spellings :: [[Text]]
spellings =
  map
    T.words
    [ "rachmaninov rachmaninoff rachmaninow"
    , "tchaikovsky tschaikowsky tschaikowski tchaikowsky tchaikovski tschaikovsky tchaikovskij tcaikovsky"
    , "shostakovich schostakowitsch schostakovich chostakovitch"
    , "prokofiev prokofieff prokofiew prokofjew"
    , "stravinsky strawinsky stravinski strawinski"
    , "mussorgsky moussorgsky mussorgski"
    , "handel haendel"
    , "scriabin scriabine skrjabin skryabin"
    , "schoenberg schonberg"
    , "korsakov korsakoff korsakow korsakyov"
    , "glazunov glasunow"
    , "khachaturian khachaturyan chatschaturjan"
    , "rostropovich rostropovitch rostropowitsch"
    , "oistrakh oistrach"
    , "mravinsky mravinski mrawinsky"
    ]
