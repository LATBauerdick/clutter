-- The names the storage locations of the files are shown under ("imspl" -> "Manzoni"): the
-- labels in the server's storage map (MenuParams.mstores). Tags, list names and links keep
-- the internal name; only what is written on the page goes through here (LATB 12-27).
module Stores (storeName, filesLabel, listTitle, placeText, posText, tagText, workOf) where

import Prelude

import Data.Array (any, find)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (drop, indexOf, stripPrefix, take, trim) as S
import Data.String.Pattern (Pattern(..))

import Data.Tuple (Tuple(..))
import Types (PlaceAt, State)

storeName :: State -> String -> String
storeName state n = maybe n _.label (find (\s -> s.name == n) (fromMaybe [] state.menu.params.mstores))

-- the name after a prefix, if the text has that prefix
after :: String -> State -> String -> String
after p state t = case S.stripPrefix (Pattern p) t of
  Just n -> p <> storeName state n
  Nothing -> t

-- a version's label from the server: "Files · imspl"
filesLabel :: State -> String -> String
filesLabel = after "Files · "

-- a list's name as the page writes it: "Server hirez" -> "Files · Hi-Res", "Server imspl" (a
-- store sorted by work) -> "Manzoni", "Discogs" -> "Records" (LATB 12-27)
listTitle :: State -> String -> String
listTitle state t = case workOf t of
  Just w -> storeName state w.store <> ": " <> w.work
  Nothing -> case S.stripPrefix (Pattern "Server ") t of
    Just n | any (\l -> map _.store (workOf l) == Just n) state.menu.params.mlistNames -> storeName state n
           | otherwise -> "Files · " <> storeName state n
    Nothing | t == "Server" -> "Files"
            | t == "Discogs" -> "Records"
            | Just p <- find (\q -> q.list == t) (fromMaybe [] state.menu.params.mplaces) -> p.name
            | Just y <- S.stripPrefix (Pattern "Listened") t -> "Plays" <> y
            | Just q <- S.stripPrefix (Pattern "Search ") t -> "Search: " <> q
            | Just n <- S.stripPrefix (Pattern "Artist ") t -> n
            | otherwise -> t

-- a list of one work of a store that is sorted by work: "Server imspl: Puccini - Tosca"
workOf :: String -> Maybe { store :: String, work :: String }
workOf t = do
  s <- S.stripPrefix (Pattern "Server ") t
  i <- S.indexOf (Pattern ": ") s
  pure { store: S.take i s, work: S.drop (i + 2) s }

-- where a record is: "Box CD3 · B14", "Cube E1 Pop · #12", "Basement"
placeText :: State -> Tuple String String -> String
placeText state (Tuple place pos) = listTitle state place <> (if pos == "" then "" else if S.take 1 pos == "(" then " " <> pos else " · " <> pos)

-- the position with the part it is of: "C562 (DVD)"
posText :: PlaceAt -> String
posText p = S.trim (p.pos <> (if p.part == "" then "" else " (" <> p.part <> ")"))

-- a tag: "storage.imspl"
tagText :: State -> String -> String
tagText = after "storage."
