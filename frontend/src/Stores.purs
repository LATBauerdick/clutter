-- The names the storage locations of the files are shown under ("imspl" -> "Manzoni"): the
-- labels in the server's storage map (MenuParams.mstores). Tags, list names and links keep
-- the internal name; only what is written on the page goes through here (LATB 12-27).
module Stores (storeName, filesLabel, listTitle, tagText, workOf) where

import Prelude

import Data.Array (find)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (drop, indexOf, stripPrefix, take) as S
import Data.String.Pattern (Pattern(..))

import Types (State)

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

-- a list's name: "Server imspl"
listTitle :: State -> String -> String
listTitle state t = case workOf t of
  Just w -> storeName state w.store <> ": " <> w.work
  Nothing -> after "Server " state t

-- a list of one work of a store that is sorted by work: "Server imspl: Puccini - Tosca"
workOf :: String -> Maybe { store :: String, work :: String }
workOf t = do
  s <- S.stripPrefix (Pattern "Server ") t
  i <- S.indexOf (Pattern ": ") s
  pure { store: S.take i s, work: S.drop (i + 2) s }

-- a tag: "storage.imspl"
tagText :: State -> String -> String
tagText = after "storage."
