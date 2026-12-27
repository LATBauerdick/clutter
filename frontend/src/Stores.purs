-- The names the storage locations of the files are shown under ("imspl" -> "Manzoni"): the
-- labels in the server's storage map (MenuParams.mstores). Tags, list names and links keep
-- the internal name; only what is written on the page goes through here (LATB 12-27).
module Stores (storeName, filesLabel, listTitle, tagText) where

import Prelude

import Data.Array (find)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (stripPrefix) as S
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
listTitle = after "Server "

-- a tag: "storage.imspl"
tagText :: State -> String -> String
tagText = after "storage."
