-- The Music menu of the lists (LATB 2026-12-27): all music, or one of the curated tags
-- (Classical, Opera, Piano, CDs), or everything without one (Non-classical). Which ones is said
-- in the server's curated-tags.json ("menu", "not"); the others are the sidebar's To do. The choice is a tag of the focus, so it goes
-- along from list to list; the menu's button tells it, not a chip. Only what was chosen in
-- the menu counts as its choice (MenuState.music): the same tag clicked on an
-- album page or in + Focus is a tag like any other (LATB 12-27).
module Music (musicChoices, musicOf, withMusic, otherFocus, otherList) where

import Prelude

import Data.Array (concatMap, elem, filter, find)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..), fst)

import Types (State)

type Focus = Array (Tuple String Boolean)

-- count: the albums in all of clutter that have the tag
musicChoices :: State -> Array { name :: String, count :: Maybe Int, f :: Tuple String Boolean }
musicChoices state = concatMap one state.curated
  where
  one c
    | c.ctMenu /= Just true = []
    | otherwise = [ { name: c.ctName, count: Just c.ctCount, f: Tuple c.ctTag true } ] <> case fromMaybe "" c.ctNot of
        "" -> []
        n -> [ { name: n, count: Nothing, f: Tuple c.ctTag false } ]

-- the menu's choice, while the focus still has it
musicOf :: State -> Maybe { name :: String, count :: Maybe Int, f :: Tuple String Boolean }
musicOf state = case state.menu.music of
  Just f | elem f state.menu.ffs -> find (\c -> c.f == f) (musicChoices state)
  _ -> Nothing

-- the focus without the choice
otherFocus :: State -> Focus
otherFocus state = case musicOf state of
  Just c -> filter (_ /= c.f) state.menu.ffs
  Nothing -> state.menu.ffs

-- the focus another list starts with: the choice alone
otherList :: State -> Focus
otherList state = maybe [] (\c -> [ c.f ]) (musicOf state)

-- the focus with another choice (Nothing: all music)
withMusic :: State -> Maybe (Tuple String Boolean) -> Focus
withMusic state = case _ of
  Just f -> filter (\x -> fst x /= fst f) (otherFocus state) <> [ f ]
  Nothing -> otherFocus state
