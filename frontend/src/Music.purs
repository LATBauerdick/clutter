-- The Music menu of the lists (LATB 2026-12-27): all music, or one of a few curated tags
-- (Classical, Opera, Jazz), or everything without one (Non-classical). Which ones is said in
-- the server's curated-tags.json ("menu", "not"). The choice is a tag of the focus, so it goes
-- along from list to list; the menu's button tells it, not a chip.
module Music (musicChoices, musicOf, withMusic, otherFocus, otherList) where

import Prelude

import Data.Array (concatMap, filter, find)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..), fst)

import Types (State)

type Focus = Array (Tuple String Boolean)

musicChoices :: State -> Array { name :: String, f :: Tuple String Boolean }
musicChoices state = concatMap one state.curated
  where
  one c
    | c.ctMenu /= Just true = []
    | otherwise = [ { name: c.ctName, f: Tuple c.ctTag true } ] <> case fromMaybe "" c.ctNot of
        "" -> []
        n -> [ { name: n, f: Tuple c.ctTag false } ]

-- the choice in the focus, if there is one (the first)
musicOf :: State -> Maybe { name :: String, f :: Tuple String Boolean }
musicOf state = find (\f -> any' f) state.menu.ffs >>= \f -> find (\c -> c.f == f) (musicChoices state)
  where any' f = find (\c -> c.f == f) (musicChoices state) /= Nothing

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
