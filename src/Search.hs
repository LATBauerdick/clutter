{-# LANGUAGE OverloadedStrings #-}

-- The search over all of clutter (~/aiws/clutter/docs/search-plan.md, step 2): the panel under
-- the box (/api/search) and the lists "Search <words>" and "Artist <name>". What the words
-- find is SearchWords' rule. An album is found by the title and artist of any version clutter
-- holds, and is named by its row's key.
module Search (
  searchAlbums,
  searchArtists,
  artistAlbums,
) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Relude
import SearchWords (nameKey, searchFor, searchWhole)
import Types (Album (..), ArtistRef (..), AlbumFacts (..), AlbumKey, Facts (..), Layer, allVersionsOf, rowOf)

-- Best first: the title or an artist is just what was typed; more of the words whole; more
-- plays; newer in clutter. entitle: the titles the lists show (Jellyfin.shownTitles).
searchAlbums :: Layer -> Map AlbumKey Album -> (Album -> Album) -> Text -> [AlbumKey]
searchAlbums ly am entitle q = case searchWhole q of
  Nothing -> []
  Just whole ->
    let hits = M.fromListWith min [(rowOf ly k, (place b, Down n)) | (k, b) <- M.toList am, Just n <- [whole (text b)]]
     in map fst (sortOn (\(k, r) -> (r, Down (albumPlays <$> M.lookup k am), Down (albumAdded <$> M.lookup k am))) (M.toList (M.filterWithKey (\k _ -> M.member k am) hits)))
 where
  text b = let t = albumTitle (entitle b) in T.unwords ([albumTitle b | t /= albumTitle b] <> [t, albumArtist b])
  asked = nameKey q
  place b = nameKey (albumTitle b) /= asked && all ((/= asked) . nameKey) (artists b)

-- The artists whose name has all the words, with their number of albums: the name typed in
-- full first, then those with most. One name in several spellings is one artist, under the
-- spelling most albums have; two people of one name are one here too.
searchArtists :: Layer -> Map AlbumKey Album -> Text -> [(Text, Int)]
searchArtists ly am q = case searchFor q of
  Nothing -> []
  Just hit ->
    let
      -- every name that has the words, with the albums (rows) that write it so
      named = M.filterWithKey (\n _ -> hit n) (M.fromListWith (<>) [(n, [rowOf ly k]) | (k, b) <- M.toList am, n <- artists b])
      spelled = M.fromListWith (<>) [(nameKey n, [(length (ordNub ks), n)]) | (n, ks) <- M.toList named]
      -- the albums of each, with those where the name is one of several in a joint credit
      whole = M.fromListWith (<>) [(p, ks) | (n, ks) <- M.toList named, p <- persons n, M.member p spelled]
      entry key ns = (maybe "" snd (viaNonEmpty head (sortOn (first Down) ns)), length (ordNub (M.findWithDefault [] key whole)))
     in
      map snd (sortOn (\(key, (n, c)) -> (key /= nameKey q, Down c, n)) (M.toList (M.mapWithKey entry spelled)))

-- a name as credited, as keys: itself, and the people of a joint credit ("Wiener
-- Philharmoniker & Karl Böhm", "Martha Argerich, Klaus Tennstedt")
persons :: Text -> [Text]
persons n = ordNub (nameKey n : filter (not . T.null) (map nameKey parts))
 where
  parts = foldl' (\ps sep -> concatMap (T.splitOn sep) ps) [n] [", ", "; ", " & ", " + ", " - ", " / ", "/"]

-- the albums with this artist, oldest first: by the original year where a record's Discogs
-- master gives it, else the earliest of the versions'; without a year last
artistAlbums :: Layer -> Map AlbumKey Album -> Facts -> Text -> [AlbumKey]
artistAlbums ly am facts name = map fst (sortOn (\(k, t) -> (isNothing (year k), year k, t)) (M.toList rows))
 where
  rows = M.fromList [(r, T.toLower (albumTitle a)) | (k, b) <- M.toList am, nameKey name `elem` concatMap persons (artists b), let r = rowOf ly k, Just a <- [M.lookup r am]]
  year k =
    let vs = allVersionsOf ly k
        first' = viaNonEmpty head . sort
     in first' (mapMaybe (afOriginal . ownFacts facts) vs)
          <|> first' (filter (> 1000) (mapMaybe (\v -> M.lookup v am >>= readMaybe . toString . T.take 4 . albumReleased) vs))

artists :: Album -> [Text]
artists b = case filter (not . T.null) (map arName (albumArtists b)) of
  [] -> [albumArtist b | not (T.null (albumArtist b))]
  ns -> ns
