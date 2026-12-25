module Quality (
  qualityRank
, versionOnShow
, kindOf
, bestVersion
, bestOfKind
) where

-- docs/album-layer-plan.md › Slice 9: the album page starts on the playable version of the
-- best quality. Hi-Res (24-bit or above 48 kHz, DSD, Tidal's "Hi-Res lossless") › Lossless
-- (16-bit up to 48 kHz, Tidal's "Lossless") › lossy › unknown; a tie goes to Tidal (it starts
-- faster on the Node), then to the version the page was opened as.

import Prelude

import Data.Array (elem, filter, find, foldl, head, null)
import Data.Int (fromString) as I
import Data.Number (fromString) as N
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), contains, split, stripSuffix, take, toUpper, trim)

import Types (Album, AlbumXJ, VersionX)

-- one quality text as the backend gives it: Tidal's ("Hi-Res lossless", "Lossless",
-- "Lossless · Dolby Atmos") or the files' ("FLAC 24/96", "ALAC 16/44.1", "DSD64",
-- "MP3 320", several joined with " · "). Several: the lowest counts. 0: unknown.
qualityRank :: String -> Int
qualityRank q =
  let unEllipsis p = fromMaybe p (stripSuffix (Pattern "…") p)
      parts = filter (\p -> p /= "" && p /= "Dolby Atmos") (map (trim <<< unEllipsis <<< trim) (split (Pattern " · ") q))
  in if null parts then 0 else foldl min 3 (map partRank parts)

partRank :: String -> Int
partRank p
  | contains (Pattern "Hi-Res") p = 3
  | contains (Pattern "Lossless") p = 2
  | take 3 (toUpper p) == "DSD" = 3
  | elem (toUpper (fromMaybe "" (head (wordsOf p)))) [ "MP3", "AAC", "OGG", "OPUS", "WMAV2" ] = 1
  | otherwise = resRank (wordsOf p)

wordsOf :: String -> Array String
wordsOf = split (Pattern " ")

-- "FLAC 24/96", "ALAC 16/44.1", "PCM 44.1": Hi-Res above 16 bit or 48 kHz; no resolution
-- given: Lossless
resRank :: Array String -> Int
resRank ws = case ws of
  [ _, res ] -> case split (Pattern "/") res of
    [ b, r ] -> if fromMaybe 0 (I.fromString b) > 16 || khz r > 48.0 then 3 else 2
    [ r ] -> if khz r > 48.0 then 3 else 2
    _ -> 2
  _ -> 2
  where
  khz r = fromMaybe 0.0 (N.fromString r)

-- the kind of a version, by its key: "D" a record, "T" Tidal, "J" files, "A" Apple Music, "Q" Qobuz
kindOf :: VersionX -> String
kindOf v = take 1 v.veKey

-- The version on show. Until the album's details are there, what the album's row says of its
-- lead version; of another version its key alone.
versionOnShow :: Album -> Maybe AlbumXJ -> String -> VersionX
versionOnShow a mx key = case mx >>= \x -> find (\v -> v.veKey == key) x.xvers of
  Just v -> v
  Nothing | key == a.albumID ->
    blank { veHeld = true, veTitle = a.albumTitle, veArtist = a.albumArtist, veFormat = a.albumFormat, veUrl = a.albumURL
          , veCover = a.albumCover, veReleased = a.albumReleased
          , veGone = tidal && gone, vePlays = tidal && not gone }
  _ -> blank
  where
  tidal = take 1 key == "T"
  gone = elem "tidal.gone" a.albumTags
  blank =
    { veKey: key, veHeld: false, veMember: false, veTitle: "", veArtist: "", veFormat: "", veUrl: "", veCover: "", veReleased: "", veAdded: ""
    , veTracks: Nothing, veSecs: Nothing, veSecsFrom: Nothing, veQuality: Nothing, veLabel: Nothing, veKind: Nothing, veExplicit: false
    , veFav: false, veGone: false, veGoneSince: Nothing, veLater: false, vePlays: false, vePlace: Nothing, veStorage: "" }

-- The version of the best quality among those the player can play (a Tidal edition not gone
-- from Tidal, files whose folder the player has; a record is not played): on a tie Tidal,
-- of its editions a favourite (LATB 12-24), then the album's lead. Nothing: none plays.
bestVersion :: AlbumXJ -> Maybe VersionX
bestVersion x = best score (filter _.vePlays x.xvers)
  where
  score v = rankOf v * 8 + (if kindOf v == "T" then 4 else 0) + (if v.veFav then 2 else 0) + (if v.veKey == x.xid then 1 else 0)

-- An album opened from a list of one kind of version ("T": Tidal; "J": the server, or one of
-- its storage locations) starts on that kind (LATB 12-24): the edition or file album of the
-- best quality (a favourite on a tie), one gone from Tidal only if there is no other
bestOfKind :: String -> String -> AlbumXJ -> Maybe VersionX
bestOfKind kind storage x = best score (filter (\v -> kindOf v == kind && (storage == "" || v.veStorage == storage)) x.xvers)
  where
  score v = rankOf v * 2 + (if v.veFav then 1 else 0) + (if v.veGone then 0 else 20)

rankOf :: VersionX -> Int
rankOf v = case v.veQuality of
  Just q -> qualityRank q
  Nothing -> 0

-- the first of those with the highest score
best :: (VersionX -> Int) -> Array VersionX -> Maybe VersionX
best score = foldl better Nothing
  where
  better acc v = case acc of
    Just b | score b >= score v -> Just b
    _ -> Just v
