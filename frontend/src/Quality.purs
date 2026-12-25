module Quality (
  versionOnShow
, kindOf
, bestVersion
) where

-- docs/album-layer-plan.md › Slice 9: the album page starts on the playable version of the
-- best quality. How good a quality is, the backend says (veRank; its Quality.hs): Hi-Res ›
-- lossless › lossy › not known.

import Prelude

import Data.Array (elem, filter, find, foldl)
import Data.Maybe (Maybe(..))
import Data.String (take)

import Types (Album, AlbumXJ, VersionX)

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
    , veTracks: Nothing, veSecs: Nothing, veSecsFrom: Nothing, veQuality: Nothing, veRank: 0, veLabel: Nothing, veKind: Nothing, veExplicit: false
    , veFav: false, veGone: false, veGoneSince: Nothing, veLater: false, vePlays: false, vePlace: Nothing, veStorage: "" }

-- The version of the best quality among those the player can play (a Tidal edition not gone
-- from Tidal, files whose folder the player has; a record is not played): on a tie Tidal,
-- of its editions a favourite (LATB 12-24), then the album's lead. Nothing: none plays.
bestVersion :: AlbumXJ -> Maybe VersionX
bestVersion x = best score (filter _.vePlays x.xvers)
  where
  score v = v.veRank * 8 + (if kindOf v == "T" then 4 else 0) + (if v.veFav then 2 else 0) + (if v.veKey == x.xid then 1 else 0)

-- the first of those with the highest score
best :: (VersionX -> Int) -> Array VersionX -> Maybe VersionX
best score = foldl better Nothing
  where
  better acc v = case acc of
    Just b | score b >= score v -> Just b
    _ -> Just v
