{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- The album strips of the album page, from what the server already holds: more by the
-- album's artists, and similar albums that have not been played for long. Albums, not
-- versions (slice 13d): each once, by its id, with its lead's face; the page's own album in
-- none of them. Pure; nothing is fetched.
module Related (
  AlbumRef (..),
  Related (..),
  noRelated,
  related,
) where

import Data.Aeson (ToJSON)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Relude
import Types (Album (..), AlbumKey, ArtistRef (..), Layer, nameOf, rowOf, versionsOfKey)

-- an album in a strip: enough to draw a card and to open the album
data AlbumRef = AlbumRef
  { rId :: AlbumKey -- the album's id
  , rTitle :: Text
  , rArtist :: Text
  , rCover :: Text
  , rYear :: Text
  , rFormat :: Text
  , rNote :: Text -- "last played 2023-04-11", or ""
  }
  deriving (Show, Generic)
instance ToJSON AlbumRef

data Related = Related
  { relByArtist :: [AlbumRef] -- other albums that share an artist, oldest first
  , relSimilar :: [AlbumRef] -- same genre, most shared styles first, then longest not played
  , relSimilarName :: Text -- the genre those were picked by, "" if none
  }
  deriving (Show, Generic)
instance ToJSON Related

noRelated :: Related
noRelated = Related [] [] ""

maxByArtist, maxSimilar :: Int
maxByArtist = 24
maxSimilar = 12

-- a: the album's row
related :: Layer -> Map AlbumKey Album -> Album -> Related
related ly am a =
  Related
    { -- if there are too many, those that share most artists; shown oldest first
      relByArtist = ref <$> sortOn albumReleased (take maxByArtist (sortOn (Down . sharedArtists) byArtist))
    , relSimilar = ref <$> take maxSimilar (sortOn (\b -> (Down (sharedStyles b), lastPlay b)) similar)
    , relSimilarName = fromMaybe "" genre
    }
 where
  -- the strips show the collection: not the inbox, not what was marked "not for me"
  -- (docs/jellyfin-plan.md, "Membership")
  others =
    [ b
    | (k, b) <- M.toList am
    , "collection.in" `elem` albumTags b
    , rowOf ly k == k
    , nameOf ly k /= nameOf ly (albumID a)
    ]

  -- the artists of all its versions, by their store key and by name, so a Tidal album meets
  -- the Discogs releases
  artistIds b = S.unions (map ofVersion (b : mapMaybe (`M.lookup` am) (versionsOfKey ly (albumID b))))
  ofVersion b =
    S.fromList $
      [k | r <- albumArtists b, let k = arKey r, k /= ""]
        <> [n | r <- albumArtists b, let n = T.toCaseFold (arName r), n `notElem` ["", "various", "various artists"]]
  myArtists = artistIds a
  sharedArtists b = S.size (S.intersection myArtists (artistIds b))
  byArtist = [b | b <- others, sharedArtists b > 0]

  -- genre tags are "genre.<name>"; Discogs styles are the tags without a dot
  genre = find ("genre." `T.isPrefixOf`) (albumTags a)
  styles b = S.fromList [t | t <- albumTags b, not (T.any (== '.') t)]
  myStyles = styles a
  sharedStyles b = S.size (S.intersection myStyles (styles b))
  lastPlay b = fromMaybe "" (viaNonEmpty head (albumListenedDates b)) -- newest first
  similar =
    [ b
    | Just g <- [genre]
    , b <- others
    , g `elem` albumTags b
    , not (null (albumListenedDates b))
    , sharedArtists b == 0
    ]

  ref b =
    AlbumRef
      { rId = nameOf ly (albumID b)
      , rTitle = albumTitle b
      , rArtist = case filter (not . T.null) (arName <$> albumArtists b) of
          [] -> albumArtist b
          ns -> T.intercalate ", " ns
      , rCover = albumCover b
      , rYear = let y = T.take 4 (albumReleased b) in if y == "0" then "" else y -- Discogs: 0 = no year
      , rFormat = albumFormat b
      , rNote = case albumListenedDates b of
          (d : _) -> "last played " <> T.take 10 d
          [] -> ""
      }
