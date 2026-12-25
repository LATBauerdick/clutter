{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- clutter's Apple Music album store (scripts/update-apple-albums.py; docs/apple-music-plan.md):
-- what Apple's public lookup says of the Apple Music albums clutter knows by id. They are
-- versions with details of their own, but mostly no rows: an album's row is a record, a Tidal or a
-- file album (Env.appleR beside Env.baseR), and an Apple Music album only where clutter holds
-- nothing else of the album (Collection.appleOnly, LATB 2026-12-25). A missing or unreadable
-- store means no details.
module FromApple (
  AppleAlbum (..),
  appleStorePath,
  readAppleStore,
  appleAlbums,
  appleDropped,
) where

import Data.Aeson (Value, eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Relude
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO (hPutStrLn)
import Types (Album (..), AlbumKey (..), ArtistRef (..), TagFolder (..))

data AppleAlbum = AppleAlbum
  { apAlbum :: Maybe Album -- Nothing: Apple never answered for this id
  , apTracks :: Maybe Int
  , apCopyright :: Maybe Text
  , apReleased :: Maybe Text -- "1971-07-01"
  , apKind :: Maybe Text -- "EP", "Single"
  , apExplicit :: Bool
  , apGone :: Maybe Text -- since when Apple does not have it any more
  , apDropped :: Bool -- removed from clutter by hand
  }

-- CLUTTER_APPLE_ALBUMS, else ~/Sync/clutter/apple-albums.json
appleStorePath :: IO FilePath
appleStorePath =
  lookupEnv "CLUTTER_APPLE_ALBUMS" >>= \case
    Just f | not (null f) -> pure f
    _ -> do
      home <- fromMaybe "." <$> lookupEnv "HOME"
      pure $ home </> "Sync" </> "clutter" </> "apple-albums.json"

readAppleStore :: IO (Map Int AppleAlbum)
readAppleStore = do
  fn <- appleStorePath
  ok <- doesFileExist fn
  if not ok
    then hPutStrLn stderr ("no Apple Music album store at " <> fn) $> M.empty
    else
      eitherDecode <$> readFileLBS fn >>= \case
        Left err -> hPutStrLn stderr ("Apple Music album store " <> fn <> ": " <> err) $> M.empty
        Right v -> do
          let m =
                M.fromList
                  [ (i, a)
                  | (k, e) <- maybe [] M.toList (parseMaybe (withObject "apple store" (.: "albums")) v :: Maybe (Map Text Value))
                  , Just i <- [readMaybe (toString k)]
                  , Just a <- [parseMaybe (entry i) e]
                  ]
          hPutStrLn stderr $ "apple music: " <> show (M.size (appleAlbums m)) <> " albums"
          pure m

-- the albums with details that were not removed from clutter
appleAlbums :: Map Int AppleAlbum -> Map AlbumKey Album
appleAlbums m = M.fromList [(A i, a) | (i, e) <- M.toList m, not (apDropped e), Just a <- [apAlbum e]]

appleDropped :: Map Int AppleAlbum -> Set AlbumKey
appleDropped m = S.fromList [A i | (i, e) <- M.toList m, apDropped e]

entry :: Int -> Value -> Parser AppleAlbum
entry i = withObject "apple entry" $ \o -> do
  gone <- o .:? "gone"
  dropped <- o .:? "dropped"
  mal <- o .:? "album"
  let without = AppleAlbum Nothing Nothing Nothing Nothing Nothing False gone (isJust (dropped :: Maybe Text))
  case mal of
    Nothing -> pure without
    Just al ->
      withObject
        "apple album"
        ( \b -> do
            name <- b .: "collectionName"
            artist <- b .:? "artistName" .!= ""
            date <- fmap (T.take 10) <$> b .:? "releaseDate"
            art <- b .:? "artworkUrl100" .!= ""
            tracks <- b .:? "trackCount"
            copyright <- b .:? "copyright"
            explicit <- b .:? "collectionExplicitness" .!= ("" :: Text)
            let (title, kind) = titleKind name
            pure
              without
                { apAlbum = Just (album i title artist (fromMaybe "" date) (T.replace "/100x100bb." "/320x320bb." art))
                , apTracks = tracks
                , apCopyright = copyright
                , apReleased = date
                , apKind = kind
                , apExplicit = explicit == "explicit"
                }
        )
        al

-- Apple writes the kind into the title: "Come On Pilgrim - EP", "Blue Monday - Single"
titleKind :: Text -> (Text, Maybe Text)
titleKind t = case (T.stripSuffix " - EP" t, T.stripSuffix " - Single" t) of
  (Just x, _) -> (x, Just "EP")
  (_, Just x) -> (x, Just "Single")
  _ -> (t, Nothing)

album :: Int -> Text -> Text -> Text -> Text -> Album
album i title artist date cover =
  Album
    { albumID = A i
    , albumInst = 0
    , albumTitle = title
    , albumArtist = artist
    , albumReleased = date
    , albumCover = cover
    , albumAdded = ""
    , albumFolder = fromEnum TAMusic
    , albumURL = "music://music.apple.com/us/album/" <> show i
    , albumFormat = "Apple Music"
    , albumLookup = Just (A i) -- its own id in the catalogue: what a play of it names (Listened.playEvent)
    , albumLocIdx = Nothing
    , albumLocation = Nothing
    , albumTags = ["provider.applemusic"]
    , albumRating = 0
    , albumPlays = 0
    , albumListenedDates = []
    , albumWikiKeys = ["a:" <> show i]
    , albumWiki = Nothing
    , albumAllMusic = Nothing
    , albumArtists = [ArtistRef{arName = artist, arKey = "", arWiki = Nothing, arAllMusic = Nothing}]
    }
