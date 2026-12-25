{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- What a player is playing, read from its status answer: the pure half of Now Playing
-- (docs/node-player-plan.md). The watchers and routes that ask the players are in App.hs.
-- Two kinds: the Bluesound Node (BluOS, /Status and /Playlist, XML) and the players of a
-- Lyrion server ("status" over its JSON-RPC). Both come out as `Now` and `[QItem]`.
module NowPlaying (
  Now (..),
  QItem (..),
  bluosNow,
  bluosEtag,
  bluosQueue,
  lmsNow,
  lmsQueue,
  lmsTags,
  albumOfNow,
)
where

import Data.Aeson (ToJSON, Value (..))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.Char as Ch
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Relude
import Types (Album (..), AlbumKey (..))

data Now = Now
  { nwState :: Text -- "play", "pause" or "stop"
  , nwSource :: Text -- "Tidal", "Files", or the service's own name
  , nwTitle :: Text
  , nwArtist :: Text
  , nwAlbum :: Text
  , nwSecs :: Double -- position when the player answered
  , nwLen :: Double -- 0: not known (radio)
  , nwCanSeek :: Bool
  , nwQuality :: Text -- "FLAC 24/96" where the player says; else what it does say
  , nwIndex :: Int -- the playing entry of the queue, from 0
  , nwTotal :: Int -- entries in the queue; 0: not known from this answer
  , nwQueueId :: Text -- changes with the queue
  , nwTidalAlbum :: Maybe Int
  , nwTidalCover :: Maybe Text -- the picture's id as in resources.tidal.com/images/<a/b/c/d/e>
  , nwFile :: Maybe Text -- the playing file's path, as the player sees it
  , nwArt :: Text -- the player's own picture: an address, or a path on the player; "" = none
  }
  deriving (Eq, Show)

data QItem = QItem
  { qiTitle :: Text
  , qiArtist :: Text
  , qiAlbum :: Text
  , qiSecs :: Int
  }
  deriving (Eq, Show, Generic)
instance ToJSON QItem

---- BluOS ---------------------------------------------------------------------------------

-- the text of the first <k>…</k>; "" if there is none
tagText :: Text -> Text -> Text
tagText k b = case T.breakOn ("<" <> k <> ">") b of
  (_, rest) | not (T.null rest) -> unescape . fst . T.breakOn "</" $ T.drop (T.length k + 2) rest
  _ -> ""

-- the value of the first k="…"
attrText :: Text -> Text -> Text
attrText k b = case T.breakOn (" " <> k <> "=\"") b of
  (_, rest) | not (T.null rest) -> unescape . T.takeWhile (/= '"') $ T.drop (T.length k + 3) rest
  _ -> ""

unescape :: Text -> Text
unescape = T.replace "&amp;" "&" . T.replace "&apos;" "'" . T.replace "&#39;" "'" . T.replace "&quot;" "\"" . T.replace "&gt;" ">" . T.replace "&lt;" "<"

numT :: Text -> Maybe Double
numT = readMaybe . fix' . toString . T.strip
 where
  fix' s = if "." `isPrefixOf` s then '0' : s else s

intT :: Text -> Int
intT = maybe 0 round . numT

orElse :: Text -> Text -> Text
orElse a b = if T.null a then b else a

bluosEtag :: Text -> Text
bluosEtag = attrText "etag"

bluosNow :: Text -> Either Text Now
bluosNow b
  | not ("<status" `T.isInfixOf` b) = Left ("Node: unexpected answer " <> T.take 200 b)
  | otherwise =
      Right
        Now
          { nwState = case tagText "state" b of
              "play" -> "play"
              "stream" -> "play" -- radio, TIDAL Connect, …
              "pause" -> "pause"
              _ -> "stop"
          , nwSource = case service of
              "LocalMusic" -> "Files"
              s -> tagText "serviceName" b `orElse` s
          , nwTitle = tagText "title1" b `orElse` tagText "name" b
          , nwArtist = tagText "artist" b `orElse` tagText "title2" b
          , nwAlbum = tagText "album" b `orElse` tagText "title3" b
          , nwSecs = fromMaybe 0 (numT (tagText "secs" b))
          , nwLen = fromMaybe 0 (numT (tagText "totlen" b))
          , nwCanSeek = tagText "canSeek" b == "1"
          , nwQuality = bluosQuality (tagText "streamFormat" b) (tagText "quality" b)
          , nwIndex = intT (tagText "song" b)
          , nwTotal = 0
          , nwQueueId = tagText "pid" b
          , nwTidalAlbum = if service == "Tidal" then readMaybe (toString (tagText "albumid" b)) else Nothing
          , nwTidalCover = Nothing
          , nwFile = if service == "LocalMusic" && not (T.null fn) then Just fn else Nothing
          , nwArt = tagText "image" b
          }
 where
  service = tagText "service" b
  fn = tagText "fn" b

-- "FLAC 96000/24/2" -> "FLAC 24/96"; the Node also sends "FLAC 24/96" itself, which stays
-- (12-24); without either the quality class the queue shows
bluosQuality :: Text -> Text -> Text
bluosQuality fmt q = case words fmt of
  [codec, r] | (rate : bits : _) <- T.splitOn "/" r, Just hz <- numT rate, hz >= 1000 -> codec <> " " <> bits <> "/" <> kHz hz
  _ -> if not (T.null fmt) then fmt else case q of
    "cd" -> "CD quality"
    "hd" -> "Hi-res"
    "" -> ""
    _ | "mqa" `T.isPrefixOf` q -> "MQA"
      | Just bps <- numT q -> if bps < 1000 then "" else show (round (bps / 1000) :: Int) <> " kbps"
      | otherwise -> q

-- 44100 -> "44.1", 96000 -> "96"
kHz :: Double -> Text
kHz hz = let t = show (hz / 1000) in fromMaybe t (T.stripSuffix ".0" t)

bluosQueue :: Text -> [QItem]
bluosQueue b =
  [ QItem (tagText "title" s) (tagText "art" s) (tagText "alb" s) (intT (tagText "time" s))
  | s <- drop 1 (T.splitOn "<song " b)
  ]

---- Lyrion --------------------------------------------------------------------------------

-- artist, album, duration, url, artwork_url, coverid, samplerate, samplesize, type, remote_title,
-- bitrate
lmsTags :: Text
lmsTags = "tags:alduKcTIoNr"

str :: Text -> KM.KeyMap Value -> Text
str k o = case KM.lookup (fromString (toString k)) o of
  Just (String t) -> t
  Just (Number n) -> let t = show (realToFrac n :: Double) in fromMaybe t (T.stripSuffix ".0" t)
  _ -> ""

loopOf :: Value -> [KM.KeyMap Value]
loopOf = \case
  Object o | Just (Array xs) <- KM.lookup "playlist_loop" o -> [x | Object x <- toList xs]
  _ -> []

-- from ["status","-","1",lmsTags]: the current entry alone
lmsNow :: Value -> Either Text Now
lmsNow v = case v of
  Object o | KM.member "mode" o || KM.member "player_name" o ->
    let t = fromMaybe mempty (viaNonEmpty head (loopOf v))
        url = str "url" t
        art = str "artwork_url" t
        cover = str "coverid" t
        field k = fromMaybe 0 (numT (str k o))
     in Right
          Now
            { nwState = case str "mode" o of
                "play" -> "play"
                "pause" -> "pause"
                _ -> "stop"
            , nwSource = lmsSource url
            , nwTitle = str "title" t `orElse` str "current_title" o
            , nwArtist = str "artist" t
            , nwAlbum = str "album" t `orElse` str "remote_title" t
            , nwSecs = field "time"
            , nwLen = fromMaybe 0 (numT (str "duration" t))
            , nwCanSeek = str "can_seek" o == "1"
            , nwQuality = lmsQuality (str "type" t) (numT (str "samplerate" t)) (str "samplesize" t) (str "bitrate" t)
            , nwIndex = intT (str "playlist_cur_index" o)
            , nwTotal = intT (str "playlist_tracks" o)
            , nwQueueId = str "playlist_timestamp" o <> "/" <> str "playlist_tracks" o
            , nwTidalAlbum = Nothing -- its TIDAL plugin does not say
            , nwTidalCover = if "tidal://" `T.isPrefixOf` url then tidalCover (urlDecode art) else Nothing
            , nwFile = urlDecode <$> T.stripPrefix "file://" url
            , nwArt = if not (T.null art) then art else if T.null cover then "" else "/music/" <> cover <> "/cover.jpg"
            }
  _ -> Left "Lyrion: unexpected status"

lmsSource :: Text -> Text
lmsSource url
  | "tidal://" `T.isPrefixOf` url = "Tidal"
  | "qobuz://" `T.isPrefixOf` url = "Qobuz"
  | "file://" `T.isPrefixOf` url = "Files"
  | "http" `T.isPrefixOf` url = "Stream"
  | otherwise = T.toTitle (fst (T.breakOn "://" url))

-- "FLAC 24/96 · 2304 kbps": the bitrate where Lyrion has one ("2304kb/s VBR"; for Tidal it says
-- "0" or repeats the format)
lmsQuality :: Text -> Maybe Double -> Text -> Text -> Text
lmsQuality ty mhz bits rate = T.intercalate " · " (filter (not . T.null) [format, kbps])
 where
  kbps = case T.breakOn "kb" (T.toLower rate) of
    (n, rest) | not (T.null rest), Just k <- numT (T.strip n), k > 0 -> show (round k :: Int) <> " kbps"
    _ -> ""
  format = case mhz of
    Just hz
      | hz >= 2822400 -> "DSD" <> show (round (hz / 44100) :: Int)
      | hz > 0 -> codec <> " " <> (if T.null bits || bits == "0" then kHz hz <> " kHz" else bits <> "/" <> kHz hz)
    _ -> codec
  codec = case T.toLower ty of
    "flc" -> "FLAC"
    "alc" -> "ALAC"
    "alcx" -> "ALAC"
    _ -> T.toUpper ty

-- ".../images/8c7271a7/e359/4457/9401/0c256faf3140/1280x1280.jpg" -> "8c7271a7/e359/…"
tidalCover :: Text -> Maybe Text
tidalCover u = case T.breakOn "resources.tidal.com/images/" u of
  (_, rest) | not (T.null rest) ->
    let ps = take 5 . drop 2 $ T.splitOn "/" rest
     in if length ps == 5 then Just (T.intercalate "/" ps) else Nothing
  _ -> Nothing

lmsQueue :: Value -> [QItem]
lmsQueue v = [QItem (str "title" t) (str "artist" t) (str "album" t `orElse` str "remote_title" t) (intT (str "duration" t)) | t <- loopOf v]

urlDecode :: Text -> Text
urlDecode = decodeUtf8 . BS.pack . go . BS.unpack . encodeUtf8
 where
  go (37 : a : b : xs) | Just x <- hex a, Just y <- hex b = (x * 16 + y) : go xs
  go (x : xs) = x : go xs
  go [] = []
  hex w = let c = Ch.chr (fromIntegral w) in if Ch.isHexDigit c then Just (fromIntegral (Ch.digitToInt c)) else Nothing

---- which of clutter's albums it is ---------------------------------------------------------

-- The version that plays, as a key clutter's album page opens: a Tidal album by its id
-- (the Node says it) or by its cover (Lyrion does not say the id, but its picture has
-- Tidal's picture id, which clutter's cover address has too); files by their folder
-- (`paths`: Jellyfin id -> folder). Else an album of the same title and artist.
albumOfNow :: Map AlbumKey Album -> Map Text Text -> Now -> Maybe AlbumKey
albumOfNow am paths n = case nwTidalAlbum n of
  Just t -> Just (T t)
  Nothing -> byCover <|> byFolder <|> byName
 where
  byCover = do
    c <- nwTidalCover n
    let hits = [a | a <- M.elems am, isTidal (albumID a), c `T.isInfixOf` albumCover a]
    albumID <$> (find (\a -> same (albumTitle a) (nwAlbum n)) hits <|> viaNonEmpty head hits)
  byFolder = nwFile n >>= folderAlbum paths
  byName
    | T.null (nwAlbum n) || T.null (nwArtist n) = Nothing
    | otherwise = albumID <$> find (\a -> same (albumTitle a) (nwAlbum n) && same (albumArtist a) (nwArtist n)) (M.elems am)
  same a b = T.toCaseFold (T.strip a) == T.toCaseFold (T.strip b)
  isTidal = \case T _ -> True; _ -> False

-- The file album a playing file belongs to. Jellyfin and the player see the same folders
-- under different roots ("/media/music/Music/x/y", "/var/mnt/umini-mediamusicMusic/x/y"), so
-- the folders are compared from their ends: the album's folder is the file's or up to two
-- above it (a "CD 1" folder), and the one with most folder names in common wins. Two equally
-- good ones: not known.
folderAlbum :: Map Text Text -> Text -> Maybe AlbumKey
folderAlbum paths file = case sortOn (Down . fst) scored of
  ((s, j) : rest) | all ((< s) . fst) rest -> Just (J j)
  _ -> Nothing
 where
  comps = reverse . filter (not . T.null) . T.splitOn "/"
  dir = drop 1 (comps file)
  ups = filter (not . null) [drop k dir | k <- [0 .. 2]]
  names = mapMaybe (viaNonEmpty head) ups
  scored =
    [ (s, j)
    | (j, p) <- M.toList paths
    , let c = comps p
    , maybe False (`elem` names) (viaNonEmpty head c)
    , let s = foldl' max 0 (map (common c) ups)
    , s > 0
    ]
  common a b = length (takeWhile id (zipWith (==) a b)) :: Int
