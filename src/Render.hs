{-# LANGUAGE ExtendedDefaultRules #-}

-- What the server writes itself: the page that loads the app (static/index.js draws the rest),
-- and the two texts of "Album Played", the note and the Day One entry.
module Render (renderApp, renderAlbumText, renderAlbumJournal) where

import qualified Data.Text as T (intercalate, replace)
import Data.Time (ZonedTime, defaultTimeLocale, formatTime)
import qualified Lucid as L
import Relude
import Types (Album (..), AlbumKey (..))

renderApp :: Text -> L.Html ()
renderApp t =
  L.html_ $ do
    L.head_ $ do
      L.title_ $ L.toHtml t
      L.meta_ [L.charset_ "utf-8"]
      L.link_ [L.rel_ "icon", L.href_ "/icons/vinyl-icon.png"]
      L.link_ [L.rel_ "stylesheet", L.href_ "/bootstrap.min.css"]
      L.meta_ [L.name_ "viewport", L.content_ "width=device-width, initial-scale=1.0"]
      L.meta_ [L.httpEquiv_ "X-UA-Compatible", L.content_ "ie=edge"]
      L.link_ [L.rel_ "stylesheet", L.href_ "/style.css"]
    L.body_ $ do
      L.div_ [L.id_ "container"] ""
      L.script_ [L.type_ "module", L.src_ "/index.js"] ("" :: Text)

-- the note of Album Played: its file name first, then the lines
-- vs: the album's versions, for the links to its Tidal and Apple Music album
renderAlbumText :: [AlbumKey] -> Album -> ZonedTime -> [Text]
renderAlbumText vs a now = txts
 where
  (mtidal, mapple) = streams vs
  ttl = T.replace ":" "_" . T.replace "/" "·" $ albumArtist a <> " – " <> albumTitle a
  dt :: Text
  dt = toText $ formatTime defaultTimeLocale "%y%m%d" now
  dtl = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M" now
  fn = dt <> "-" <> ttl
  txts =
    [ fn
    , "---" :: Text
    , toText $ "date: " <> dtl
    , toText $ "title: " <> ttl
    , "---" :: Text
    , toText ("### " <> albumArtist a <> " – " <> albumTitle a)
    , toText ("[![](" <> albumCover a <> ")][1] ")
    , " "
    , -- icon with link to album page
      toText ("[1]: " <> albumURL a)
    , maybe "" ("[2]: https://music.apple.com/us/album/" <>) mapple
    , maybe "" ("[3]: https://listen.tidal.com/album/" <>) mtidal
    , case mapple of
        Nothing -> ""
        Just _ -> toText ("[![[attachments/am-is.png]]][2]" :: Text)
    , case mtidal of
        Nothing -> ""
        Just _ -> toText ("[![[attachments/tidal-is.png]]][3]" :: Text)
    , -- embeded player for album
      case mapple of
        Nothing -> ""
        Just amid -> toText ("<iframe allow=\"autoplay *; encrypted-media *; fullscreen *\" frameborder=\"0\" height=\"450\" style=\"width:100%;max-width:660px;overflow:hidden;background:transparent;\" sandbox=\"allow-forms allow-popups allow-same-origin allow-scripts allow-storage-access-by-user-activation allow-top-navigation-by-user-activation\" src=\"https://embed.music.apple.com/us/album/turn-blue/" <> amid <> "\"></iframe>")
    , case mtidal of
        Nothing -> ""
        Just tid -> toText ("<div style=\"position: relative; padding-bottom: 100%; height: 0; overflow: hidden; max-width: 100%;\"><iframe src=\"https://embed.tidal.com/albums/" <> tid <> "?layout=gridify\" frameborder= \"0\" allowfullscreen style=\"position: absolute; top: 0; left: 0; width: 100%; height: 1px; min-height: 100%; margin: 0 auto;\"></iframe></div>")
    ]

-- the Tidal and the Apple Music album to link to, of an album's versions (the best first)
streams :: [AlbumKey] -> (Maybe Text, Maybe Text)
streams vs = (viaNonEmpty head [show n | T n <- vs], viaNonEmpty head [show n | A n <- vs])

-- the Day One entry: the cover's address first, then the text
renderAlbumJournal :: [AlbumKey] -> Album -> [Text]
renderAlbumJournal vs a = txts
 where
  (mtidal, mapple) = streams vs
  -- the album where it is: Discogs (only for a Discogs release), Tidal, Apple Music
  links =
    [ "[Discogs](https://www.discogs.com/release/" <> show i <> ")" | D i <- [albumID a] ]
      <> [ "[Tidal](https://listen.tidal.com/album/" <> t <> ")" | Just t <- [mtidal] ]
      <> [ "[Apple Music](https://music.apple.com/us/album/" <> am <> ")" | Just am <- [mapple] ]
  txts =
    [ toText (albumCover a)
    , toText (albumArtist a <> " – " <> albumTitle a <> "<br>")
    , T.intercalate " · " links
    ]
