module RenderPlayer
  ( renderBar, renderNow, hasNow, nowLink, onCd, playerLabel
  ) where

-- Now Playing (docs/node-player-plan.md): the bar at the bottom of every page, and the
-- view that fills the window. A Lyrion player has a better view of its own (Material, plWeb):
-- there the links go to that one, and the bar has a button for clutter's. Both draw state.np, the chosen
-- player's state as /api/nowplaying last gave it. The position moves between two answers
-- without a redraw: GetStuff.setProgress fills every .np-range, .np-line and .np-time.

import Prelude
import Data.Array (filter, find, head, length, mapWithIndex, index)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Data.String.Common (replaceAll)
import Data.String.Pattern (Pattern(..), Replacement(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.UIEvent.KeyboardEvent as KE

import Types (State, Action(..), NowJ)

cls :: forall r i. String -> HP.IProp ( class :: String | r ) i
cls = HP.class_ <<< HH.ClassName

-- something to show: the player answers and has an entry (playing, paused or stopped on it)
hasNow :: State -> Boolean
hasNow state = case state.np of
  Just n -> n.npState /= "off" && n.npTitle /= ""
  Nothing -> false

-- the Node plays one of its own inputs (the CD transport's is the optical one), not its queue
onInput :: NowJ -> Boolean
onInput n = n.npSource == "Capture"

-- the chosen player is the Node and it plays the CD transport: in the chooser "CD", not "Node"
onCd :: State -> Boolean
onCd state = state.player == "node" && map onInput state.np == Just true

-- the chosen player's name as the chooser has it
playerLabel :: State -> String
playerLabel state = if onCd state then "CD" else state.nodeName

-- the chosen player's own Now Playing page, where it has one (Lyrion's Material)
playerWeb :: State -> Maybe String
playerWeb state = case find (\p -> p.plId == state.player) state.players >>= _.plWeb of
  Just url | url /= "" -> Just url
  _ -> Nothing

-- what opens Now Playing: the player's own page in a new tab, else clutter's view
nowLink :: forall m. State -> String -> String -> Array (H.ComponentHTML Action () m) -> H.ComponentHTML Action () m
nowLink state c tip inner = case playerWeb state of
  Just url -> HH.a [ cls c, HP.href url, HP.target "_blank", HP.title tip ] inner
  Nothing -> HH.button [ cls c, HE.onClick \_ -> NowOpen true, HP.title tip ] inner

renderBar :: forall m. State -> H.ComponentHTML Action () m
renderBar state = case state.np of
  Just n | hasNow state ->
    HH.div [ cls "np-bar" ]
      [ HH.div [ cls "np-line" ] []
      , nowLink state "np-open" ("Now playing on " <> state.nodeName) [ coverImg "np-thumb" n.npCover ]
      , HH.div [ cls "np-text" ]
          [ nowLink state "np-title" n.npTitle [ HH.text n.npTitle ]
          , HH.div [ cls "np-sub" ] (byline n)
          ]
      -- what the player says it gets: format, bits and rate, and the bitrate if it has one
      , if n.npQuality == "" then HH.text ""
        else HH.span [ cls "np-qual", HP.title (joinWith " · " (filter (_ /= "") [ n.npSource, n.npQuality ]) <> ", as " <> state.nodeName <> " reports it") ] [ HH.text n.npQuality ]
      , HH.span [ cls "np-time" ] []
      , transport n
      , case playerWeb state of
          Just _ -> HH.button [ cls "np-btn np-list", HE.onClick \_ -> NowOpen true, HP.title "Queue, in clutter", HP.attr (HH.AttrName "aria-label") "Queue, in clutter" ]
                              [ icon "M2 4h12 M2 8h12 M2 12h12" ]
          Nothing -> HH.text ""
      ]
  _ -> HH.text ""

renderNow :: forall m. State -> H.ComponentHTML Action () m
renderNow state
  | not state.npOpen = HH.text ""
  | otherwise =
      HH.div [ cls "np-full", HE.onKeyDown \ev -> if KE.key ev == "Escape" then NowOpen false else NowKey
             , HP.attr (HH.AttrName "role") "dialog", HP.attr (HH.AttrName "aria-label") "Now playing" ]
        [ HH.div [ cls "np-top" ]
            [ HH.span_ [ HH.text (playerLabel state) ]
            , case playerWeb state of
                Just url -> HH.a [ HP.href url, HP.target "_blank" ] [ HH.text "Lyrion ↗" ]
                Nothing -> HH.text ""
            , HH.button [ cls "np-close", HE.onClick \_ -> NowOpen false, HP.title "Close (Esc)", HP.attr (HH.AttrName "aria-label") "Close" ] [ icon "M3.5 3.5l9 9 M12.5 3.5l-9 9" ]
            ]
        , case state.np of
            Just n | hasNow state -> HH.div [ cls "np-body" ] [ playing n, queue n ]
            Just n | n.npState == "off" ->
              HH.p [ cls "np-none", HP.title n.npInfo ] [ HH.text (state.nodeName <> " does not answer.") ]
            Just _ -> HH.p [ cls "np-none" ] [ HH.text ("Nothing in the queue of " <> state.nodeName <> ".") ]
            Nothing -> HH.p [ cls "np-none" ] [ HH.text ("Asking " <> state.nodeName <> "…") ]
        ]
  where
  playing n =
    HH.div [ cls "np-main" ]
      [ coverImg "np-cover" (bigCover n.npCover)
      , HH.h2_ [ HH.text n.npTitle ]
      , HH.p [ cls "np-by" ] (byline n)
      , HH.p [ cls "np-facts" ] [ HH.text (joinWith " · " (filter (_ /= "") [ if onInput n then "" else n.npSource, n.npQuality ])) ]
      , if n.npSeek && n.npLen > 0.0
          then HH.input [ HP.type_ HP.InputRange, cls "np-range", HP.attr (HH.AttrName "aria-label") "Position"
                        , HP.min 0.0, HP.max n.npLen, HE.onValueChange NowSeek ]
          else HH.div [ cls "np-line np-line-in" ] []
      , HH.p [ cls "np-time" ] []
      , HH.div [ cls "np-ctl" ]
          [ transport n
          , HH.button [ cls "np-btn", HE.onClick \_ -> NodeCtl "stop", HP.title "Stop", HP.attr (HH.AttrName "aria-label") "Stop" ] [ icon "M4 4h8v8H4z" ]
          ]
      ]
  queue n =
    HH.div [ cls "np-queue" ] $
      [ HH.h3_ [ HH.text ("Queue · " <> show n.npTotal <> (if n.npTotal == 1 then " track" else " tracks")) ] ]
      <> (join (mapWithIndex (row n) n.npQueue))
      <> (if n.npTotal > length n.npQueue then [ HH.p [ cls "np-more" ] [ HH.text ("and " <> show (n.npTotal - length n.npQueue) <> " more") ] ] else [])
  -- an album's name before its first track; a click on a track plays it
  row n i q =
    (if map _.qiAlbum (index n.npQueue (i - 1)) == Just q.qiAlbum then []
     else [ HH.h4_ [ HH.text (joinWith " — " (filter (_ /= "") [ q.qiAlbum, albumArtist n q ])) ] ])
    <> [ HH.button [ cls (if i == n.npIndex then "np-row np-row-on" else "np-row"), HE.onClick \_ -> NodeCtlTo "jump" i
                   , HP.title "Play from here" ]
           [ HH.span_ [ HH.text q.qiTitle ]
           , HH.small_ [ HH.text (if q.qiSecs > 0 then mmss q.qiSecs else "") ] ] ]
  albumArtist n q = fromMaybe "" (map _.qiArtist (head (filter (\x -> x.qiAlbum == q.qiAlbum) n.npQueue)))

-- artist — album; the album opens its page where clutter knows it
byline :: forall m. NowJ -> Array (H.ComponentHTML Action () m)
byline n =
  [ HH.text (n.npArtist <> (if n.npArtist /= "" && n.npAlbum /= "" then " — " else "")) ]
  <> case n.npKey of
       Just k -> [ HH.a [ HP.href "#", HE.onClick \_ -> NowAlbum k, HP.title "Open the album" ] [ HH.text (if n.npAlbum == "" then "album" else n.npAlbum) ] ]
       Nothing -> [ HH.text n.npAlbum ]

-- ⏮, pause or play (never "toggle": the button does what it shows), ⏭; an input has no tracks
transport :: forall m. NowJ -> H.ComponentHTML Action () m
transport n =
  HH.span [ cls "np-transport" ] (if onInput n then [ playPause ] else
    [ btn "back" "Back: the start of the track, or the one before" "M4 3v10 M13 3L6 8l7 5z"
    , playPause
    , btn "skip" "Next track" "M12 3v10 M3 3l7 5-7 5z"
    ])
  where
  playPause = if n.npState == "play" then btn "pause" "Pause" "M4 3h3v10H4z M9 3h3v10H9z" else btn "play" "Play" "M4 2.5L13 8l-9 5.5z"
  btn cmd tip d = HH.button [ cls ("np-btn np-" <> cmd), HE.onClick \_ -> NodeCtl cmd, HP.title tip, HP.attr (HH.AttrName "aria-label") tip ] [ icon d ]

icon :: forall m. String -> H.ComponentHTML Action () m
icon d =
  HH.elementNS svgNS (HH.ElemName "svg")
    [ HP.attr (HH.AttrName "viewBox") "0 0 16 16", HP.attr (HH.AttrName "aria-hidden") "true" ]
    [ HH.elementNS svgNS (HH.ElemName "path")
        [ HP.attr (HH.AttrName "d") d, HP.attr (HH.AttrName "fill") "currentColor", HP.attr (HH.AttrName "stroke") "currentColor"
        , HP.attr (HH.AttrName "stroke-width") "1.4", HP.attr (HH.AttrName "stroke-linejoin") "round" ] [] ]
  where
  svgNS = HH.Namespace "http://www.w3.org/2000/svg"

coverImg :: forall m. String -> String -> H.ComponentHTML Action () m
coverImg c src = HH.img [ cls c, HP.src (if src == "" then "/icons/no-cover.png" else src), HP.alt "" ]

-- the lists' covers are 320 pixels; Tidal and Jellyfin have the same picture larger
bigCover :: String -> String
bigCover = replaceAll (Pattern "/320x320.jpg") (Replacement "/1280x1280.jpg")
       <<< replaceAll (Pattern "fillWidth=320&fillHeight=320") (Replacement "fillWidth=1200&fillHeight=1200")

mmss :: Int -> String
mmss s = show (s / 60) <> ":" <> (if s `mod` 60 < 10 then "0" else "") <> show (s `mod` 60)
