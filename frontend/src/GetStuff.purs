module GetStuff ( confirmBox
  , placeBox
  , getNow
                , getUrl
                , postStrings
                , _encodeURIComponent
                , pushHistory
                , takeOpenParam
                , historyBack
                , historyForward
                , initHistory
                , onPopState
                , onNearBottom
                , focusSel
                , minutesSince
                , isClamped
                , saveView
                , saveSetting
                , loadSetting
                , loadView
                , setProgress
                , isHidden
                , listenSignal
                ) where

import Prelude
import Affjax.Node as AN
import Affjax.ResponseFormat as ResponseFormat
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Data.Maybe (Maybe(..), fromMaybe)
import Affjax.RequestBody as RequestBody
import Data.Argonaut.Encode (encodeJson)
import Effect.Now (nowDateTime, getTimezoneOffset)
import Data.DateTime (DateTime, adjust)
import Data.Time.Duration (negateDuration)
import Effect.Class (liftEffect)

getNow :: Aff DateTime
getNow = do
  utc <- liftEffect nowDateTime
  dt <- liftEffect getTimezoneOffset
  pure $ fromMaybe utc $ adjust (negateDuration dt) utc

getUrl :: String -> Aff String
getUrl url = do
  result <- AN.get ResponseFormat.string url
  pure case result of
           Left err -> "GET / api response failed to decode: " <> AN.printError err
           Right response -> response.body

-- POST a list of strings as a JSON array (many album keys do not fit in a URL)
postStrings :: String -> Array String -> Aff String
postStrings url xs = do
  result <- AN.post ResponseFormat.string url (Just (RequestBody.json (encodeJson xs)))
  pure case result of
           Left err -> "POST / api response failed to decode: " <> AN.printError err
           Right response -> response.body

foreign import _encodeURIComponent :: String -> String

-- browser history, so that Back returns to the view before (AlbumComponent keeps the views)
-- every entry carries its index, so that a move is known to be Back or Forward
foreign import initHistory :: Effect Unit
foreign import pushHistory :: Int -> Effect Unit
-- ?open=<id or stream link> in the page's address, taken out of it; "" if none
foreign import takeOpenParam :: Effect String
foreign import historyBack :: Effect Unit
foreign import historyForward :: Effect Unit
foreign import onPopState :: (Int -> Effect Unit) -> Effect Unit
-- the page scrolled to within a screen or two of its end (a long list draws more cards)
foreign import onNearBottom :: Effect Unit -> Effect Unit
-- focus the first element matching a CSS selector, once it is drawn
foreign import focusSel :: String -> Effect Unit

-- whole minutes since a time in the play log; -1 if it is none
foreign import minutesSince :: String -> Effect Int

-- is the element (a CSS selector) cut off by its line clamp?
foreign import isClamped :: String -> Effect Boolean

-- the last view shown, in this browser's storage ("" if none or storage is off)
foreign import saveView :: String -> Effect Unit
foreign import loadView :: Effect String

-- the player's position: seconds, length (0: not known), is it playing. Drawn into every
-- .np-range, .np-line and .np-time, and moved on every half second while it plays
foreign import setProgress :: Number -> Number -> Boolean -> Effect Unit
-- is the page in a tab nobody sees?
foreign import isHidden :: Effect Boolean
-- the server's word to this page: an album to show, the lists changed
foreign import listenSignal :: String -> (String -> Effect Unit) -> Effect Unit -> Effect Unit

-- "are you sure?" in a box of clutter's own: true for OK
confirmBox :: String -> Aff Boolean
confirmBox msg = makeAff \answer -> confirmImpl msg (answer <<< Right) $> nonCanceler

-- the name and group of a place, asked for in the same box; Nothing: Cancel
placeBox :: { title :: String, name :: String, group :: String, groups :: Array String } -> Aff (Maybe { name :: String, group :: String })
placeBox q = makeAff \answer -> placeImpl Nothing Just q (answer <<< Right) $> nonCanceler

foreign import placeImpl :: (forall a. Maybe a) -> (forall a. a -> Maybe a) -> { title :: String, name :: String, group :: String, groups :: Array String } -> (Maybe { name :: String, group :: String } -> Effect Unit) -> Effect Unit

foreign import confirmImpl :: String -> (Boolean -> Effect Unit) -> Effect Unit

foreign import saveSetting :: String -> String -> Effect Unit
foreign import loadSetting :: String -> Effect String
