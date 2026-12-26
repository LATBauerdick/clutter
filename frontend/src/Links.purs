-- What a pasted link or id names: the loupe's box, "?open=" and the box "Add a version".
module Links (streamLinkId, trackLinkId, looksLikeId, Added(..), addedOf) where

import Prelude
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (contains, stripPrefix, length, toLower, trim)
import Data.String (take, drop, split) as S
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.String.Common (replaceAll)
import Data.Array (filter, last, length) as A
import Data.String.CodeUnits (takeWhile) as CU
import Data.Foldable (all, any)
import Data.String.CodeUnits (toCharArray)

-- a pasted stream link → its id, anything else unchanged (the links Collection.parseStreamRef
-- takes on the server): https://tidal.com/album/378695864/u, https://listen.tidal.com/album/…,
-- https://tidal.com/browse/album/…?u, tidal://album/… → T…;
-- https://music.apple.com/us/album/before-the-flood/399275146?i=…, music://…, itunes.apple.com/…/id… → A…;
-- https://www.qobuz.com/us-en/album/<title>/<id>, https://open.qobuz.com/album/<id> → Q…
streamLinkId :: String -> String
streamLinkId q =
  let low = toLower q
      path = CU.takeWhile (\c -> c /= '?' && c /= '#') q
      pieces = A.filter (_ /= "") (S.split (Pattern "/") path)
      isDigit c = c >= '0' && c <= '9'
      digitsOf = CU.takeWhile isDigit
      unId p = fromMaybe p (stripPrefix (Pattern "id") p)
      isAppleId p = unId p /= "" && all isDigit (toCharArray (unId p))
      tidalParts = S.split (Pattern "album/") path
  in if contains (Pattern "qobuz.com") low then maybe q ("Q" <> _) (A.last pieces)
     else if (contains (Pattern "tidal.com") low || S.take 8 low == "tidal://") then
       case A.last tidalParts of
         Just rest | A.length tidalParts > 1 && digitsOf rest /= "" -> "T" <> digitsOf rest
         _ -> q
     else if contains (Pattern "music.apple.com") low || contains (Pattern "itunes.apple.com") low
             || S.take 8 low == "music://" then
       maybe q (\p -> "A" <> unId p) (A.last (A.filter isAppleId pieces))
     else q

-- the id of a Tidal track link (…/track/<id>, no album in it); "" for anything else
trackLinkId :: String -> String
trackLinkId q =
  let parts = S.split (Pattern "track/") q
      digitsOf = CU.takeWhile (\c -> c >= '0' && c <= '9')
  in if (contains (Pattern "tidal.com") (toLower q) || S.take 8 (toLower q) == "tidal://") && not (looksLikeId (streamLinkId q)) && A.length parts > 1
       then maybe "" digitsOf (A.last parts) else ""

-- shaped like an album key: D/T/A and digits (a record, a Tidal or an Apple Music album),
-- C and six lower-case letters or digits (an album), J and 32 hex digits (a file album)
looksLikeId :: String -> Boolean
looksLikeId q = case S.take 1 q of
  "D" -> digits
  "T" -> digits
  "A" -> digits
  "Q" -> length q > 1 && all (\c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '-' || c == '_') rest
  "C" -> (length q == 7 || length q == 9) && all (\c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')) rest
  "J" -> length q == 33 && all (\c -> (c >= 'a' && c <= 'f') || (c >= '0' && c <= '9')) rest
  _ -> false
  where
  rest = toCharArray (S.drop 1 q)
  digits = length q > 1 && all (\c -> c >= '0' && c <= '9') rest

-- What the box "Add a version" holds (LATB 12-25: one box for words, ids and links)
data Added
  = Words
  | Stream String -- T<id>, A<id>, Q<id>
  | Reference String -- a Discogs release or master, as /api/albumref takes it
  | NoAlbum -- a link, but to nothing that can be added

derive instance eqAdded :: Eq Added

-- Words, unless it is plainly an id or a link: "M83", "A1" and "Queen" are words, so an id
-- without a link needs five digits (a Qobuz id twelve characters, one of them a digit; a Discogs
-- id fewer only in the brackets Discogs shows, "[r123]").
addedOf :: String -> Added
addedOf raw = held
  where
  held | discogs = Reference (fromMaybe q code)
       | looksLikeId id && (isLink || longId) = Stream id
       | isLink = NoAlbum
       | otherwise = Words
  q = trim raw
  low = toLower q
  id = streamLinkId q
  isLink = contains (Pattern "://") q || any (\h -> contains (Pattern h) low) [ "tidal.com/", "music.apple.com/", "itunes.apple.com/", "qobuz.com/", "discogs.com/" ]
  longId = case S.take 1 id of
    "T" -> length id > 5
    "A" -> length id > 5
    "Q" -> length id > 12 && any (\c -> c >= '0' && c <= '9') (toCharArray id)
    _ -> false
  discogs = contains (Pattern "discogs.com/") low || S.take 8 low == "release/" || S.take 7 low == "master/" || isJust code
  -- D<id> (r<id>) a release, m<id> a master; the code Discogs shows on a page, "[r123]" /
  -- "[m456]", also as "D[r123]"
  bracket = contains (Pattern "[") low && contains (Pattern "]") low
  bare = replaceAll (Pattern "[") (Replacement "") (replaceAll (Pattern "]") (Replacement "") (replaceAll (Pattern " ") (Replacement "") low))
  short = if S.take 2 bare == "dr" || S.take 2 bare == "dm" then S.drop 1 bare else bare
  number = S.drop 1 short
  code = if any (_ == S.take 1 short) [ "d", "r", "m" ] && number /= "" && all (\c -> c >= '0' && c <= '9') (toCharArray number)
            && (bracket || (length number >= 5 && not (contains (Pattern " ") q)))
         then Just short else Nothing
