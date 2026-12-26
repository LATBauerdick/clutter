{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- "Find on Tidal" on the album page (~/aiws/clutter/docs/tidal-search-plan.md, 2026-12-25):
-- Tidal's own catalogue, asked with the login in tok.json, only on a click.
--
-- An edition that is gone from Tidal is asked for by its barcode first: Tidal often has the
-- same release again under a new id, and then nothing else is asked. Else the words, one
-- question at a time, at most four: Tidal answers with nothing to a long
-- Discogs title ("Klavierkonzerte Nos. 20 & 25 = Piano Concertos …"), so the queries are
-- short -- a composer's surname with a performer, the first part of the title -- and the
-- hits of all of them are put in one order: title and performer decide, the same number of
-- tracks and the same length help a little. (Measured on 107 records with a known Tidal
-- album: it, or one of the same tracks and length, was among the first five for 103.)
module TidalSearch (
  Want (..),
  Hit (..),
  Kind (..),
  findOnTidal,
  -- the words and the order, also for Apple's catalogue (AppleSearch)
  queries,
  score,
  related,
  kindOfHit,
  below,
  uniqHits,
  folded,
) where

import Control.Concurrent (threadDelay)
import Data.Aeson (Value, eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.Char as Ch
import Data.List (partition)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Details (qualityText)
import Relude
import Tracks (TSession, newTidal, tidalGet, tidalGetUrl)

-- what is looked for
data Want = Want
  { waArtists :: [Text]
  , waTitle :: Text
  , waTracks :: Maybe Int
  , waSecs :: Maybe Int
  , waBarcodes :: [Text] -- of its gone Tidal editions
  }
  deriving (Show)

-- an album at Tidal, or at Apple Music (AppleSearch)
data Hit = Hit
  { hiId :: Int
  , hiTitle :: Text
  , hiArtists :: [Text]
  , hiReleased :: Text
  , hiTracks :: Int
  , hiSecs :: Int
  , hiQuality :: Maybe Text
  , hiCover :: Maybe Text
  , hiExplicit :: Bool
  , hiCleaned :: Bool -- Apple says so itself
  , hiUpc :: Text
  , hiStreams :: Bool
  }
  deriving (Show)

-- Which kind of edition (LATB 2026-12-25: he wants to see the versions Tidal has, usually not
-- the special editions, and never radio edits): said beside the hit, and further down the list
data Kind = Plain | Special | Edited | Clean
  deriving (Eq, Show)

-- hs: all the hits. Clean: the same album is there marked explicit, and this one is not
kindOfHit :: [Hit] -> Hit -> Kind
kindOfHit hs h
  | any (`T.isInfixOf` t) [" radio edit", " radio version", " radio mix", " edited", " clean version"] = Edited
  | hiCleaned h || not (hiExplicit h) && any twin hs = Clean
  | specialTitle (hiTitle h) = Special
  | otherwise = Plain
 where
  t = " " <> folded (hiTitle h)
  twin o = hiExplicit o && hiTracks o == hiTracks h && folded (hiTitle o) == folded (hiTitle h) && take 1 (hiArtists o) == take 1 (hiArtists h)

specialTitle :: Text -> Bool
specialTitle title = any (`elem` T.words t) ["deluxe", "expanded", "anniversary", "collector", "collectors", "bonus"] || any (`T.isInfixOf` t) ["special edition", "limited edition", "legacy edition", "extended edition"]
 where
  t = folded title

-- how much further down each kind stands (a special edition does not where one is looked for)
below :: Want -> Kind -> Double
below w = \case
  Plain -> 0
  Special -> if specialTitle (waTitle w) then 0 else 0.6
  _ -> 2

uniqHits :: [Hit] -> [Hit]
uniqHits = go S.empty
 where
  go _ [] = []
  go seen (h : hs)
    | hiId h `S.member` seen = go seen hs
    | otherwise = h : go (S.insert (hiId h) seen) hs

-- The words asked for, the hits best first (with: the same barcode as a gone edition), or why
-- there are none. Own words are asked as they are and keep Tidal's order.
-- everything: also the words where the barcode found it (its other versions).
findOnTidal :: Bool -> Maybe Text -> Want -> IO (Text, Either Text [(Hit, Bool, Kind)])
findOnTidal everything mown w = do
  s <- newTidal
  let own = mfilter (not . T.null) (T.strip <$> mown)
      qs = maybe (queries w) pure own
  coded <- if isJust own then pure [] else concat <$> mapM (byBarcode s) (waBarcodes w)
  -- in order; the first failure ends it, unless something was found before
  let askAll :: [Hit] -> [Text] -> IO (Either Text [Hit])
      askAll acc [] = pure (Right acc)
      askAll acc (q : rest) =
        search s q >>= \case
          Right hs -> askAll (acc <> hs) rest
          Left e
            | null acc && null coded -> pure (Left e)
            | otherwise -> pure (Right acc)
  -- the same barcode is the same release: no need to ask with words too (go easy on Tidal)
  found <- if any hiStreams coded && not everything then pure (Right []) else askAll [] qs
  let same h = any (`sameCode` hiUpc h) (waBarcodes w)
      ranked hs
        | isJust own = hs
        | otherwise = sortOn (\h -> Down (score w h - below w (kindOfHit hs h))) hs
      out hs =
        let every = uniqHits (filter hiStreams (coded <> hs))
            (a, b) = partition same every
         in take 20 [(h, c, kindOfHit every h) | (h, c) <- map (,True) a <> map (,False) (ranked b)]
  pure (fromMaybe "" (viaNonEmpty head qs), out <$> found)

-- a barcode with or without its leading zeros
sameCode :: Text -> Text -> Bool
sameCode a b = not (T.null (bare a)) && bare a == bare b
 where
  bare = T.dropWhile (== '0')

-- asking ----------------------------------------------------------------------------------

search :: TSession -> Text -> IO (Either Text [Hit])
search s q =
  patient (tidalGet s "search/albums" [("query", Just (encodeUtf8 q)), ("limit", Just "50"), ("countryCode", Just "US")]) <&> \case
    Right (200, b) -> maybe (Left "Tidal: unexpected response") (Right . mapMaybe (parseMaybe hit)) (rightToMaybe (eitherDecode b) >>= parseMaybe items)
    Right (st, _) -> Left ("Tidal: HTTP " <> show st)
    Left e -> Left e
 where
  items :: Value -> Parser [Value]
  items = withObject "search" (.: "items")

-- Tidal answers 429 to too many questions at once: again after one and two seconds
patient :: IO (Either Text (Int, LByteString)) -> IO (Either Text (Int, LByteString))
patient act = go [1, 2]
 where
  go waits =
    act >>= \case
      Right (429, _) | w : rest <- waits -> threadDelay (w * 1000000) >> go rest
      r -> pure r

-- Only Tidal's official API finds an album by its barcode; its answer has no artist or cover,
-- so each album is then asked for. Whatever fails here is left out: the words are still asked.
byBarcode :: TSession -> Text -> IO [Hit]
byBarcode s code =
  patient (tidalGetUrl s "https://openapi.tidal.com/v2/albums" [("filter[barcodeId]", Just (encodeUtf8 code)), ("countryCode", Just "US")]) >>= \case
    Right (200, b) -> catMaybes <$> mapM album (take 5 (fromMaybe [] (rightToMaybe (eitherDecode b) >>= parseMaybe ids)))
    _ -> pure []
 where
  ids :: Value -> Parser [Text]
  ids = withObject "albums" $ \o -> o .: "data" >>= mapM (withObject "album" (.: "id"))
  album i =
    tidalGet s ("albums/" <> toString i) [("countryCode", Just "US")] <&> \case
      Right (200, b) -> rightToMaybe (eitherDecode b) >>= parseMaybe hit
      _ -> Nothing

hit :: Value -> Parser Hit
hit = withObject "tidal album" $ \o -> do
  arts <- o .:? "artists" .!= []
  names <- mapM (withObject "artist" (.: "name")) (arts :: [Value])
  tags <- o .:? "mediaMetadata" >>= maybe (pure []) (withObject "mediaMetadata" (\m -> m .:? "tags" .!= []))
  aq <- o .:? "audioQuality"
  ready <- o .:? "streamReady" .!= True
  allowed <- o .:? "allowStreaming" .!= True
  title <- o .: "title"
  version <- o .:? "version" .!= "" -- "Deluxe Edition", where the title does not say it
  Hit
    <$> o .: "id"
    <*> pure (if T.null version || T.toLower version `T.isInfixOf` T.toLower title then title else title <> " (" <> version <> ")")
    <*> pure names
    <*> o .:? "releaseDate" .!= ""
    <*> o .:? "numberOfTracks" .!= 0
    <*> o .:? "duration" .!= 0
    <*> pure (qualityText (if null tags then maybeToList aq else tags))
    <*> o .:? "cover"
    <*> o .:? "explicit" .!= False
    <*> pure False
    <*> o .:? "upc" .!= ""
    <*> pure (ready && allowed)

-- the queries ------------------------------------------------------------------------------

-- At most four. Classical (a composer among several artists): the composer's surname with a
-- performer, that with the first part of the title, with another soloist, and the composer
-- with the title. Else: artist and title, the title, the artist.
queries :: Want -> [Text]
queries w = take 4 . ordNub . filter (not . T.null) . map (T.unwords . T.words) $
  case (comps, solo) of
    (c : _, p : ps) ->
      [surname c <> " " <> p, surname c <> " " <> p <> " " <> title]
        <> [surname c <> " " <> l | Just l <- [viaNonEmpty last ps]]
        <> [surname c <> " " <> title]
    _ -> case waArtists w of
      a : _ | not (various a) -> [a <> " " <> title, title, a]
      _ -> [title]
 where
  title = firstTitle (waTitle w)
  (comps, solo) = people (waArtists w)
  various a = folded a `elem` ["various", "various artists", "unknown artist"]

-- the composers, and who performs: soloists and conductors, else a second "composer" (one who
-- conducts: Mahler, Bernstein), else the ensembles
people :: [Text] -> ([Text], [Text])
people as = (take 1 cs, fromMaybe [] (find (not . null) [filter (not . ensemble) ps, drop 1 cs, ps]))
 where
  (cs, ps) = partition (\a -> surname a `S.member` composers) as
  ensemble a = any (`T.isInfixOf` folded a) ["orchest", "philharm", "chor", "ensemble", "quartet", "symphon", "various", "academy", "kapelle", "trio"]

-- "Symphonie Nr. 7 = Symphony No. 7", "Wanderer-Fantasie / Klaviersonate …", "Fun House
-- (Deluxe)": the first part, without brackets
firstTitle :: Text -> Text
firstTitle t = if T.null cut then T.strip t else cut
 where
  cut = T.strip . T.takeWhile (`notElem` ("=/•·∙;–" :: String)) . before " - " . before ", " $ noBrackets t
  before x = fst . T.breakOn x

noBrackets :: Text -> Text
noBrackets t = case T.break (`elem` ("([" :: String)) t of
  (a, r)
    | T.null r -> a
    | otherwise -> T.stripEnd a <> noBrackets (T.drop 1 (T.dropWhile (`notElem` (")]" :: String)) r))

-- the order -------------------------------------------------------------------------------

score :: Want -> Hit -> Double
score w h = 1.2 * per both (min (S.size tw) (S.size hw)) + 0.8 * per both (S.size (S.union tw hw)) + 1.5 * per known who + agree
 where
  (tw, hw, both, known, who) = shared w h
  agree =
    (if maybe False (\s -> s > 0 && 200 * abs (s - hiSecs h) <= 3 * s) (waSecs w) then 0.4 else 0)
      + (if waTracks w == Just (hiTracks h) then 0.1 else 0)
  per :: Int -> Int -> Double
  per a b = fromIntegral a / fromIntegral (max 1 b)

-- Can it be the album at all? One of the performers in common; else (a name spelled in another
-- way, a sampler) the whole title and as many tracks. No karaoke and no tribute.
related :: Want -> Hit -> Bool
related w h = (known > 0 || (both > 0 && both == min (S.size tw) (S.size hw) && waTracks w == Just (hiTracks h))) && not (any imitation ["karaoke", "tribute", "in the style of", "made famous by"])
 where
  (tw, hw, both, known, _) = shared w h
  imitation x = x `T.isInfixOf` folded (T.unwords (hiTitle h : hiArtists h)) && not (x `T.isInfixOf` folded (waTitle w))

-- the title's words, the hit's, how many they share; how many of the performers the hit
-- names, and how many there are
shared :: Want -> Hit -> (Set Text, Set Text, Int, Int, Int)
shared w h = (tw, hw, S.size (S.intersection tw hw), length (filter ((`S.member` hitWords) . surname) who), length who)
 where
  tw = S.union (ws (firstTitle (waTitle w))) (ws (waTitle w))
  hw = ws (hiTitle h)
  hitWords = S.union hw (ws (T.unwords (hiArtists h)))
  who = case people (waArtists w) of
    (_ : _, ps@(_ : _)) -> ps
    _ -> waArtists w
  ws = S.fromList . filter (`notElem` ["the", "a", "of", "and", "in", "for", "no", "op"]) . T.words . folded

surname :: Text -> Text
surname = fromMaybe "" . viaNonEmpty last . T.words . folded

-- lower case, letters without their accents, everything else a space
folded :: Text -> Text
folded = T.unwords . T.words . T.concatMap plain . T.toLower
 where
  plain c
    | Ch.isAscii c = if Ch.isAlphaNum c then T.singleton c else " "
    | c `elem` ("\769\768\770\776\771\780\807" :: String) = "" -- a combining accent
    | c == '\8217' = " "
    | otherwise = M.findWithDefault (if Ch.isAlphaNum c then T.singleton c else " ") c accents
  accents =
    M.fromList . concat $
      [ [(c, to) | c <- toString from]
      | (from, to) <-
          [ ("àáâãäåāă", "a"), ("çćč", "c"), ("ďđ", "d"), ("èéêëēěę", "e"), ("ğ", "g"), ("ìíîïīı", "i"), ("ł", "l")
          , ("ñńň", "n"), ("òóôõöøōő", "o"), ("řŕ", "r"), ("śšş", "s"), ("ťţ", "t"), ("ùúûüūůű", "u"), ("ýÿ", "y"), ("źżž", "z")
          , ("æ", "ae"), ("œ", "oe"), ("ß", "ss") :: (Text, Text)
          ]
      ]

composers :: Set Text
composers =
  S.fromList . T.words $
    "bach mozart beethoven schubert brahms haydn handel vivaldi chopin liszt schumann mendelssohn tchaikovsky tschaikowsky \
    \dvorak mahler bruckner wagner verdi puccini rossini debussy ravel strauss stravinsky prokofiev prokofieff shostakovich \
    \schostakowitsch bartok sibelius grieg rachmaninov rachmaninoff mussorgsky berlioz bizet satie scarlatti telemann purcell \
    \monteverdi part glass reich ligeti penderecki messiaen britten elgar holst palestrina dowland couperin rameau lully corelli \
    \albinoni boccherini paganini saens faure franck gluck weber bellini donizetti offenbach smetana janacek nielsen respighi \
    \hindemith schoenberg schonberg webern berg berio ives copland barber gershwin bernstein poulenc honegger milhaud rzewski \
    \cage feldman xenakis stockhausen boulez"
