module Render (
  render
  ) where

import Prelude
-- import CSS (CSS)
-- import CSS as CSS
-- import CSS.Background (backgroundColor)
-- import CSS.Color (Color, rgb)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Either (fromRight)
import Data.Tuple (Tuple(..), snd)
import Data.Array (range, length, replicate, take, drop, zip, head, mapMaybe, elem, filter, concat, index, null, cons, any, nub, find, sortWith, mapWithIndex)
import Control.Alt ((<|>))
import Data.Foldable (minimum, maximum, sum)
import Data.Traversable (traverse)
import Data.Set as Set
import Data.Int (fromString)
import Halogen as H
import Halogen.HTML as HH
-- import Halogen.HTML.CSS as HC
import Halogen.HTML.Properties as HP
import Halogen.HTML.Events as HE
import Web.UIEvent.KeyboardEvent as KE

import Data.DateTime (DateTime, date, year)
import Data.Enum (fromEnum)
import Data.Formatter.DateTime (formatDateTime)
import Data.String (take, drop, length, contains, stripPrefix, joinWith, toLower, split, trim) as S
import Data.String.Common (replaceAll)
import Data.String.Pattern (Pattern(..), Replacement(..))

import Types (Album, VersionRef, AlbumRef, ReviewJ, Track, State, AlbumList(..), Action(..), SortOrder(..), pLocList)
import RenderPlayer (hasNow, nowLink, renderBar, renderNow)
import RenderTopMenu (renderSide, renderTop, renderTools, shownAlbums)
import Quality (bestVersion, tidalGone)

render :: forall m0. State -> H.ComponentHTML Action () m0
render state =
  -- the frame (RenderTopMenu): sidebar, top bar, and on a list its toolbar
  HH.div [ HP.class_ (HH.ClassName (if hasNow state then "shell np-has" else "shell")) ]
    [ renderSide state
    , HH.div [ HP.class_ (HH.ClassName "main") ] $
        case state.review, state.listName of
             Just rv, _ -> [ renderTop state, reviewView rv ]
             _, AlbumList Nothing -> [ renderTop state, albumView state.album state.now ]
             -- a list: the top bar and the toolbar (the focus, sort) stay in view together
             -- while the cards scroll under them
             _, _ -> [ HH.div [ HP.class_ (HH.ClassName "head") ] [ renderTop state, renderTools state ], renderListView ]
    -- a click beside an open menu or the drawer closes it
    , if state.menuOpen /= Nothing || state.sideOpen
        then HH.div [ HP.class_ (HH.ClassName "backdrop"), HE.onClick \_ -> ClosePops ] []
        else HH.text ""
    , renderBar state
    , renderNow state
    ]

  where
  -- The review of the inventory's unsure matches (docs/jellyfin-plan.md): one block per file
  -- album -- what it is and where it lies -- and under it the albums it may be a version
  -- of, the inventory's choice first. Link makes the files a version of that album, "None
  -- of these" logs a skip; either way the block goes. The names open the albums.
  reviewView :: forall m. ReviewJ -> H.ComponentHTML Action () m
  reviewView rv =
    HH.div [ rc "review" ] $
      [ HH.p [ rc "rv-head" ]
          [ HH.text (if rv.rvError /= "" then rv.rvError
                     else if null rv.rvRows then "Nothing left to review."
                     else show (length rv.rvRows) <> " file albums on the server may be versions of albums in clutter. "
                          <> "Link the right one, or pass with “None of these”."
                          <> (if rv.rvDone > 0 then " " <> show rv.rvDone <> " done." else "")) ]
      ] <> map block rv.rvRows
    where
    rc :: forall r i. String -> HP.IProp ( class :: String | r ) i
    rc = HP.class_ <<< HH.ClassName
    block row =
      HH.div [ rc "rv-row" ] $
        [ HH.div [ rc "rv-file" ]
            [ HH.a [ HP.href "#", HE.onClick \_ -> ShowAlbum row.rrKey, HP.title "Open the file album" ]
                   [ HH.text (row.rrTitle <> " — " <> (if row.rrArtist == "" then "no album artist" else row.rrArtist)) ]
            , HH.small_ [ HH.text (" " <> S.joinWith " · " (filter (_ /= "")
                            [ row.rrYear, if row.rrMins == "" || row.rrMins == "0" then "" else row.rrMins <> " min", row.rrStorage ])) ]
            , if row.rrUrl == "" then HH.text "" else
                HH.a [ rc "rv-jf", HP.href row.rrUrl, HP.target "_blank", HP.title "Open in Jellyfin" ] [ HH.text "Jellyfin ↗" ]
            ]
        , HH.p [ rc "rv-why" ] [ HH.text (row.rrFolder <> (if row.rrFolder == "" then "" else " — ") <> row.rrWhy) ]
        ]
        <> map (cand row) row.rrCands
        <> [ HH.p [ rc "av-file" ]
               [ HH.button [ rc "pill rv-skip", HE.onClick \_ -> ReviewSkip row.rrKey
                           , HP.title "None of these is this album: do not offer it again" ]
                           [ HH.text "None of these" ] ] ]
    cand row c =
      HH.p [ rc "av-file" ]
        [ HH.button [ rc "pill", HE.onClick \_ -> ReviewLink c.cvKey row.rrKey
                    , HP.title "These files are a version of this album: link them" ]
                    [ HH.text "Link" ]
        , HH.a [ HP.href "#", HE.onClick \_ -> ShowAlbum c.cvKey, HP.title "Open this album" ]
               [ HH.text (c.cvTitle <> " — " <> c.cvArtist) ]
        , HH.small_ [ HH.text (" " <> c.cvFormat <> (if c.cvReleased == "" then "" else " · " <> S.take 4 c.cvReleased)) ]
        ]

  albumView :: forall m. Maybe Album -> DateTime -> H.ComponentHTML Action () m
  albumView am now = case am of
                    Just a -> HH.div_ [ renderAlbumView a now
                                      -- , renderPlayedButton a now
                                      ]
                    Nothing -> HH.div_ [ noAlbum ]

  -- renderPlayedButton :: forall m. Album -> DateTime -> H.ComponentHTML Action () m
  -- renderPlayedButton a _ =
  --   HH.div [ HP.class_ $ HH.ClassName "album-view" ]
  --          [ HH.button [ HE.onClick \_ -> AlbumPlayed (a.albumID) ]
  --                      [ HH.text " Album Played "]
  --          ]

  renderListView :: forall m. H.ComponentHTML Action () m
  renderListView =
    HH.div  [ HP.class_ $ HH.ClassName (if state.smallCards then "albums cards-s" else "albums") ]
            ( [ HH.div
                [ HP.class_ $ HH.ClassName "cards" ]
                ( map renderAlbumTN $ take state.shownMax as )
              ]
              -- a long list draws its cards in steps (State.shownMax): more as the page
              -- nears its end, or with this button
              <> (if length as <= state.shownMax then [] else
                    [ HH.div [ HP.class_ $ HH.ClassName "list-more" ]
                        [ HH.button [ HP.class_ $ HH.ClassName "av-btn", HE.onClick \_ -> ShowMore ]
                            [ HH.text ("Show more · " <> show state.shownMax <> " of " <> show (length as) <> " shown") ] ] ])
            )
    where as = shownAlbums state -- what the search box lets through

  tc :: forall r i. String -> HP.IProp ( class :: String | r ) i
  tc = HP.class_ <<< HH.ClassName

  -- a card in a list (docs/list-view-proposal.md): the cover with nothing on it, then
  -- title, artist and one line of facts
  renderAlbumTN :: forall m. Album -> H.ComponentHTML Action () m
  renderAlbumTN a =
    -- in select mode (bulk Keep) a click on the cover selects the album instead of opening it
    HH.div [ tc (if state.selecting && Set.member a.albumID state.selected then "tile album-sel" else "tile") ]
      [ HH.button [ tc "tile-cover", HE.onClick \_ -> if state.selecting then SelectAlbum a.albumID else ShowAlbum (a.albumID) ]
          $ [ HH.img [ HP.src (if a.albumCover == "" then "/icons/no-cover.png" else a.albumCover)
                   , HP.alt "cover image"
                   , tc "tile-img"
                   -- a list has thousands: fetch a cover when it comes near the window
                   , HP.attr (HH.AttrName "loading") "lazy"
                   ]
          ] <> ( case discsOf a of
                   -- a record of several discs: their number in the cover's corner
                   Just (Tuple what n) -> [ HH.span [ tc "tile-discs", HP.title (show n <> " × " <> what) ] [ HH.span_ [ HH.text (show n) ] ] ]
                   Nothing -> [] )
      , HH.div [ tc "tile-text" ] $
          [ HH.p [ tc "tile-title" ] [ HH.text a.albumTitle ]
          , HH.p [ tc "tile-artist" ] [ HH.text (artistOf a) ]
          ] <> ( case a.albumPlayedAt of
                   -- in the Listened views: when this play was, "2026-11-01 13:50"
                   Just p -> [ HH.p [ tc "tile-played" ]
                                    [ HH.text $ replaceAll (Pattern "T") (Replacement " ") (S.take 16 p) ] ]
                   Nothing -> [] )
            <> [ renderFacts a ]
      , renderHovAlbumInfo a
      ]

  -- a version's name as the card says it: the server's label ("Vinyl", "Tidal",
  -- "Files · imspl", "Apple Music") or, for an album of one, its format
  shortVersion :: String -> String
  shortVersion f
    | S.take 5 f == "Files" || f == "Jellyfin" = "Files"
    | f == "Apple Music" || f == "AppleMusic" = "Apple"
    | f == "Streaming" = "Stream"
    | otherwise = S.trim (fromMaybe f (head (S.split (Pattern ",") f)))

  -- a version's mark: the icon of its kind (a record by its format, Tidal, Apple Music,
  -- Qobuz, files) with its name beside it, a link where the version lives
  versionMark :: forall m. VersionRef -> String -> H.ComponentHTML Action () m
  versionMark v txt =
    let body = (case versionIcon v of
                  Just f -> [ HH.img [ HP.src ("/icons/" <> f), HP.alt "", tc "ver-icon" ] ]
                  Nothing -> [])
               <> [ HH.span [ tc "ver-name" ] [ HH.text txt ] ]
    in case versionOpen v of
      Just o -> HH.a ([ HP.href o.href, HP.title (o.title <> " · " <> v.l), tc "ver" ] <> (if o.app then [] else [ HP.target "_blank" ])) body
      Nothing -> HH.span [ tc "ver", HP.title v.l ] body

  -- the order of an album's versions (LATB, 12-05): records, files, Tidal, Apple Music,
  -- Qobuz -- what he owns first (the server sends them so; sorted here too)
  versionRank :: VersionRef -> Int
  versionRank v = case S.take 1 v.k of
    "D" -> 0
    "J" -> 1
    "T" -> 2
    "A" -> 3
    "Q" -> 4
    _ -> 5

  versionIcon :: VersionRef -> Maybe String
  versionIcon v = case S.take 1 v.k of
    "T" -> Just "tidal-is.png"
    "A" -> Just "am-is.png"
    "Q" -> Just "qobuz-icon.svg"
    "J" -> Just "files-icon.svg"
    "D" -> case toLower' (shortVersion v.l) of
      "vinyl" -> Just "vinyl-icon.png"
      "cd" -> Just "cd-icon.png"
      "cdr" -> Just "cd-r-icon.png"
      "sacd" -> Just "sacd-icon.png"
      "hybrid" -> Just "sacd-icon.png"
      "dvd" -> Just "dvd-icon.png"
      "blu-ray" -> Just "blueray-icon-4.jpg.png"
      _ -> Just "record-icon.svg"
    _ -> Nothing
    where toLower' = S.toLower

  -- where a version opens: the app for Tidal and Apple Music (tidal://, music://; GetStuff
  -- hands those to the app), a new tab for Discogs, Qobuz, Jellyfin and an Apple library album
  versionOpen :: VersionRef -> Maybe { href :: String, title :: String, app :: Boolean }
  versionOpen v =
    let id = S.drop 1 v.k
    in case S.take 1 v.k of
      "D" -> Just { href: "https://www.discogs.com/release/" <> id, title: "Open on Discogs", app: false }
      "T" -> Just { href: "tidal://album/" <> id, title: "Open in the Tidal app", app: true }
      "A" | S.take 2 id == "l." -> Just { href: "https://music.apple.com/library/albums/" <> id, title: "Open in Apple Music (web)", app: false }
          | otherwise -> Just { href: "music://music.apple.com/us/album/" <> id, title: "Open in the Music app", app: true }
      "Q" -> Just { href: "https://open.qobuz.com/album/" <> id, title: "Open in Qobuz (web player)", app: false }
      "J" | state.menu.params.mjellyfin /= "" -> Just { href: state.menu.params.mjellyfin <> "/web/#/details?id=" <> id, title: "Open in Jellyfin", app: false }
      _ -> Nothing

  -- a record of several discs: the server writes a Discogs format with a quantity as
  -- "Vinyl, Vinyl x 2, LP" (FromDiscogs); the first such part, as (name, number)
  discsOf :: Album -> Maybe (Tuple String Int)
  discsOf a
    | S.take 1 a.albumID /= "D" = Nothing
    | otherwise = head (mapMaybe part (S.split (Pattern ",") a.albumFormat))
    where
    part s = case S.split (Pattern " x ") (S.trim s) of
      [ n, q ] | Just i <- fromString q, i > 1 -> Just (Tuple n i)
      _ -> Nothing

  -- the card's line of facts. Left: on a shelf the record's position, then the album's
  -- versions, each a small mark of its kind and its name, and each opens where it lives:
  -- the record on Discogs, Tidal and Apple Music in their apps, Qobuz and the files in the
  -- browser (versionOpen). Two editions of one service are one entry ("Tidal ×2"). Small
  -- cards show the marks only. Right: the rating where there is one, and a dot for played.
  renderFacts :: forall m. Album -> H.ComponentHTML Action () m
  renderFacts a =
    HH.p [ tc "tile-facts" ]
      [ HH.span [ tc "tile-vers" ] (pos <> between (map ver groups))
      , HH.span [ tc "tile-marks" ] (stars <> plays)
      ]
    where
    vs0 = case a.albumVersions of
      Just vs | length vs > 1 -> sortWith versionRank vs
      _ -> [ { k: a.albumID, l: a.albumFormat } ]
    -- one entry per name, with the number of versions under it
    names = nub (map (\v -> shortVersion v.l) vs0)
    groups = mapMaybe (\n -> map (\v -> { v, n, count: length (filter (\w -> shortVersion w.l == n) vs0) })
                                   (find (\w -> shortVersion w.l == n) vs0)) names
    -- the face's record says how many discs it has: "Vinyl ×2"
    discs = discsOf a
    between xs = concat (mapWithIndex (\i x -> if i == 0 then [ x ] else [ HH.span [ tc "ver-sep" ] [ HH.text " · " ], x ]) xs)
    ver g =
      let txt = case discs of
            Just (Tuple what d) | S.take 1 g.v.k == "D" && g.v.k == a.albumID -> what <> " ×" <> show d
            _ -> g.n <> (if g.count > 1 then " ×" <> show g.count else "")
      in versionMark g.v txt
    pos = if not (pLocList state.listName) then [] else
      case map snd a.albumShelf <|> a.albumLocIdx of
        Just i -> [ HH.span [ tc "tile-pos" ] [ HH.text ("#" <> show i) ], HH.text " · " ]
        Nothing -> []
    stars = if a.albumRating < 1 || a.albumRating > 5 then [] else
      [ HH.span [ tc "tile-stars", HP.title (show a.albumRating <> (if a.albumRating == 1 then " star" else " stars")) ]
                [ HH.text (S.joinWith "" (replicate a.albumRating "★")) ] ]
    -- plays from clutter's play log; albumPlays also holds plays from before the log
    np = length a.albumListenedDates
    early = a.albumPlays > np
    last' = S.take 10 (fromMaybe "" (head a.albumListenedDates))
    plays
      | np == 0 && early = [ HH.span [ tc "tile-plays tile-early", HP.title "Played before the log" ] [ HH.text "●" ] ]
      | np == 0 = []
      | np == 1 && not early = [ HH.span [ tc "tile-plays", HP.title ("Played once, " <> last') ] [ HH.text "●" ] ]
      | otherwise = [ HH.span [ tc "tile-plays tile-again", HP.title ("Played " <> show np <> " times, last " <> last' <> (if early then " (also before the log)" else "")) ]
                              [ HH.text "●" ] ]

  -- the artists' display names, without the Discogs "(n)" suffix, where the backend sends them
  artistOf :: Album -> String
  artistOf a = case filter (_ /= "") (map _.arName (fromMaybe [] a.albumArtists)) of
    [] -> a.albumArtist
    ns -> S.joinWith ", " ns

  renderHovAlbumInfo :: forall m. Album -> H.ComponentHTML Action () m
  renderHovAlbumInfo a =
    -- a card under the tile while the pointer is on it: title and artist in full (the
    -- lines under the cover cut them off), then year and versions, the plays, and the
    -- location -- a click shows that shelf
    let np = length a.albumListenedDates
        year = if a.albumReleased == "0" then "" else S.take 4 a.albumReleased
        -- the versions as on the card, each with its mark and full name ("Files · imspl")
        vs0 = case a.albumVersions of
          Just vs | length vs > 1 -> sortWith versionRank vs
          _ -> [ { k: a.albumID, l: shortVersion a.albumFormat } ]
        vers = [ HH.p [ tc "hov-meta hov-vers" ]
                   (concat (mapWithIndex (\i v -> (if i == 0 then [] else [ HH.span [ tc "ver-sep" ] [ HH.text " · " ] ]) <> [ versionMark v v.l ]) vs0)) ]
        plays = if np == 0 then (if a.albumPlays > 0 then "played before the log" else "not played yet")
                else "played " <> show np <> (if np == 1 then " time" else " times") <> " · last "
                     <> S.take 10 (fromMaybe "" (head a.albumListenedDates))
        loc = case a.albumShelf of
          Just (Tuple shelf i) ->
            [ HH.p [ tc "hov-meta" ]
                [ HH.button [ tc "hov-loc", HE.onClick \_ -> ShowListSort (AlbumList (Just shelf)) "Default" Asc, HP.title ("Show " <> shelf) ]
                            [ HH.text (shelf <> " · #" <> show i) ] ] ]
          Nothing -> []
        meta t = if t == "" then [] else [ HH.p [ tc "hov-meta" ] [ HH.text t ] ]
    in
    HH.div [ tc "hov-album-info" ] $
           [ HH.p [ tc "hov-title" ] [ HH.text a.albumTitle ]
           , HH.p [ tc "hov-artist" ] [ HH.text (artistOf a) ]
           ]
           <> meta year
           <> vers
           <> meta plays
           <> loc

  -- the album page, laid out after Roon's (docs/album-page-plan.md, design A, phase 0):
  -- one view for a Discogs release (D…) and for a stream without one (T…, A…)
  renderAlbumView :: forall m. Album -> DateTime -> H.ComponentHTML Action () m
  renderAlbumView a now =
    HH.div [ cls "album-view av" ]
      [ HH.div [ cls "av-hero" ]
        [ HH.a [ HP.href a.albumURL, cls "av-cover" ]
            [ HH.img [ HP.src (largeCover heroCover), HP.alt "cover image" ] ]
        , HH.div [ cls "av-head" ]
          [ HH.p [ cls "av-date" ] [ HH.text (S.joinWith " · " (filter (_ /= "") [ headDate, shownEP ])) ]
          , HH.h1 [ cls "av-title" ] [ HH.text a.albumTitle ]
          , HH.p [ cls "av-artist" ] (case filter (\r -> r.arName /= "") (fromMaybe [] a.albumArtists) of
                                        [] -> [ HH.text artistNames ]
                                        rs -> commaSep (map (person <<< _.arName) rs))
          , whereView
          , actionsView
          , dropAsk
          ]
        ]
      , chipsView
      , HH.div [ cls "av-body" ]
        [ HH.div [ cls "av-main" ] aboutView
        , HH.div [ cls "av-side" ] [ factsView ]
        ]
      -- Tracks · Credits · Versions · Plays (after Roon's tabs; 2026-12-22)
      , HH.div [ cls "av-tabs" ]
          [ tabBtn "tracks" "Tracks" Nothing
          , tabBtn "credits" "Credits" (map (length <<< _.atCredits) tracks)
          , tabBtn "versions" "Versions" (Just versionsData.count)
          , tabBtn "plays" "Plays" (Just np)
          ]
      , HH.div [ cls "av-pane" ] $ case state.tab of
          "credits" -> creditsView <> refDataView
          "versions" -> versionsPane
          "plays" -> [ playsView ]
          _ -> tracksView
      , HH.div_ stripsView
      ]
    where
    cls :: forall r i. String -> HP.IProp ( class :: String | r ) i
    cls = HP.class_ <<< HH.ClassName
    isDiscogs = S.take 1 a.albumID == "D"
    tabBtn key label n =
      HH.button [ cls (if state.tab == key || (key == "tracks" && not (elem state.tab [ "credits", "versions", "plays" ])) then "av-tab av-tab-on" else "av-tab")
                , HE.onClick \_ -> ShowTab key ]
                ([ HH.text label ] <> case n of
                   Just k | k > 0 -> [ HH.small_ [ HH.text (show k) ] ]
                   _ -> [])
    -- Tidal's covers are held at 320 px for the lists; the large one is asked for at 1280
    largeCover u = if S.contains (Pattern "//resources.tidal.com/images/") u
                     then replaceAll (Pattern "/320x320.jpg") (Replacement "/1280x1280.jpg") u else u
    -- the large cover follows the version on show, where clutter holds that version
    -- (the linked Tidal album is on show as "tidal", not by its key)
    heroCover = case vinfo (if state.version == "tidal" then "T" <> tidalId else state.version), state.verA of
      Just i, _ | state.version /= "" && i.viCover /= "" -> i.viCover
      _, Just v | verOwn && v.albumCover /= "" -> v.albumCover
      _, _ -> if a.albumCover /= "" then a.albumCover else fromMaybe "/icons/no-cover.png" refCover
    pop p = if state.menuOpen == Just p then "pop pop-open" else "pop"
    item act tip label = HH.button [ cls "menuitem", HE.onClick \_ -> act, HP.title tip ] [ HH.text label ]
    hasTag t = elem t a.albumTags
    -- Tidal's artist id of a name: from the album's Tidal artists (the store), the album's
    -- own artist keys ("ta:<id>"), or the credits where Tidal gave them
    tidalIds =
      map (\t -> Tuple (S.toLower t.taName) t.taId) (fromMaybe [] (facts >>= _.afArtists))
      <> mapMaybe (\r -> (S.stripPrefix (Pattern "ta:") r.arKey >>= fromString) <#> Tuple (S.toLower r.arName)) (fromMaybe [] a.albumArtists)
      <> concat (map (\c -> mapMaybe (\(Tuple n mi) -> Tuple (S.toLower n) <$> mi) (zip c.crNames (fromMaybe [] c.crIds))) (maybe [] _.atCredits tracks))
    -- a name as a way into Tidal (LATB, 12-22: browse there, come back with ?open=): the
    -- artist's page in the Tidal app where clutter knows the id, else a search in the web player
    person name = case snd <$> find (\(Tuple n _) -> n == S.toLower name) tidalIds of
      Just i -> HH.a [ cls "av-person", HP.href ("tidal://artist/" <> show i), HP.title (name <> ": the artist's page in the Tidal app") ] [ HH.text name ]
      Nothing -> HH.a [ cls "av-person av-person-q", HP.href ("https://listen.tidal.com/search?q=" <> enc name), HP.target "_blank"
                      , HP.title ("Search Tidal for " <> name <> " (web player; clutter has no Tidal id for this name)") ] [ HH.text name ]
    commaSep xs = concat (mapWithIndex (\i x -> (if i == 0 then [] else [ HH.text ", " ]) <> [ x ]) xs)
    firstFormat f = S.trim (fromMaybe f (head (S.split (Pattern ",") f)))
    -- the album, or the Tidal album of this release, is off Tidal
    isGone = tidalGone a detail (fromMaybe "" a.albumTidal)
    -- the details from /api/albumxq, once they are there and belong to this album
    detail = case state.albumX of
      Just x | x.xid == a.albumID -> Just x
      _ -> Nothing
    facts = _.xfacts <$> detail
    -- the Discogs styles, without those that are a genre chip already
    styles = filter (\st -> not (elem (S.toLower st) genres)) (nub (maybe [] _.afStyles facts))
    artistNames = artistOf a
    -- The header's date (concepts.md, 9): the album's original year -- its Discogs master's,
    -- else the earliest of its versions' -- then the version on show with its own where that
    -- is another year: "1986 · Tidal 2015".
    shownKind = S.take 1 (if state.version == "" then a.albumID else if state.version == "tidal" then "T" else state.version)
    shownFacts = if state.version == "" || state.version == "tidal" then facts else verFacts
    shownDate = case shownKind of
      "T" -> fromMaybe (if state.version == "" then a.albumReleased else "") (shownFacts >>= _.afReleased)
      _ | state.version == "" -> a.albumReleased
      _ -> maybe "" _.cvReleased (find (\v -> v.cvKey == state.version) (fromMaybe [] (detail >>= _.xversions)))
    shownLabel = case shownKind of
      "T" -> "Tidal"
      "J" -> "Files"
      "D" -> firstFormat (if state.version == "" then a.albumFormat else maybe "" _.albumFormat state.verA)
      _ -> "this version"
    yearNum d = case fromString (S.take 4 d) of
      Just y | y > 0 -> Just y
      _ -> Nothing
    originalYear = (detail >>= _.xyear)
      <|> minimum (mapMaybe yearNum ([ a.albumReleased, shownDate ] <> map _.cvReleased (fromMaybe [] (detail >>= _.xversions))))
    headDate = case originalYear, yearNum shownDate of
      Just o, Just y | o /= y -> show o <> " · " <> shownLabel <> " " <> monthYear shownDate
      Just _, Just _ -> monthYear shownDate
      Just o, Nothing -> show o
      Nothing, _ -> monthYear shownDate
    shownEP = if shownKind == "T" then fromMaybe "" (shownFacts >>= _.afKind) else ""
    -- the year; with the month for this and last year's releases. The day says little, and
    -- the first of January is mostly a stand-in for "some time that year" (LATB 12-24)
    monthYear d = case yearNum d, fromString (S.take 2 (S.drop 5 d)) of
      Just y, Just m | S.length d == 10 && S.drop 5 d /= "01-01" && y >= fromEnum (year (date state.now)) - 1
                     , Just mn <- index months (m - 1) -> mn <> " " <> show y
      Just y, _ -> show y
      _, _ -> ""
    months = [ "January", "February", "March", "April", "May", "June", "July"
             , "August", "September", "October", "November", "December" ]

    -- where the physical album is: its location list and position there (from the details),
    -- or the CD box number from the Discogs Location field; a click shows that shelf
    whereIs = case detail >>= _.xloc of
      Just l -> Just l
      Nothing -> case a.albumLocation of
        Just loc | S.contains (Pattern "Box CDs") (S.take 7 loc) -> Just (Tuple "Box CDs" (fromMaybe 0 a.albumLocIdx))
        _ -> a.albumShelf
    whereView = case whereIs of
      Just (Tuple shelf i) ->
        HH.button [ cls "av-loc", HE.onClick \_ -> ShowListSort (AlbumList (Just shelf)) "Default" Asc
                  , HP.title ("Show " <> shelf) ]
                  [ HH.span_ [ HH.text "Location" ], HH.text (shelf <> " · #" <> show i) ]
      -- a physical album in no location list; said only once the details are there
      Nothing | isPhysical && detail /= Nothing ->
        HH.div [ cls "av-loc av-loc-none", HP.title "In none of the location lists (Shelf, Cube, Box, …)" ]
               [ HH.span_ [ HH.text "Location" ], HH.text "not filed" ]
      Nothing -> HH.text ""
    -- a Discogs release that is not a download or a stream
    isPhysical = isDiscogs && a.albumFormat /= "Streaming" && not (S.contains (Pattern "File") a.albumFormat)

    -- ▶ Play on <player> with a ▾ menu of the backend's four modes; then the collection
    -- mark, Album Played and ⋯ as round buttons. ▶ plays the version on show (Versions tab).
    -- A record on show does not play: its place is above, and here one small button per
    -- version that does play (Tidal, each file album), as a shortcut.
    shownIsRecord = (state.version == "" && isPhysical) || verIsRecord
    actionsView =
      HH.div [ cls "av-actions" ] $
        -- its Tidal album is off Tidal: say so; the files, if any, still play
        ( if hasTidal && isGone
            then
              [ HH.span [ cls "av-gone" ]
                  [ HH.text ("No longer on Tidal" <> maybe "" (\d -> " (noticed " <> S.take 10 d <> ")") (facts >>= _.afGone) <> " · ")
                  , HH.a [ HP.href ("https://listen.tidal.com/search?q=" <> enc (artistNames <> " " <> a.albumTitle)), HP.target "_blank" ]
                         [ HH.text "look for another edition" ]
                  ]
              ]
            else [] )
        <> ( if shownIsRecord then shortcuts
             else if not canPlay then []
             else [ HH.span [ cls "av-play pop-anchor" ]
                      [ HH.button [ cls "av-btn av-primary", HE.onClick \_ -> play "replace"
                                  , HP.title ("Play " <> what <> " on " <> state.nodeName <> ", replacing its queue") ]
                                  [ HH.text ("▶ Play on " <> state.nodeName) ]
                      , HH.button [ cls "av-btn av-primary av-caret", HE.onClick \_ -> TogglePop "play", HP.title "Other ways to play" ] [ HH.text "▾" ]
                      , modesMenu ] ] )
        <> keepBtn
        <> [ HH.button [ cls "av-round", HE.onClick \_ -> AlbumPlayed a.albumID, HP.title "Album Played: log a play now" ] [ HH.text "♪" ]
           , HH.span [ cls "pop-anchor" ]
               [ HH.button [ cls "av-round", HE.onClick \_ -> TogglePop "album", HP.title "More" ] [ HH.text "⋯" ]
               , HH.div [ cls (pop "album") ] $
                   [ item (UpdateAlbum a.albumID) "Ask Jellyfin, Tidal and Discogs again about this album's versions: cover, title, quality, gone (seconds)" "Update this album"
                   , item RefreshTracks "Fetch tracks, credits and review again" "Fetch tracks and review again" ]
                   -- an edition of an album with other versions is removed in its row (Versions)
                   <> (if isTidalAlbum && not (elem a.albumID (fromMaybe [] (detail >>= _.xmembers)))
                         then [ item (AskDrop true) "Take this stream album out of clutter; saving it again on Tidal brings it back" "Remove from clutter…" ]
                         else [])
               ] ]
        -- what ▶ plays; a click goes to Versions, where another can be chosen
        <> ( if canPlay && not shownIsRecord
               then [ HH.button [ cls "av-plays-what", HE.onClick \_ -> ShowTab "versions", HP.title ("▶ plays " <> what <> " — choose another in Versions") ]
                                [ HH.text ("plays " <> playsWhat) ] ]
               else [] )
        <> case state.nodeMsg of
             -- "<player>: playing" opens Now Playing, as the player's name in the top bar does;
             -- an error ("Lyrion: ...", "Node refused: ...") stays plain text
             Just m -> [ HH.span [ cls "av-msg" ]
                           [ if starts (state.nodeName <> ": ") m || starts "Node: playing" m || starts "Node: queued" m
                               then nowLink state "av-msg-link" ("Now playing on " <> state.nodeName) [ HH.text m ]
                               else HH.text m ] ]
             Nothing -> []
    playsWhat =
      if useFiles
        then S.joinWith " · " (filter (_ /= "") [ "Files", maybe "" _.fvStorage playFile, fromMaybe "" (playFile >>= _.fvQuality) ])
        else S.joinWith " · " (filter (_ /= "") [ "Tidal", fromMaybe "" (if verIsTidal then verFacts >>= _.afQuality
                                                                          else if state.version == "" && recordTidal then vinfo recordBest >>= _.viQuality
                                                                          else facts >>= _.afQuality) ])
    -- what clutter holds of another version (the backend's xvinfo)
    vinfo k = find (\i -> i.viKey == k) (fromMaybe [] (detail >>= _.xvinfo))
    modesMenu =
      HH.div [ cls (pop "play") ]
        [ item (play "replace") "Replaces the queue" "Play now"
        , item (play "now") "What was queued after the song that was playing follows this album" "Play now, keep the queue"
        , item (play "next") "After the song that is playing" "Queue next"
        , item (play "last") "At the end of the queue" "Queue last"
        ]
    -- the versions that play, for a record's page: Tidal, then each file album the player has
    playable =
      (if tidalPlays
         then [ { label: "the Tidal album", icon: "tidal-is.png", act: NodePlay tidalId "replace" } ]
         else [])
      <> map (\f -> { label: S.joinWith " · " (filter (_ /= "") [ "the files", f.fvStorage, fromMaybe "" f.fvQuality ])
                    , icon: "files-icon.svg", act: NodePlayFiles f.fvKey "replace" })
             (filter (\f -> fromMaybe true f.fvNode) files)
      -- other Tidal editions of the album
      <> map (\i -> { label: S.joinWith " · " (filter (_ /= "") [ "the Tidal album", fromMaybe "" i.viQuality ]), icon: "tidal-is.png"
                    , act: NodePlay (S.drop 1 i.viKey) "replace" })
             (filter (\i -> S.take 1 i.viKey == "T" && i.viKey /= "T" <> tidalId) (fromMaybe [] (detail >>= _.xvinfo)))
    shortcuts =
      map (\p -> HH.button [ cls "av-round av-short", HE.onClick \_ -> p.act
                           , HP.title ("Play " <> p.label <> " on " <> state.nodeName <> ", replacing its queue") ]
                           [ HH.img [ HP.src ("/icons/" <> p.icon), HP.alt p.label ] ]) playable
      <> (if canPlay
            then [ HH.span [ cls "pop-anchor" ]
                     [ HH.button [ cls "av-round av-short", HE.onClick \_ -> TogglePop "play"
                                 , HP.title ("Other ways to play " <> what <> " (" <> playsWhat <> ")") ] [ HH.text "▾" ]
                     , modesMenu ] ]
            else [])
    -- in the collection or not, why, and the keep mark (docs/jellyfin-plan.md, "Membership"):
    -- a record on a shelf and anything played is in; "Keep" puts an album in, "Not for me"
    -- takes it out. The round button says which; its menu sets or takes off the mark.
    keepBtn =
      let kept = hasTag "keep.yes"
          refused = hasTag "keep.no"
          played = not (hasTag "played.never")
          inC = hasTag "collection.in"
          status
            | refused = "Not in the collection — marked “not for me”"
            | inC =
                "In the collection — " <> (if kept then "kept" else if isPhysical then "on the shelf" else if played then "played" else "a record")
                <> (if kept && played then ", played" else "")
            | hasTag "collection.inbox" = "In the inbox — not judged yet"
            | otherwise = ""
          k label value tip = item (KeepAlbum a.albumID value) tip label
          back = "Take the mark off: back to the rule (a record on a shelf, or played)"
      in
      if status == "" then [] else
        [ HH.span [ cls "pop-anchor" ]
            [ HH.button [ cls (if refused then "av-round av-round-no" else if inC then "av-round av-round-on" else "av-round")
                        , HE.onClick \_ -> TogglePop "keep", HP.title status ]
                        [ HH.text (if refused then "⊘" else if inC then "✓" else "+") ]
            , HH.div [ cls (pop "keep") ] $
                [ HH.p [ cls "pop-note av-pop-head" ] [ HH.text status ] ]
                -- an album the rule has in already (on the shelf, played) needs no Keep
                <> (if kept then [ k "Take “Keep” off" "unset" back ]
                    else if inC then []
                    else [ k "Keep" "yes" "Put this album in the collection" ])
                <> [ if refused then k "Take “Not for me” off" "unset" back
                                else k "Not for me" "no" "Leave this album out of the collection, whatever the rule says" ]
            ] ]
    -- a stream album can be removed from clutter (⋯): asked once more, then marked in the store
    dropAsk =
      if isTidalAlbum && state.confirmDrop
        then HH.div [ cls "av-remove" ]
               [ HH.span_ [ HH.text "Remove this album from clutter? Its plays stay in the log." ]
               , HH.button [ cls "av-tag av-danger", HE.onClick \_ -> DropAlbum a.albumID ] [ HH.text "Remove" ]
               , HH.button [ cls "av-tag", HE.onClick \_ -> AskDrop false ] [ HH.text "Keep" ]
               ]
        else HH.text ""
    starts pre s = S.take (S.length pre) s == pre
    tidalId = fromMaybe "" a.albumTidal
    hasTidal = tidalId /= ""
    tidalPlays = hasTidal && not isGone
    -- a file album, or an album with file versions -- where the player has their folder in
    -- one of its shares (the backend asks the player; an older backend does not say, and
    -- then the files are offered and the player answers)
    hasFiles = (S.take 1 a.albumID == "J" || (case a.albumJellyfin of
      Just j -> j /= ""
      Nothing -> false)) && (case detail of
      Just d -> fromMaybe true d.xnode
      Nothing -> false)
    -- the version chosen in Versions decides what ▶ plays: the Tidal album, a file album
    -- (where the player has its folder), or for the album itself its Tidal album where
    -- there is one, else its files
    verIsFile = S.take 1 state.version == "J"
    -- another record of the album, picked in Versions: its own facts and tracklist; a
    -- record does not play, so ▶ stays as for the album itself
    verIsRecord = S.take 1 state.version == "D"
    -- another Tidal edition of the album (T…), picked in Versions: its tracks, and ▶ plays it
    verIsTidal = S.take 1 state.version == "T"
    verOwn = verIsFile || verIsRecord || verIsTidal
    playVer = if verIsRecord then "" else state.version
    verDetail = case state.verX of
      Just x | x.xid == state.version -> Just x
      _ -> Nothing
    verNode = verIsFile && maybe false (\x -> fromMaybe true x.xnode) verDetail
    -- the album itself: a release or a Tidal album plays Tidal where it can; a file album
    -- plays its own files (its Tidal album is a version of its own)
    -- A record's page stays on the record; its ▶ plays the version of the best quality
    -- (Slice 9: Quality.bestVersion, its Tidal album on a tie)
    recordBest = if isDiscogs then maybe "" (bestVersion a) detail else ""
    recordFile = S.take 1 recordBest == "J"
    recordTidal = S.take 1 recordBest == "T" -- another Tidal edition is the best
    useTidal = case playVer of
      "tidal" -> tidalPlays
      "" -> (tidalPlays && not isFile && not recordFile) || recordTidal
      _ -> verIsTidal && not (tidalGone a detail (S.drop 1 state.version))
    useFiles = case playVer of
      "tidal" -> false
      "" -> if recordFile then maybe false (\f -> fromMaybe true f.fvNode) playFile else not useTidal && hasFiles
      _ -> verNode
    canPlay = useTidal || useFiles
    -- the file album ▶ plays: the chosen one, a record's best, else the album's first
    playKey = if verIsFile then state.version else if recordFile then recordBest else "J" <> fromMaybe "" a.albumJellyfin
    playFile = find (\f -> f.fvKey == playKey) files
    what = if useFiles then "the files, from the player's own library," else "the Tidal album"
    play mode
      | verIsFile = NodePlayFiles state.version mode
      | verIsTidal = NodePlay (S.drop 1 state.version) mode
      | state.version == "" && recordTidal = NodePlay (S.drop 1 recordBest) mode
      | useTidal = NodePlay tidalId mode
      | recordFile = NodePlayFiles recordBest mode
      | otherwise = NodePlayFiles a.albumID mode
    -- genres as chips; a click shows that genre from all albums
    genres = mapMaybe (S.stripPrefix (Pattern "genre.")) a.albumTags
    -- then the curated tags (my.*) in their own colour: × takes one off, "+ tag" puts one on
    chipsView =
      HH.div [ cls "av-chips" ] $
        map (\g -> HH.button [ cls "av-chip", HE.onClick \_ -> ShowFocus ("genre." <> g), HP.title ("All albums: " <> g) ]
                             [ HH.text g ]) genres
        <> map (\s -> HH.button [ cls "av-chip av-style", HE.onClick \_ -> ShowFocus (S.toLower s), HP.title ("All albums: " <> s) ]
                                [ HH.text s ]) styles
        <> (if null genres && null styles then [] else [ HH.span [ cls "av-chip-sep" ] [] ])
        <> map (\t -> HH.span [ cls "av-chip av-my" ]
                        [ HH.button [ HE.onClick \_ -> ShowCurated t, HP.title ("All albums tagged " <> curatedName t) ] [ HH.text (curatedName t) ]
                        , HH.button [ cls "av-my-x", HE.onClick \_ -> TagAlbum a.albumID t false, HP.title ("Take " <> curatedName t <> " off") ] [ HH.text "×" ] ])
               myTags
        <> (if null tagChoices then [] else
              [ HH.select [ cls "av-mytag-add", HP.title "Put one of your tags on this album"
                          , HE.onValueChange \v -> if v == "" then ClosePops else TagAlbum a.albumID v true ]
                  ([ HH.option [ HP.value "", HP.selected true ] [ HH.text "+ tag" ] ]
                   <> map (\c -> HH.option [ HP.value c.ctTag ] [ HH.text c.ctName ]) tagChoices) ])

    -- the facts column
    row k v = [ HH.span [ cls "av-k" ] [ HH.text k ], HH.span [ cls "av-v" ] v ]
    np = length a.albumListenedDates
    early = a.albumPlays > np -- the Discogs "Plays" mark also holds plays from before the log
    -- no length on record: the sum of the track durations, if every track has one
    tracksSecs = case tj of
      Just t | Just at <- t.tjTracks, not (null at.atTracks) ->
        map sum (traverse _.tkSecs at.atTracks)
      _ -> Nothing
    ownCount = case tracks <#> _.atTracks of
      Just ts | not (null ts) -> Just (length ts)
      _ -> Nothing
    -- the version's facts (Length, Format, Quality, Label, Added) follow the Versions
    -- choice; rating, plays, Tidal status and tags are the album's
    verFacts = _.xfacts <$> verDetail
    lengthRow s n = row "Length" [ HH.text (show ((s + 30) / 60) <> " min" <> maybe "" (\k -> " · " <> show k <> " tracks") n) ]
    factsView =
      HH.div [ cls "av-facts" ] $ concat
        [ case state.version of
            -- the album's own version: its own tracks too, once they are here
            "" -> case ownCount of
                    Just n -> case tracksSecs <|> (if (facts >>= _.afTracks) == Just n then facts >>= _.afLength else Nothing) of
                      Just s -> lengthRow s (Just n)
                      Nothing -> row "Length" [ HH.text (show n <> " tracks") ]
                    Nothing -> case facts >>= _.afLength of
                      Just s -> lengthRow s (facts >>= _.afTracks)
                      Nothing -> []
            "tidal" -> maybe [] (\s -> lengthRow s (length <$> (tracks <#> _.atTracks))) tracksSecs
            -- another version on show: its own tracks say how long it is
            _ -> case tracksSecs <|> (verFacts >>= _.afLength) of
                    Just s -> lengthRow s (length <$> (tracks <#> _.atTracks))
                    Nothing -> []
        -- the plays are the album's, whatever version was played; the dates are in the Plays tab
        , row "Plays" [ HH.button [ cls "av-linkbtn", HE.onClick \_ -> ShowTab "plays", HP.title ("Show the play history" <> (if early && np > 0 then " (also played before the log began)" else "")) ] [ HH.text playsText ] ]
        -- the album's rating (its rated.* tags: clutter's own once seeded from Discogs);
        -- a click on a star sets it, on the star that is set takes it off
        , row "Rating" (map (\i -> HH.button [ cls (if i <= rating then "av-star av-star-on" else "av-star")
                                             , HE.onClick \_ -> RateAlbum a.albumID (if i == rating then 0 else i)
                                             , HP.title (if i == rating then "Take the rating off" else "Rate " <> show i <> "★") ]
                                             [ HH.text (if i <= rating then "★" else "☆") ]) (range 1 5)
                         <> (if null shownHeart then [] else [ HH.span [ cls "av-heart-shown" ] shownHeart ]))
        ]
    -- the rating from the rated.* tags ("rated.****": 4), 0 if none
    rating = fromMaybe 0 (maximum (mapMaybe (\t -> S.stripPrefix (Pattern "rated.*") t <#> \r -> 1 + S.length r) a.albumTags))
    myTags = filter (\t -> S.take 3 t == "my.") a.albumTags
    curatedName t = maybe (S.drop 3 t) _.ctName (find (\c -> c.ctTag == t) state.curated)
    tagChoices = filter (\c -> not (elem c.ctTag myTags)) state.curated
    playsText
      | np == 0 = if early then "before the log began" else "not played yet"
      | otherwise = show np <> " · last " <> S.take 10 (fromMaybe "" (head a.albumListenedDates))

    -- a Tidal album's row: "♥ Tidal" for a favourite (a click takes it off the favourites, also
    -- one that is gone from Tidal), "+ Tidal" for one that is none
    -- (a heart, filled for a favourite: LATB 12-22). Each edition by its own state (the
    -- backend's xfavs): the album's tags are those of all its versions together.
    tidalBtn tid gone
      | isFav tid = [ HH.button [ cls "av-heart av-heart-on", HE.onClick \_ -> TidalUnfav a.albumID tid
                                , HP.title ("A Tidal favourite. Click: take it off your Tidal favourites · T" <> tid) ] [ HH.text "♥" ] ]
      | gone = []
      | otherwise = [ HH.button [ cls "av-heart", HE.onClick \_ -> TidalAdd a.albumID tid
                                , HP.title ("Not a Tidal favourite. Click: add it to your Tidal favourites · T" <> tid) ] [ HH.text "♡" ] ]
    isFav tid = case detail >>= _.xfavs of
      Just fs -> elem ("T" <> tid) fs
      Nothing -> tid == tidalId && elem "tidal.collection" a.albumTags -- an older backend
    ownTidalBtn = if tidalId == "" then [] else tidalBtn tidalId isGone
    -- the hearts after the rating stars (LATB 12-24): in front the edition on show's (on a
    -- record's page the one ▶ plays), a click sets it or takes it off; behind it, staggered,
    -- a second one where another edition of the album is a favourite, whatever version is on
    -- show: a click opens Versions, where each edition has its own. No Tidal edition on
    -- show: the second one alone. None before the details say which editions are favourites
    shownHeart
      | detail == Nothing = []
      | otherwise = shownTidalBtn <> (if null otherFavs then [] else
          [ HH.button [ cls (if null shownTidalBtn then "av-heart av-heart-on" else "av-heart av-heart-on av-heart-behind"), HE.onClick \_ -> ShowTab "versions"
                      , HP.title ((if length otherFavs == 1 then "Another edition is a Tidal favourite: " else "Other editions are Tidal favourites: ") <> S.joinWith ", " otherFavs <> ". Click: the versions, each with its own heart") ] [ HH.text "♥" ] ])
    otherFavs = filter (_ /= shownEdition) favs
    favs = fromMaybe [] (detail >>= _.xfavs)
    shownEdition = case state.version of
      "" | isTidalAlbum -> a.albumID
         | recordTidal -> recordBest
         | useTidal -> "T" <> tidalId
         | otherwise -> ""
      "tidal" -> "T" <> tidalId
      v | verIsTidal -> v
        | otherwise -> ""
    shownTidalBtn
      | shownEdition == "" = []
      | shownEdition == "T" <> tidalId = ownTidalBtn
      | otherwise = editionBtn shownEdition
    editionBtn k = tidalBtn (S.drop 1 k) (fromMaybe false (vinfo k >>= _.viGone))
    -- a shelf or box is shown under the artist (whereView); here only a location that is a link
    locLink = case a.albumLocation of
      Just loc | loc /= "" && whereIs == Nothing -> [ HH.a [ HP.href loc ] [ HH.text loc ] ]
      _ -> []

    -- Wikipedia and AllMusic for the album and each artist (docs/wikidata-plan.md, phase 4);
    -- where Wikidata had nothing, a dimmed search link instead
    readMoreView =
      let artists = filter (\r -> r.arName /= "") (fromMaybe [] a.albumArtists)
          firstArtist = maybe a.albumArtist _.arName (head artists)
          link c tip url txt = HH.a [ HP.href url, cls c, HP.title tip, HP.target "_blank" ] [ HH.text txt ]
          found url txt = link "wiki-link" url url txt
          search url txt = link "wiki-search" "nothing in Wikidata: search" url txt
          wpSearch q = "https://en.wikipedia.org/w/index.php?search=" <> enc q
          amSearch kind q = "https://www.allmusic.com/search/" <> kind <> "/" <> enc q
          pair w am wq amq =
            [ maybe (search (wpSearch wq) "Wikipedia") (\u -> found u "Wikipedia") w
            , HH.text " · "
            , maybe (search amq "AllMusic") (\u -> found u "AllMusic") am
            ]
          albumQ = firstArtist <> " " <> a.albumTitle
          inline name links = [ HH.span [ cls "av-who" ] [ HH.text (" — " <> name <> " ") ] ] <> links
      in
      HH.p [ cls "av-src av-more" ] $
        [ HH.text "Read more: album " ] <> pair a.albumWiki a.albumAllMusic albumQ (amSearch "albums" albumQ)
        <> concat (map (\r -> inline r.arName (pair r.arWiki r.arAllMusic r.arName (amSearch "artists" r.arName))) artists)
    -- enough URL encoding for a search term
    enc = replaceAll (Pattern " ") (Replacement "+")
        <<< replaceAll (Pattern "/") (Replacement "%2F")
        <<< replaceAll (Pattern "?") (Replacement "%3F")
        <<< replaceAll (Pattern "#") (Replacement "%23")
        <<< replaceAll (Pattern "&") (Replacement "%26")
        <<< replaceAll (Pattern "+") (Replacement "%2B")
        <<< replaceAll (Pattern "%") (Replacement "%25")

    -- the file albums on the server that are versions of this album (docs/jellyfin-plan.md)
    files = fromMaybe [] (detail >>= _.xfiles)
    ownStorage = head (mapMaybe (S.stripPrefix (Pattern "storage.")) a.albumTags)

    -- Versions (the tab, after Roon's): one row per version of the album -- the one the page
    -- was opened as, its Tidal album, its file albums, and the rest (other records, Apple
    -- Music, Qobuz). A click on a row's cover or name shows that version: its tracks, its
    -- length, and ▶ plays it. Each row has the version's own links (its place, Discogs,
    -- Tidal, Jellyfin, its own page) and what can be done with it: its cover on the album's
    -- card, + Tidal, × for a version that does not belong.
    versionsData =
      let vrow r =
            let on = r.key == Just state.version
                pickable = r.key /= Nothing
                sel = ShowVersion (fromMaybe "" r.key)
                pic = if r.cover /= ""
                        then HH.img [ HP.src r.cover, HP.alt "", cls "av-vrow-img" ]
                        else HH.span [ cls "av-vrow-img av-vrow-ph" ]
                               [ HH.img [ HP.src ("/icons/" <> fromMaybe "record-icon.svg" (versionIcon r.vk)), HP.alt "" ] ]
            in
            -- a click anywhere on a row that can be shown chooses it: one button lies under
            -- the whole row, the row's own controls (links, heart, ⋯, the id) above it
            HH.div [ cls ((if on then "av-vrow av-vrow-on" else "av-vrow") <> (if pickable && not on then " av-vrow-pick" else "")) ] $
              (if pickable then [ HH.button [ cls "av-vrow-hit", HE.onClick \_ -> sel, HP.title r.tip ] [] ] else [])
              <>
              [ HH.span [ cls "av-vrow-cover" ] [ pic ]
              , HH.div [ cls "av-vrow-what" ] $
                  (if on then [ HH.div [ cls "av-vrow-showing" ] [ HH.text "Showing" ] ] else [])
                  <> [ HH.span [ cls "av-vrow-name", HP.title r.tip ] [ HH.text r.name ] ]
                  <> (if null r.sub then [] else [ HH.div [ cls "av-vrow-sub" ] r.sub ])
                  <> [ HH.div [ cls "av-ids" ]
                         [ HH.span [ cls "av-id", HP.title "Click to select; type it into the search (loupe) to open it" ] [ HH.text r.vk.k ] ] ]
              , HH.div [ cls "av-vrow-q" ] r.qual
              , HH.div [ cls "av-vrow-links" ] r.links
              , HH.div [ cls "av-vrow-acts" ] r.acts
              ]
          dots parts = S.joinWith " · " (filter (_ /= "") parts)
          line parts = if dots parts == "" then [] else [ HH.text (dots parts) ]
          small t = if t == "" then [] else [ HH.small_ [ HH.text t ] ]
          lenText ms mn = dots [ maybe "" (\n -> show n <> " tracks") mn, maybe "" (\sec -> show ((sec + 30) / 60) <> " min") ms ]
          -- Discogs gives year 0 where it has none
          yearOf d = let y = S.take 4 d in if y == "0" || y == "0000" then "" else y
          ext url label tip = HH.a [ HP.href url, HP.target "_blank", HP.title tip ] [ HH.text (label <> " ↗") ]
          appl url label tip = HH.a [ HP.href url, HP.title tip ] [ HH.text (label <> " ↗") ]
          page k = HH.a [ HP.href "#", HE.onClick \_ -> ShowAlbum k, HP.title "Open this version's own page" ] [ HH.text "its page" ]
          tidalLinks t = [ appl ("tidal://album/" <> t) "Tidal app" "Open in the Tidal app"
                         , ext ("https://listen.tidal.com/album/" <> t) "Tidal web" "Open in Tidal's web player" ]
          openLink vk label = case versionOpen vk of
            Just o -> [ (if o.app then appl else ext) o.href label o.title ]
            Nothing -> []
          storageBtn st = if st == "" then [] else
            [ HH.button [ cls "av-linkbtn", HE.onClick \_ -> ShowList (AlbumList (Just ("Server " <> st))), HP.title ("All albums stored in " <> st) ]
                        [ HH.text ("Storage " <> st) ] ]
          placeBtn (Tuple shelf n) =
            HH.button [ cls "av-linkbtn", HE.onClick \_ -> ShowListSort (AlbumList (Just shelf)) "Default" Asc, HP.title ("Show " <> shelf) ]
                      [ HH.text (shelf <> " · #" <> show n) ]
          -- the album layer by hand (slice 3): every version of an album of two or more
          -- can be taken off (×), and one that clutter holds can lead the album
          -- (the server's list: not a stand-in release, nor the page of an Apple twin)
          albumKeys = fromMaybe [] (detail >>= _.xmembers)
          inAlbum k = elem k albumKeys
          leadKey = fromMaybe a.albumID (detail >>= _.xlead)
          leadSet = fromMaybe false (detail >>= _.xleadSet)
          -- one menu per row (⋯) for what is rarely done to a version:
          --  - the album's face in the lists (Slice 9; was "lead"): the version whose title,
          --    cover, year and date added the album's card shows. The rule picks it (record,
          --    Tidal, files, Apple Music, Qobuz); "Use as album cover" on another version
          --    clutter holds chooses it instead, and the rule can be had back;
          --  - a Tidal edition clutter holds can be removed: it leaves clutter, its plays stay
          --    with the album;
          --  - a version that is not this album is taken off: an album of its own again, its
          --    plays with it.
          rowMenu k held heldTidal =
            let cover
                  | k == leadKey =
                      [ HH.p [ cls "pop-note av-pop-head" ] [ HH.text ("✓ The album's card shows this version" <> (if leadSet then ", chosen by hand" else "")) ] ]
                      <> (if leadSet then [ item (LeadVersion a.albumID "") "Back to the rule: record, Tidal, files, Apple Music, Qobuz" "Let the rule choose the cover" ] else [])
                  | held = [ item (LeadVersion a.albumID k) "Show this version's title and cover on the album's card in the lists" "Use as album cover" ]
                  | otherwise = []
            in
            if not (inAlbum k) then [] else
              [ HH.span [ cls "pop-anchor" ]
                  [ HH.button [ cls "av-vrow-x", HE.onClick \_ -> TogglePop ("x:" <> k), HP.title "This version: album cover, remove, not this album" ] [ HH.text "⋯" ]
                  , HH.div [ cls (pop ("x:" <> k) <> " pop-right") ] $
                      cover
                      <> (if heldTidal then [ item (RemoveEdition a.albumID k) "This edition leaves clutter; its plays stay with the album" "Remove this edition" ] else [])
                      <> [ item (SplitVersion a.albumID k) "Not this album: an album of its own again; its plays go with it" "Not this album" ]
                  ] ]
          allVersions = fromMaybe [] (detail >>= _.xversions)
          verYear k = maybe "" (\v -> yearOf v.cvReleased) (find (\v -> v.cvKey == k) allVersions)
          -- the cover of a version other than the page's own: known once it is on show
          shownCover k = case vinfo k of
            Just i | i.viCover /= "" -> i.viCover
            _ -> if state.version == k then maybe "" _.albumCover state.verA else ""
          -- tracks and length, and the date added, of a version other than the page's own
          lenOf k = lenText (vinfo k >>= _.viSecs) (vinfo k >>= _.viTracks)
          addedOf k = maybe "" (\i -> if i.viAdded == "" then "" else "added " <> S.take 10 i.viAdded) (vinfo k)
          -- a Tidal row, like a record's: "Tidal · 1971", under it the copyright line (which
          -- tells the editions apart) and the date added. Favourite or not is the heart's to
          -- say (LATB 12-23); gone from Tidal is in the name.
          tidalName year gone = dots [ "Tidal", year, if gone then "gone from Tidal" else "" ]
          tidalSub tid label title added =
            line [ fromMaybe "" label, if title /= "" && title /= a.albumTitle then title else "", added
                 , if tid == tidalId && elem "tidal.later" a.albumTags then "saved for later on Tidal" else "" ]
          labelOf k = vinfo k >>= _.viLabel
          titleOfVer k = maybe "" _.cvTitle (find (\v -> v.cvKey == k) allVersions)
          explicit = if maybe false _.afExplicit facts then "explicit" else ""
          ownActs = rowMenu a.albumID true isTidalAlbum
          ownBase = { vk: { k: a.albumID, l: a.albumFormat }, key: Just "", cover: a.albumCover
                    , tip: "The album as it was opened · " <> a.albumID }
          ownRow
            | isDiscogs =
                vrow { vk: ownBase.vk, key: ownBase.key, cover: ownBase.cover, tip: ownBase.tip
                     , name: dots [ firstFormat a.albumFormat, yearOf a.albumReleased ]
                     , sub: line [ fromMaybe "" (facts >>= _.afLabel), maybe "" (\d -> if d == "" then "" else "added " <> S.take 10 d) a.albumAdded ]
                     , qual: line [ S.joinWith ", " (map S.trim (drop 1 (S.split (Pattern ",") a.albumFormat))) ]
                             <> small (lenText (facts >>= _.afLength) (facts >>= _.afTracks))
                     , links: maybe [] (\w -> [ placeBtn w ]) whereIs <> locLink <> [ ext a.albumURL "Discogs" "Open on Discogs" ]
                     , acts: ownActs }
            | isTidalAlbum =
                vrow { vk: ownBase.vk, key: ownBase.key, cover: ownBase.cover, tip: ownBase.tip
                     , name: tidalName (yearOf a.albumReleased) isGone
                     , sub: tidalSub tidalId (facts >>= _.afLabel) "" (maybe "" (\d -> if d == "" then "" else "added " <> S.take 10 d) a.albumAdded)
                     , qual: line [ fromMaybe "" (facts >>= _.afQuality), explicit ]
                             <> small (lenText (facts >>= _.afLength) (facts >>= _.afTracks))
                     , links: tidalLinks tidalId
                     , acts: ownTidalBtn <> ownActs }
            | isFile =
                vrow { vk: ownBase.vk, key: ownBase.key, cover: ownBase.cover, tip: ownBase.tip
                     , name: dots [ "Files", fromMaybe "" ownStorage ]
                     , sub: line [ yearOf a.albumReleased, maybe "" (\d -> if d == "" then "" else "added " <> S.take 10 d) a.albumAdded ]
                     , qual: line [ fromMaybe "" (detail >>= _.xquality) ]
                             <> small (lenText (facts >>= _.afLength) (facts >>= _.afTracks))
                     , links: storageBtn (fromMaybe "" ownStorage) <> openLink ownBase.vk "Jellyfin"
                     , acts: ownActs }
            | otherwise =
                vrow { vk: ownBase.vk, key: ownBase.key, cover: ownBase.cover, tip: ownBase.tip
                     , name: a.albumFormat, sub: [], qual: []
                     , links: openLink ownBase.vk "Open", acts: ownActs }
          -- a Tidal album that is no favourite is a version, but clutter does not hold it
          -- (xversions: key alone, no title), so it cannot lead
          tKey = "T" <> tidalId
          tidalHeld = maybe true (\v -> v.cvTitle /= "") (find (\v -> v.cvKey == tKey) allVersions)
          tidalRow =
            -- a release's or a file album's Tidal album (a Tidal album is its own row)
            if not isTidalAlbum && hasTidal
              then [ vrow { vk: { k: tKey, l: "Tidal" }, key: Just "tidal", cover: shownCover tKey
                          , tip: "The Tidal album: its tracks, quality and ▶ · " <> tKey
                          , name: tidalName (verYear tKey) isGone
                          , sub: tidalSub tidalId (labelOf tKey) (titleOfVer tKey) (addedOf tKey)
                          , qual: line [ fromMaybe "" (facts >>= _.afQuality) ] <> small (lenOf tKey)
                          , links: tidalLinks tidalId <> [ page tKey ]
                          , acts: ownTidalBtn <> rowMenu tKey tidalHeld tidalHeld } ]
              else []
          fileRow f =
            vrow { vk: { k: f.fvKey, l: "Files" }, key: Just f.fvKey, cover: shownCover f.fvKey
                 , tip: f.fvTitle <> " — " <> f.fvArtist <> ": its tracks, quality and ▶ · " <> f.fvKey
                 , name: dots [ "Files", f.fvStorage ]
                 -- a different title, or linked to another release of this album: say so
                 , sub: line [ verYear f.fvKey, if f.fvTitle /= a.albumTitle then f.fvTitle else "", addedOf f.fvKey ]
                        <> (case f.fvOwner of
                              Just o -> [ HH.text " · linked to the "
                                        , HH.a [ HP.href "#", HE.onClick \_ -> ShowAlbum o, HP.title "The release these files are linked to" ]
                                               [ HH.text (fromMaybe "other release" f.fvOwnerFormat) ] ]
                              Nothing -> [])
                 , qual: line [ fromMaybe "" f.fvQuality ] <> small (lenOf f.fvKey)
                 , links: storageBtn f.fvStorage
                          <> (if f.fvUrl == "" then [] else [ ext f.fvUrl "Jellyfin" "Open in Jellyfin" ])
                          <> [ page f.fvKey ]
                 , acts: rowMenu f.fvKey true false }
          -- the album's other versions not shown above (album layer): other records, more
          -- editions of a stream, Apple Music, Qobuz
          shownKeys = [ a.albumID ] <> map _.fvKey files <> (if hasTidal then [ tKey ] else [])
          otherRow v =
            let letter = S.take 1 v.cvKey
                kind = case letter of
                  "D" -> firstFormat v.cvFormat
                  "T" -> "Tidal"
                  "A" -> "Apple Music"
                  "Q" -> "Qobuz"
                  "J" -> if v.cvFormat == "" then "Files" else v.cvFormat -- "Files · 1001"
                  _ -> "Version"
                linkName = case letter of
                  "D" -> "Discogs"
                  "T" -> "Tidal app"
                  "J" -> "Jellyfin"
                  _ -> kind
                held = v.cvTitle /= ""
                vk = { k: v.cvKey, l: kind }
                -- a record's place, so that every copy can be found (a click shows that shelf)
                place = case find (\(Tuple k _) -> k == v.cvKey) (fromMaybe [] (detail >>= _.xlocs)) of
                  Just (Tuple _ w) -> [ placeBtn w ]
                  Nothing -> []
            in
            -- another record of the album that clutter holds is picked like the other
            -- versions (its facts and tracklist); the rest are named only
            -- so is another Tidal edition, held or not: picking it takes it in
            vrow { vk, key: if (held && letter == "D") || letter == "T" then Just v.cvKey else Nothing, cover: shownCover v.cvKey
                 , tip: if held then v.cvTitle <> " — " <> v.cvArtist <> " · " <> v.cvKey else v.cvKey <> ": linked; clutter has no details of it"
                 , name: if letter == "T" then tidalName (if held then yearOf v.cvReleased else "") (tidalGone a detail (S.drop 1 v.cvKey))
                         else dots [ kind, if held then yearOf v.cvReleased else "" ]
                 , sub: if held && letter == "T" then tidalSub (S.drop 1 v.cvKey) (labelOf v.cvKey) v.cvTitle (addedOf v.cvKey) else
                        line [ if held then (if v.cvTitle /= a.albumTitle then v.cvTitle else "")
                               else if letter == "T" then "no details yet — click the name to fetch them from Tidal"
                               else "linked only: no tracks or quality here"
                             , addedOf v.cvKey ]
                 , qual: line [ fromMaybe "" (vinfo v.cvKey >>= _.viQuality) ] <> small (lenOf v.cvKey)
                 , links: place <> (if letter == "T" then tidalLinks (S.drop 1 v.cvKey) else openLink vk linkName) <> (if held then [ page v.cvKey ] else [])
                 , acts: (if letter == "T" then maybe [] (\i -> tidalBtn (S.drop 1 v.cvKey) (fromMaybe false i.viGone)) (vinfo v.cvKey) else [])
                         <> rowMenu v.cvKey held (held && letter == "T") }
          -- every version is listed (since 12-05), also one clutter has no details of (an Apple
          -- Music or Qobuz album only linked). A Tidal album held or not (its tracks are
          -- fetched and it plays on the Node).
          others = filter (\v -> not (elem v.cvKey shownKeys) && (v.cvTitle /= "" || elem (S.take 1 v.cvKey) [ "T", "A", "Q" ])) allVersions
          keyed = [ Tuple a.albumID ownRow ]
                  <> map (Tuple tKey) tidalRow
                  <> map (\f -> Tuple f.fvKey (fileRow f)) files
                  <> map (\v -> Tuple v.cvKey (otherRow v)) others
          kindRank k = versionRank { k, l: "" }
          -- a fixed order (LATB, 12-22): by kind (records, files, Tidal, Apple Music, Qobuz),
          -- then by id, the older one first -- not by which is the cover, a favourite, or held
          rows = map (\r -> r.row) $ sortWith (\r -> r.order) $
                   map (\(Tuple k rw) -> { order: Tuple (kindRank k) (Tuple (S.length k) k), row: rw }) keyed
          -- a version that is not its album's lead: the album, with all its versions, one click away
          ofRow = case detail >>= _.xof of
            Just o -> [ HH.p [ cls "av-ver-of" ]
                          [ HH.text "Version of "
                          , HH.a [ HP.href "#", HE.onClick \_ -> ShowAlbum o.cvKey, HP.title (o.cvArtist <> " — " <> o.cvTitle <> ": the album and all its versions") ]
                                 [ HH.text (firstFormat o.cvFormat <> " · " <> o.cvTitle) ] ] ]
            Nothing -> []
      in { rows, ofRow, count: length keyed }
    versionsPane =
      let n = versionsData.count
          name = fromMaybe a.albumID (detail >>= _.xname)
      in
      [ HH.div [ cls "av-versions" ] $
          versionsData.ofRow
          <> [ HH.div [ cls "av-sect-head" ]
                 [ HH.h2_ [ HH.text (show n <> (if n == 1 then " version" else " versions") <> " of this album") ]
                 , HH.span [ cls "av-ids" ] (if name == a.albumID then [] else [ HH.span [ cls "av-id", HP.title "The album's id: type it into the search (loupe) to open it" ] [ HH.text name ] ]) ] ]
          <> versionsData.rows
          <> [ HH.div [ cls "av-sect-head av-add-head" ] [ HH.h2_ [ HH.text "Add a version" ] ]
             , HH.div [ cls "av-add" ] [ sameAsView, streamView ]
             ]
      ]

    -- one box for what the album is linked to by hand (kept in clutter's log, nothing is
    -- written to Discogs): any album gets its Tidal / Apple Music / Qobuz
    -- album (T<id>, A<id>, Q<id> or a share link), and any album a Discogs release or master
    -- that describes it without being owned (D<id>, a discogs.com address;
    -- docs/album-layer-plan.md › Discogs references). Each can be taken off (×).
    streamView =
      let linked = fromMaybe [] (detail >>= _.xstreams)
          refs = fromMaybe [] (detail >>= _.xrefs)
          -- any album takes a stream (since 12-05; a Tidal-only album its Apple Music album, say)
          streams = true
          -- a linked stream that is a row above has its × there
          members = fromMaybe [] (detail >>= _.xmembers)
          loose = filter (\k -> not (elem k members)) linked
          -- where to look for one
          qry = enc (a.albumArtist <> " - " <> a.albumTitle)
          lookFor =
            HH.p [ cls "av-src" ] $
              (if isDiscogs then [] else
                 [ HH.a [ HP.href ("https://www.discogs.com/search/?q=" <> qry <> "&type=all"), HP.target "_blank" ] [ HH.text "find on Discogs ↗" ], HH.text "  " ])
              <> (if hasTidal || isTidalAlbum then [] else
                    [ HH.a [ HP.href ("https://listen.tidal.com/search?q=" <> enc (artistNames <> " " <> a.albumTitle)), HP.target "_blank" ] [ HH.text "find on Tidal ↗" ] ])
          label s = (case S.take 1 s of
                       "T" -> "Tidal "
                       "A" -> "Apple Music "
                       "Q" -> "Qobuz "
                       _ -> "") <> S.drop 1 s
          one s =
            HH.p [ cls "av-file" ]
              [ HH.text (label s)
              , HH.button [ cls "av-tag av-unlink", HE.onClick \_ -> UnlinkStream a.albumID s
                          , HP.title "Not this album's stream: take it off" ] [ HH.text "×" ] ]
          refLabel ref = (if S.take 7 ref == "master/" then "Discogs master " <> S.drop 7 ref else "Discogs release " <> S.drop 8 ref)
          oneRef ref =
            HH.p [ cls "av-file" ]
              [ HH.a [ HP.href ("https://www.discogs.com/" <> ref), HP.target "_blank", HP.title "Open on discogs.com" ] [ HH.text (refLabel ref) ]
              , HH.button [ cls "av-tag av-unlink", HE.onClick \_ -> DropRef a.albumID ref
                          , HP.title "Does not describe this album: take it off" ] [ HH.text "×" ] ]
          box =
            HH.div [ cls "av-streambox" ]
              [ HH.input [ HP.value state.streamRef
                         , HP.placeholder (if streams then "T<id>, A<id>, Q<id>, [r<id>] or a link" else "[r<id>], D<id> or a discogs.com link")
                         , HE.onValueInput SetStreamRef
                         -- Return links, as the button does
                         , HE.onKeyDown \e -> if KE.key e == "Enter" && S.trim state.streamRef /= "" then LinkStream a.albumID else NowKey
                         , HP.title ((if streams then "A Tidal, Apple Music or Qobuz album (another edition is added beside the ones it has), or " else "")
                                     <> "a Discogs release or master that describes this album: credits, label, year. Nothing is added to the Discogs collection.") ]
              , HH.button [ cls "pill", HP.type_ HP.ButtonButton, HE.onClick \_ -> LinkStream a.albumID, HP.disabled (S.trim state.streamRef == "") ]
                          [ HH.text "Link" ]
              ]
      in
      if detail == Nothing then HH.text "" else
        HH.div [ cls "av-files" ] $
          [ HH.h3_ [ HH.text (if streams then "A stream or a Discogs release" else "A Discogs release") ] ]
          <> (if streams then map one loose else []) <> map oneRef refs <> [ box, lookFor ]

    -- on a file album's page: the albums it may be a version of (same or similar title);
    -- a click links the files to that album and shows it; the name opens it first
    -- since slice 3 of the album layer: on any album's page (its row), the albums it may be
    -- the same as, and a search for any other; Join makes the two one album (nothing is
    -- replaced: a version that does not belong is taken off with × in Versions)
    sameAsView =
      let cands = fromMaybe [] (detail >>= _.xcandidates)
          joinBtn c =
            HH.button [ cls "pill", HE.onClick \_ -> JoinAlbum c.cvKey a.albumID
                      , HP.title "The same album: join them (every version of both)" ] [ HH.text "+ Add" ]
          name c =
            [ HH.a [ HP.href "#", HE.onClick \_ -> ShowAlbum c.cvKey, HP.title "Open this album" ]
                   [ HH.text (c.cvTitle <> " — " <> c.cvArtist) ]
            , HH.small_ [ HH.text (" " <> c.cvFormat <> (if c.cvReleased == "" then "" else " · " <> S.take 4 c.cvReleased)
                                   <> (case c.cvHas of
                                         Just h | h /= "" -> " · has " <> h <> " (it stays: a second edition)"
                                         _ -> "")) ] ]
          one c =
            HH.p [ cls "av-file" ] $
              [ joinBtn c ] <> name c <>
              [ HH.button [ cls "av-tag av-unlink", HE.onClick \_ -> NotSame a.albumID c.cvKey true
                          , HP.title "Not the same album: don't suggest it again" ] [ HH.text "×" ]
              ]
          hit c = HH.p [ cls "av-file" ] ([ joinBtn c ] <> name c)
          isRow = case detail of
            Just x -> x.xof == Nothing
            Nothing -> false
          box =
            HH.div [ cls "av-streambox" ]
              [ HH.input [ HP.value state.findQ, HP.placeholder "Find another album: title, artist", HE.onValueInput SetFindQ
                         , HE.onKeyDown \e -> if KE.key e == "Enter" && S.trim state.findQ /= "" then FindAlbums a.albumID else NowKey
                         , HP.title "Words of the title and the artist (beginnings are enough)" ]
              , HH.button [ cls "pill", HP.type_ HP.ButtonButton, HE.onClick \_ -> FindAlbums a.albumID, HP.disabled (S.trim state.findQ == "") ]
                          [ HH.text "Find" ]
              ]
          -- those marked × , small, each with ↺ to suggest it again
          notSame = fromMaybe [] (detail >>= _.xnotsame)
          gone c =
            HH.p [ cls "av-file av-notsame" ]
              [ HH.text ("not " <> c.cvTitle <> " — " <> c.cvArtist <> " ")
              , HH.button [ cls "av-tag", HE.onClick \_ -> NotSame a.albumID c.cvKey false
                          , HP.title "Suggest it again" ] [ HH.text "↺" ] ]
      in
      if not isRow then HH.text "" else
        HH.div [ cls "av-files" ] ([ HH.h3_ [ HH.text "An album clutter has" ] ] <> map one cands <> map gone notSame <> [ box ] <> map hit state.found)

    -- no cover of its own: the image of its first Discogs reference that has one, as soon as
    -- the references are there (the server shows it on the list cards from then on; a cover
    -- of its own, a Jellyfin image found later, always wins)
    refCover = case state.refsX of
      Just (Tuple rid rs) | rid == a.albumID -> head (mapMaybe (\r -> r.rfData >>= _.drCover) rs)
      _ -> Nothing

    -- tracks, credits and review from /api/albumtq, once they are there and belong to this album
    tj = case state.albumT of
      Just t | t.tjId == (if verOwn then state.version else a.albumID) -> Just t
      _ -> Nothing
    tracks = tj >>= _.tjTracks

    -- the review: its first four lines, all of it after "more"; folded again with each album
    aboutView = case tracks >>= _.atReview of
      Just txt | txt /= "" ->
        [ HH.div [ cls "av-about" ]
            [ HH.div [ cls (if state.aboutOpen then "av-about-text" else "av-about-text av-clamp") ] [ HH.text txt ]
            -- only when the review is longer than the lines shown
            , if state.aboutLong || state.aboutOpen
                then HH.button [ cls "av-expand", HE.onClick \_ -> ToggleAbout, HP.title (if state.aboutOpen then "Fold the text" else "Show the whole text") ]
                               [ HH.text (if state.aboutOpen then "⌃" else "⌄") ]
                else HH.text ""
            , case tracks >>= _.atReviewUrl of
                -- a Wikipedia lead (CC BY-SA): say whom it is about, and link the article
                Just url ->
                  HH.p [ cls "av-src" ]
                    [ HH.text (maybe "From " (\n -> "About " <> n <> ", from ") (tracks >>= _.atReviewAbout))
                    , HH.a [ HP.href url, HP.target "_blank", HP.rel "noopener" ] [ HH.text "Wikipedia" ]
                    , HH.text " (CC BY-SA)"
                    ]
                Nothing ->
                  HH.p [ cls "av-src" ] [ HH.text (fromMaybe "Review" (tracks >>= _.atReviewSource) <> ", via Tidal") ]
            , readMoreView
            ]
        ]
      _ -> [ HH.div [ cls "av-about" ] [ readMoreView ] ]

    -- the track list, with a line per disc and per work; ↻ fetches it again
    tracksView =
      [ HH.div [ cls "av-tracks" ] $
          [ HH.div [ cls "av-sect-head av-shown" ] $
              -- whose tracks: the version on show (chosen in Versions)
              [ HH.span_ [ HH.text (S.joinWith " · " (filter (_ /= "")
                             [ shownName
                             , maybe "" (\t -> "from " <> t.atSource) tracks
                             , fromMaybe "" (tracks >>= _.atQuality)
                             , maybe "" (\t -> S.take 10 t.atFetched) tracks ])) ] ]
              <> [ HH.button [ cls "av-tag", HE.onClick \_ -> RefreshTracks, HP.disabled state.tracksLoading
                             , HP.title "Fetch tracks, credits and review again" ] [ HH.text "↻" ] ]
          ] <> case tracks of
                 Just t -> trackRows t.atTracks
                 Nothing | state.tracksLoading -> [ HH.p [ cls "av-note" ] [ HH.text "Loading tracks…" ] ]
                         | otherwise -> [ HH.p [ cls "av-note" ] [ HH.text (maybe "No tracks." (\t -> "No tracks: " <> t.tjError) tj) ] ]
      ]
    isFile = S.take 1 a.albumID == "J"
    shownName = case state.version of
      "" | isDiscogs -> firstFormat a.albumFormat
         | isFile -> "Files" <> maybe "" (" · " <> _) ownStorage
         | isTidalAlbum -> "Tidal"
         | otherwise -> a.albumFormat
      "tidal" -> "Tidal"
      _ | verIsRecord -> maybe "Record" (firstFormat <<< _.albumFormat) state.verA
        | verIsTidal -> "Tidal"
        | otherwise -> "Files" <> maybe "" (\f -> if f.fvStorage == "" then "" else " · " <> f.fvStorage) playFile
    isTidalAlbum = S.take 1 a.albumID == "T"
    trackRows :: Array Track -> Array (H.ComponentHTML Action () m)
    trackRows ts =
      let discs = nub (map _.tkDisc ts)
          multi = length discs > 1
          -- the position column is as wide as the longest position ("CD-12", "DVD-3"), so
          -- that none wraps and the titles stay in line
          posLen = fromMaybe 2 (maximum (map (S.length <<< _.tkPos) ts))
          rowStyle = "grid-template-columns: max(34px, " <> show posLen <> "ch) minmax(0, 1fr) auto"
          -- other artists than the album's on some track: show them (compilations)
          showArtists = any (\t -> not (null t.tkArtists) && S.joinWith ", " t.tkArtists /= artistNames) ts
                        && S.contains (Pattern "Various") a.albumArtist
          one (Tuple prev t) =
            (if multi && map _.tkDisc prev /= Just t.tkDisc
               then [ HH.div [ cls "av-disc" ] [ HH.text ("Disc " <> show t.tkDisc) ] ] else [])
            <> (case t.tkWork of
                  Just w | (prev >>= _.tkWork) /= Just w || map _.tkDisc prev /= Just t.tkDisc ->
                    [ HH.div [ cls "av-work" ] [ HH.text w ] ]
                  _ -> [])
            <> [ HH.div [ cls (if t.tkWork == Nothing then "av-trk" else "av-trk av-mov"), HP.style rowStyle ]
                 [ HH.span [ cls "av-trk-n" ] [ HH.text t.tkPos ]
                 , HH.span [ cls "av-trk-t" ] $
                     [ HH.text t.tkTitle ]
                     <> (if showArtists then [ HH.small_ [ HH.text (S.joinWith ", " t.tkArtists) ] ] else [])
                 , HH.span [ cls "av-trk-d" ] [ HH.text (maybe "" mmss t.tkSecs) ]
                 ]
               ]
      in concat (map one (zip (cons Nothing (map Just ts)) ts))
    mmss s = (if s >= 3600 then show (s / 3600) <> ":" <> two ((s `mod` 3600) / 60) else show (s / 60)) <> ":" <> two (s `mod` 60)
    two n = (if n < 10 then "0" else "") <> show n

    -- who did what, folded away
    creditsView = case tracks of
      Just t | not (null t.atCredits) ->
        [ HH.div [ cls "av-credits" ]
            [ HH.div [ cls "av-sect-head av-shown" ] [ HH.span_ [ HH.text (shownName <> " · from " <> t.atSource) ] ]
            , HH.div [ cls "av-facts" ] (concat (map (\c -> row c.crRole (commaSep (map person c.crNames)))
                                                    -- Discogs' catch-all "Other [...]" roles last
                                                    (filter (not <<< isOther) t.atCredits <> filter isOther t.atCredits)))
            ]
        ]
      Nothing | state.tracksLoading -> [ HH.p [ cls "av-note" ] [ HH.text "Loading…" ] ]
      _ -> [ HH.p [ cls "av-note" ] [ HH.text "No credits for this version." ] ]

    isOther c = S.take 5 c.crRole == "Other"

    -- what the references say: one fold per reference, credits open (an opera's cast), the
    -- tracklist only when asked for
    refData = case state.refsX of
      Just (Tuple k rs) | k == a.albumID -> rs
      _ -> []
    refDataView =
      if null refData then [] else
        [ HH.div [ cls "av-refs" ] $
            [ HH.h3_ [ HH.text "From Discogs "
                     , HH.button [ cls "av-tag", HE.onClick \_ -> RefreshRefs, HP.title "Fetch from Discogs again" ] [ HH.text "↻" ] ] ]
            <> map refOne refData
        ]
    refOne rf = case rf.rfData of
      Nothing -> HH.p [ cls "av-note" ] [ HH.a [ HP.href rf.rfUrl, HP.target "_blank" ] [ HH.text rf.rfRef ], HH.text (": " <> rf.rfError) ]
      Just d ->
        let isMaster = S.take 7 d.drRef == "master/"
            yr = maybe "" show d.drYear
            line = S.joinWith " · " (filter (_ /= "")
                     [ S.trim (d.drLabel <> " " <> d.drCatno), d.drFormat, d.drCountry
                     , (if isMaster then maybe "" (\m -> "first " <> show m) d.drMasterYear else "")
                     , (if isMaster && d.drMasterYear == d.drYear then "" else yr) ])
        in
        HH.div [ cls "av-ref" ] $
          [ HH.p_ [ HH.a [ HP.href d.drUrl, HP.target "_blank", HP.title "Open on discogs.com" ]
                        [ HH.text ((if isMaster then "Master · " else "Release · ") <> d.drArtist <> " — " <> d.drTitle) ] ]
          , HH.p [ cls "av-note" ] [ HH.text (line <> (if isMaster then " (main release " <> show d.drRelease <> ")" else "")) ]
          ]
          <> (if null d.drCredits then [] else
                [ HH.details [ cls "av-credits", HP.attr (HH.AttrName "open") "" ]
                    [ HH.summary_ [ HH.text ("Credits (" <> show (length d.drCredits) <> ")") ]
                    , HH.div [ cls "av-facts" ] (concat (map (\c -> row c.crRole [ HH.text (S.joinWith ", " c.crNames) ])
                                                            (filter (not <<< isOther) d.drCredits <> filter isOther d.drCredits)))
                    ] ])
          <> (if null d.drTracks then [] else
                [ HH.details [ cls "av-credits" ]
                    [ HH.summary_ [ HH.text ("Tracklist (" <> show (length d.drTracks) <> ")") ]
                    , HH.div [ cls "av-tracks" ] (trackRows d.drTracks)
                    ] ])

    -- the album strips: other versions, more by the artists, similar albums; all from the library
    stripsView = case _.xrelated <$> detail of
      Nothing -> []
      Just rel ->
        strip "Other versions" "in my library" rel.relVersions
        <> strip artistNames "in my library" rel.relByArtist
        <> strip "Similar albums" ("in my library · " <> S.drop 6 rel.relSimilarName <> " · longest not played first") rel.relSimilar
    strip title sub refs =
      if null refs then [] else
        [ HH.div [ cls "av-sect" ]
          [ HH.div [ cls "av-sect-head" ] [ HH.h2_ [ HH.text title ], HH.span_ [ HH.text sub ] ]
          , HH.div [ cls "av-strip av-row" ] (map card refs)
          ]
        ]
    card :: AlbumRef -> H.ComponentHTML Action () m
    card r =
      let fmt = fromMaybe "" (head (S.split (Pattern ",") r.rFormat)) in
      HH.button [ cls (if r.rId == a.albumID || elem r.rId (fromMaybe [] (detail >>= _.xmembers)) then "av-card av-card-this" else "av-card"), HE.onClick \_ -> ShowAlbum r.rId, HP.title (r.rArtist <> " – " <> r.rTitle) ] $
        [ HH.img [ HP.src (if r.rCover == "" then "/icons/no-cover.png" else r.rCover), HP.alt "" ]
        , HH.span [ cls "av-card-y" ] [ HH.text (S.joinWith " · " (filter (_ /= "") [ r.rYear, fmt ])) ]
        , HH.span [ cls "av-card-t" ] [ HH.text r.rTitle ]
        , HH.span [ cls "av-card-a" ] [ HH.text r.rArtist ]
        ] <> (if r.rNote == "" then [] else [ HH.span [ cls "av-card-y" ] [ HH.text r.rNote ] ])

    -- every play from the log, newest first, with a bar per year
    playYears = mapMaybe (fromString <<< S.take 4) a.albumListenedDates
    yearNow = fromMaybe 0 (fromString (fromRight "" (formatDateTime "YYYY" now)))
    playsView =
      HH.div [ cls "album-plays av-plays" ] $
        case a.albumListenedDates of
          [] -> [ HH.p_ [ HH.text (if early then "Played before the log began." else "Not played yet.") ] ]
          ds -> [ HH.p_ [ HH.text $ "Played " <> show np <> (if np == 1 then " time" else " times")
                                    <> (if early then ", and before the log began" else "") ]
                , yearsView
                , HH.ul_ (map (\d -> HH.li_ [ HH.text $ replaceAll (Pattern "T") (Replacement " ") (S.take 16 d) ]) ds)
                ]
    yearsView =
      let first = fromMaybe yearNow (minimum playYears)
          ys = range first (max first yearNow)
          count y = length (filter (_ == y) playYears)
          mx = max 1 (fromMaybe 1 (maximum (map count ys)))
          bar y =
            let n = count y
                h = if n == 0 then 2 else 8 + (26 * n) / mx
            in HH.div [ cls "av-year", HP.title (show y <> ": " <> show n) ]
                 [ HH.i [ cls (if n == 0 then "z" else "n"), HP.style ("height:" <> show h <> "px") ] []
                 , HH.text (S.drop 2 (show y))
                 ]
      in HH.div [ cls "av-years" ] (map bar ys)

--L.div_ [L.class_ "login-message"] $ do
-- L.p_ $ "Tidal Album <" <> show (albumID a) <> ">."
-- L.br_ []
-- let qry = T.replace " " "+" $ albumArtist a <> "+-+" <> albumTitle a
-- L.p_ $ do
--   L.toHtml ("Search \"" <> albumTitle a <> "\" by " <> albumArtist a <> " on ")
--   L.a_ [L.href_ $ "https://www.discogs.com/search/?q=" <> qry <> "&type=all"] "DISCOGS"
  -- allow :: forall r i. String -> HH.IProp ( allow :: String | r ) i
  -- allow = HH.prop (HH.PropName "allow")
  -- frameborder :: forall r i. String -> HH.IProp ( frameborder :: String | r ) i
  -- frameborder = HH.prop (HH.PropName "frameborder")

  noAlbum :: forall w i. HH.HTML w i
  noAlbum =
    HH.div
      [ HP.id "root" ]
      [
        HH.h1 [ ] [ HH.text "This is the Clutter App!" ]
      , HH.div
        [ HP.class_ $ HH.ClassName "login-message" ]
        [ HH.span_
          [ HH.h2 [ ] [ HH.text "...server is working..." ] ]
        ]
      ]
