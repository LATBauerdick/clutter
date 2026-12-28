module Render (
  render
  ) where

import Prelude
import GetStuff (_encodeURIComponent)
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
import Halogen.HTML.Properties as HP
import Halogen.HTML.Events as HE
import Web.UIEvent.KeyboardEvent as KE

import Data.DateTime (DateTime, date, year)
import Data.Enum (fromEnum)
import Data.Formatter.DateTime (formatDateTime)
import Data.String (take, drop, length, contains, stripPrefix, joinWith, toLower, split, trim) as S
import Data.String.Common (replaceAll)
import Data.String.Pattern (Pattern(..), Replacement(..))

import Types (Album, VersionRef, AlbumRef, ReviewJ, Track, State, AlbumList(..), Action(..), SortOrder(..), pLocList, rowRef)
import RenderPlayer (hasNow, nowLink, renderBar, renderNow)
import RenderTopMenu (renderSide, renderTop, renderTools, shownAlbums)
import Quality (bestVersion, kindOf, versionOnShow)
import Stores (filesLabel, listTitle, placeText, posText, storeName)
import Links (Added(..), addedOf)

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
                            [ row.rrYear, if row.rrMins == "" || row.rrMins == "0" then "" else row.rrMins <> " min", storeName state row.rrStorage ])) ]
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
        , HH.small_ [ HH.text (" " <> filesLabel state c.cvFormat <> (if c.cvReleased == "" then "" else " · " <> S.take 4 c.cvReleased)) ]
        ]

  albumView :: forall m. Maybe Album -> DateTime -> H.ComponentHTML Action () m
  albumView am now = case am of
                    Just a -> HH.div_ [ renderAlbumView a now
                                      ]
                    Nothing -> HH.div_ [ noAlbum ]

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
      [ HH.button [ tc "tile-cover", HE.onClick \_ -> if state.selecting then SelectAlbum a.albumID else ShowRow (rowRef a) ]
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

  -- the version of an album of one: its format, or for files the server's kind of label with
  -- where they are stored ("Files · imspl"), from the album's storage tag (LATB 12-27)
  onlyVersion :: Album -> VersionRef
  onlyVersion a = { k: a.albumID, l: label }
    where
    label
      | S.take 1 a.albumID == "J" = S.joinWith " · " ([ "Files" ] <> take 1 (mapMaybe (S.stripPrefix (Pattern "storage.")) a.albumTags))
      | otherwise = a.albumFormat

  -- a version's name beside its icon: files by their store alone ("Manzoni"), since the
  -- icon says that they are files (LATB 12-27)
  besideIcon :: String -> String
  besideIcon l = case S.stripPrefix (Pattern "Files · ") l of
    Just n -> storeName state n
    Nothing -> shortVersion l

  -- a version's mark: the icon of its kind (a record by its format, Tidal, Apple Music,
  -- Qobuz, files) with its name beside it, a link where the version lives
  versionMark :: forall m. VersionRef -> String -> H.ComponentHTML Action () m
  versionMark v txt =
    let body = (case versionIcon v of
                  Just f -> [ HH.img [ HP.src ("/icons/" <> f), HP.alt "", tc "ver-icon" ] ]
                  Nothing -> [])
               <> [ HH.span [ tc "ver-name" ] [ HH.text txt ] ]
    in case versionOpen v of
      Just o -> HH.a ([ HP.href o.href, HP.title (o.title <> " · " <> filesLabel state v.l), tc "ver" ] <> (if o.app then [] else [ HP.target "_blank" ])) body
      Nothing -> HH.span [ tc "ver", HP.title (filesLabel state v.l) ] body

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
      _ -> [ onlyVersion a ]
    -- one entry per name, with the number of versions under it
    names = nub (map (\v -> besideIcon v.l) vs0)
    groups = mapMaybe (\n -> map (\v -> { v, n, count: length (filter (\w -> besideIcon w.l == n) vs0) })
                                   (find (\w -> besideIcon w.l == n) vs0)) names
    -- the face's record says how many discs it has: "Vinyl ×2"
    discs = discsOf a
    between xs = concat (mapWithIndex (\i x -> if i == 0 then [ x ] else [ HH.span [ tc "ver-sep" ] [ HH.text " · " ], x ]) xs)
    ver g =
      let txt = case discs of
            Just (Tuple what d) | S.take 1 g.v.k == "D" && g.v.k == a.albumID -> what <> " ×" <> show d
            _ -> g.n <> (if g.count > 1 then " ×" <> show g.count else "")
      in versionMark g.v txt
    pos = if not (pLocList state.listName) then [] else
      case map snd a.albumShelf of
        Just i | i /= "" -> [ HH.span [ tc "tile-pos" ] [ HH.text i ], HH.text " · " ]
        _ -> []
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
  artistOf a = case filter (_ /= "") (map _.arName a.albumArtists) of
    [] -> a.albumArtist
    ns -> S.joinWith ", " ns

  renderHovAlbumInfo :: forall m. Album -> H.ComponentHTML Action () m
  renderHovAlbumInfo a =
    -- a card under the tile while the pointer is on it: title and artist in full (the
    -- lines under the cover cut them off) with the year, the versions, length and plays on
    -- one line (LATB 12-26), and the location -- a click shows that shelf
    let np = length a.albumListenedDates
        year = if a.albumReleased == "0" then "" else S.take 4 a.albumReleased
        -- the versions as on the card, each with its mark and name
        vs0 = case a.albumVersions of
          Just vs | length vs > 1 -> sortWith versionRank vs
          _ -> [ if S.take 1 a.albumID == "J" then onlyVersion a else { k: a.albumID, l: shortVersion a.albumFormat } ]
        vers = [ HH.p [ tc "hov-meta hov-vers" ]
                   (concat (mapWithIndex (\i v -> (if i == 0 then [] else [ HH.span [ tc "ver-sep" ] [ HH.text " · " ] ]) <> [ versionMark v (if S.take 1 v.k == "J" then besideIcon v.l else v.l) ]) vs0)) ]
        plays = if np == 0 then (if a.albumPlays > 0 then "played before the log" else "not played yet")
                else if np == 1 then "played once" else "played " <> show np <> "×"
        -- "48 min", "1h10"; one that stands in for a missing length says whose it is
        row = rowRef a
        len = case row.secs of
          Just s | s > 0 ->
            let m = (s + 30) / 60
                mm = mod m 60
            in (if m < 60 then show m <> " min" else show (m / 60) <> "h" <> (if mm < 10 then "0" else "") <> show mm)
               <> maybe "" (" " <> _) row.secsFrom
          _ -> ""
        loc = case a.albumShelf of
          Just at@(Tuple shelf _) ->
            [ HH.p [ tc "hov-meta" ]
                [ HH.button [ tc "hov-loc", HE.onClick \_ -> ShowListSort (AlbumList (Just shelf)) "Default" Asc, HP.title ("Show " <> listTitle state shelf) ]
                            [ HH.text (placeText state at) ] ] ]
          Nothing -> []
        meta t = if t == "" then [] else [ HH.p [ tc "hov-meta" ] [ HH.text t ] ]
    in
    HH.div [ tc "hov-album-info" ] $
           [ HH.p [ tc "hov-title" ] [ HH.text a.albumTitle ]
           , HH.p [ tc "hov-artist" ] ([ HH.text (artistOf a) ] <> (if year == "" then [] else [ HH.span [ tc "hov-year" ] [ HH.text (" · " <> year) ] ]))
           ]
           <> vers
           <> meta (S.joinWith " · " (filter (_ /= "") [ len, plays ]))
           <> loc

  -- the album page, laid out after Roon's (docs/album-page-plan.md, design A, phase 0):
  -- one view for a Discogs release (D…) and for a stream without one (T…, A…)
  renderAlbumView :: forall m. Album -> DateTime -> H.ComponentHTML Action () m
  renderAlbumView a now =
    HH.div [ cls "album-view av" ]
      [ HH.div [ cls "av-hero" ]
        [ HH.a [ HP.href (if shown.veUrl /= "" then shown.veUrl else a.albumURL), cls "av-cover" ]
            [ HH.img [ HP.src (largeCover heroCover), HP.alt "cover image" ] ]
        , HH.div [ cls "av-head" ]
          [ HH.p [ cls "av-date" ] [ HH.text (S.joinWith " · " (filter (_ /= "") [ headDate, shownEP ])) ]
          , HH.h1 [ cls "av-title" ] [ HH.text a.albumTitle ]
          , HH.p [ cls "av-artist" ] (case filter (\r -> r.arName /= "") a.albumArtists of
                                        [] -> [ HH.text artistNames ]
                                        rs -> commaSep (map (artistLink <<< _.arName) rs))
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
          , tabBtn "versions" "Versions" (map (\x -> length x.xvers) detail)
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
    -- the album's details, once they are there; its versions; the one on show
    detail = case state.albumX of
      Just x | x.xid == a.albumID -> Just x
      _ -> Nothing
    vers = maybe [] _.xvers detail
    shown = versionOnShow a detail state.version
    shownKind = kindOf shown
    tidals = filter (\v -> kindOf v == "T") vers
    tabBtn key label n =
      HH.button [ cls (if state.tab == key || (key == "tracks" && not (elem state.tab [ "credits", "versions", "plays" ])) then "av-tab av-tab-on" else "av-tab")
                , HE.onClick \_ -> ShowTab key ]
                ([ HH.text label ] <> case n of
                   Just k | k > 0 -> [ HH.small_ [ HH.text (show k) ] ]
                   _ -> [])
    -- Tidal's and Apple's covers are held at 320 px for the lists; the large one is asked for at 1280
    largeCover u
      | S.contains (Pattern "//resources.tidal.com/images/") u = replaceAll (Pattern "/320x320.jpg") (Replacement "/1280x1280.jpg") u
      | S.contains (Pattern ".mzstatic.com/") u = replaceAll (Pattern "/320x320bb.") (Replacement "/1280x1280bb.") u
      | otherwise = u
    -- the large cover follows the version on show, where clutter holds that version
    heroCover = if shown.veCover /= "" then shown.veCover
                else if a.albumCover /= "" then a.albumCover else fromMaybe "/icons/no-cover.png" refCover
    pop p = if state.menuOpen == Just p then "pop pop-open" else "pop"
    item act tip label = HH.button [ cls "menuitem", HE.onClick \_ -> act, HP.title tip ] [ HH.text label ]
    hasTag t = elem t a.albumTags
    -- Tidal's artist id of a name: from the album's Tidal artists (the store), the album's
    -- own artist keys ("ta:<id>"), or the credits where Tidal gave them
    tidalIds =
      map (\t -> Tuple (S.toLower t.taName) t.taId) (maybe [] _.xartists detail)
      <> mapMaybe (\r -> (S.stripPrefix (Pattern "ta:") r.arKey >>= fromString) <#> Tuple (S.toLower r.arName)) a.albumArtists
      <> concat (map (\c -> mapMaybe (\(Tuple n mi) -> Tuple (S.toLower n) <$> mi) (zip c.crNames (fromMaybe [] c.crIds))) (maybe [] _.atCredits tracks))
    -- a name as a way into Tidal (LATB, 12-22: browse there, come back with ?open=): the
    -- artist's page in the Tidal app where clutter knows the id, else a search there
    person name = case snd <$> find (\(Tuple n _) -> n == S.toLower name) tidalIds of
      Just i -> HH.a [ cls "av-person", HP.href ("tidal://artist/" <> show i), HP.title (name <> ": the artist's page in the Tidal app") ] [ HH.text name ]
      Nothing -> HH.a [ cls "av-person av-person-q", HP.href ("tidal://search/artists?q=" <> _encodeURIComponent name)
                      , HP.title ("Search Tidal for " <> name <> " (in the app; clutter has no Tidal id for this name)") ] [ HH.text name ]
    -- an artist of the album: the name opens the artist's albums in clutter, the icon beside it
    -- Tidal (LATB 12-27); the names in Credits lead into Tidal only
    artistLink name = HH.span [ cls "av-artistlink" ]
      [ HH.a [ cls "av-person", HP.href "#", HE.onClick \_ -> ShowArtist name, HP.title (name <> ": the albums in clutter") ] [ HH.text name ]
      , case snd <$> find (\(Tuple n _) -> n == S.toLower name) tidalIds of
          Just i -> HH.a [ cls "av-totidal", HP.href ("tidal://artist/" <> show i), HP.title (name <> ": the artist's page in the Tidal app") ] [ tidalMark ]
          Nothing -> HH.a [ cls "av-totidal av-totidal-q", HP.href ("tidal://search/artists?q=" <> _encodeURIComponent name)
                          , HP.title ("Search Tidal for " <> name <> " (in the app; clutter has no Tidal id for this name)") ] [ tidalMark ] ]
    tidalMark = HH.img [ HP.src "/icons/tidal-is.png", HP.alt "Tidal" ]
    commaSep xs = concat (mapWithIndex (\i x -> (if i == 0 then [] else [ HH.text ", " ]) <> [ x ]) xs)
    firstFormat f = S.trim (fromMaybe f (head (S.split (Pattern ",") f)))
    -- the Discogs styles, without those that are a genre chip already
    styles = filter (\st -> not (elem (S.toLower st) genres)) (maybe [] _.xstyles detail)
    artistNames = artistOf a
    -- The header's date (concepts.md, 9): the album's original year -- its Discogs master's,
    -- else the earliest of its versions' -- then the version on show with its own where that
    -- is another year: "1986 · Tidal 2015".
    shownLabel = case shownKind of
      "T" -> "Tidal"
      "J" -> "Files"
      "D" -> firstFormat shown.veFormat
      "A" -> "Apple Music"
      _ -> "this version"
    yearNum d = case fromString (S.take 4 d) of
      Just y | y > 0 -> Just y
      _ -> Nothing
    originalYear = (detail >>= _.xyear) <|> minimum (mapMaybe yearNum ([ a.albumReleased ] <> map _.veReleased vers))
    shownDate = shown.veReleased
    headDate = case originalYear, yearNum shownDate of
      Just o, Just y | o /= y -> show o <> " · " <> shownLabel <> " " <> monthYear shownDate
      Just _, Just _ -> monthYear shownDate
      Just o, Nothing -> show o
      Nothing, _ -> monthYear shownDate
    shownEP = fromMaybe "" shown.veKind
    -- the year; with the month for this and last year's releases. The day says little, and
    -- the first of January is mostly a stand-in for "some time that year" (LATB 12-24)
    monthYear d = case yearNum d, fromString (S.take 2 (S.drop 5 d)) of
      Just y, Just m | S.length d == 10 && S.drop 5 d /= "01-01" && y >= fromEnum (year (date state.now)) - 1
                     , Just mn <- index months (m - 1) -> mn <> " " <> show y
      Just y, _ -> show y
      _, _ -> ""
    months = [ "January", "February", "March", "April", "May", "June", "July"
             , "August", "September", "October", "November", "December" ]

    -- where the record on show is, and its parts that stand elsewhere (a DVD, a second copy);
    -- with another version on show, the album's first record that has a place. A click shows
    -- that place, "Move" beside it moves it. Before the details are there: the place alone
    whereV = if isPhysical shown then Just shown else find (not <<< null <<< _.vePlaces) vers
    whereView = case whereV of
      Just v | detail /= Nothing ->
        HH.div [ cls "av-where" ] $
          if null v.vePlaces then
            -- a record without a place
            [ HH.span [ cls "av-loc av-loc-none", HP.title "No place: in none of the cubes, shelves and boxes" ]
                      [ HH.span_ [ HH.text "Location" ], HH.text "not filed" ]
            , mover v { list: "", pos: "", part: "" } ]
          else concat (map (\p -> [ whereOne (Tuple p.list (posText p)), mover v p ]) v.vePlaces)
      _ -> maybe (HH.text "") whereOne a.albumShelf
    whereOne at@(Tuple shelf _) =
      HH.button [ cls "av-loc", HE.onClick \_ -> ShowListSort (AlbumList (Just shelf)) "Default" Asc
                , HP.title ("Show " <> listTitle state shelf) ]
                [ HH.span_ [ HH.text (if hasTag "my.lostfound" then "Last seen" else "Location") ], HH.text (placeText state at) ]
    -- "Move": the places by group, the position as it is shown there. A part of the record, or
    -- a second copy, gets a place of its own from the menu of the record itself
    mover v p =
      let name = "move:" <> v.veKey <> ":" <> p.part
          m = state.mv
          places = fromMaybe [] state.menu.params.mplaces
          count = maybe "" _.count (find (\q -> q.list == m.list) places)
          hint = case count of
            "row" -> "Position: a number, or empty for the end"
            "stacks" -> "Position: B14, or B for the end of stack B"
            "slots" -> "Number: C551"
            _ -> ""
          ready = m.list /= "" && not (m.newPart && S.trim m.part == "")
          heading = if m.newPart then "Where a part of it stands" else if p.part == "" then "Move this record to" else "Move “" <> p.part <> "” to"
      in HH.span [ cls "pop-anchor av-mover" ]
        [ HH.button [ cls "av-move", HE.onClick \_ -> OpenMove name { list: p.list, pos: "", part: p.part, newPart: false }
                    , HP.title (if p.list == "" then "Give it a place" else "Put it somewhere else") ]
                    [ HH.text (if p.list == "" then "File it ▾" else "Move ▾") ]
        , HH.div [ cls (pop name <> " pop-move") ] $
            [ HH.h5_ [ HH.text heading ] ]
            <> (if not m.newPart then [] else
                  [ HH.input [ HP.value m.part, HP.placeholder "Which part: DVD, CD, 2nd copy", HE.onValueInput \x -> SetMove m { part = x } ] ])
            <> [ HH.select [ HE.onValueChange \x -> if x == "new" then NewPlace (Just m) else SetMove m { list = x, pos = "" } ]
                   ([ HH.option [ HP.value "", HP.selected (m.list == "") ] [ HH.text "Choose a place" ] ]
                    <> map (\g -> HH.optgroup [ HP.attr (HH.AttrName "label") g ]
                                 (map (\q -> HH.option [ HP.value q.list, HP.selected (q.list == m.list) ] [ HH.text q.name ]) (filter (\q -> q.group == g) places)))
                           (nub (map _.group places))
                    <> [ HH.option [ HP.value "new" ] [ HH.text "New place…" ] ]) ]
            <> (if hint == "" then [] else
                  [ HH.input [ HP.value m.pos, HP.placeholder hint, HP.title hint, HE.onValueInput \x -> SetMove m { pos = x }
                             , HE.onKeyDown \e -> if KE.key e == "Enter" && ready then MoveRecord a.albumID v.veKey m else NowKey ] ])
            <> [ HH.div [ cls "pop-acts" ] $
                   [ HH.button [ cls "pill av-on", HP.disabled (not ready), HE.onClick \_ -> MoveRecord a.albumID v.veKey m ] [ HH.text (if m.newPart || p.list == "" then "Put it there" else "Move") ] ]
                   <> (if m.newPart || p.list == "" then [] else
                         [ HH.button [ cls "av-linkbtn", HE.onClick \_ -> MoveRecord a.albumID v.veKey { list: "", pos: "", part: p.part, newPart: false }
                                     , HP.title (if p.part == "" then "The record is in none of the places" else "“" <> p.part <> "” has no place of its own") ]
                                     [ HH.text "Take it out" ] ])
                   <> (if m.newPart || p.part /= "" || p.list == "" then [] else
                         [ HH.button [ cls "av-linkbtn", HE.onClick \_ -> SetMove { list: "", pos: "", part: "", newPart: true }
                                     , HP.title "A DVD or CD of the set, or a second copy, that stands somewhere else" ]
                                     [ HH.text "A part stands elsewhere…" ] ]) ]
        ]
    -- a Discogs release that is not a download or a stream
    isPhysical v = kindOf v == "D" && v.veFormat /= "Streaming" && not (S.contains (Pattern "File") v.veFormat)

    -- ▶ Play on <player> with a ▾ menu of the backend's four modes; then the collection
    -- mark, Album Played and ⋯ as round buttons. ▶ plays the version on show (Versions tab).
    -- One on show that does not play -- a record, an edition gone from Tidal, files the player
    -- does not have -- has one small button per version that does instead (Tidal, each file
    -- album), and ▾ for the best of them.
    playV = if shown.vePlays then Just shown else detail >>= bestVersion
    -- its Tidal edition on show is off Tidal; with another version on show: all it has are
    goneNow = if shownKind == "T" then (if shown.veGone then Just shown else Nothing)
              else if all' _.veGone tidals then head tidals else Nothing
    all' f xs = not (null xs) && not (any (not <<< f) xs)
    actionsView =
      HH.div [ cls "av-actions" ] $
        ( case goneNow of
            Just g ->
              [ HH.span [ cls "av-gone" ]
                  [ HH.text ("No longer on Tidal" <> maybe "" (\d -> " (noticed " <> S.take 10 d <> ")") g.veGoneSince <> " · ")
                  , HH.a [ HP.href ("tidal://search/albums?q=" <> _encodeURIComponent (artistNames <> " " <> a.albumTitle)), HP.title "Search in the Tidal app" ]
                         [ HH.text "look for another edition" ]
                  ]
              ]
            Nothing -> [] )
        <> ( if not shown.vePlays then shortcuts
             else [ HH.span [ cls "av-play pop-anchor" ]
                      [ HH.button [ cls "av-btn av-primary", HE.onClick \_ -> play shown "replace"
                                  , HP.title ("Play " <> what shown <> " on " <> state.nodeName <> ", replacing its queue") ]
                                  [ HH.text ("▶ Play on " <> state.nodeName) ]
                      , HH.button [ cls "av-btn av-primary av-caret", HE.onClick \_ -> TogglePop "play", HP.title "Other ways to play" ] [ HH.text "▾" ]
                      , modesMenu shown ] ] )
        <> keepBtn
        <> [ HH.button [ cls "av-round", HE.onClick \_ -> AlbumPlayed a.albumID, HP.title "Album Played: log a play now" ] [ HH.text "♪" ]
           , HH.span [ cls "pop-anchor" ]
               [ HH.button [ cls "av-round", HE.onClick \_ -> TogglePop "album", HP.title "More" ] [ HH.text "⋯" ]
               , HH.div [ cls (pop "album") ] $
                   [ item (UpdateAlbum a.albumID) "Ask Jellyfin, Tidal, Apple Music and Discogs again about this album's versions: cover, title, quality, gone (seconds)" "Update this album"
                   , item RefreshTracks "Fetch tracks, credits and review again" "Fetch tracks and review again" ]
                   -- an edition of an album with other versions is removed in its row (Versions)
                   <> (if loneTidal
                         then [ item (AskDrop true) "Take this stream album out of clutter; saving it again on Tidal, or linking it again, brings it back" "Remove from clutter…" ]
                         else [])
               ] ]
        -- what ▶ plays; a click goes to Versions, where another can be chosen
        <> ( if shown.vePlays
               then [ HH.button [ cls "av-plays-what", HE.onClick \_ -> ShowTab "versions", HP.title ("▶ plays " <> what shown <> " — choose another in Versions") ]
                                [ HH.text ("plays " <> playsWhat shown) ] ]
               else [] )
        <> case state.nodeMsg of
             -- "<player>: playing" opens Now Playing, as the player's name in the top bar does;
             -- an error ("Lyrion: ...", "Node refused: ...") stays plain text
             Just m -> [ HH.span [ cls "av-msg" ]
                           [ if starts (state.nodeName <> ": ") m || starts "Node: playing" m || starts "Node: queued" m
                               then nowLink state "av-msg-link" ("Now playing on " <> state.nodeName) [ HH.text m ]
                               else HH.text m ] ]
             Nothing -> []
    dots parts = S.joinWith " · " (filter (_ /= "") parts)
    playsWhat v = dots [ if kindOf v == "T" then "Tidal" else "Files", storeName state v.veStorage, fromMaybe "" v.veQuality ]
    what v = if kindOf v == "T" then "the Tidal album" else "the files, from the player's own library,"
    play v mode = if kindOf v == "T" then NodePlay (S.drop 1 v.veKey) mode else NodePlayFiles v.veKey mode
    modesMenu v =
      HH.div [ cls (pop "play") ]
        [ item (play v "replace") "Replaces the queue" "Play now"
        , item (play v "now") "What was queued after the song that was playing follows this album" "Play now, keep the queue"
        , item (play v "next") "After the song that is playing" "Queue next"
        , item (play v "last") "At the end of the queue" "Queue last"
        ]
    -- the versions that play: Tidal, then each file album the player has
    shortcuts =
      map (\v -> let label = dots [ if kindOf v == "T" then "the Tidal album" else "the files", storeName state v.veStorage, fromMaybe "" v.veQuality ] in
                 HH.button [ cls "av-round av-short", HE.onClick \_ -> play v "replace"
                           , HP.title ("Play " <> label <> " on " <> state.nodeName <> ", replacing its queue") ]
                           [ HH.img [ HP.src (if kindOf v == "T" then "/icons/tidal-is.png" else "/icons/files-icon.svg"), HP.alt label ] ])
          (sortWith (\v -> if kindOf v == "T" then 0 else 1) (filter _.vePlays vers))
      <> (case playV of
            Just v -> [ HH.span [ cls "pop-anchor" ]
                          [ HH.button [ cls "av-round av-short", HE.onClick \_ -> TogglePop "play"
                                      , HP.title ("Other ways to play " <> what v <> " (" <> playsWhat v <> ")") ] [ HH.text "▾" ]
                          , modesMenu v ] ]
            Nothing -> [])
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
                "In the collection — " <> (if kept then "kept" else if isPhysical (versionOnShow a detail a.albumID) || any isPhysical vers then "on the shelf" else if played then "played" else "a record")
                <> (if kept && played then ", played" else "")
            | hasTag "collection.inbox" = "In the inbox — not judged yet"
            | hasTag "collection.store" = "Not in the collection — it stays in its store's lists; Keep or a play takes it in"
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
      if loneTidal && state.confirmDrop
        then HH.div [ cls "av-remove" ]
               [ HH.span_ [ HH.text "Remove this album from clutter? Its plays stay in the log." ]
               , HH.button [ cls "av-tag av-danger", HE.onClick \_ -> DropAlbum a.albumID ] [ HH.text "Remove" ]
               , HH.button [ cls "av-tag", HE.onClick \_ -> AskDrop false ] [ HH.text "Keep" ]
               ]
        else HH.text ""
    starts pre s = S.take (S.length pre) s == pre
    -- a Tidal or Apple Music album that is its album's only version (an edition of an album with others is
    -- removed in its row in Versions)
    loneTidal = elem (S.take 1 a.albumID) [ "T", "A" ] && detail /= Nothing && not (versionOnShow a detail a.albumID).veMember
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
                        [ HH.button [ HE.onClick \_ -> ShowFocus t, HP.title ("All albums tagged " <> curatedName t) ] [ HH.text (curatedName t) ]
                        , HH.button [ cls "av-my-x", HE.onClick \_ -> TagAlbum a.albumID t false, HP.title ("Take " <> curatedName t <> " off") ] [ HH.text "×" ] ])
               myTags
        <> (if null tagChoices then [] else
              [ HH.select [ cls "av-mytag-add", HP.title "Put one of your tags on this album"
                          , HE.onValueChange \v -> if v == "" then ClosePops else TagAlbum a.albumID v true ]
                  ([ HH.option [ HP.value "", HP.selected true ] [ HH.text "+ tag" ] ]
                   <> map (\c -> HH.option [ HP.value c.ctTag ] [ HH.text c.ctName ]) tagChoices) ])

    -- the facts column
    minutes s from = show ((s + 30) / 60) <> " min" <> maybe "" (" " <> _) from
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
    -- the length is the version's: the sum of its tracks, else as clutter has it on record
    -- (not where the tracklist on show has another number of tracks); one that stands in for
    -- a missing length says whose it is
    factsView =
      HH.div [ cls "av-facts" ] $ concat
        [ let n = ownCount <|> shown.veTracks
              onRecord = if ownCount == Nothing || shown.veTracks == ownCount then shown.veSecs else Nothing
          in case dots [ case tracksSecs, onRecord of
                           Just s, _ -> minutes s Nothing
                           Nothing, Just s -> minutes s shown.veSecsFrom
                           _, _ -> ""
                       , maybe "" (\k -> show k <> " tracks") n ] of
            "" -> []
            t -> row "Length" [ HH.text t ]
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

    -- a Tidal edition's heart, filled for a favourite (LATB 12-22): a click takes it off the
    -- favourites (also one that is gone from Tidal), or puts it on. Each edition by its own state.
    tidalBtn v
      | v.veFav = [ HH.button [ cls "av-heart av-heart-on", HE.onClick \_ -> TidalUnfav a.albumID (S.drop 1 v.veKey)
                              , HP.title ("A Tidal favourite. Click: take it off your Tidal favourites · " <> v.veKey) ] [ HH.text "♥" ] ]
      | v.veGone = []
      | otherwise = [ HH.button [ cls "av-heart", HE.onClick \_ -> TidalAdd a.albumID (S.drop 1 v.veKey)
                                , HP.title ("Not a Tidal favourite. Click: add it to your Tidal favourites · " <> v.veKey) ] [ HH.text "♡" ] ]
    -- the hearts after the rating stars (LATB 12-24): in front the edition on show's (with a
    -- record or an Apple Music album on show the one ▶ plays), a click sets it or takes it off; behind it, staggered,
    -- a second one where another edition of the album is a favourite, whatever version is on
    -- show: a click opens Versions, where each edition has its own. No Tidal edition on
    -- show: the second one alone. None before the details say which editions are favourites
    shownHeart
      | detail == Nothing = []
      | otherwise = shownTidalBtn <> (if null otherFavs then [] else
          [ HH.button [ cls (if null shownTidalBtn then "av-heart av-heart-on" else "av-heart av-heart-on av-heart-behind"), HE.onClick \_ -> ShowTab "versions"
                      , HP.title ((if length otherFavs == 1 then "Another edition is a Tidal favourite: " else "Other editions are Tidal favourites: ") <> S.joinWith ", " otherFavs <> ". Click: the versions, each with its own heart") ] [ HH.text "♥" ] ])
    heartOf = case shownKind of
      "T" -> Just shown
      k | k == "D" || k == "A" -> head (filter (\v -> kindOf v == "T") (fromMaybe [] (map (\v -> [ v ]) playV)))
      _ -> Nothing
    shownTidalBtn = maybe [] tidalBtn heartOf
    otherFavs = filter (\k -> Just k /= map _.veKey heartOf) (map _.veKey (filter _.veFav tidals))
    -- Wikipedia and AllMusic for the album and each artist (docs/wikidata-plan.md, phase 4);
    -- where Wikidata had nothing, a dimmed search link instead
    readMoreView =
      let artists = filter (\r -> r.arName /= "") a.albumArtists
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

    -- Versions (the tab, after Roon's): one row per version of the album. A click on a row
    -- shows that version: its tracks, its length, and ▶ plays it. Each row has the version's
    -- own links (its place, Discogs, Tidal, Jellyfin) and what can be done with it: the heart
    -- of a Tidal edition, and ⋯.
    versionRow v =
      let on = v.veKey == state.version
          kind = kindOf v
          -- one that clutter holds, and a Tidal edition also if it is only linked: showing it takes it in
          pickable = (kind == "T" && (v.veHeld || not v.veGone)) || (v.veHeld && (kind == "D" || kind == "J" || kind == "A")) || v.veKey == a.albumID
          vk = { k: v.veKey, l: if kind == "D" then firstFormat v.veFormat else v.veFormat }
          small t = if t == "" then [] else [ HH.small_ [ HH.text t ] ]
          year = let y = S.take 4 v.veReleased in if y == "0" || y == "0000" then "" else y -- Discogs gives 0 where it has none
          ext url label hint = HH.a [ HP.href url, HP.target "_blank", HP.title hint ] [ HH.text (label <> " ↗") ]
          appl url label hint = HH.a [ HP.href url, HP.title hint ] [ HH.text (label <> " ↗") ]
          name = dots case kind of
            "D" -> [ firstFormat v.veFormat, year ]
            "T" -> [ "Tidal", year ]
            "J" -> [ "Files", storeName state v.veStorage ]
            "A" -> [ "Apple Music", year ]
            "Q" -> [ "Qobuz", year ]
            _ -> [ v.veFormat ]
          tip | v.veHeld = v.veTitle <> " — " <> v.veArtist <> " · " <> v.veKey
              | kind == "A" && not v.veGone = v.veKey <> ": Apple did not have it when asked, or was not asked yet"
              | otherwise = v.veKey <> ": linked; clutter has no details of it"
          -- under the name: the label or copyright line (which tells the editions apart), a
          -- title other than the album's, the date added
          sub | v.veHeld = dots [ if kind == "J" then year else "", fromMaybe "" v.veLabel
                                , if v.veTitle /= a.albumTitle then v.veTitle else ""
                                , if v.veAdded == "" then "" else "added " <> S.take 10 v.veAdded
                                , if v.veLater then "saved for later on Tidal" else "" ]
              | kind == "T" && v.veGone = "No details"
              | kind == "T" = "No details yet · click to fetch"
              | kind == "A" = if v.veGone then "No details" else "No details from Apple"
              | otherwise = "Linked only"
          qual = dots [ if kind == "D" then S.joinWith ", " (map S.trim (drop 1 (S.split (Pattern ",") v.veFormat))) else fromMaybe "" v.veQuality
                      , if v.veExplicit then "explicit" else "" ]
          len = dots [ maybe "" (\n -> show n <> " tracks") v.veTracks, maybe "" (\s -> minutes s v.veSecsFrom) v.veSecs ]
          place = map (\p ->
              HH.button [ cls "av-linkbtn", HE.onClick \_ -> ShowListSort (AlbumList (Just p.list)) "Default" Asc, HP.title ("Show " <> listTitle state p.list) ]
                        [ HH.text (placeText state (Tuple p.list (posText p))) ]) v.vePlaces
          storage = if v.veStorage == "" then [] else
            [ HH.button [ cls "av-linkbtn", HE.onClick \_ -> ShowList (AlbumList (Just ("Server " <> v.veStorage))), HP.title ("All albums stored in " <> storeName state v.veStorage) ]
                        [ HH.text ("Storage " <> storeName state v.veStorage) ] ]
          open label = case versionOpen vk of
            Just o -> [ (if o.app then appl else ext) o.href label o.title ]
            Nothing -> []
          again = if not v.veGone then [] else
            [ HH.button [ cls "pill av-on", HP.type_ HP.ButtonButton, HP.disabled state.catBusy, HE.onClick \_ -> FindAgain kind a.albumID v.veKey
                        , HP.title ("Ask " <> svcName kind <> " for an edition to take its place") ] [ HH.text "Find it again" ] ]
          links = again <> place <> storage <> if v.veGone then [] else case kind of
            "D" -> open "Discogs"
            "T" -> open "Tidal app" <> [ ext ("https://listen.tidal.com/album/" <> S.drop 1 v.veKey) "Tidal web" "Open in Tidal's web player" ]
            "J" -> open "Jellyfin"
            "A" -> open "Apple Music"
            _ -> open "Qobuz"
      in
      -- a click anywhere on a row that can be shown chooses it: one button lies under
      -- the whole row, the row's own controls (links, heart, ⋯, the id) above it
      HH.div [ cls ((if on then "av-vrow av-vrow-on" else "av-vrow") <> (if pickable && not on then " av-vrow-pick" else "")) ] $
        (if pickable then [ HH.button [ cls "av-vrow-hit", HE.onClick \_ -> ShowVersion v.veKey, HP.title tip ] [] ] else [])
        <>
        [ HH.span [ cls "av-vrow-cover" ]
            [ if v.veCover /= ""
                then HH.img [ HP.src v.veCover, HP.alt "", cls "av-vrow-img" ]
                else HH.span [ cls "av-vrow-img av-vrow-ph" ]
                       [ HH.img [ HP.src ("/icons/" <> fromMaybe "record-icon.svg" (versionIcon vk)), HP.alt "" ] ] ]
        , HH.div [ cls "av-vrow-what" ] $
            (if on then [ HH.div [ cls "av-vrow-showing" ] [ HH.text "Showing" ] ] else [])
            <> [ HH.span [ cls "av-vrow-name", HP.title tip ] ([ HH.text name ] <> (if v.veGone then [ HH.span [ cls "av-gone" ] [ HH.text (" · gone from " <> svcName kind) ] ] else [])) ]
            <> (if sub == "" then [] else [ HH.div [ cls "av-vrow-sub" ] [ HH.text sub ] ])
            <> [ HH.div [ cls "av-ids" ]
                   [ HH.span [ cls "av-id", HP.title "Click to select; type it into the search (loupe) to open it" ] [ HH.text v.veKey ] ] ]
        , HH.div [ cls "av-vrow-q" ] ((if qual == "" then [] else [ HH.span_ [ HH.text qual ] ]) <> small len)
        , HH.div [ cls "av-vrow-links" ] links
        , HH.div [ cls "av-vrow-acts" ] ((if kind == "T" then tidalBtn v else []) <> rowMenu v)
        ]
    -- one menu per row (⋯) for what is rarely done to a version:
    --  - the album's face in the lists (Slice 9; was "lead"): the version whose title,
    --    cover, year and date added the album's card shows. The rule picks it (record,
    --    Tidal, files, Apple Music, Qobuz); "Use as album cover" on another version
    --    clutter holds chooses it instead, and the rule can be had back;
    --  - a Tidal or Apple Music edition, held or only linked, can be removed: it leaves clutter, its plays stay
    --    with the album;
    --  - a version that is not this album is taken off: an album of its own again, its
    --    plays with it.
    rowMenu v =
      let k = v.veKey
          leadSet = maybe false _.xleadSet detail
          cover
            | k == a.albumID =
                [ HH.p [ cls "pop-note av-pop-head" ] [ HH.text ("✓ The album's card shows this version" <> (if leadSet then ", chosen by hand" else "")) ] ]
                <> (if leadSet then [ item (LeadVersion a.albumID "") "Back to the rule: record, Tidal, files, Apple Music, Qobuz" "Let the rule choose the cover" ] else [])
            -- (an Apple Music album has details but is no row, so it cannot be the face)
            | v.veHeld && kindOf v /= "A" = [ item (LeadVersion a.albumID k) "Show this version's title and cover on the album's card in the lists" "Use as album cover" ]
            | otherwise = []
      in
      if not v.veMember then [] else
        [ HH.span [ cls "pop-anchor" ]
            [ HH.button [ cls "av-vrow-x", HE.onClick \_ -> TogglePop ("x:" <> k), HP.title "This version: album cover, remove, not this album" ] [ HH.text "⋯" ]
            , HH.div [ cls (pop ("x:" <> k) <> " pop-right") ] $
                cover
                <> (if kindOf v == "A" || kindOf v == "T" then [ item (RemoveEdition a.albumID k) "This edition leaves clutter; its plays stay with the album" "Remove this edition" ] else [])
                <> [ item (SplitVersion a.albumID k) "Not this album: an album of its own again; its plays go with it" "Not this album" ]
            ] ]
    versionsPane =
      let n = length vers
          -- a fixed order (LATB, 12-22): by kind (records, files, Tidal, Apple Music, Qobuz),
          -- then by id, the older one first -- not by which is the cover, a favourite, or held
          order v = Tuple (versionRank { k: v.veKey, l: "" }) (Tuple (S.length v.veKey) v.veKey)
      in
      if detail == Nothing then [ HH.p [ cls "av-note" ] [ HH.text "Loading…" ] ] else
      [ HH.div [ cls "av-versions" ] $
          [ HH.div [ cls "av-sect-head" ]
                 [ HH.h2_ [ HH.text (show n <> (if n == 1 then " version" else " versions") <> " of this album") ]
                 , HH.span [ cls "av-ids" ] [ HH.span [ cls "av-id", HP.title "The album's id: type it into the search (loupe) to open it" ] [ HH.text (maybe "" _.xname detail) ] ] ] ]
          <> map versionRow (sortWith order vers)
          <> refsLine
          <> [ HH.div [ cls "av-sect-head av-add-head" ] [ HH.h2_ [ HH.text "Add a version" ] ] ]
          <> suggestions <> addBox <> hitsPanel
      ]

    svcName svc = if svc == "A" then "Apple Music" else "Tidal"

    -- the Discogs releases and masters that describe the album without being owned
    -- (docs/album-layer-plan.md › Discogs references): one line under the versions (LATB 12-25)
    refsLine =
      let refs = maybe [] _.xrefs detail
          label ref = if S.take 7 ref == "master/" then "Discogs master " <> S.drop 7 ref else "Discogs release " <> S.drop 8 ref
          one ref =
            HH.span_
              [ HH.a [ HP.href ("https://www.discogs.com/" <> ref), HP.target "_blank", HP.title "Open on discogs.com" ] [ HH.text (label ref) ]
              , HH.button [ cls "av-tag", HE.onClick \_ -> DropRef a.albumID ref, HP.title "Does not describe this album: take it off" ] [ HH.text "×" ] ]
          look = if any (\v -> kindOf v == "D") vers then [] else
            [ HH.a [ HP.href ("https://www.discogs.com/search/?q=" <> enc (a.albumArtist <> " - " <> a.albumTitle) <> "&type=all"), HP.target "_blank"
                   , HP.title "A release or master that describes this album: paste its address below" ] [ HH.text "find on Discogs ↗" ] ]
      in if null refs && null look then [] else
        [ HH.div [ cls "av-refs" ] ((if null refs then [] else [ HH.span_ [ HH.text "Described by" ] ]) <> map one refs <> look) ]

    -- an album clutter has, as a hit: "+ Add" makes the two one album (nothing is replaced)
    clutterHit suggested c =
      HH.div [ cls "av-thit" ]
        [ if c.cvCover == "" then HH.span [ cls "av-thit-img" ] [] else HH.img [ HP.src c.cvCover, HP.alt "", cls "av-thit-img" ]
        , HH.div [ cls "av-thit-what" ] $
            [ HH.a [ HP.href "#", HE.onClick \_ -> ShowAlbum c.cvKey, HP.title "Open this album" ] [ HH.text c.cvTitle ]
            , HH.div_ [ HH.text (dots [ c.cvArtist, filesLabel state c.cvFormat, S.take 4 c.cvReleased ]) ] ]
            <> (if c.cvHas == "" then [] else [ HH.div_ [ HH.text ("has " <> c.cvHas <> ", which stays as a second edition") ] ])
        , HH.div [ cls "av-hit-acts" ] $
            [ HH.button [ cls "pill", HP.type_ HP.ButtonButton, HE.onClick \_ -> JoinAlbum c.cvKey a.albumID, HP.title "The same album: join them (every version of both)" ] [ HH.text "+ Add" ] ]
            <> (if not suggested then [] else
                  [ HH.button [ cls "av-tag", HE.onClick \_ -> NotSame a.albumID c.cvKey true, HP.title "Not the same album: don't suggest it again" ] [ HH.text "×" ] ])
        ]

    -- unasked: the albums this one may be the same as; and those said not to be, folded away
    suggestions =
      let cands = maybe [] _.xcandidates detail
          notSame = maybe [] _.xnotsame detail
          back c =
            HH.p_ [ HH.text (c.cvTitle <> " — " <> c.cvArtist <> " ")
                  , HH.button [ cls "av-tag", HE.onClick \_ -> NotSame a.albumID c.cvKey false, HP.title "Suggest it again" ] [ HH.text "↺" ] ]
      in (if null cands then [] else
            [ HH.div [ cls "av-group av-suggest" ] ([ HH.div [ cls "av-group-head" ] [ HH.b_ [ HH.text "May be the same album" ] ] ] <> map (clutterHit true) cands) ])
         <> (if null notSame then [] else
            [ HH.details [ cls "av-notsame" ] ([ HH.summary_ [ HH.text (show (length notSame) <> " marked not the same") ] ] <> map back notSame) ])

    -- One box for words, an id or a link (LATB 12-25; mockup docs/versions-mockup.html). An id
    -- or a link is added as it is; for words three places can be asked, Tidal and Apple Music
    -- only on the click. With LATB's own words they are asked for those, else for this album.
    addBox =
      let q = S.trim state.addQ
          added = addedOf q
          how = if state.addOwn && q /= "" then "own" else ""
          place svc label act off tip =
            HH.button [ cls (if state.catSvc == svc then "pill av-on" else "pill"), HP.type_ HP.ButtonButton, HP.disabled (state.catBusy || off), HE.onClick \_ -> act, HP.title tip ] [ HH.text label ]
          ask svc = place svc ("on " <> svcName svc) (FindCat svc a.albumID how) false
                      (if how == "own" then "Ask " <> svcName svc <> " for these words" else "Ask " <> svcName svc <> " for this album")
          add label = HH.button [ cls "pill av-on", HP.type_ HP.ButtonButton, HE.onClick \_ -> LinkStream a.albumID ] [ HH.text label ]
          buttons = case added of
            Stream k -> [ add ("+ Add this " <> (if S.take 1 k == "Q" then "Qobuz" else svcName (S.take 1 k)) <> " album") ]
            Reference _ -> [ add "+ Add as a reference", HH.span_ [ HH.text "describes the album; not a version" ] ]
            NoAlbum -> [ HH.span_ [ HH.text "Not the link of a Tidal, Apple Music or Qobuz album or a Discogs release" ] ]
            Words -> [ HH.span_ [ HH.text "Find" ], place "C" "in clutter" (FindAlbums a.albumID) (q == "") "Albums clutter has: words of the title and the artist (beginnings are enough)", ask "T", ask "A" ]
          -- Return: what is pasted is added; words go to the place asked last, else to clutter
          enter | state.catBusy || q == "" = NowKey
                | otherwise = case added of
                    Words -> if state.catSvc == "T" || state.catSvc == "A" then FindCat state.catSvc a.albumID how else FindAlbums a.albumID
                    NoAlbum -> NowKey
                    _ -> LinkStream a.albumID
      in
      [ HH.div [ cls "av-find" ]
          [ HH.input [ HP.value state.addQ, HP.placeholder "Words, an id or a link", HE.onValueInput SetAddQ
                     , HE.onKeyDown \e -> if KE.key e == "Enter" then enter else NowKey
                     , HP.title "Words to look for; or T<id>, A<id>, Q<id> or a link of a Tidal, Apple Music or Qobuz album; or a Discogs release or master that describes the album ([r<id>], [m<id>] or its address)" ]
          , HH.div [ cls "av-find-in", HP.tabIndex (-1) ] buttons
          ] ]
      <> (if q == "" then [ HH.p [ cls "av-hint" ] [ HH.text "Empty: Tidal and Apple Music are asked for this album." ] ] else [])

    -- What was found, wherever it was looked for: one place, one kind of row. A service's hit
    -- has its tracks and length beside those of the version on show. "Replace" where an edition
    -- is gone from the service: the one whose "Find it again" was clicked, else the one on
    -- show; for Apple Music also any other (those Apple never answered for cannot be shown).
    hitsPanel =
      let shownV = find (\v -> v.veKey == state.version) vers
          isGone v = v.veGone && kindOf v == state.catSvc
          onA = state.catSvc == "A"
          gone = maybe "" _.veKey (find (\v -> isGone v && v.veKey == state.catGone) vers
                                   <|> find (\v -> isGone v && v.veKey == state.version) vers
                                   <|> (if onA then find isGone vers else Nothing))
          num n one = show n <> " " <> one <> (if n == 1 then "" else "s")
          abs' n = if n < 0 then negate n else n
          tracksOf h = case shownV >>= _.veTracks of
            Just n | n == h.chTracks -> { t: num h.chTracks "track", same: true }
                   | otherwise -> { t: num h.chTracks "track" <> " (here " <> show n <> ")", same: false }
            Nothing -> { t: num h.chTracks "track", same: false }
          lengthOf h = if h.chSecs == 0 then { t: "", same: false } else case shownV of
            Just v | v.veSecsFrom == Nothing, Just s <- v.veSecs ->
              let d = h.chSecs - s
                  m = (abs' d + 30) / 60
              in if 200 * abs' d <= 3 * s then { t: minutes h.chSecs Nothing <> ", same length", same: true }
                 else { t: minutes h.chSecs Nothing <> (if m == 0 then "" else " (" <> (if d < 0 then "−" else "+") <> show m <> " min)"), same: false }
            _ -> { t: minutes h.chSecs Nothing, same: false }
          fact f = if f.t == "" then HH.text "" else HH.span [ cls (if f.same then "av-same" else "") ] [ HH.text f.t ]
          hit h =
            HH.div [ cls "av-thit" ]
              [ if h.chCover == "" then HH.span [ cls "av-thit-img" ] [] else HH.img [ HP.src h.chCover, HP.alt "", cls "av-thit-img" ]
              , HH.div [ cls "av-thit-what" ]
                  [ HH.a [ HP.href ((if onA then "https://music.apple.com/us/album/" else "https://listen.tidal.com/album/") <> S.drop 1 h.chKey), HP.target "_blank", HP.title (if onA then "Look at it on Apple Music's web page" else "Look at it in Tidal's web player") ] [ HH.text h.chTitle ]
                  , HH.div_ [ HH.text (dots [ h.chArtist, S.take 4 h.chReleased, h.chQuality, if h.chExplicit then "explicit" else "" ]) ]
                  , HH.div_ ([ fact (tracksOf h), HH.text (if h.chSecs == 0 then "" else " · "), fact (lengthOf h) ]
                             <> (if h.chKind == "" then [] else [ HH.text " · ", HH.span [ cls "av-kind" ] [ HH.text h.chKind ] ])
                             <> (if h.chBarcode then [ HH.text " · ", HH.span [ cls "av-same", HP.title (if onA then "The barcode of the album's Tidal edition: the same release" else "The barcode of the edition that is gone: the same release") ] [ HH.text "same barcode" ] ] else [])
                             <> (if h.chElse then [ HH.text " · in clutter as another album (they become one)" ] else [])
                             <> (if h.chFrom == "" || h.chElse || h.chHere then [] else [ HH.text (" · now with “" <> h.chFrom <> "” (it moves here)") ])) ]
              , if h.chHere then HH.span [ cls "av-note" ] [ HH.text "a version already" ]
                else HH.button [ cls (if gone /= "" && h.chBarcode then "pill av-on" else "pill"), HP.type_ HP.ButtonButton, HP.disabled state.catBusy, HE.onClick \_ -> AddCat a.albumID h.chKey gone
                               , HP.title (if gone == "" then "One more version of this album; nothing is changed on " <> svcName state.catSvc
                                           else "Take it in, and the gone edition (" <> gone <> ") out of clutter; its plays stay with the album") ]
                               [ HH.text (if gone == "" then "+ Add" else "Replace") ]
              ]
          panel title n rows =
            [ HH.div [ cls "av-group" ] $
                [ HH.div [ cls "av-group-head" ]
                    [ HH.span_ ([ HH.b_ [ HH.text title ], HH.text (if n == 0 then "" else if n == 20 then " · the first 20 albums" else " · " <> num n "album") ]
                                <> (if gone == "" || n == 0 then [] else [ HH.text " · ", HH.span [ cls "av-gone" ] [ HH.text ("Replace takes one in and the gone " <> gone <> " out; its plays stay") ] ]))
                    , HH.button [ cls "av-linkbtn", HE.onClick \_ -> CloseFind ] [ HH.text "Close" ] ] ]
                <> rows ]
          none = [ HH.p [ cls "av-note" ] [ HH.text "Nothing found; try other words." ] ]
          more f =
            (if length f.cfHits > 5 && not state.catAll
               then [ HH.button [ cls "av-linkbtn", HE.onClick \_ -> MoreCat ] [ HH.text (show (length f.cfHits - 5) <> " more") ] ] else [])
            <> (if not (null f.cfHits) && not (any (\h -> not h.chBarcode) f.cfHits)
                  then [ HH.button [ cls "av-linkbtn", HP.disabled state.catBusy, HE.onClick \_ -> FindCat state.catSvc a.albumID "all", HP.title "Ask with words too: other editions of this album" ] [ HH.text ("Other versions on " <> svcName state.catSvc) ] ] else [])
          small' xs = if null xs then [] else [ HH.p [ cls "av-small" ] xs ]
      in case state.catSvc of
        "C" -> case state.found of
          Just cs -> panel "In clutter" (length cs) (if null cs then none else map (clutterHit false) cs)
          Nothing -> []
        "" -> []
        svc -> case state.catF of
          Nothing -> panel ("Asking " <> svcName svc <> "…") 0 []
          Just f -> panel (if state.catBusy then "Asking " <> svcName svc <> "…" else "On " <> svcName svc) (length f.cfHits) $
            if f.cfError /= "" then [ HH.p [ cls "av-note" ] [ HH.text f.cfError ] ]
            else if null f.cfHits then none
            else map hit (if state.catAll then f.cfHits else take 5 f.cfHits) <> small' (more f)

    -- no cover of its own: the image of its first Discogs reference that has one, as soon as
    -- the references are there (the server shows it on the list cards from then on; a cover
    -- of its own, a Jellyfin image found later, always wins)
    refCover = case state.refsX of
      Just (Tuple rid rs) | rid == a.albumID -> head (mapMaybe (\r -> r.rfData >>= _.drCover) rs)
      _ -> Nothing

    -- tracks, credits and review from /api/albumtq, once they are there and belong to this album
    tj = case state.albumT of
      Just t | t.tjId == state.version -> Just t
      _ -> Nothing
    tracks = tj >>= _.tjTracks

    review = state.aboutT

    -- the review: its first four lines, all of it after "more"; folded again with each album
    aboutView = case review >>= _.atReview of
      Just txt | txt /= "" ->
        [ HH.div [ cls "av-about" ]
            [ HH.div [ cls (if state.aboutOpen then "av-about-text" else "av-about-text av-clamp") ] [ HH.text txt ]
            -- only when the review is longer than the lines shown
            , if state.aboutLong || state.aboutOpen
                then HH.button [ cls "av-expand", HE.onClick \_ -> ToggleAbout, HP.title (if state.aboutOpen then "Fold the text" else "Show the whole text") ]
                               [ HH.text (if state.aboutOpen then "⌃" else "⌄") ]
                else HH.text ""
            , case review >>= _.atReviewUrl of
                -- a Wikipedia lead (CC BY-SA): say whom it is about, and link the article
                Just url ->
                  HH.p [ cls "av-src" ]
                    [ HH.text (maybe "From " (\n -> "About " <> n <> ", from ") (review >>= _.atReviewAbout))
                    , HH.a [ HP.href url, HP.target "_blank", HP.rel "noopener" ] [ HH.text "Wikipedia" ]
                    , HH.text " (CC BY-SA)"
                    ]
                Nothing ->
                  HH.p [ cls "av-src" ] [ HH.text (fromMaybe "Review" (review >>= _.atReviewSource) <> ", via Tidal") ]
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
    shownName = case shownKind of
      "D" -> firstFormat shown.veFormat
      "J" -> dots [ "Files", storeName state shown.veStorage ]
      _ -> shownLabel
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

    -- the album strips: more by the artists, similar albums; all from the library, each
    -- opened by its id
    stripsView = case _.xrelated <$> detail of
      Nothing -> []
      Just rel ->
        strip artistNames "in my library" rel.relByArtist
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
      HH.button [ cls "av-card", HE.onClick \_ -> ShowAlbum r.rId, HP.title (r.rArtist <> " – " <> r.rTitle) ] $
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
