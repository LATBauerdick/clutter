module RenderTopMenu (
  renderSide
, renderTop
, renderTools
, shownAlbums
) where

-- The app's frame (docs/menu-mockup.html, design A): a sidebar with everything that is
-- navigation, a slim top bar (‹ ›, title, search, player, ⋯), and — on list views only —
-- a toolbar for focus and sort. Menus open on click, so they work on a touch screen.

import Prelude

import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.HTML.Events as HE
import Web.UIEvent.KeyboardEvent as KE

import Data.Array (length, filter, find, null, elem, nub, mapMaybe, head, last, reverse, sort, sortWith, any)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Map as M
import Data.Set as Set
import Data.Tuple (Tuple(..), fst)
import Data.String (take, drop, toLower, contains, split, indexOf, trim) as S
import Data.String.Pattern (Pattern(..))

import RenderPlayer (hasNow, nowLink)
import Music (musicChoices, musicOf, otherFocus)
import Stores (listTitle, storeName, tagText, workOf)
import Types (Album, SortOrder (..), State, AlbumList(..),  Action(..))

cls :: forall r i. String -> HP.IProp ( class :: String | r ) i
cls = HP.class_ <<< HH.ClassName

-- the albums of the list that the search box lets through
shownAlbums :: State -> Array Album
shownAlbums state =
  let q = S.toLower (S.trim state.search) in
  if q == "" then state.albumList
  else filter (\a -> S.contains (Pattern q) (S.toLower (a.albumTitle <> " " <> a.albumArtist))) state.albumList

inList :: State -> Boolean
inList state = case state.listName of
  AlbumList Nothing -> false
  _ -> true

-- the saved focuses of the sidebar: All with that focus
savedFocuses :: Array { name :: String, tip :: String, ffs :: Array (Tuple String Boolean) }
savedFocuses =
  [ { name: "Never-played vinyl", tip: "All albums never played, on vinyl"
    , ffs: [ Tuple "played.never" true, Tuple "format.vinyl" true ] } ]

-- the sidebar: collection lists, then folds: my tags, the play log, the server, the records
-- (cubes and shelves) and the other locations. A drawer on a narrow screen. The genre
-- folders are gone (2026-11-27): the curated tags replaced them.
renderSide :: forall m. State -> H.ComponentHTML Action () m
renderSide state =
  HH.div [ cls (if state.sideOpen then "side side-open" else "side") ] $
    [ HH.div [ cls "brand" ] [ HH.i_ [], HH.text "clutter" ] ]
    <> [ HH.h4_ [ HH.text "Library" ] ]
    -- (a store sorted by work stands below the Inbox, LATB 12-27)
    <> (library >>= \n -> [ item n ] <> (if n == "Inbox" then workFolds else []))
    <> savedViews
    <> myTagsFold
    <> listenedFold
    <> serverFold
    <> fold "Records" (cubes <> shelves)
    <> fold "Boxes and more" otherLocs
  where
  names = state.menu.params.mlistNames
  locs = state.menu.params.mlocNames
  isListened n = S.take 8 n == "Listened"
  listened = filter isListened names
  -- What is not the play log is told apart by the tags: a Discogs collection folder has a
  -- "folder.<name>" tag; a folder named after a medium (CD, CDR, Files, Streaming) also has a
  -- "format.<name>" tag, a genre folder (Piano, Pop, …) does not. The rest are the built-in
  -- collections and the Discogs lists, which the sidebar no longer shows (curated tags
  -- replaced them, 2026-11-27).
  tags = state.menu.params.msts
  isFolder n = elem ("folder." <> S.toLower n) tags
  isMedium n = elem ("format." <> S.toLower n) tags
  builtIn n = elem n [ "Collection", "New Arrivals", "Inbox", "All", "Discogs", "Tidal", "Apple Music" ]
  -- the file albums on the server (Jellyfin): "Server" is all of them, "Server <name>" a
  -- storage location
  isServer n = n == "Server" || S.take 7 n == "Server "
  -- a store sorted by work has a fold of its own, with all of it and a list per work
  works = mapMaybe (\n -> workOf n <#> \w -> { n, store: w.store, work: w.work }) (filter isServer names)
  workStores = nub (map _.store works)
  server = filter (\n -> isServer n && workOf n == Nothing && not (elem (S.drop 7 n) workStores)) names
  rest = filter (\n -> not (isListened n) && not (isServer n)) names
  library = filter (\n -> builtIn n || (isFolder n && isMedium n)) rest
  firstWord n = fromMaybe "" (head (S.split (Pattern " ") n))
  shelves = filter (\n -> firstWord n == "Shelf") locs
  cubes = filter (\n -> firstWord n == "Cube") locs
  otherLocs = filter (\n -> not (elem (firstWord n) [ "Shelf", "Cube" ])) locs
  current = if inList state then state.menu.ln else ""
  -- (a tag view is All with a focus: the tag lights up, not All)
  item n =
    HH.button [ cls (if n == current && not (any onTag (filter (\c -> c.ctMenu /= Just true) state.curated)) && not (any onSaved saved) then "nav-item nav-on" else "nav-item")
              , HE.onClick \_ -> ShowList (AlbumList (Just n)) ]
              [ HH.text n ]
  -- saved focuses, under the Library: All with that focus; lit while it is on show
  saved = savedFocuses
  onSaved s = inList state && state.menu.ln == "All" && otherFocus state == s.ffs
  savedViews = map (\s -> HH.button [ cls (if onSaved s then "nav-item nav-on" else "nav-item")
                                    , HE.onClick \_ -> ShowSaved s.ffs, HP.title s.tip ]
                                    [ HH.text s.name ]) saved
  -- the curated tags as views (album layer, slice 5): All, focused on the tag; a tag no
  -- album has yet (my.vocal) is listed with 0. Folded, open while one of them is on show.
  onTag c = inList state && state.menu.ln == "All" && (if c.ctMenu == Just true then state.menu.ffs else otherFocus state) == [ Tuple c.ctTag true ]
  myTagsFold =
    if null state.curated then [] else
      [ HH.details (if any onTag (filter (\c -> c.ctMenu /= Just true) state.curated) then [ HP.attr (HH.AttrName "open") "" ] else [])
          ([ HH.summary_ [ HH.text "My tags" ] ]
           <> map (\c -> HH.button [ cls (if onTag c then "nav-item nav-on" else "nav-item")
                                   , HE.onClick \_ -> ShowCurated c.ctTag
                                   , HP.title (show c.ctCount <> " albums tagged " <> c.ctName) ]
                                   [ HH.text c.ctName, HH.small [ cls "nav-count" ] [ HH.text (" " <> show c.ctCount) ] ])
                  state.curated)
      ]
  -- (a tag of the Music menu lights up beside All: it is All with that choice in the toolbar)
  -- the play log, folded: a click on "Listened" shows this year's plays (the newest year in
  -- the log) and opens the fold; a click while a Listened list is on show closes or opens it,
  -- and closed it is blue, since the list on show is one of its own. Inside, every year and
  -- "All years". Not a <details>, whose own toggle would undo ours.
  onListened = elem current listened
  listenedShown = onListened && state.listenedOpen
  years = sort (filter (\n -> n /= "Listened") listened)
  thisYear = fromMaybe "Listened" (last years)
  listenedFold =
    if null listened then [] else
      [ HH.button [ cls (if listenedShown then "nav-fold nav-fold-open"
                         else if onListened then "nav-fold nav-fold-on"
                         else "nav-fold")
                  , HE.onClick \_ -> ListenedClick thisYear
                  , HP.title (if onListened then current else "Show " <> thisYear) ]
                  [ HH.text "Listened" ]
      ]
      <> (if listenedShown
            then [ HH.div [ cls "nav-folded" ]
                     ( map (\n -> itemAs (S.drop 9 n) n) (reverse years)
                       <> (if elem "Listened" listened then [ itemAs "All years" "Listened" ] else []) ) ]
            else [])
  itemAs label n =
    HH.button [ cls (if n == current then "nav-item nav-on" else "nav-item")
              , HE.onClick \_ -> ShowList (AlbumList (Just n)) ]
              [ HH.text label ]
  workFolds = workStores >>= \s ->
    let mine = filter (\w -> w.store == s) works
        whole = "Server " <> s
        -- like Listened (LATB 12-27): a click shows the whole store and opens the fold, a click
        -- while it is on show closes or opens it; open while one of the works is on show
        on = current == whole
        shown = (on && state.listenedOpen) || elem current (map _.n mine) in
      [ HH.button [ cls ("nav-fold" <> (if shown then " nav-fold-open" else "") <> (if on then " nav-fold-on" else ""))
                  , HE.onClick \_ -> StoreClick whole
                  , HP.title (if on then storeName state s else "Show all of " <> storeName state s) ]
                  [ HH.text (storeName state s) ] ]
      <> (if shown then [ HH.div [ cls "nav-folded" ] (map (\w -> itemAs w.work w.n) mine) ] else [])
  serverFold =
    if null server then [] else
      [ HH.details (if elem current server then [ HP.attr (HH.AttrName "open") "" ] else [])
          ([ HH.summary_ [ HH.text "On the server" ] ]
           <> map (\n -> itemAs (if n == "Server" then "Everything" else storeName state (S.drop 7 n)) n)
                  (sortWith (\n -> if n == "Server" then "" else S.toLower (storeName state (S.drop 7 n))) server)
           -- the review of the inventory's matches that were not linked for sure
           <> [ HH.button [ cls (if state.review /= Nothing then "nav-item nav-on" else "nav-item")
                          , HE.onClick \_ -> ShowReview
                          , HP.title "File albums that may be versions of albums in clutter: link or pass" ]
                          [ HH.text "Unsure matches" ] ])
      ]
  -- folded; open when the list on show is in it
  fold title ns =
    if null ns then [] else
      [ HH.details (if elem current ns then [ HP.attr (HH.AttrName "open") "" ] else [])
          ([ HH.summary_ [ HH.text title ] ] <> map item ns)
      ]

-- the top bar: ☰ (narrow screens), ‹ ›, what is on show, search in the list, the player, ⋯
renderTop :: forall m. State -> H.ComponentHTML Action () m
renderTop state =
  HH.div [ cls "top" ]
    [ HH.button [ cls "ic burger", HE.onClick \_ -> ToggleSide, HP.title "Lists and locations" ] [ HH.text "☰" ]
    , HH.button [ cls "ic ic-nav", HE.onClick \_ -> Back, HP.title "Back to the view before", HP.disabled (state.pos == 0) ]
                [ HH.text "‹" ]
    , HH.button [ cls "ic ic-nav", HE.onClick \_ -> Forward, HP.title "Forward again"
                , HP.disabled (state.pos >= length state.views - 1) ]
                [ HH.text "›" ]
    , HH.div [ cls "top-title" ] title
    -- the loupe: opens a box that searches the list on show as you type, and opens an
    -- album by its id on Enter (on a list and on an album page); Escape closes it
    , if state.searchOpen || state.search /= ""
        then HH.form [ cls "search-form", HE.onSubmit SearchSubmit ]
               [ HH.input [ cls "search top-search", HP.value state.search, HP.autofocus true
                          , HP.placeholder (if inList state then "Search this list, an id (D… T… C… J… A… Q…) or a stream link"
                                                            else "Go to an id (D… T… C… J… A… Q…) or a Tidal, Apple or Qobuz link")
                          , HE.onValueInput SetSearch, HE.onKeyDown \ev -> SearchKey (KE.key ev) ] ]
        else HH.text ""
    , HH.button [ cls (if state.searchOpen then "ic ic-loupe ic-on" else "ic ic-loupe"), HE.onClick \_ -> ToggleSearch
                , HP.title (if state.searchOpen then "Close the search" else "Search this list, or go to an album by its id") ]
        [ loupe ]
    -- the player ▶ uses: its name opens Now Playing; where there is more than one, the ▾
    -- beside it is a chooser (a native select, invisible, laid over the arrow). Its transport
    -- is in the bar at the bottom; here only while that is not there (nothing in the queue)
    , HH.span [ cls "player" ] $
        (if hasNow state then [] else
          [ HH.button [ cls "ic", HE.onClick \_ -> NodeCtl "toggle", HP.title (state.nodeName <> ": pause / resume" <> nodeTip) ]
                      [ HH.text "⏯" ]
          , HH.button [ cls "ic", HE.onClick \_ -> NodeCtl "skip", HP.title (state.nodeName <> ": next track" <> nodeTip) ]
                      [ HH.text "⏭" ]
          , HH.button [ cls "ic", HE.onClick \_ -> NodeCtl "stop", HP.title (state.nodeName <> ": stop" <> nodeTip) ]
                      [ HH.text "⏹" ] ])
        <>
        [ nowLink state "player-name" ("Now playing on " <> state.nodeName <> nodeTip) [ HH.text state.nodeName ]
        , if length state.players > 1
            then HH.span [ cls "player-pick", HP.title "Choose the player ▶ and these buttons use" ]
                   [ HH.text "▾"
                   , HH.select [ HE.onValueChange SetPlayer ]
                       (map (\p -> HH.option [ HP.value p.plId, HP.selected (p.plId == state.player) ] [ HH.text p.plName ]) state.players) ]
            else HH.text ""
        -- the DAC it feeds, where it is one of several sources (CLUTTER_DAC): lit while this
        -- player has it; grey: another source has it, a click gives it to this one
        , case find (\p -> p.plId == state.player) state.players of
            Just p | Just dac <- p.plDac ->
              case state.dacHolder of
                Just h | h == p.plName ->
                  HH.button [ cls "ic ic-dac ic-on", HE.onClick \_ -> DacAsk false
                            , HP.title (p.plName <> " plays through the " <> dac) ]
                            [ HH.text dac ]
                Just h ->
                  HH.button [ cls "ic ic-dac", HE.onClick \_ -> DacAsk true
                            , HP.title ("The " <> dac <> " plays " <> h <> ". Click: give it to " <> p.plName <> " (" <> h <> " pauses; ▶ on " <> p.plName <> " does this too)") ]
                            [ HH.text dac ]
                Nothing ->
                  HH.button [ cls "ic ic-dac ic-unknown", HE.onClick \_ -> DacAsk false
                            , HP.title ("Not known who has the " <> dac <> nodeTip <> ". Click to ask again") ]
                            [ HH.text (dac <> "?") ]
            _ -> HH.text ""
        ]
    , HH.span [ cls "pop-anchor" ]
        [ HH.button [ cls "ic", HE.onClick \_ -> TogglePop "more", HP.title "More" ] [ HH.text "⋯" ]
        , HH.div [ cls (pop "more" <> " pop-right") ] $
            -- on an album page: that album's versions asked for again at their sources
            (case state.album of
               Just a | not (inList state) ->
                 [ HH.button [ cls "menuitem", HE.onClick \_ -> UpdateAlbum a.albumID, HP.disabled state.loading
                             , HP.title "Ask Jellyfin, Tidal and Discogs again about this album's versions: cover, title, quality, gone (seconds)" ]
                             [ HH.text "Update this album" ] ]
               _ -> [])
            <>
            [ HH.button [ cls "menuitem", HE.onClick \_ -> UpdateDiscogs, HP.disabled state.loading
                        , HP.title "Fetch the newest releases of the Discogs collection" ]
                        [ HH.text "Update from Discogs" ]
            , HH.button [ cls "menuitem", HE.onClick \_ -> UpdateTidal, HP.disabled state.loading
                        , HP.title "Take in new Tidal favourites and the Save for later list" ]
                        [ HH.text "Update from Tidal" ]
            , HH.button [ cls "menuitem", HE.onClick \_ -> UpdateServer, HP.disabled state.loading
                        , HP.title "Take in the albums Jellyfin has added on the file server (seconds)" ]
                        [ HH.text "Update from the server" ]
            , HH.button [ cls "menuitem", HE.onClick \_ -> UpdateServerFull, HP.disabled state.loading
                        , HP.title "Ask Jellyfin for every album: also finds those that left, moved or were retagged. Takes minutes." ]
                        [ HH.text "Full update from the server…" ]
            ]
        ]
    ]
  where
  pop p = if state.menuOpen == Just p then "pop pop-open" else "pop"
  -- a magnifying glass, drawn like the other line icons
  loupe =
    HH.elementNS svgNS (HH.ElemName "svg")
      [ HP.attr (HH.AttrName "viewBox") "0 0 16 16", HP.attr (HH.AttrName "width") "17", HP.attr (HH.AttrName "height") "17"
      , HP.attr (HH.AttrName "aria-hidden") "true" ]
      [ HH.elementNS svgNS (HH.ElemName "path")
          [ HP.attr (HH.AttrName "d") "M6.8 2.2a4.6 4.6 0 1 0 0 9.2a4.6 4.6 0 1 0 0-9.2z M10.2 10.2L14 14"
          , HP.attr (HH.AttrName "fill") "none", HP.attr (HH.AttrName "stroke") "currentColor"
          , HP.attr (HH.AttrName "stroke-width") "1.7", HP.attr (HH.AttrName "stroke-linecap") "round" ]
          [] ]
  svgNS = HH.Namespace "http://www.w3.org/2000/svg"
  nodeTip = case state.nodeMsg of
    Just m -> " — last: " <> m
    Nothing -> ""
  counted k = show k <> " " <> rowsNoun state k
  title
    | state.loading = [ HH.text (fromMaybe "Loading…" state.notice) ]
    | Just rv <- state.review =
        [ HH.text "Unsure matches"
        , HH.small_ [ HH.text (show (length rv.rvRows) <> " to review") ]
        ] <> case state.notice of
               Just m -> [ HH.small [ cls "notice", HP.title m ] [ HH.text m ] ]
               Nothing -> []
    | inList state =
        let n = length (shownAlbums state)
            all = length state.albumList in
        [ HH.text (listTitle state state.menu.ln)
        , HH.small_ [ HH.text (if n == all then counted all else show n <> " of " <> counted all) ]
        ] <> case state.notice of
               Just m -> [ HH.small [ cls "notice", HP.title m ] [ HH.text m ] ]
               Nothing -> []
    | otherwise = case state.album of
        Just a -> [ HH.text a.albumTitle ] <> case state.notice of
          Just m -> [ HH.small [ cls "notice", HP.title m ] [ HH.text m ] ]
          Nothing -> []
        Nothing -> []

-- what a list's rows are: albums (one per album, whatever its versions) or one kind of
-- version -- stream albums, file albums, records -- or plays
rowsNoun :: State -> Int -> String
rowsNoun state k =
  let ln = state.menu.ln
      one = k == 1
      tags = state.menu.params.msts
      -- a Discogs collection folder named after a medium (CD, Vinyl, Streaming…): its records
      isMedium = elem ("format." <> S.toLower ln) tags && elem ("folder." <> S.toLower ln) tags
      firstWord = fromMaybe "" (head (S.split (Pattern " ") ln))
  in if ln == "Tidal" then (if one then "Tidal album" else "Tidal albums")
     else if ln == "Apple Music" then (if one then "Apple Music album" else "Apple Music albums")
     else if ln == "Server" || S.take 7 ln == "Server " then (if one then "file album" else "file albums")
     else if S.take 8 ln == "Listened" then (if one then "play" else "plays")
     else if ln == "Discogs" || isMedium || elem ln state.menu.params.mlocNames || elem firstWord [ "Shelf", "Cube" ]
       then (if one then "record" else "records")
     else (if one then "album" else "albums")

-- the list toolbar: the focus as chips, the tag picker, a saved focus, sort and order
renderTools :: forall m. State -> H.ComponentHTML Action () m
renderTools state =
  HH.div [ cls (if hiding then "tools tools-focus" else "tools") ] $
    map chip others
    <> [ HH.span [ cls "pop-anchor" ]
           [ HH.button [ cls "pill", HE.onClick \_ -> TogglePop "focus" ] [ HH.text "+ Focus" ]
           , HH.div [ cls (pop "focus" <> " pop-focus") ] focusPicker
           ]
       ]
    <> (if null ffs then [] else [ HH.button [ cls "pill pill-all", HE.onClick \_ -> SetFocus [], HP.title "Take the focus off: show every album of this list" ] [ HH.text "Show all" ] ])
    <> [ HH.span [ cls "grow" ] []
       -- bulk Keep: select mode, where a click on a cover selects it
       , HH.button [ cls (if state.selecting then "pill av-on" else "pill"), HE.onClick \_ -> ToggleSelect
                   , HP.title "Select albums in this list, then mark them all: Keep / Not for me" ]
                   [ HH.text (if state.selecting then "Done" else "Select") ]
       , HH.button [ cls "pill", HE.onClick \_ -> ToggleCardSize, HP.title "Small or large covers" ]
                   [ HH.text ("Covers: " <> (if state.smallCards then "small" else "large")) ]
       , HH.span [ cls "pop-anchor" ]
           [ HH.button [ cls (if music == Nothing then "pill" else "pill av-on"), HE.onClick \_ -> TogglePop "music"
                       , HP.title "Show one kind of music; an album in the wrong place: put the tag on or take it off on its page" ]
                       [ HH.text ("Music: " <> maybe "All" _.name music <> " ▾") ]
           , HH.div [ cls (pop "music" <> " pop-right") ]
               (map (\c -> HH.button [ cls "menuitem", HE.onClick \_ -> SetMusic c.f ]
                                     [ HH.text ((if c.f == map _.f music then "✓ " else "") <> c.name) ])
                    ([ { name: "All", f: Nothing } ] <> map (\c -> { name: c.name, f: Just c.f }) (musicChoices state)))
           ]
       , HH.span [ cls "pop-anchor" ]
           [ HH.button [ cls "pill", HE.onClick \_ -> TogglePop "sort" ] [ HH.text ("Sort: " <> state.menu.sortName <> " ▾") ]
           , HH.div [ cls (pop "sort" <> " pop-right") ]
               (map (\s -> HH.button [ cls "menuitem", HE.onClick \_ -> SetSort s ]
                                     [ HH.text ((if s == state.menu.sortName then "✓ " else "") <> s) ])
                    state.menu.params.msorts)
           ]
       , HH.button [ cls "pill", HE.onClick \_ -> ToggleSortOrder, HP.disabled state.loading
                   , HP.title "Ascending / descending" ]
                   [ HH.text (case state.menu.sso of
                                Asc -> "↑"
                                Desc -> "↓") ]
       ]
    <> (if not state.selecting then [] else
          [ HH.div [ cls "selbar" ]
              [ HH.span [ cls "sel-n" ] [ HH.text (show nsel <> " selected") ]
              , HH.button [ cls "pill", HE.onClick \_ -> SelectShown, HP.title "Select every album the list shows now (focus and search applied)" ]
                          [ HH.text ("All " <> show (length (shownAlbums state)) <> " shown") ]
              , HH.button [ cls "pill", HE.onClick \_ -> SelectNone, HP.disabled (nsel == 0) ] [ HH.text "None" ]
              , HH.span [ cls "sel-gap" ] []
              , HH.button [ cls "pill", HE.onClick \_ -> KeepSelected "yes", HP.disabled (nsel == 0 || state.loading)
                          , HP.title "Keep the selected albums: they are in the collection" ] [ HH.text "Keep" ]
              , HH.button [ cls "pill", HE.onClick \_ -> KeepSelected "no", HP.disabled (nsel == 0 || state.loading)
                          , HP.title "The selected albums are not for me: out of the collection and the Inbox" ] [ HH.text "Not for me" ]
              , HH.button [ cls "pill", HE.onClick \_ -> KeepSelected "unset", HP.disabled (nsel == 0 || state.loading)
                          , HP.title "Take the mark off the selected albums: back to the rule" ] [ HH.text "Take mark off" ]
              ]
          ])
  where
  ffs = state.menu.ffs
  others = otherFocus state
  music = musicOf state
  -- The focus goes along from list to list and over a reload, and was overlooked several
  -- times: albums seemed to be lost (LATB, 2026-12-23). So the toolbar is orange while it hides some.
  -- Not on a view of the sidebar that is a focus itself (My tags, a saved focus).
  -- Nor for the Music menu alone: its button says so, and it may stay on for days.
  hiding = not (null others) && not (state.menu.ln == "All" && ( any (\s -> s.ffs == others) savedFocuses
                                                          || any (\c -> others == [ Tuple c.ctTag true ]) state.curated ))
  nsel = Set.size state.selected
  pop p = if state.menuOpen == Just p then "pop pop-open" else "pop"
  -- a tag of the focus: a click on its name flips has / has not, × takes it out
  chip (Tuple t on) =
    HH.span [ cls (if on then "chipf" else "chipf chipf-not") ]
      [ HH.button [ HE.onClick \_ -> ToggleFocus t, HP.title (if on then "Albums with this tag — click: without it" else "Albums without this tag — click: with it") ]
                  [ HH.text ((if on then "#" else "− #") <> tagText state t) ]
      , HH.button [ HE.onClick \_ -> SetFocus (filter (\x -> fst x /= t) ffs), HP.title "Take it out" ] [ HH.text "×" ]
      ]

  -- the tags by their prefix (genre., format., played., …); those without one are the
  -- Discogs styles. Click: has the tag, again: has not, and back; × on its chip takes it out.
  tags = state.menu.params.msts
  tf = S.toLower (S.trim state.tagFilter)
  shown = if tf == "" then tags else filter (\t -> S.contains (Pattern tf) (S.toLower (t <> " " <> tagText state t))) tags
  prefix t = case S.indexOf (Pattern ".") t of
    Just i -> S.take i t
    Nothing -> ""
  prefixes = sort (nub (mapMaybe (\t -> let p = prefix t in if p == "" then Nothing else Just p) shown))
  sel :: M.Map String Boolean
  sel = M.fromFoldable ffs
  tagBtn t =
    HH.button [ cls (case M.lookup t sel of
                       Just true -> "tag tag-on"
                       Just false -> "tag tag-not"
                       Nothing -> "tag")
              , HE.onClick \_ -> ToggleFocus t ]
              [ HH.text (tagText state t) ]
  section title ts = if null ts then [] else [ HH.h5_ [ HH.text title ], HH.div_ (map tagBtn ts) ]
  focusPicker =
    [ HH.input [ cls "search", HP.placeholder "Filter the tags", HP.value state.tagFilter, HE.onValueInput SetTagFilter ] ]
    <> (prefixes >>= \p -> section p (filter (\t -> prefix t == p) shown))
    <> section "styles" (filter (\t -> prefix t == "") shown)
    <> [ HH.p [ cls "pop-note" ] [ HH.text "Click: has the tag · again: has not · × above: take it out" ] ]
