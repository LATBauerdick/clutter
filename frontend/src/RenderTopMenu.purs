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

import Data.Array (concatMap, take, length, filter, find, null, elem, nub, mapMaybe, head, reverse, sort, sortWith, any)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Map as M
import Data.Set as Set
import Data.Tuple (Tuple(..), fst)
import Data.String (take, drop, toLower, contains, split, indexOf, trim) as S
import Data.String.Pattern (Pattern(..))
import Data.String (joinWith)

import RenderPlayer (hasNow, nowLink, onCd, playerLabel)
import Music (musicChoices, musicOf, otherFocus)
import GetStuff (_encodeURIComponent)
import SearchWords (searchFor)
import Stores (filesLabel, listTitle, storeName, tagText, workOf)
import Types (Album, SortOrder (..), State, AlbumList(..), Action(..), Curated, rowRef)

cls :: forall r i. String -> HP.IProp ( class :: String | r ) i
cls = HP.class_ <<< HH.ClassName

-- the albums of the list that the search box lets through
shownAlbums :: State -> Array Album
shownAlbums state =
  if S.trim state.search == "" then state.albumList
  else let has = searchFor state.search in filter (\a -> has (a.albumTitle <> " " <> a.albumArtist)) state.albumList

inList :: State -> Boolean
inList state = case state.listName of
  AlbumList Nothing -> false
  _ -> true

-- the curated tags that are lists to work through (Incoming, Lost&Found): the sidebar's To do
todoTags :: State -> Array Curated
todoTags state = filter (\c -> c.ctMenu /= Just true) state.curated

-- the saved focuses of the sidebar: All with that focus
savedFocuses :: Array { name :: String, tip :: String, ffs :: Array (Tuple String Boolean) }
savedFocuses =
  [ { name: "Never-played vinyl", tip: "All albums never played, on vinyl"
    , ffs: [ Tuple "played.never" true, Tuple "format.vinyl" true ] } ]

-- the sidebar: the Library's lists, the sources (Streaming, Records with their places,
-- Files, a store sorted by work), then the play log and To do. A drawer on a narrow
-- screen. The genre folders are gone (2026-11-27): the curated tags replaced them,
-- and those moved to the lists' Music menu (2026-12-27).
renderSide :: forall m. State -> H.ComponentHTML Action () m
renderSide state =
  HH.div [ cls (if state.sideOpen then "side side-open" else "side") ] $
    [ HH.div [ cls "brand" ] [ HH.i_ [], HH.text "clutter" ] ]
    -- first what LATB says of the albums, then where the music is, then the plays, and what waits for him
    -- (LATB 12-27)
    <> group "Library" [ "All", "Collection", "New Arrivals", "Inbox" ]
    <> [ HH.h4_ [ HH.text "Sources" ] ]
    <> streamingFold
    <> recordsFold
    <> filesFold
    <> workFolds
    <> playsFold
    <> todoFold
  where
  names = state.menu.params.mlistNames
  locs = state.menu.params.mlocNames
  -- the file albums on the server (Jellyfin): "Server" is all of them, "Server <name>" a
  -- storage location
  isServer n = n == "Server" || S.take 7 n == "Server "
  -- a store sorted by work has a fold of its own, with all of it and a list per work
  works = mapMaybe (\n -> workOf n <#> \w -> { n, store: w.store, work: w.work }) (filter isServer names)
  workStores = nub (map _.store works)
  server = filter (\n -> isServer n && workOf n == Nothing && not (elem (S.drop 7 n) workStores)) names
  current = if inList state then state.menu.ln else ""
  -- (a tag view is All with a focus: the tag lights up, not All)
  item n =
    HH.button [ cls (if n == current && not (any onTag todo) && not (any onSaved saved) then "nav-item nav-on" else "nav-item")
              , HE.onClick \_ -> ShowList (AlbumList (Just n)) ]
              [ HH.text n ]
  group title ns = [ HH.h4_ [ HH.text title ] ] <> map item (filter (\n -> elem n names) ns)
  -- saved focuses, in Records: All with that focus; lit while it is on show
  saved = savedFocuses
  onSaved s = inList state && state.menu.ln == "All" && otherFocus state == s.ffs
  savedViews = map (\s -> HH.button [ cls (if onSaved s then "nav-item nav-on" else "nav-item")
                                    , HE.onClick \_ -> ShowSaved s.ffs, HP.title s.tip ]
                                    [ HH.text s.name ]) saved
  -- the curated tags that are lists to work through, not kinds of music (those are in the
  -- Music menu): All, focused on the tag; gone from here when no album has it any more
  onTag c = inList state && state.menu.ln == "All" && otherFocus state == [ Tuple c.ctTag true ]
  todo = filter (\c -> c.ctCount > 0 || onTag c) (todoTags state)
  -- folded: it is not to be in the way (LATB 12-27); closed with one of them on show it is blue
  todoFold =
    if null todo then [] else
      [ HH.button [ cls ("nav-fold nav-todo" <> (if state.todoOpen then " nav-fold-open" else if any onTag todo then " nav-fold-on" else ""))
                  , HE.onClick \_ -> TodoClick, HP.title "Tags to work through" ]
                  [ HH.text "To do" ] ]
      <> (if state.todoOpen then [ HH.div [ cls "nav-folded" ] (map todoItem todo) ] else [])
  todoItem c =
    HH.button [ cls (if onTag c then "nav-item nav-on" else "nav-item")
              , HE.onClick \_ -> ShowFocus c.ctTag
              , HP.title (show c.ctCount <> " albums tagged " <> c.ctName) ]
              [ HH.text c.ctName, HH.small [ cls "nav-count" ] [ HH.text (" " <> show c.ctCount) ] ]
  -- the play log: a heading that opens on the newest year (all plays at once are slow)
  years = reverse (sort (filter (\n -> S.take 9 n == "Listened ") names))
  playsFold = case head years of
    Just y -> foldOf "nav-head" "Plays" years (FoldClick years y) (map (\n -> itemAs (S.drop 9 n) n) years)
    Nothing -> []
  itemAs label n =
    HH.button [ cls (if n == current then "nav-item nav-on" else "nav-item")
              , HE.onClick \_ -> ShowList (AlbumList (Just n)) ]
              [ HH.text label ]
  -- a source with lists of its own (LATB 12-27): a click shows all of it and
  -- opens the fold, a click while it is on show closes or opens it; open while one of its
  -- lists is on show
  source title whole more inside =
    let on = current == whole
        shown = (on && state.listenedOpen) || more
    in [ HH.button [ cls ("nav-fold" <> (if shown then " nav-fold-open" else "") <> (if on then " nav-fold-on" else ""))
                   , HE.onClick \_ -> FoldClick [ whole ] whole
                   , HP.title (if on then title else "Show all of " <> title) ]
                   [ HH.text title ] ]
       <> (if shown then [ HH.div [ cls "nav-folded" ] inside ] else [])
  -- a fold without a whole list: a click shows one of its lists, lit inside, and opens it;
  -- a click with one on show closes or opens it, and closed it is blue
  foldOf look title ls click inside =
    let on = elem current ls
        shown = on && state.listenedOpen
    in [ HH.button [ cls (look <> (if shown then " nav-fold-open" else if on then " nav-fold-on" else ""))
                   , HE.onClick \_ -> click, HP.title (if on then listTitle state current else "Show " <> title) ]
                   [ HH.text title ] ]
       <> (if shown then [ HH.div [ cls "nav-folded" ] inside ] else [])
  -- the streaming services: which one is a detail, like the player (LATB 12-27)
  streamingFold =
    let ls = filter (\n -> elem n names) [ "Tidal", "Apple Music" ]
    in if null ls then [] else foldOf "nav-fold" "Streaming" ls StreamingClick (map item ls)
  -- what LATB owns on disc (all of Discogs), by place, the places in folds by group (LATB
  -- 12-28); the media are in the Music menu (CDs)
  recordsFold =
    let ls = locs <> filter (_ == "No place") names
        places = fromMaybe [] state.menu.params.mplaces
        groupFold g =
          let qs = filter (\p -> p.group == g) places
              shown = Set.member g state.groupsOpen
          in [ HH.button [ cls ("nav-fold nav-group" <> (if shown then " nav-fold-open" else if any (\p -> p.list == current) qs then " nav-fold-on" else ""))
                         , HE.onClick \_ -> GroupClick g, HP.title (show (length qs) <> (if length qs == 1 then " place" else " places")) ]
                         [ HH.text g ] ]
             <> (if shown then [ HH.div [ cls "nav-folded" ] (map (\p -> itemAs p.name p.list) qs) ] else [])
        new = HH.button [ cls "nav-item nav-new", HE.onClick \_ -> NewPlace Nothing, HP.title "Add a cube, a shelf, a box" ] [ HH.text "New place…" ]
        inside = concatMap groupFold (nub (map _.group places)) <> map (\n -> itemAs n n) (filter (_ == "No place") names) <> savedViews <> [ new ]
    in if elem "Discogs" names then source "Records" "Discogs" (elem current ls || any onSaved saved) inside else []
  filesFold =
    let ls = sortWith (\n -> S.toLower (storeName state (S.drop 7 n))) (filter (_ /= "Server") server)
    in if null server then [] else
         source "Files" "Server" (elem current ls || state.review /= Nothing) $
           map (\n -> itemAs (storeName state (S.drop 7 n)) n) ls
           -- the review of the inventory's matches that were not linked for sure
           <> [ HH.button [ cls (if state.review /= Nothing then "nav-item nav-on" else "nav-item")
                          , HE.onClick \_ -> ShowReview
                          , HP.title "File albums that may be versions of albums in clutter: link or pass" ]
                          [ HH.text "Unsure matches" ] ]
  workFolds = workStores >>= \s ->
    let mine = filter (\w -> w.store == s) works
    in source (storeName state s) ("Server " <> s) (elem current (map _.n mine)) (map (\w -> itemAs w.work w.n) mine)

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
    -- the loupe: a box that filters the list on show as you type, with a panel of what all of
    -- clutter has for the words; Enter opens that as a list, or an album by its id; Escape
    -- closes it. The panel is there while the box has the focus (style.css)
    , if state.searchOpen || state.search /= ""
        then HH.form [ cls "search-form", HE.onSubmit SearchSubmit ]
               [ HH.input [ cls "search top-search", HP.value state.search, HP.autofocus true
                          , HP.placeholder "Search clutter, or an id or stream link"
                          , HP.title "Words of title and artist, in any order; Enter: all of clutter as a list. Also an id (D… T… C… J… A… Q…) or a Tidal, Apple Music or Qobuz link"
                          , HP.autocomplete HP.AutocompleteOff
                          , HE.onValueInput SetSearch, HE.onKeyDown \ev -> SearchKey (KE.key ev) ]
               , maybe (HH.text "") foundPanel (if S.trim state.search == "" then Nothing else state.searchR) ]
        else HH.text ""
    , HH.button [ cls (if state.searchOpen then "ic ic-loupe ic-on" else "ic ic-loupe"), HE.onClick \_ -> ToggleSearch
                , HP.title (if state.searchOpen then "Close the search" else "Search clutter, or go to an album by its id") ]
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
        [ nowLink state "player-name" ("Now playing on " <> state.nodeName <> nodeTip) [ HH.text (playerLabel state) ]
        , if length choices > 1
            then HH.span [ cls "player-pick", HP.title "Choose what plays; a source of the DAC gets it, and the one that had it pauses" ]
                   [ HH.text "▾"
                   , HH.select [ HE.onValueChange PickPlayer ]
                       (map (\c -> HH.option [ HP.value c.id, HP.selected (c.id == (if onCd state then "cd" else state.player)) ] [ HH.text c.name ]) choices) ]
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
            -- on a place's list: its name; gone only when nothing is in it
            <> (if not (inList state) || S.take 6 state.menu.ln /= "Place " then [] else
                 [ HH.button [ cls "menuitem", HE.onClick \_ -> EditPlace state.menu.ln, HP.title "Its name, and its group in the side bar" ]
                             [ HH.text ("Rename “" <> listTitle state state.menu.ln <> "”…") ] ]
                 <> (if not (null state.albumList) || state.loading || not (null state.menu.ffs) then [] else
                      [ HH.button [ cls "menuitem", HE.onClick \_ -> RemovePlace state.menu.ln, HP.title "It is empty" ] [ HH.text "Remove this place…" ] ]))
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
  -- the players, and before the Node its optical input, where the CD transport is
  choices = concatMap (\p -> (if p.plId == "node" then [ { id: "cd", name: "CD" } ] else []) <> [ { id: p.plId, name: p.plName } ]) state.players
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
  -- on a list: only what it does not show already
  foundPanel f =
    let here = if inList state then Set.fromFoldable (map (_.id <<< rowRef) (shownAlbums state)) else Set.empty
        others = filter (\c -> not (Set.member c.cvKey here)) f.srAlbums
        head' t = HH.h5_ [ HH.text t ]
        more = f.srArtistsTotal - length f.srArtists
    in HH.div [ cls "found" ] $
         (if null others then [] else
            [ head' (if inList state then "Elsewhere in clutter" else "Albums") ] <> map foundAlbum (take 6 others))
         <> (if null f.srArtists then [] else
            [ head' "Artists" ]
            <> map (\r -> HH.button [ cls "menuitem found-artist", HP.type_ HP.ButtonButton, HE.onClick \_ -> ShowArtist r.ahName ]
                            [ HH.span_ [ HH.text r.ahName ], HH.small_ [ HH.text (albumsN r.ahAlbums) ] ]) f.srArtists
            <> (if more > 0 then [ HH.p [ cls "found-more" ] [ HH.text (show more <> " more names") ] ] else []))
         <> [ if f.srTotal == 0 then HH.p [ cls "found-more" ] [ HH.text "No album in clutter has these words" ]
              else HH.button [ cls "menuitem found-all", HP.type_ HP.ButtonButton, HE.onClick \_ -> SearchAll f.srQ ]
                     [ HH.text ("All of clutter: " <> albumsN f.srTotal), HH.small_ [ HH.text "Enter" ] ]
            -- (the app takes the words only with "albums" in the path; tried by LATB 12-27)
            , HH.a [ cls "menuitem found-tidal", HP.href ("tidal://search/albums?q=" <> _encodeURIComponent f.srQ), HP.title "Opens the search in the Tidal app" ]
                [ HH.text ("Search Tidal for “" <> f.srQ <> "”"), HH.small_ [ HH.text "Tidal app" ] ] ]
  albumsN n = show n <> (if n == 1 then " album" else " albums")
  foundAlbum c =
    HH.button [ cls "menuitem found-album", HP.type_ HP.ButtonButton, HE.onClick \_ -> SearchAlbum c.cvKey ]
      [ HH.img [ HP.src (if c.cvCover == "" then "/icons/no-cover.png" else c.cvCover), HP.alt "" ]
      , HH.span_
          [ HH.b_ [ HH.text c.cvTitle ]
          , HH.span_ [ HH.text c.cvArtist ]
          , HH.small_ [ HH.text (joinWith " · " (filter (_ /= "") [ year c.cvReleased, joinWith ", " (map (filesLabel state) (S.split (Pattern ", ") c.cvFormat)) ])) ] ] ]
  year d = let y = S.take 4 d in if length (S.split (Pattern "") y) < 4 || y == "0000" || y == "0001" then "" else y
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
  in if ln == "Tidal" then (if one then "Tidal album" else "Tidal albums")
     else if ln == "Apple Music" then (if one then "Apple Music album" else "Apple Music albums")
     else if ln == "Server" || S.take 7 ln == "Server " then (if one then "file album" else "file albums")
     else if S.take 8 ln == "Listened" then (if one then "play" else "plays")
     else if ln == "Discogs" || ln == "No place" || isMedium || elem ln state.menu.params.mlocNames
       then (if one then "record" else "records")
     else (if one then "album" else "albums")

-- the list toolbar: Show all, the focus as chips, the tag picker, the Music menu, sort and order
renderTools :: forall m. State -> H.ComponentHTML Action () m
renderTools state =
  HH.div [ cls (if hiding then "tools tools-focus" else "tools") ] $
    (if null ffs then [] else [ HH.button [ cls "pill pill-all", HE.onClick \_ -> SetFocus [], HP.title "Take the focus and the Music menu's choice off: show every album of this list" ] [ HH.text "Show all" ] ])
    <> map chip others
    <> [ HH.span [ cls "pop-anchor" ]
           [ HH.button [ cls "pill", HE.onClick \_ -> TogglePop "focus" ] [ HH.text "+ Focus" ]
           , HH.div [ cls (pop "focus" <> " pop-focus") ] focusPicker
           ]
       ]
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
           , HH.div [ cls (pop "music" <> " pop-right pop-music") ]
               (map (\c -> HH.button [ cls "menuitem", HE.onClick \_ -> SetMusic c.f ]
                                     ([ HH.text ((if c.f == map _.f music then "✓ " else "") <> c.name) ]
                                      <> maybe [] (\n -> [ HH.small [ cls "nav-count", HP.title "albums in all of clutter" ] [ HH.text (" " <> show n) ] ]) c.count))
                    ([ { name: "All", count: Nothing, f: Nothing } ] <> map (\c -> { name: c.name, count: c.count, f: Just c.f }) (musicChoices state)))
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
  -- The focus stays over a reload (until 12-27 also from list to list) and was overlooked several
  -- times: albums seemed to be lost (LATB, 2026-12-23). So the toolbar is orange while it hides some.
  -- Not on a view of the sidebar that is a focus itself (To do, a saved focus).
  -- Nor for the Music menu alone: its button says so, and it may stay on for days.
  hiding = not (null others) && not (state.menu.ln == "All" && ( any (\s -> s.ffs == others) savedFocuses
                                                          || any (\c -> others == [ Tuple c.ctTag true ]) (todoTags state) ))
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
