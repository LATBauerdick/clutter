module AlbumComponent (
  aComponent
  ) where

import Prelude
import Data.Newtype (unwrap)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Int (round)
import Data.Number (fromString) as N
import Data.Tuple (Tuple(..), fst, snd)
import Data.Either (Either(..))
import Data.Map as M
import Data.String (contains, stripPrefix, length, joinWith, trim)
import Data.String (take, drop, split) as S
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.String.Common (replaceAll)
import Effect.Class.Console as Console
import Data.Array (foldMap, zipWith, snoc, take, index, updateAt)
import Halogen as H
import Halogen.Subscription as HS

import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Web.Event.Event as Event

import Data.Argonaut.Decode (JsonDecodeError, decodeJson, parseJson)

import Music (musicOf, otherList, withMusic)
import Stores (listTitle, workOf)
import Types  (Album, Curated, NowJ, Player, VersionRef, AlbumJ, AlbumXJ, AlbumTJ, RefJ, CandV, CatFindJ, AlbumsJ, SearchJ, ListenedJ, ReviewJ, State, ParamsJ, AlbumList(..), Action(..), SortOrder(..), View(..), RowRef, pageSize)
import Data.Array (filter, find, head, length, mapMaybe, mapWithIndex, nub, null) as A
import Data.Foldable (any, elem, for_, traverse_)
import Data.Set as Set
import RenderTopMenu (shownAlbums)
import GetStuff (confirmBox, placeBox, getUrl, postStrings, getNow, _encodeURIComponent, initHistory, takeOpenParam, pushHistory, historyBack, historyForward, onPopState, onNearBottom, setProgress, isHidden, focusSel, minutesSince, isClamped, saveView, loadView, saveSetting, loadSetting, listenSignal)
import Render (render)
import Quality (bestVersion)
import Links (Added(..), addedOf, looksLikeId, streamLinkId, trackLinkId)

aComponent :: forall query input output m. MonadAff m => State -> H.Component query input output m
aComponent is =
  H.mkComponent
  { initialState: const is
  , render
  , eval: H.mkEval $ H.defaultEval { handleAction = handleAction, initialize = Just LoadNodeName }
  }

-- as streamLinkId; for a Tidal track link the server is asked which album it is on
resolveLink :: forall o m. MonadAff m => String -> H.HalogenM State Action () o m String
resolveLink q = case trackLinkId q of
  "" -> pure (streamLinkId q)
  t -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "trackalbum/" <> t)
    pure case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
      Right { reqInfo: k, reqResult: 1 } -> k
      _ -> q

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  SetFocus fo -> do
    ofo <- H.gets _.menu.ffs -- define what == is for Array of Tuples...
    H.liftAff $ Console.logShow fo
    if ofo == fo then pure unit else H.modify_ _ { menu { ffs = fo } }
    if ofo == fo then pure unit else updateAlbumList
  ToggleFocus f -> do
    ffs <- H.gets _.menu.ffs
    H.liftAff $ Console.logShow f
    let mffs :: M.Map String Boolean
        mffs = M.fromFoldable ffs
    -- has the tag, has it not, and back; only the × of its chip takes it out (LATB 12-25)
    let nffs :: Array (Tuple String Boolean)
        nffs = M.toUnfoldable $ M.alter (Just <<< maybe true not) f mffs
    -- a tag clicked here is a tag like any other from now on, not the Music menu's choice
    H.modify_ \st -> st { menu { ffs = nffs, music = if map fst st.menu.music == Just f then Nothing else st.menu.music } }
    updateAlbumList
  SetSort sn -> do
    osn <- H.gets _.menu.sortName
    H.liftAff $ Console.logShow sn
    H.modify_ _ { menuOpen = Nothing }
    if osn == sn then pure unit else H.modify_ _ { menu { sortName = sn } }
    if osn == sn then pure unit else updateAlbumList

  ToggleSortOrder -> do
    so <- H.gets _.menu.sso
    let so' = case so of
                  Asc -> Desc
                  _ ->  Asc
    H.liftAff $ Console.logShow so'
    H.modify_ _ { menu { sso =  so'  }}
    updateAlbumList

  MakeRequest event -> do
    H.liftEffect $ Event.preventDefault event
    pushView
    H.modify_ _ { listName = AlbumList Nothing, tab = "tracks" }
    showAlbum =<< H.gets _.albumID

  -- going to an album starts on its Tracks tab; a page drawn again after a change to it
  -- (a version added or taken off, a cover chosen) keeps the tab it was on
  ShowAlbum aid -> pushView *> H.modify_ _ { tab = "tracks" } *> showAlbum aid
  -- from a list: the album by its id, drawn at once, by the start rule or on the version the
  -- row stands for; a shelf's record by its key
  ShowRow row -> pushView *> H.modify_ _ { tab = "tracks" } *> showAlbumAt (if row.open == row.id then "" else row.open) row.id

  ToggleAbout -> H.modify_ \st -> st { aboutOpen = not st.aboutOpen }
  ShowTab t -> H.modify_ _ { tab = t, menuOpen = Nothing }
  RefreshTracks -> do
    H.modify_ _ { menuOpen = Nothing }
    loadTracks true
  -- × / ↺ under "Same album as…": one suggestion off the list, or back on it; the details
  -- (with the suggestions) are asked for again
  NotSame aid cand off -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumnotsame/" <> aid <> "?cand=" <> cand <> (if off then "" else "&op=undo"))
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String } of
      Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Not the same: no answer" }
    pl <- H.gets _.player
    rx <- H.liftAff $ getUrl (api <> "albumxq/" <> aid <> "?player=" <> pl)
    case (decodeJson =<< parseJson rx) :: Either JsonDecodeError AlbumXJ of
      Right x -> H.modify_ \st -> if map _.albumID st.album == Just aid then st { albumX = Just x } else st
      Left _ -> pure unit
  -- the album layer by hand (docs/album-layer-plan.md › Slices, 3): the backend writes the
  -- lines and answers with the album's row afterwards, which is then shown
  JoinAlbum aid other -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumjoin/" <> aid <> "?other=" <> other)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
      Right { rjInfo: i, rjResult: 1, rjRow: row } -> do
        pushView
        showAgain row
        H.modify_ _ { notice = Just i }
        handleAction LoadCurated -- the sidebar's counts: two albums are one now
      Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Join: no answer" }
  SplitVersion aid v -> do
    H.modify_ _ { menuOpen = Nothing }
    t <- titleOf aid
    ok <- H.liftAff (confirmBox ("Not this album: take " <> versionName v <> " off " <> t <> "?\n\nIt becomes an album of its own again, and its plays go with it. (To drop an edition but keep its plays with the album, use “Remove this edition” on a Tidal row.) To put it back, add it again under “Add a version”."))
    when ok do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumsplit/" <> aid <> "?version=" <> v)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
        Right { rjInfo: i, rjResult: 1, rjRow: row } -> do
          showAgain row -- (another version, if the one taken off was on show)
          H.modify_ _ { notice = Just i }
          handleAction LoadCurated -- the sidebar's counts: one album is two now
        Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
        Left _ -> H.modify_ _ { notice = Just "Take off: no answer" }
  LeadVersion aid v -> do
    H.modify_ _ { menuOpen = Nothing }
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumlead/" <> aid <> (if v == "" then "" else "?version=" <> v))
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
      Right { rjInfo: i, rjResult: 1, rjRow: row } -> do
        showAgain row
        H.modify_ _ { notice = Just i }
      Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Lead: no answer" }
  -- curated tags and rating (album layer, slice 5): the album is shown again with them, and
  -- the sidebar's counts are fetched again
  TagAlbum aid t v -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumtag/" <> aid <> "?tag=" <> _encodeURIComponent t <> "&value=" <> (if v then "true" else "false"))
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
      Right { rjInfo: i, rjResult: 1 } -> do
        showAgain aid
        H.modify_ _ { notice = Just i }
        handleAction LoadCurated
      Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Tag: no answer" }
  -- the menu "Move" of a record's place (places-plan.md, step 2)
  OpenMove name m -> H.modify_ \st -> st { menuOpen = if st.menuOpen == Just name then Nothing else Just name, mv = m }
  SetMove m -> H.modify_ _ { mv = m }
  MoveRecord aid k m -> do
    st0 <- H.get
    let lost = maybe false (elem "my.lostfound" <<< _.albumTags) st0.album
    H.modify_ _ { menuOpen = Nothing }
    r <- H.liftAff $ getUrl (st0.apiUrl <> "albumplace/" <> k <> "?place=" <> _encodeURIComponent m.list <> "&pos=" <> _encodeURIComponent (trim m.pos) <> "&part=" <> _encodeURIComponent (trim m.part))
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
      Right { rjInfo: i, rjResult: 1 } -> do
        showAgain aid
        H.modify_ _ { notice = Just i }
        found <- if lost && m.list /= "" && trim m.part == "" then H.liftAff (confirmBox (i <> ".\n\nFound: take it off Lost&Found?")) else pure false
        when found $ handleAction (TagAlbum aid "my.lostfound" false)
      Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Move: no answer" }
  -- the places themselves (places-plan.md, step 3)
  GroupClick g -> H.modify_ \st -> st { groupsOpen = Set.toggle g st.groupsOpen }
  NewPlace from -> do
    st0 <- H.get
    let here = maybe "CD boxes" _.group (A.find (\p -> p.list == st0.menu.ln) (placesOf st0))
    H.modify_ _ { sideOpen = false }
    asked <- H.liftAff (placeBox { title: "New place", name: "", group: here, groups: groupsOf st0 })
    for_ asked \q -> do
      done <- editPlace ("op=add&name=" <> _encodeURIComponent q.name <> "&group=" <> _encodeURIComponent q.group)
      for_ done \ln -> case from of
        Just m -> H.modify_ _ { mv = m { list = ln, pos = "" } }
        Nothing -> do
          H.modify_ \st -> st { groupsOpen = Set.insert q.group st.groupsOpen }
          note <- H.gets _.notice
          handleAction (ShowList (AlbumList (Just ln)))
          H.modify_ _ { notice = note }
  EditPlace ln -> do
    st0 <- H.get
    H.modify_ _ { menuOpen = Nothing }
    for_ (A.find (\p -> p.list == ln) (placesOf st0)) \p -> do
      asked <- H.liftAff (placeBox { title: "Rename “" <> p.name <> "”\n\nIts records stay in it.", name: p.name, group: p.group, groups: groupsOf st0 })
      for_ asked \q -> void $ editPlace ("op=name&id=" <> _encodeURIComponent ln <> "&name=" <> _encodeURIComponent q.name <> "&group=" <> _encodeURIComponent q.group)
  RemovePlace ln -> do
    H.modify_ _ { menuOpen = Nothing }
    name <- H.gets \st -> listTitle st ln
    ok <- H.liftAff (confirmBox ("Remove the place “" <> name <> "”?\n\nIt is empty."))
    when ok do
      done <- editPlace ("op=remove&id=" <> _encodeURIComponent ln)
      for_ done \_ -> do
        note <- H.gets _.notice
        handleAction (ShowList (AlbumList (Just "Discogs")))
        H.modify_ _ { notice = note }
  RateAlbum aid s -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumrate/" <> aid <> "?stars=" <> show s)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
      Right { rjInfo: i, rjResult: 1 } -> do
        showAgain aid
        H.modify_ _ { notice = Just i }
      Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Rate: no answer" }
  SetMusic mf -> do
    fo <- H.gets \st -> withMusic st mf
    H.modify_ _ { menuOpen = Nothing, menu { music = mf } }
    handleAction (SetFocus fo)
  LoadCurated -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "curated")
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError (Array Curated) of
      Right cs -> H.modify_ _ { curated = cs }
      Left _ -> H.liftAff $ Console.log ("curated: " <> r)
  -- the box "Add a version": words count as LATB's own once they are typed or changed, so a
  -- button asks for the album itself while the box is empty or holds what clutter put there
  SetAddQ s -> H.modify_ _ { addQ = s, addOwn = trim s /= "" }
  CloseFind -> H.modify_ \st -> st { catSvc = "", catF = Nothing, catBusy = false, catAll = false, catGone = "", found = Nothing, addQ = if st.addOwn then st.addQ else "" }
  FindAlbums aid -> do
    api <- H.gets _.apiUrl
    q <- H.gets (trim <<< _.addQ)
    H.modify_ _ { catSvc = "C", catF = Nothing, catAll = false, catGone = "" }
    let enc = replaceAll (Pattern " ") (Replacement "%20")
          <<< replaceAll (Pattern "+") (Replacement "%2B")
          <<< replaceAll (Pattern "&") (Replacement "%26")
          <<< replaceAll (Pattern "#") (Replacement "%23")
          <<< replaceAll (Pattern "?") (Replacement "%3F")
          <<< replaceAll (Pattern "%") (Replacement "%25")
    r <- H.liftAff $ getUrl (api <> "albumfind/" <> aid <> "?q=" <> enc q)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError (Array CandV) of
      -- only on the page it was asked from
      Right cs -> H.modify_ \st -> if map _.albumID st.album /= Just aid || st.catSvc /= "C" then st else st { found = Just cs }
      Left _ -> H.modify_ _ { notice = Just "Find: no answer" }
  -- "Find on Tidal", "Find on Apple Music" (docs/tidal-search-plan.md, apple-music-plan.md): a few seconds; the answer counts only on the
  -- page it was asked from
  MoreCat -> H.modify_ _ { catAll = true }
  -- how "own": with LATB's own words; "": for this album; "all": also its other versions
  -- "Find it again" in the row of a gone edition: that one is replaced, whichever is on show
  FindAgain svc aid k -> do
    H.modify_ _ { catGone = k, addQ = "", addOwn = false }
    H.liftEffect (focusSel ".av-find-in")
    handleAction (FindCat svc aid "")
  FindCat svc aid own -> do
    st <- H.get
    H.modify_ _ { catBusy = true, catAll = false, catSvc = svc, found = Nothing, catF = if svc == st.catSvc then st.catF else Nothing }
    r <- H.liftAff $ getUrl (st.apiUrl <> (if svc == "A" then "applefind/" else "tidalfind/") <> aid <> "?on=" <> _encodeURIComponent st.version
                             <> (if own == "own" && trim st.addQ /= "" then "&q=" <> _encodeURIComponent (trim st.addQ) else "")
                             <> (if own == "all" then "&all=1" else ""))
    let got = case (decodeJson =<< parseJson r) :: Either JsonDecodeError CatFindJ of
          Right f -> f
          Left _ -> { cfWords: "", cfHits: [], cfError: "no answer" }
    H.modify_ \s -> if map _.albumID s.album /= Just aid || s.catSvc /= svc then s
                    else s { catBusy = false, catF = Just got, addQ = if s.addOwn || got.cfWords == "" then s.addQ else got.cfWords }
  -- "+ Add" on a hit: one more version, linked as from the box (nothing is written to Tidal or Apple).
  -- "Replace" for an edition that is gone (LATB 12-25): then that one leaves clutter, its
  -- plays stay with the album -- only once the new one is there
  AddCat aid new old -> do
    st <- H.get
    let api = st.apiUrl
        name = maybe aid _.xname st.albumX
        answer t = case (decodeJson =<< parseJson t) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
          Right a -> a
          Left _ -> { reqInfo: "no answer", reqResult: 0 }
    H.modify_ _ { catBusy = true }
    r <- answer <$> H.liftAff (getUrl (api <> "albumstream/" <> aid <> "?ref=" <> new <> "&op=link"))
    if r.reqResult /= 1 then H.modify_ _ { catBusy = false, notice = Just ("Link: " <> r.reqInfo) } else do
      -- the album now, by any of its versions (a one-version album gets a new id with the link)
      rx <- H.liftAff $ getUrl (api <> "albumxq/" <> new <> "?player=" <> st.player)
      let there = case (decodeJson =<< parseJson rx) :: Either JsonDecodeError AlbumXJ of
            Right x -> any (\v -> v.veKey == new && v.veHeld) x.xvers && any (\v -> v.veKey == old) x.xvers
            Left _ -> false
      msg <- if old == "" then pure r.reqInfo
             else if not there then pure (r.reqInfo <> "; the gone edition stays (the new one has no details yet)")
             else do
               d <- answer <$> H.liftAff (getUrl (api <> "albumdrop/" <> old <> "?for=" <> new))
               pure (if d.reqResult == 1 then "Replaced: " <> old <> " is gone from clutter, its plays stay with the album"
                     else r.reqInfo <> "; the gone edition stays: " <> d.reqInfo)
      cur <- H.get
      if map _.albumID cur.album == Just aid || map _.xname cur.albumX == Just name
        then showAlbumAt new new *> H.modify_ _ { notice = Just msg }
        else H.modify_ _ { notice = Just msg }
  ShowVersion v -> do
    -- (the tracks on show stay until the new ones are there: the review with them is the album's)
    H.modify_ _ { version = v, nodeMsg = Nothing }
    H.liftEffect (saveView ("album\t" <> v))
    st <- H.get
    -- a Tidal edition that is only linked: the backend takes it in when asked for it, then
    -- the album's details again, for its row; its tracks after that
    when (S.take 1 v == "T" && maybe false (\x -> not (any (\w -> w.veKey == v && w.veHeld) x.xvers)) st.albumX) do
      r <- H.liftAff $ getUrl (st.apiUrl <> "albumq/" <> v)
      -- (it can lead the album now: then the album has another row)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ of
        Right { aid: _, album: a } -> H.modify_ \s -> if s.version == v && map _.albumID s.album == map _.albumID st.album then s { album = Just a } else s
        Left _ -> pure unit
      reloadDetail
    cur <- H.gets _.version
    when (cur == v) (void (H.fork (loadTracks false)))

  TogglePop p -> H.modify_ \st -> st { menuOpen = if st.menuOpen == Just p then Nothing else Just p }
  ClosePops -> H.modify_ _ { menuOpen = Nothing, sideOpen = false }
  StreamingClick -> do
    services <- H.gets (A.filter (\n -> n == "Tidal" || n == "Apple Music") <<< _.menu.params.mlistNames)
    last' <- H.liftEffect (loadSetting "clutter.stream")
    handleAction (FoldClick services (if elem last' services then last' else "Tidal"))
  FoldClick lists first -> do
    st <- H.get
    if maybe false (\n -> elem n lists) (unwrap st.listName)
      then H.modify_ _ { listenedOpen = not st.listenedOpen }
      else do
        H.modify_ _ { listenedOpen = true }
        handleAction (ShowList (AlbumList (Just first)))
  TodoClick -> H.modify_ \st -> st { todoOpen = not st.todoOpen }
  ToggleSide -> H.modify_ \st -> st { sideOpen = not st.sideOpen, menuOpen = Nothing }
  -- the list on show filters at once; all of clutter is asked when the typing pauses
  SetSearch s -> do
    H.modify_ _ { search = s }
    let q = trim s
        -- an id with a number, or a link; "Queen" and "Cabaret" look like ids but are words
        isId = contains (Pattern "://") q || (looksLikeId q && N.fromString (S.drop 1 q) /= Nothing)
    if length q < 2 || isId then H.modify_ _ { searchR = Nothing } else do
      H.liftAff $ delay (Milliseconds 180.0)
      now <- H.gets _.search
      when (now == s) do
        api <- H.gets _.apiUrl
        r <- H.liftAff $ getUrl (api <> "search?q=" <> _encodeURIComponent q)
        later <- H.gets _.search
        when (later == s) $ case (decodeJson =<< parseJson r) :: Either JsonDecodeError SearchJ of
          Right f -> H.modify_ _ { searchR = Just f }
          Left _ -> H.modify_ _ { searchR = Nothing }
  SearchAll q -> closeSearch *> handleAction (ShowList (AlbumList (Just ("Search " <> q))))
  SearchAlbum aid -> closeSearch *> handleAction (ShowAlbum aid)
  ShowArtist n -> closeSearch *> handleAction (ShowList (AlbumList (Just ("Artist " <> n))))
  ToggleSearch -> do
    H.modify_ \st -> if st.searchOpen then st { searchOpen = false, search = "", searchR = Nothing, notice = Nothing } else st { searchOpen = true }
    H.liftEffect (focusSel ".top-search")
  SearchKey k -> when (k == "Escape") $ H.modify_ _ { searchOpen = false, search = "", searchR = Nothing, notice = Nothing }
  -- Enter: a text shaped like an id opens that album (asked first, so a title that only
  -- looks like a C id, "Cabaret", stays a search); anything else shows what all of clutter
  -- has for it, as a list
  SearchSubmit ev -> do
    H.liftEffect $ Event.preventDefault ev
    typed <- H.gets (trim <<< _.search)
    q <- resolveLink typed
    if typed == "" then pure unit
      else if contains (Pattern "://") q && not (looksLikeId q)
      then H.modify_ _ { notice = Just "Not an album link: it takes a Tidal, Apple Music or Qobuz album link, or a Tidal track link" }
      else if not (looksLikeId q) then handleAction (SearchAll typed)
      else do
        api <- H.gets _.apiUrl
        r <- H.liftAff $ getUrl (api <> "albumq/" <> q)
        case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ of
          -- (an answer without an album does not decode)
          Right _ -> do
            H.modify_ _ { albumID = q, search = "", searchR = Nothing, searchOpen = false, notice = Nothing }
            handleAction (MakeRequest ev)
          -- not found: a word ("Cabaret") is searched; an id or a link has no album
          _ | q == typed && S.take 1 (S.drop 1 q) /= "" && N.fromString (S.drop 1 q) == Nothing -> handleAction (SearchAll typed)
            | otherwise -> H.modify_ _ { notice = Just ("No album with the id " <> q) }
  SetTagFilter s -> H.modify_ _ { tagFilter = s }

  Back -> H.liftEffect historyBack
  Forward -> H.liftEffect historyForward
  GoTo j -> do
    st <- H.get
    -- keep the view we are leaving at its own entry, so that Forward finds it again
    let vs = case currentView st of
               Just v -> fromMaybe (snoc (take st.pos st.views) v) (updateAt st.pos v st.views)
               Nothing -> st.views
    case index vs j of
      Nothing -> pure unit -- an entry from before a reload: nothing to show
      Just v -> do
        H.modify_ _ { views = vs, pos = j, menuOpen = Nothing, sideOpen = false, search = "", review = Nothing }
        case v of
          VReview -> loadReview
          -- the version that was on show, not the best one again (opened from a list)
          VAlbum aid ver -> H.modify_ _ { tab = "tracks" } *> showAlbumAt ver aid
          VList alist ln ffs mu sn so -> do
            -- the entry brings its own sort; going back into a list with its own order (play
            -- log, shelf), keep the lists' sort
            H.modify_ _ { sortKept = if inOrder st ln && not (inOrder st st.menu.ln)
                                       then Just (Tuple st.menu.sortName st.menu.sso)
                                       else if inOrder st ln then st.sortKept else Nothing }
            H.modify_ _ { listName = alist, loading = true, menu { ln = ln, ffs = ffs, music = mu, sortName = sn, sso = so } }
            updateAlbumList

  ShowListSort alist sn so -> do
    pushView
    st <- H.get
    H.modify_ _ { sortKept = Nothing }
    H.modify_ _ { listName = alist, loading = true, menu { ln = fromMaybe "Nothing" <<< unwrap $ alist, ffs = if unwrap alist == Just st.menu.ln then st.menu.ffs else otherList st, sso = so, sortName = sn } }
    updateAlbumList
  ShowSent aid -> do
    -- asked first, as in the loupe's box: what is on show stays if there is no such album.
    -- An album new to clutter is fetched from Tidal meanwhile
    H.modify_ _ { notice = Just "Opening the album from Tidal…" }
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumq/" <> aid)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ of
      Right _ -> do
        pushView
        -- (from no list: the page opens on the edition that was sent)
        H.modify_ _ { searchOpen = false, tab = "tracks", listName = AlbumList Nothing }
        showAlbum aid
      _ -> H.modify_ _ { notice = Just ("No album with the id " <> aid) }
  -- the same list in the same place: nothing moves unless it is another list now, and a
  -- selection stays
  ListsChanged -> do
    st <- H.get
    let onInbox s = elem (unwrap s.listName) [ Just "Inbox", Just "New Arrivals" ] && s.review == Nothing && not s.loading
        same s = s.menu.sortName == st.menu.sortName && s.menu.sso == st.menu.sso && s.menu.ffs == st.menu.ffs
    when (onInbox st) do
      ls <- fetchAlbumList
      now <- H.get
      when (onInbox now && same now && not (A.null ls) && (map _.albumID ls /= map _.albumID now.albumList || map _.albumRow ls /= map _.albumRow now.albumList)) $
        H.modify_ _ { albumList = ls }
  ShowList alist -> do
    pushView
    let ln = fromMaybe "Nothing" (unwrap alist)
    adjustSort ln
    -- another list starts without the focus (until 12-27 it went along, and was overlooked);
    -- only the Music menu's choice stays, which its button always shows (LATB 12-27)
    st <- H.get
    let ffs = if ln == st.menu.ln then st.menu.ffs else otherList st
    when (ln == "Tidal" || ln == "Apple Music") $ H.liftEffect (saveSetting "clutter.stream" ln)
    H.modify_ _ { listName = alist, loading = true, menu { ln = ln, ffs = ffs } }
    updateAlbumList
  ShowSaved ffs -> do
    pushView
    -- the Music menu's choice stays as it is
    kept <- H.gets musicOf
    adjustSort "All"
    H.modify_ _ { listName = AlbumList (Just "All"), loading = true, menu { ln = "All", ffs = maybe ffs (\c -> ffs <> [ c.f ]) kept } }
    updateAlbumList
  ShowFocus tag -> do
    pushView
    -- all albums with this tag (the album page's chips, the sidebar's To do)
    let alist = AlbumList (Just "All")
    adjustSort "All"
    H.modify_ _ { listName = alist, loading = true, menu { ln = "All", ffs = [ Tuple tag true ], music = Nothing } }
    updateAlbumList
  AlbumPlayed aid -> do
    t <- titleOf aid
    -- the play is of the version on show (LATB 12-24)
    key <- H.gets _.version
    let what = case S.take 1 key of
              "D" -> "the record"
              "T" -> "the Tidal version"
              "J" -> "the files"
              "A" -> "the Apple Music version"
              _ -> "this version"
        dest = "It goes into the play log, an Obsidian note and a Day One entry."
    -- one logged in the last ten minutes is said first (LATB 12-25: a second click had logged
    -- an album twice). Asked of the server: the page may be older than that play
    api <- H.gets _.apiUrl
    r0 <- H.liftAff $ getUrl (api <> "albumq/" <> key)
    let lastPlay = case (decodeJson =<< parseJson r0) :: Either JsonDecodeError AlbumJ of
          Right { album: al } -> fromMaybe "" (A.head al.albumListenedDates)
          Left _ -> ""
    ago <- H.liftEffect (minutesSince lastPlay)
    ok <- H.liftAff (confirmBox (if ago >= 0 && ago < 10
            then "Already logged at " <> S.take 5 (S.drop 11 lastPlay) <> ". Log a second play of " <> t <> "?\n\n" <> dest
            else "Log a play of " <> t <> " now: " <> what <> "?\n\n" <> dest))
    when ok do
      H.modify_ _ { notice = Just "Logging the play…" }
      r <- H.liftAff $ getUrl (api <> "albump/" <> key)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ of
        Right _ -> do
          -- the page again with the play in its dates, on the same version and tab
          cur <- H.gets (map _.albumID <<< _.album)
          when (cur == Just aid) (showAgain aid)
          H.modify_ _ { notice = Just ("Play logged: " <> what) }
        Left _ -> H.modify_ _ { notice = Just "The play was NOT logged: no answer from clutter, or its log could not be written" }
  NodePlay tid mode -> do
    -- the album view stays; only the status line under the button changes
    H.modify_ \s -> s { nodeMsg = Just (s.nodeName <> ": starting…"), menuOpen = Nothing }
    api <- H.gets _.apiUrl
    pl <- H.gets _.player
    r <- H.liftAff $ getUrl (api <> "nodeplay/" <> tid <> "?mode=" <> mode <> "&player=" <> pl)
    let msg = case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String } of
                Right { reqInfo: i } -> i
                Left _ -> r
    H.liftAff $ Console.log msg
    H.modify_ _ { nodeMsg = Just msg }
    dacAgain
  NodePlayFiles aid mode -> do
    H.modify_ \s -> s { nodeMsg = Just (s.nodeName <> ": starting…"), menuOpen = Nothing }
    api <- H.gets _.apiUrl
    pl <- H.gets _.player
    r <- H.liftAff $ getUrl (api <> "nodeplayfiles/" <> aid <> "?mode=" <> mode <> "&player=" <> pl)
    let msg = case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String } of
                Right { reqInfo: i } -> i
                Left _ -> r
    H.modify_ _ { nodeMsg = Just msg }
    dacAgain
  LoadNodeName -> do
    -- on start: also listen for the browser's Back and Forward
    { emitter, listener } <- H.liftEffect HS.create
    _ <- H.subscribe emitter
    H.liftEffect initHistory
    H.liftEffect $ onPopState (\j -> HS.notify listener (GoTo j))
    -- a long list draws its cards in steps, the next ones as the page nears its end
    H.liftEffect $ onNearBottom (HS.notify listener ShowMore)
    -- an album sent from the Mac, and new albums for the Inbox
    sigApi <- H.gets _.apiUrl
    H.liftEffect $ listenSignal sigApi (\k -> HS.notify listener (ShowSent k)) (HS.notify listener ListsChanged)
    -- the last view shown in this browser (an album, or a list with its focus and sort);
    -- none: the start list (Collection) stays
    -- ?open=<id or link> in the address (the share-sheet shortcut) wins over the saved view;
    -- what is not an album link stays in the loupe's box with a word why
    opened <- trim <$> H.liftEffect takeOpenParam
    openId <- resolveLink opened
    saved <- if opened == "" then H.liftEffect loadView
             else if looksLikeId openId then pure ("album\t" <> openId)
             else do
               H.modify_ _ { searchOpen = true, search = opened, notice = Just "Not an album link: it takes a Tidal, Apple Music or Qobuz album link, a Tidal track link, or an album id" }
               H.liftEffect loadView
    -- (a list saved before 12-27 has no sixth field, the Music menu's choice)
    case (\ps -> if A.length ps == 5 then snoc ps "" else ps) (S.split (Pattern "\t") saved) of
      [ "album", aid ] | aid /= "" -> H.modify_ _ { listName = AlbumList Nothing } *> showAlbum aid -- on that version
      [ "list", ln, sn, so, fs, mu ] | ln /= "" -> do
        let focusOf = \f -> case S.take 1 f of
              "1" -> Just (Tuple (S.drop 1 f) true)
              "0" -> Just (Tuple (S.drop 1 f) false)
              _ -> Nothing
            ffs = A.mapMaybe focusOf (S.split (Pattern "\n") fs)
        H.modify_ _ { listName = AlbumList (Just ln), loading = true, menu { ln = ln, ffs = ffs, music = focusOf mu, sortName = sn, sso = if so == "Desc" then Desc else Asc } }
        updateAlbumList
      _ -> pure unit
    -- the players, in the background (a player that is off answers late): the one chosen
    -- in this browser last time if it is still there, else the first -- the Node, where it
    -- answers
    _ <- H.fork do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "players")
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError (Array Player) of
        Right ps | not (A.null ps) -> do
          savedPl <- H.liftEffect (loadSetting "clutter.player")
          let chosen = case A.find (\p -> p.plId == savedPl) ps of
                Just p -> Just p
                Nothing -> maybe (A.head ps) Just (A.find (\p -> p.plId == "node") ps)
          H.modify_ _ { players = ps, player = maybe "" _.plId chosen, nodeName = maybe "Node" _.plName chosen }
          handleAction NowWatch
          handleAction (DacAsk false)
          -- an album opened meanwhile was asked about for the Node: again, for this player
          st <- H.get
          when (st.player /= "node" && isJust st.album) (handleAction (SetPlayer st.player))
        _ -> handleAction NowWatch -- none answers
    handleAction LoadCurated
  SetPlayer pid -> do
    st <- choosePlayer pid
    handleAction (DacAsk false)
    -- which files ▶ can play depends on the player: the page's details again
    when (isJust st.album) reloadDetail
  -- only a choice by hand takes the DAC: opening a page must not stop what plays. Nothing
  -- starts by it but the CD transport, which plays by itself
  PickPlayer pick -> do
    st <- choosePlayer (if pick == "cd" then "node" else pick)
    case pick of
      "cd" -> nodeCtl "optical" ""
      "node" -> nodeCtl "queue" ""
      _ -> handleAction (DacAsk true)
    when (isJust st.album) reloadDetail
  -- the chosen player's DAC (CLUTTER_DAC on the server): who has it; take = give it to this
  -- player (the source that had it is paused, the USB source's power switched)
  DacAsk take -> do
    st <- H.get
    case A.find (\p -> p.plId == st.player) st.players of
      Just p | Just dac <- p.plDac -> do
        when take $ H.modify_ _ { nodeMsg = Just (dac <> " → " <> p.plName <> "…") }
        r <- H.liftAff $ getUrl (st.apiUrl <> "dac?player=" <> st.player <> (if take then "&take=1" else ""))
        case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
          Right { reqInfo: i, reqResult: 1 } ->
            H.modify_ \s -> if s.player /= st.player then s
                            else s { dacHolder = Just i, nodeMsg = if take then Just (dac <> ": " <> i) else s.nodeMsg }
          Right { reqInfo: i } -> H.modify_ _ { dacHolder = Nothing, nodeMsg = Just (dac <> ": " <> i) }
          Left _ -> H.modify_ _ { dacHolder = Nothing }
      _ -> H.modify_ _ { dacHolder = Nothing }
  NodeCtl cmd -> nodeCtl cmd ""
  NodeCtlTo cmd to -> nodeCtl cmd ("&to=" <> show to)
  NowSeek v -> case N.fromString v of
    Just s -> handleAction (NodeCtlTo "seek" (round s))
    Nothing -> pure unit
  NowKey -> pure unit
  -- the version that plays, whatever list the page came from
  NowAlbum k -> do
    H.modify_ _ { npOpen = false }
    pushView
    H.modify_ _ { listName = AlbumList Nothing, tab = "tracks" }
    showAlbum k
  NowOpen b -> do
    H.modify_ _ { npOpen = b, menuOpen = Nothing }
    when b $ H.liftEffect (focusSel ".np-close")
  -- what the chosen player plays: each answer waits on the server until something changes
  -- (at most 25 s), so the loop asks again at once. Not from a tab nobody sees: a browser
  -- opens only a few connections to a server, and each waiting page holds one.
  NowWatch -> do
    H.gets _.npFork >>= traverse_ H.kill
    fid <- H.fork (nowLoop "")
    H.modify_ _ { npFork = Just fid }
  UpdateDiscogs -> do
    H.modify_ _ { menuOpen = Nothing, sideOpen = false, search = "", review = Nothing }
    H.modify_ _ { album = Nothing, albumX = Nothing, albumT = Nothing, aboutOpen = false, aboutLong = false, tab = "tracks", version = "", loading = true, listName = AlbumList Nothing }
    now <- H.liftAff getNow
    H.liftAff $ Console.logShow now
    api <- H.gets _.apiUrl
    H.modify_ _ { notice = Just "Updating from Discogs: about a minute…" }
    -- the backend fetches the collection, folders and lists anew and takes them in;
    -- its answer says what came in, or why it failed (the old snapshot stays)
    r <- H.liftAff $ getUrl (api <> "req?event=update")
    let msg = case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String } of
                Right { reqInfo: i } -> i
                Left _ -> "Update from Discogs: no answer"
    -- the menu's lists, folders and locations anew (a new list or shelf position)
    ps <- H.liftAff $ getUrl (api <> "paramsq/all")
    case (decodeJson =<< parseJson ps) :: Either JsonDecodeError ParamsJ of
      Right { params: p } -> H.modify_ \st -> st { menu { params = p } }
      Left _ -> pure unit
    let alist = AlbumList (Just "Discogs")
    adjustSort "Discogs"
    H.modify_ _ { notice = Just msg, listName = alist, loading = true, menu { ln = fromMaybe "Nothing" <<< unwrap $ alist } }
    updateAlbumList

  -- a Discogs release or master describes the album (not owned): the backend appends a ref
  -- line to the collection log and answers with the album's row
  AddRef aid ref -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumref/" <> aid <> "?ref=" <> _encodeURIComponent ref)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
      Right { rjInfo: i, rjResult: 1, rjRow: row } -> do
        showAgain row
        H.modify_ _ { notice = Just i, addQ = "", addOwn = false }
      Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Discogs: no answer" }
  DropRef aid ref -> do
    t <- titleOf aid
    ok <- H.liftAff (confirmBox ("Take Discogs " <> ref <> " off " <> t <> "?\n\nIt no longer describes this album in clutter; Discogs itself is not changed."))
    when ok do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumref/" <> aid <> "?ref=" <> ref <> "&value=false")
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
        Right { rjInfo: i, rjResult: 1, rjRow: row } -> do
          showAgain row
          H.modify_ _ { notice = Just i }
        Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
        Left _ -> H.modify_ _ { notice = Just "Discogs: no answer" }
  RefreshRefs -> loadRefs true
  -- give the release the Tidal / Apple Music album named in the box (T<id>, A<id> or a
  -- share link; the backend parses it and appends the link to the collection log); a
  -- Discogs address there is a reference (AddRef)
  LinkStream aid -> do
   ref0 <- H.gets _.addQ
   case addedOf ref0 of
    Reference ref -> handleAction (AddRef aid ref)
    Stream ref -> do
     api <- H.gets _.apiUrl
     r <- H.liftAff $ getUrl (api <> "albumstream/" <> aid <> "?ref=" <> _encodeURIComponent ref <> "&op=link")
     case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
       Right { reqInfo: i, reqResult: 1 } -> do
         showAgain aid
         H.modify_ _ { notice = Just i, addQ = "", addOwn = false }
       Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
       Left _ -> H.modify_ _ { notice = Just "Link: no answer" }
    _ -> pure unit
  -- the keep mark: the backend appends it to the collection log and re-tags the album;
  -- the page stays, with the album as it now is
  KeepAlbum aid value -> do
    H.modify_ _ { menuOpen = Nothing }
    t <- titleOf aid
    ok <- H.liftAff (confirmBox (case value of
                  "yes" -> "Keep " <> t <> "?\n\nIt goes into the collection."
                  "no" -> "Mark " <> t <> " as not for me?\n\nIt leaves the collection."
                  _ -> "Take the mark off " <> t <> "?\n\nThe collection rule decides again (record on a shelf, or played)."))
    when ok do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumkeep/" <> aid <> "?value=" <> value)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
        Right { reqInfo: i, reqResult: 1 } -> do
          ra <- H.liftAff $ getUrl (api <> "albumq/" <> aid)
          case (decodeJson =<< parseJson ra) :: Either JsonDecodeError AlbumJ of
            Right { aid: _, album: a } -> H.modify_ _ { album = Just a, notice = Just i }
            Left _ -> H.modify_ _ { notice = Just i }
        Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
        Left _ -> H.modify_ _ { notice = Just "Keep mark: no answer" }
  -- "+ Tidal": the album into the Tidal collection; the backend then updates from Tidal
  -- (a few seconds), and the page is drawn again with the album as a favourite
  TidalAdd aid tid -> do
    H.modify_ _ { notice = Just "Adding to the Tidal collection…" }
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "tidaladd/" <> tid)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
      Right { reqInfo: i } -> do
        -- the page again (on the tab it was), so that every row has its new state
        cur <- H.gets (map _.albumID <<< _.album)
        when (cur == Just aid) (showAgain aid) -- the heart by the stars is that of the version on show
        H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Add to Tidal: no answer" }
  -- "♥ Tidal" on a version row: off the Tidal favourites (a write to the Tidal account; not
  -- asked first: LATB 12-23; the empty heart puts it back, unless it is gone from Tidal); then the page again, on the tab it was
  TidalUnfav aid tid -> do
    H.modify_ _ { menuOpen = Nothing, notice = Just "Taking it off the Tidal favourites…" }
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "tidaladd/" <> tid <> "?op=remove")
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
      Right { reqInfo: i } -> do
        cur <- H.gets (map _.albumID <<< _.album)
        when (cur == Just aid) (showAgain aid) -- the heart by the stars is that of the version on show
        H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Tidal favourites: no answer" }
  -- ⋯ › "Remove this edition" on a Tidal row: the edition leaves clutter (the store's
  -- "dropped"); the log still has it as this album's version, so its plays stay with the
  -- album. Then the album again, by its id (the edition may have been its lead), on the
  -- version that was on show, or by the start rule if that is the one removed. An album whose
  -- other versions are links only has nothing left to show: the Tidal list then.
  RemoveEdition aid k -> do
    H.modify_ _ { menuOpen = Nothing }
    t <- titleOf aid
    let apple = S.take 1 k == "A"
    ok <- H.liftAff (confirmBox ("Remove this " <> (if apple then "Apple Music" else "Tidal") <> " edition (" <> k <> ") of " <> t <> " from clutter?\n\nIts plays stay with the album. "
                                 <> (if apple then "Linking it again" else "Favouriting it again on Tidal") <> " brings it back."))
    when ok do
      api <- H.gets _.apiUrl
      name <- H.gets (\st -> maybe aid _.xname st.albumX)
      ver <- H.gets _.version
      r <- H.liftAff $ getUrl (api <> "albumdrop/" <> k)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
        Right { reqInfo: _, reqResult: 1 } -> do
          let done = "Edition removed; its plays stay with the album"
          ra <- H.liftAff $ getUrl (api <> "albumq/" <> name)
          case (decodeJson =<< parseJson ra) :: Either JsonDecodeError AlbumJ of
            Right _ -> showAlbumAt (if ver == k then "" else ver) name *> H.modify_ _ { notice = Just done }
            Left _ -> tidalList done
        Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
        Left _ -> H.modify_ _ { notice = Just "Remove: no answer" }
  -- bulk Keep: select albums in a list, then mark them all at once
  ToggleSelect -> H.modify_ \st -> st { selecting = not st.selecting, selected = (Set.empty :: Set.Set String) }
  ToggleCardSize -> do
    st <- H.modify \s -> s { smallCards = not s.smallCards }
    H.liftEffect (saveSetting "clutter.cards" (if st.smallCards then "small" else "large"))
  SelectAlbum aid -> H.modify_ \st -> st { selected = if Set.member aid st.selected then Set.delete aid st.selected else Set.insert aid st.selected }
  SelectShown -> H.modify_ \st -> st { selected = Set.fromFoldable (map _.albumID (shownAlbums st)) }
  SelectNone -> H.modify_ _ { selected = (Set.empty :: Set.Set String) }
  -- only on a list (not an album page), and only while the list has more than it draws;
  -- the view is told by listName, as in render: `album` stays set after going back to a list
  ShowMore -> H.modify_ \st -> case st.listName of
    AlbumList Nothing -> st
    _ -> if st.shownMax < A.length st.albumList then st { shownMax = st.shownMax + pageSize } else st
  KeepSelected value -> do
    sel <- H.gets _.selected
    ok <- if Set.isEmpty sel then pure false else H.liftAff (confirmBox (let n = show (Set.size sel) <> (if Set.size sel == 1 then " album" else " albums")
                 in case value of
                      "yes" -> "Keep these " <> n <> "?\n\nThey go into the collection."
                      "no" -> "Mark these " <> n <> " as not for me?\n\nThey leave the collection."
                      _ -> "Take the mark off these " <> n <> "?"))
    when ok do
      st <- H.get
      if Set.isEmpty st.selected then pure unit else do
        H.modify_ _ { loading = true, notice = Just ("Marking " <> show (Set.size st.selected) <> " albums…") }
        r <- H.liftAff $ postStrings (st.apiUrl <> "albumskeep?value=" <> value) (Set.toUnfoldable st.selected)
        let msg = case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
                    Right { reqInfo: i } -> i
                    Left _ -> "Keep mark: no answer"
        -- the list anew: in the Inbox the marked albums are gone from it
        updateAlbumList
        H.modify_ _ { notice = Just msg }
  ShowReview -> pushView *> loadReview
  -- from the review: the files are a version of that album; the row goes, the page stays
  ReviewLink aid version -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumlink/" <> aid <> "?version=" <> version <> "&op=link")
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
      Right { reqInfo: i, reqResult: 1 } -> reviewDone version i
      Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Link: no answer" }
  -- none of the albums offered: logged as a skip, not offered again
  ReviewSkip version -> do
    ok <- H.liftAff (confirmBox ("None of these albums is this file album?\n\nIt will not be offered for review again (linking it by hand still works)."))
    when ok do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumskip/" <> version)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
        Right { reqInfo: i, reqResult: 1 } -> reviewDone version i
        Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
        Left _ -> H.modify_ _ { notice = Just "Skip: no answer" }
  AskDrop ask -> H.modify_ _ { confirmDrop = ask, menuOpen = Nothing }
  -- the backend marks the album as removed in the Tidal album store and forgets it; its
  -- plays stay in the log
  DropAlbum aid -> do
    H.modify_ _ { confirmDrop = false, loading = true, notice = Just "Removing…" }
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumdrop/" <> aid)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
      Right { reqInfo: i, reqResult: 1 } -> tidalList i
      Right { reqInfo: i } -> H.modify_ _ { notice = Just i, loading = false }
      Left _ -> H.modify_ _ { notice = Just "Removing: no answer", loading = false }

  -- the backend asks Jellyfin for its new albums (or, full, for all of them: minutes) and
  -- takes the store in again, no restart. The view stays; a list on show is loaded anew.
  UpdateServer -> updateServer "jellyfin" "Updating from the server…"
  UpdateServerFull -> updateServer "jellyfinfull" "Full update from the server: this takes minutes…"

  -- "Update this album" (Slice 10): the backend asks each version's source again and takes
  -- the stores in; the page is drawn anew (the album's row, which an update may change)
  -- with its Discogs references fetched again, and the answer says what changed
  UpdateAlbum aid -> do
    H.modify_ _ { menuOpen = Nothing, notice = Just "Updating this album…" }
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumupdate/" <> aid)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjRow :: String } of
      Right { rjInfo: i, rjRow: row } -> do
        st <- H.gets identity
        -- still on that album's page: show it again (another page or a list was opened
        -- meanwhile: leave it)
        let onPage = case st.listName of
              AlbumList Nothing -> true
              _ -> false
        when (onPage && map _.albumID st.album == Just aid) do
          showAgain row
          loadRefs true
        H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Update this album: no answer" }

  -- the backend runs update-json --tidal and takes the album store in again (no restart);
  -- then the Tidal list, newest first, and the menu's tags and lists anew
  UpdateTidal -> do
    pushView
    H.modify_ _ { album = Nothing, albumX = Nothing, albumT = Nothing, loading = true, notice = Just "Updating from Tidal…" }
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "req?event=tidal")
    let msg = case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String } of
                Right { reqInfo: i } -> i
                Left _ -> "Update from Tidal: no answer"
    ps <- H.liftAff $ getUrl (api <> "paramsq/all")
    case (decodeJson =<< parseJson ps) :: Either JsonDecodeError ParamsJ of
      Right { params: p } -> H.modify_ \st -> st { menu { params = p } }
      Left _ -> pure unit
    let alist = AlbumList (Just "Tidal")
    H.modify_ _ { notice = Just msg, listName = alist, menu { ln = "Tidal", ffs = [], sortName = "Added", sso = Asc }, sortKept = Nothing }
    updateAlbumList

  where
    -- an album has left clutter: the Tidal list, newest first, with a word about it
    tidalList :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' Unit
    tidalList msg = do
      H.modify_ _ { notice = Just msg, album = Nothing, albumX = Nothing, albumT = Nothing
                  , listName = AlbumList (Just "Tidal"), menu { ln = "Tidal", ffs = [], sortName = "Added", sso = Asc }, sortKept = Nothing }
      updateAlbumList

    updateServer :: forall output' m'. MonadAff m' => String -> String -> H.HalogenM State Action () output' m' Unit
    updateServer event busy = do
      H.modify_ _ { menuOpen = Nothing, notice = Just busy }
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "req?event=" <> event)
      let msg = case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String } of
                  Right { reqInfo: i } -> i
                  Left _ -> "Update from the server: no answer"
      ps <- H.liftAff $ getUrl (api <> "paramsq/all")
      case (decodeJson =<< parseJson ps) :: Either JsonDecodeError ParamsJ of
        Right { params: p } -> H.modify_ \st -> st { menu { params = p } }
        Left _ -> pure unit
      st <- H.get
      case st.listName, st.review of
        AlbumList (Just _), Nothing -> updateAlbumList
        _, _ -> pure unit
      H.modify_ _ { notice = Just msg }

    isListened :: String -> Boolean
    isListened n = S.take 8 n == "Listened"

    -- a list with an order of its own: the play log (play order), a location list (a
    -- shelf, cube or the CD box: the order on the shelf, for the box its slots) and the CDR
    -- folder (in the box's order, the server sorts it)
    inOrder :: State -> String -> Boolean
    inOrder st n = isListened n || n == "CDR" || n == "New Arrivals" || workOf n /= Nothing || S.take 7 n == "Search " || S.take 7 n == "Artist " || elem n st.menu.params.mlocNames

    -- such a list opens in its own order (Default), whatever the other lists are sorted by;
    -- their sort is kept meanwhile and comes back with the next list that has none.
    -- Call before menu.ln changes to the new list's name
    adjustSort :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' Unit
    adjustSort new = do
      st <- H.get
      case inOrder st st.menu.ln, inOrder st new of
        false, true -> H.modify_ _ { sortKept = Just (Tuple st.menu.sortName st.menu.sso), menu { sortName = "Default", sso = Asc } }
        true, true | new /= st.menu.ln -> H.modify_ _ { menu { sortName = "Default", sso = Asc } }
        true, false -> case st.sortKept of
          Just (Tuple sn so) -> H.modify_ _ { sortKept = Nothing, menu { sortName = sn, sso = so } }
          Nothing -> pure unit
        _, _ -> pure unit

    -- the review of the unsure matches: asked for anew each time it is shown
    loadReview :: forall output' m'. MonadAff m' => H.HalogenM State Action () output' m' Unit
    loadReview = do
      H.modify_ _ { album = Nothing, albumX = Nothing, albumT = Nothing, listName = AlbumList Nothing, loading = true, notice = Nothing }
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "reviewq")
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError ReviewJ of
        Right rv -> H.modify_ _ { review = Just rv, loading = false, notice = if rv.rvError == "" then Nothing else Just rv.rvError }
        Left _ -> H.modify_ _ { review = Just { rvRows: [], rvDone: 0, rvError: "" }, loading = false, notice = Just "Review: no answer from the server" }

    -- a row of the review is decided: it leaves the list
    reviewDone :: forall output' m'. MonadAff m' => String -> String -> H.HalogenM State Action () output' m' Unit
    reviewDone version msg =
      H.modify_ \st -> st { notice = Just msg
                          , review = map (\rv -> rv { rvRows = A.filter (\row -> row.rrKey /= version) rv.rvRows, rvDone = rv.rvDone + 1 }) st.review }

    currentView :: State -> Maybe View
    currentView st = case st.listName, st.album of
      _, _ | st.review /= Nothing -> Just VReview
      AlbumList Nothing, Just a -> Just (VAlbum a.albumID st.version)
      AlbumList Nothing, Nothing -> Nothing
      l, _ -> Just (VList l st.menu.ln st.menu.ffs st.menu.music st.menu.sortName st.menu.sso)

    -- before showing something new: keep the view we are leaving at its history entry,
    -- drop what was ahead of it, and open a new entry for what comes
    pushView :: forall output' m'. MonadAff m' => H.HalogenM State Action () output' m' Unit
    pushView = do
      H.modify_ _ { menuOpen = Nothing, sideOpen = false, search = "", notice = Nothing, confirmDrop = false }
      st <- H.get
      case currentView st of
        Nothing -> pure unit
        Just v -> do
          H.modify_ _ { views = snoc (take st.pos st.views) v, pos = st.pos + 1 }
          H.liftEffect $ pushHistory (st.pos + 1)
      -- whatever comes next is not the review (ShowReview loads it again after this),
      -- and select mode ends with the view
      H.modify_ _ { review = Nothing, selecting = false, selected = (Set.empty :: Set.Set String) }

    closeSearch :: forall output' m'. MonadAff m' => H.HalogenM State Action () output' m' Unit
    closeSearch = H.modify_ _ { searchOpen = false, search = "", searchR = Nothing }

    -- the album's title for a question, quoted, if it is the one on show
    titleOf :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' String
    titleOf aid = do
      cur <- H.gets _.album
      pure $ case cur of
        Just c | c.albumID == aid -> "“" <> c.albumTitle <> "”"
        _ -> "this album"
    versionName v = case S.take 1 v of
      "D" -> "the record"
      "T" -> "the Tidal album"
      "A" -> "the Apple Music album"
      "Q" -> "the Qobuz album"
      "J" -> "the file album"
      _ -> "this version"

    -- the details of the album on show, again (a version was just taken into clutter)
    reloadDetail :: forall output' m'. MonadAff m' => H.HalogenM State Action () output' m' Unit
    reloadDetail = do
      own <- H.gets (map _.albumID <<< _.album)
      case own of
        Just aid -> do
          api <- H.gets _.apiUrl
          pl0 <- H.gets _.player
          rd <- H.liftAff $ getUrl (api <> "albumxq/" <> aid <> "?player=" <> pl0)
          case (decodeJson =<< parseJson rd) :: Either JsonDecodeError AlbumXJ of
            Right x -> H.modify_ \st -> if map _.albumID st.album == Just aid && x.xid == aid then st { albumX = Just x } else st
            Left _ -> pure unit
        Nothing -> pure unit

    showAlbum :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' Unit
    showAlbum = showAlbumAt ""

    -- the album on show again after a change to it, on the version it was on
    -- a change to the places (/api/place), then the menu's lists anew: the place's list, or
    -- Nothing where it was refused (the notice says why)
    editPlace :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' (Maybe String)
    editPlace q = do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "place?" <> q)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { pdInfo :: String, pdResult :: Int, pdList :: String } of
        Right d -> do
          when (d.pdResult == 1) do
            ps <- H.liftAff $ getUrl (api <> "paramsq/all")
            case (decodeJson =<< parseJson ps) :: Either JsonDecodeError ParamsJ of
              Right { params: p } -> H.modify_ \st -> st { menu { params = p } }
              Left _ -> pure unit
          H.modify_ _ { notice = Just d.pdInfo }
          pure (if d.pdResult == 1 then Just d.pdList else Nothing)
        Left _ -> H.modify_ _ { notice = Just "Places: no answer" } $> Nothing

    placesOf st = fromMaybe [] st.menu.params.mplaces
    groupsOf st = A.nub (map _.group (placesOf st) <> [ "CD boxes", "Elsewhere" ])

    showAgain :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' Unit
    showAgain aid = H.gets _.version >>= \ver -> showAlbumAt ver aid

    -- aid: any key of the album, or its id. at: the version to show (Back/Forward, a page
    -- drawn again); "" lets the page choose (loadDetail)
    showAlbumAt :: forall output' m'. MonadAff m' => String -> String -> H.HalogenM State Action () output' m' Unit
    showAlbumAt at aid = do
      H.modify_ _ { album = Nothing, albumX = Nothing, albumT = Nothing, aboutT = Nothing, aboutOpen = false, aboutLong = false, version = "", loading = true, listName = AlbumList Nothing, nodeMsg = Nothing, addQ = "", addOwn = false, catGone = "", found = Nothing, catSvc = "", catF = Nothing, catBusy = false, catAll = false }
      now <- H.liftAff getNow
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumq/" <> aid)
      let got = case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ of
                  Right { aid: k, album: a } -> Just { version: if at == "" then k else at, album: a }
                  Left _ -> Nothing
          ver = maybe "" _.version got
      H.modify_ _ { album = map _.album got, version = ver, now = now, loading = false, result = Just r }
      when (isJust got) (H.liftEffect (saveView ("album\t" <> ver)))
      -- an album named by its id alone starts by the rule (concepts.md 6), one named by a
      -- version's key on that version
      loadDetail (at == "" && S.take 1 aid == "C") (map _.album got)

    -- the album page's details, once the album itself is there. Tracks are asked for at the
    -- same time (they may take seconds: fetched from Tidal, Discogs or Jellyfin the first
    -- time), and a Discogs release is checked with Discogs last (slice 18).
    -- byRule: the page starts on the playable version of the best quality
    -- (Quality.bestVersion) once the details say what each version is; the tracks wait for
    -- that choice. An album led by a record stays on the record (its Discogs tracklist, as
    -- decided 11-22); ▶ there plays the best version (Render). Else on the version it was
    -- opened as; if that is no version of the album any more (it was taken off, or removed),
    -- on the lead. A Tidal edition other than the lead may be one that is only linked: its
    -- tracks wait until the details say so, and it is then taken in first (ShowVersion).
    loadDetail :: forall output' m'. MonadAff m' => Boolean -> Maybe Album -> H.HalogenM State Action () output' m' Unit
    loadDetail byRule am = case am of
      Nothing -> pure unit
      Just a -> do
        opened <- H.gets _.version
        let choose = byRule && S.take 1 a.albumID /= "D"
            wait = choose || (S.take 1 opened == "T" && opened /= a.albumID)
            tracks = void (H.fork (loadTracks false))
        -- (the page says "Loading tracks…" while they wait)
        if wait then H.modify_ _ { tracksLoading = true } else tracks
        api <- H.gets _.apiUrl
        pl <- H.gets _.player
        r <- H.liftAff $ getUrl (api <> "albumxq/" <> a.albumID <> "?player=" <> pl)
        st <- H.get
        -- still that album's page, and on no version the reader picked meanwhile
        let here = map _.albumID st.album == Just a.albumID
            untouched = here && st.version == opened
        case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumXJ of
          Right x | here && x.xid == a.albumID -> do
            H.modify_ _ { albumX = Just x }
            _ <- H.fork (loadRefs false)
            when untouched
              if choose then case bestVersion x of
                Just b | b.veKey /= opened -> handleAction (ShowVersion b.veKey)
                _ -> tracks
              else case A.find (\v -> v.veKey == opened) x.xvers of
                Nothing -> handleAction (ShowVersion x.xid)
                Just v | wait -> if v.veHeld then tracks else handleAction (ShowVersion opened)
                _ -> pure unit
          _ -> when (wait && untouched) tracks
        when here (refreshFromDiscogs (if S.take 1 opened == "D" then opened else a.albumID))

    -- what the album's Discogs references say (docs/album-layer-plan.md › Discogs
    -- references): asked for once the details name them; refresh: fetched from Discogs again
    loadRefs :: forall output' m'. MonadAff m' => Boolean -> H.HalogenM State Action () output' m' Unit
    loadRefs refresh = do
      st <- H.get
      case st.album, st.albumX of
        Just a, Just x | x.xid == a.albumID ->
          if x.xrefs == [] then H.modify_ _ { refsX = Just (Tuple a.albumID []) } else do
            r <- H.liftAff $ getUrl (st.apiUrl <> "albumrefq/" <> a.albumID <> (if refresh then "?refresh=1" else ""))
            case (decodeJson =<< parseJson r) :: Either JsonDecodeError (Array RefJ) of
              Right rs -> H.modify_ \s -> if map _.albumID s.album == Just a.albumID then s { refsX = Just (Tuple a.albumID rs) } else s
              Left _ -> pure unit
        _, _ -> pure unit

    -- has Discogs changed the release since clutter read it? Then show it as it is now
    refreshFromDiscogs :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' Unit
    refreshFromDiscogs k = when (S.take 1 k == "D") do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumrefresh/" <> k)
      cur <- H.gets _.album
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ, cur of
        Right { aid: _, album: a' }, Just c -> do
          when (a'.albumID == c.albumID) (H.modify_ _ { album = Just a' })
          reloadDetail
        _, _ -> pure unit

    -- tracks, credits and review: from the backend's per-album cache, or fetched by it
    -- (refresh: fetched again)
    loadTracks :: forall output' m'. MonadAff m' => Boolean -> H.HalogenM State Action () output' m' Unit
    loadTracks refresh = do
      key <- H.gets _.version
      when (key /= "") do
        H.modify_ _ { tracksLoading = true }
        api <- H.gets _.apiUrl
        r <- H.liftAff $ getUrl (api <> "albumtq/" <> key <> (if refresh then "?refresh=1" else ""))
        cur <- H.gets _.version
        case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumTJ of
          Right t | cur == key -> do
            -- the review is on the page: is there more of it than the lines shown?
            H.modify_ \s -> s { albumT = Just t, tracksLoading = false, aboutT = if isJust (t.tjTracks >>= _.atReview) then t.tjTracks else s.aboutT }
            -- (one unfolded stays so, over a change of version too)
            unfolded <- H.gets _.aboutOpen
            unless unfolded do
              long <- H.liftEffect (isClamped ".av-about-text")
              H.modify_ _ { aboutLong = long }
            -- the first time the tracks of a record or of files are here, their number is
            -- new to the Versions rows: the details again
            x <- H.gets _.albumX
            let known = maybe true (\v -> isJust v.veTracks) (x >>= \d -> A.find (\v -> v.veKey == key) d.xvers)
            when (not known && isJust t.tjTracks && S.take 1 key /= "T") reloadDetail
          Right _ -> pure unit -- another version or album was opened meanwhile
          Left _ -> when (cur == key) (H.modify_ _ { tracksLoading = false })

    -- each row's id and versions, from the answer's lrows and lversions (row by row)
    withRows :: Array RowRef -> Array (Array VersionRef) -> Array Album -> Array Album
    withRows rs vs = A.mapWithIndex (\i a -> a { albumRow = index rs i, albumVersions = index vs i })

    updateAlbumList :: forall output' m'. MonadAff m' => H.HalogenM State Action () output' m' Unit
    updateAlbumList = do
      H.modify_ _ { loading = true }
      AlbumList mln <- H.gets _.listName
      sn <- H.gets _.menu.sortName
      so <- H.gets _.menu.sso
      ffs <- H.gets _.menu.ffs
      mu <- H.gets _.menu.music
      let ln = fromMaybe "" mln
          written (Tuple t b) = (if b then "1" else "0") <> t
      ls <- fetchAlbumList
      H.modify_ _ { loading = false, albumList = ls, selected = (Set.empty :: Set.Set String), shownMax = pageSize }
      -- remembered for a refresh or restart (not the review, not the album page's list)
      when (ln /= "") $ H.liftEffect $ saveView $ joinWith "\t"
        [ "list", ln, sn, show so, joinWith "\n" (map written ffs), maybe "" written mu ]

    -- the albums of the list on show, as the server has them now
    fetchAlbumList :: forall output' m'. MonadAff m' => H.HalogenM State Action () output' m' (Array Album)
    fetchAlbumList = do
      aln <- H.gets _.listName
      let AlbumList mln = aln
          ln = fromMaybe "" mln
      so <- H.gets _.menu.sso
      sn <- H.gets _.menu.sortName
      ffs <- H.gets _.menu.ffs
      api <- H.gets _.apiUrl
      let affs = map (\(Tuple a b) -> if b then a else "-" <> a) ffs
          query = "sortOrder=" <> show so
              <> "&sortBy=" <> sn
              <> foldMap (\f -> "&focus=%23" <> _encodeURIComponent f) affs
      case listenedYear ln of
        -- the play log: one row per play, with its time
        Just y -> do
          let url = api <> "listenedq/" <> y <> "?" <> query
          H.liftAff $ Console.log url
          r <- H.liftAff $ getUrl url
          let lje = (decodeJson =<< parseJson r) :: Either JsonDecodeError ListenedJ
          pure case lje of
            Right { lalbums: ls', lplayed: ps, lrows: rs, lversions: vs } ->
              withRows rs vs (zipWith (\a p -> (fst a) { albumShelf = snd a, albumPlayedAt = Just p }) ls' ps)
            Left _ -> []
        Nothing -> do
          let url = api <> "albumsq/"
                  <>  _encodeURIComponent ln
                  <> "?"
                  <> query
          H.liftAff $ Console.log url
          r <- H.liftAff $ getUrl url
          let lje = (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumsJ
          pure case lje of
            Right { lalbums: ls', lrows: rs, lversions: vs } -> withRows rs vs (map (\a -> (fst a) { albumShelf = (snd a) } ) ls')
            Left _ -> []

    -- "Listened" -> all years, "Listened 2026" -> 2026
    listenedYear :: String -> Maybe String
    listenedYear ln
      | ln == "Listened" = Just "all"
      | otherwise = case stripPrefix (Pattern "Listened ") ln of
          Just y | length y == 4 -> Just y
          _ -> Nothing

nowLoop :: forall o m. MonadAff m => String -> H.HalogenM State Action () o m Unit
nowLoop since = do
  hidden <- H.liftEffect isHidden
  if hidden then H.liftAff (delay (Milliseconds 1000.0)) *> nowLoop since else do
    st <- H.get
    r <- H.liftAff $ getUrl (st.apiUrl <> "nowplaying?player=" <> st.player <> "&since=" <> since)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError NowJ of
      Right n -> do
        when (n.npSeq /= since || n.npState == "off") $ H.modify_ _ { np = Just n }
        H.liftEffect (setProgress n.npSecs n.npLen (n.npState == "play"))
        -- the player's first answer is still to come
        when (n.npSeq == "") $ H.liftAff (delay (Milliseconds 5000.0))
        nowLoop n.npSeq
      -- the server restarts, or has no such route: the bar goes, asked again later
      Left _ -> do
        H.modify_ _ { np = Nothing }
        H.liftAff (delay (Milliseconds 10000.0))
        nowLoop ""

-- the player the page is about from now on; what it plays is asked for anew
choosePlayer :: forall o m. MonadAff m => String -> H.HalogenM State Action () o m State
choosePlayer pid = do
    st <- H.modify \s -> s { player = pid, nodeMsg = Nothing, dacHolder = Nothing, np = Nothing
                           , nodeName = maybe s.nodeName _.plName (A.find (\p -> p.plId == pid) s.players) }
    H.liftEffect (saveSetting "clutter.player" pid)
    handleAction NowWatch
    pure st

nodeCtl :: forall o m. MonadAff m => String -> String -> H.HalogenM State Action () o m Unit
nodeCtl cmd more = do
    api <- H.gets _.apiUrl
    pl <- H.gets _.player
    r <- H.liftAff $ getUrl (api <> "nodectl/" <> cmd <> "?player=" <> pl <> more)
    let msg = case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String } of
                Right { reqInfo: i } -> i
                Left _ -> r
    H.liftAff $ Console.log msg
    H.modify_ _ { nodeMsg = Just msg }
    dacAgain

-- after ▶ or ⏯ on a player that feeds a DAC: the server may have given it the DAC
dacAgain :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
dacAgain = do
  st <- H.get
  when (isJust (A.find (\p -> p.plId == st.player) st.players >>= _.plDac)) (handleAction (DacAsk false))
