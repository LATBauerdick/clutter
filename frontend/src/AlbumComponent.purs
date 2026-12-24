module AlbumComponent (
  aComponent, streamLinkId, looksLikeId
  ) where

import Prelude
import Data.Newtype (unwrap)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Int (fromString, round)
import Data.Number (fromString) as N
import Data.Tuple (Tuple(..), fst, snd)
import Data.Either (Either(..))
import Data.Map as M
import Data.String (contains, stripPrefix, length, joinWith, toLower, trim)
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

import Types  (Album, NowJ, Player, VersionRef, AlbumJ, AlbumXJ, AlbumTJ, RefJ, CandV, AlbumsJ, ListenedJ, ReviewJ, State, ParamsJ, AlbumList(..), Action(..), SortOrder(..), View(..), pageSize)
import Data.Array (filter, find, head, last, length, mapMaybe, mapWithIndex, null) as A
import Data.String.CodeUnits (takeWhile) as CU
import Data.Foldable (all, elem, traverse_)
import Data.String.CodeUnits (toCharArray)
import Data.Set as Set
import RenderTopMenu (shownAlbums)
import GetStuff (confirmBox, getUrl, postStrings, getNow, _encodeURIComponent, initHistory, takeOpenParam, pushHistory, historyBack, historyForward, onPopState, onNearBottom, setProgress, isHidden, focusSel, isClamped, saveView, loadView, saveSetting, loadSetting, listenSignal)
import Render (render)
import Quality (bestOfKind, bestVersion)

aComponent :: forall query input output m. MonadAff m => State -> H.Component query input output m
aComponent is =
  H.mkComponent
  { initialState: const is
  , render
  , eval: H.mkEval $ H.defaultEval { handleAction = handleAction, initialize = Just LoadNodeName }
  }

-- shaped like an album key: D/T/A and digits (a record, a Tidal or an Apple Music album),
-- C and six lower-case letters or digits (an album), J and 32 hex digits (a file album)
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

-- what an album page starts on (autoFrom)
data Start
  = StartOwn -- the version it was opened as
  | StartBest -- the playable version of the best quality
  | StartKind String String -- the best of a kind: "T"; "J" with a storage location or ""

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
    let doAlter :: Maybe Boolean -> Maybe Boolean
        doAlter mv = if mv == Nothing
                          then Just true
                          else if mv == Just true then Just false
                                                  else Nothing
    let nffs :: Array (Tuple String Boolean)
        nffs = M.toUnfoldable $ M.alter doAlter f mffs
    H.modify_ _ { menu { ffs = nffs }}
    updateAlbumList
  SetSort sn -> do
    osn <- H.gets _.menu.sortName
    H.liftAff $ Console.logShow sn
    H.modify_ _ { menuOpen = Nothing }
    if osn == sn then pure unit else H.modify_ _ { menu { sortName = sn } }
    if osn == sn then pure unit else updateAlbumList

  SetSortOrder so -> do
    oso <- H.gets _.menu.sso
    if oso == so then pure unit else H.modify_ _ { menu { sso = so } }
    if oso == so then pure unit else updateAlbumList
  ToggleSortOrder -> do
    so <- H.gets _.menu.sso
    let so' = case so of
                  Asc -> Desc
                  _ ->  Asc
    H.liftAff $ Console.logShow so'
    H.modify_ _ { menu { sso =  so'  }}
    updateAlbumList

  SetAlbumID albumID -> do
    now <- H.liftAff getNow
    H.liftAff $ Console.logShow now
    H.modify_ _ { albumID = albumID, now = now, result = Nothing }

  MakeRequest event -> do
    H.liftEffect $ Event.preventDefault event
    pushView
    H.modify_ _ { listName = AlbumList Nothing, albumX = Nothing, albumT = Nothing, aboutOpen = false, aboutLong = false, tab = "tracks", version = "", verX = Nothing, verA = Nothing, loading = true }
    albumID <- H.gets _.albumID
    now <- H.liftAff getNow
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumq/" <> albumID)
    H.liftAff $ Console.logShow ((decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ)
    let aje :: Either JsonDecodeError AlbumJ
        aje = (decodeJson =<< parseJson r) -- :: Either JsonDecodeError AlbumJ
    let am = case aje of
                      Right { aid: _, album: a } -> Just a
                      Left _ -> Nothing
    H.modify_ _ { album = am, loading = false, result = Just r, now = now }
    loadDetail StartOwn "" am

  -- going to an album starts on its Tracks tab; a page drawn again after a change to it
  -- (a version added or taken off, a cover chosen) keeps the tab it was on
  ShowAlbum aid -> pushView *> H.modify_ _ { tab = "tracks" } *> showAlbum aid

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
        showAlbum row
        H.modify_ _ { notice = Just i, findQ = "", found = [] }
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
          showAlbum row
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
        showAlbum row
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
        ver <- H.gets _.version -- the version on show stays
        showAlbumAt ver aid
        H.modify_ _ { notice = Just i }
        handleAction LoadCurated
      Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Tag: no answer" }
  RateAlbum aid s -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumrate/" <> aid <> "?stars=" <> show s)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
      Right { rjInfo: i, rjResult: 1 } -> do
        ver <- H.gets _.version -- the version on show stays
        showAlbumAt ver aid
        H.modify_ _ { notice = Just i }
      Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Rate: no answer" }
  ShowCurated t -> do
    pushView
    adjustSort "All"
    H.modify_ _ { listName = AlbumList (Just "All"), loading = true, menu { ln = "All", ffs = [ Tuple t true ] } }
    updateAlbumList
  LoadCurated -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "curated")
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError (Array { ctTag :: String, ctName :: String, ctCount :: Int }) of
      Right cs -> H.modify_ _ { curated = cs }
      Left _ -> H.liftAff $ Console.log ("curated: " <> r)
  SetFindQ s -> H.modify_ _ { findQ = s }
  FindAlbums aid -> do
    api <- H.gets _.apiUrl
    q <- H.gets _.findQ
    let enc = replaceAll (Pattern " ") (Replacement "%20")
          <<< replaceAll (Pattern "+") (Replacement "%2B")
          <<< replaceAll (Pattern "&") (Replacement "%26")
          <<< replaceAll (Pattern "#") (Replacement "%23")
          <<< replaceAll (Pattern "?") (Replacement "%3F")
          <<< replaceAll (Pattern "%") (Replacement "%25")
    r <- H.liftAff $ getUrl (api <> "albumfind/" <> aid <> "?q=" <> enc q)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError (Array CandV) of
      -- only on the page it was asked from
      Right cs -> H.modify_ \st -> if map _.albumID st.album /= Just aid then st
                                   else st { found = cs, notice = if cs == [] then Just ("Nothing found for “" <> q <> "”") else Nothing }
      Left _ -> H.modify_ _ { notice = Just "Find: no answer" }
  ShowVersion v -> do
    H.modify_ _ { version = v, verX = Nothing, verA = Nothing, albumT = Nothing, nodeMsg = Nothing }
    -- another Tidal edition (T…): the backend takes one it does not hold yet in when asked
    -- for the album, so its tracks are asked for after that
    let tidalV = S.take 1 v == "T"
    when (not tidalV) (void (H.fork (loadTracks false)))
    -- a file album, another record or another Tidal edition of the album: its own record
    -- and details, for the facts (and for a file album's ▶)
    when (S.take 1 v == "J" || S.take 1 v == "D" || tidalV) do
      api <- H.gets _.apiUrl
      ra <- H.liftAff $ getUrl (api <> "albumq/" <> v)
      case (decodeJson =<< parseJson ra) :: Either JsonDecodeError AlbumJ of
        Right { aid: _, album: va } -> H.modify_ \st -> if st.version == v then st { verA = Just va } else st
        Left _ -> pure unit
      when tidalV do
        _ <- H.fork (loadTracks false)
        -- it may just have been taken in: the album's details again, for its row
        reloadDetail
      pl <- H.gets _.player
      rx <- H.liftAff $ getUrl (api <> "albumxq/" <> v <> "?player=" <> pl)
      case (decodeJson =<< parseJson rx) :: Either JsonDecodeError AlbumXJ of
        Right x -> H.modify_ \st -> if st.version == v then st { verX = Just x } else st
        Left _ -> pure unit
    -- the Tidal album of a record or of files, chosen: one that clutter does not hold yet
    -- (linked long ago) is taken in now, so that its row has its cover, quality and length
    when (v == "tidal") do
      s0 <- H.get
      case s0.album >>= _.albumTidal of
        Just tid | tid /= "" && maybe true (\x -> A.null (A.filter (\i -> i.viKey == "T" <> tid) (fromMaybe [] x.xvinfo))) s0.albumX -> do
          _ <- H.liftAff $ getUrl (s0.apiUrl <> "albumq/T" <> tid)
          reloadDetail
        _ -> pure unit

  TogglePop p -> H.modify_ \st -> st { menuOpen = if st.menuOpen == Just p then Nothing else Just p }
  ClosePops -> H.modify_ _ { menuOpen = Nothing, sideOpen = false }
  ListenedClick year -> do
    st <- H.get
    let onListened = case st.listName of
          AlbumList (Just n) -> S.take 8 n == "Listened"
          _ -> false
    if onListened
      then H.modify_ _ { listenedOpen = not st.listenedOpen }
      else do
        H.modify_ _ { listenedOpen = true }
        handleAction (ShowList (AlbumList (Just year)))
  ToggleSide -> H.modify_ \st -> st { sideOpen = not st.sideOpen, menuOpen = Nothing }
  SetSearch s -> H.modify_ _ { search = s }
  ToggleSearch -> do
    H.modify_ \st -> if st.searchOpen then st { searchOpen = false, search = "", notice = Nothing } else st { searchOpen = true }
    H.liftEffect (focusSel ".top-search")
  SearchKey k -> when (k == "Escape") $ H.modify_ _ { searchOpen = false, search = "", notice = Nothing }
  -- Enter: a text shaped like an id opens that album (asked first, so a title that only
  -- looks like a C id, "Cabaret", stays a search); on a list anything else just filters it
  SearchSubmit ev -> do
    H.liftEffect $ Event.preventDefault ev
    q <- resolveLink <<< trim =<< H.gets _.search
    onList <- H.gets \st -> case st.listName of
      AlbumList Nothing -> false
      _ -> true
    if not (looksLikeId q)
      then unless onList $ H.modify_ _ { notice = Just "On an album page the box takes an id (D…, T…, C…, J…, A…, Q…) or a Tidal, Apple Music or Qobuz link" }
      else do
        api <- H.gets _.apiUrl
        r <- H.liftAff $ getUrl (api <> "albumq/" <> q)
        case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ of
          -- (an answer without an album does not decode)
          Right _ -> do
            H.modify_ _ { albumID = q, search = "", searchOpen = false, notice = Nothing }
            handleAction (MakeRequest ev)
          -- not found: say so, unless the text also filters the list on show ("Cabaret")
          _ -> do
            st <- H.get
            unless (onList && not (A.null (shownAlbums st))) $ H.modify_ _ { notice = Just ("No album with the id " <> q) }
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
          VList alist ln ffs sn so -> do
            -- the entry brings its own sort; going back into a list with its own order (play
            -- log, shelf), keep the lists' sort
            H.modify_ _ { sortKept = if inOrder st ln && not (inOrder st st.menu.ln)
                                       then Just (Tuple st.menu.sortName st.menu.sso)
                                       else if inOrder st ln then st.sortKept else Nothing }
            H.modify_ _ { listName = alist, loading = true, menu { ln = ln, ffs = ffs, sortName = sn, sso = so } }
            updateAlbumList

  ShowListSort alist sn so -> do
    pushView
    H.modify_ _ { sortKept = Nothing }
    H.modify_ _ { listName = alist, loading = true, menu { ln = fromMaybe "Nothing" <<< unwrap $ alist, sso = so, sortName = sn } }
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
        H.modify_ _ { searchOpen = false, tab = "tracks" }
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
      when (onInbox now && same now && not (A.null ls) && map _.albumID ls /= map _.albumID now.albumList) $
        H.modify_ _ { albumList = ls }
  ShowList alist -> do
    pushView
    adjustSort (fromMaybe "Nothing" <<< unwrap $ alist)
    H.modify_ _ { listName = alist, loading = true, menu { ln = fromMaybe "Nothing" <<< unwrap $ alist } }
    updateAlbumList
  ShowSaved ffs -> do
    pushView
    adjustSort "All"
    H.modify_ _ { listName = AlbumList (Just "All"), loading = true, menu { ln = "All", ffs = ffs } }
    updateAlbumList
  ShowFocus tag -> do
    pushView
    -- from the album view: all albums with this tag (a genre chip, a tag)
    let alist = AlbumList (Just "All")
    adjustSort "All"
    H.modify_ _ { listName = alist, loading = true, menu { ln = "All", ffs = [ Tuple tag true ] } }
    updateAlbumList
  AlbumPlayed aid -> do
    t <- titleOf aid
    -- the play is of the version on show (LATB 12-24); on a record's page that is the record
    -- unless another version was picked
    st0 <- H.get
    let ver = st0.version
        key = case ver of
          "" -> aid
          "tidal" -> maybe aid ("T" <> _) (st0.album >>= _.albumTidal)
          v -> v
        what = case S.take 1 key of
          "D" -> "the record"
          "T" -> "the Tidal version"
          "J" -> "the files"
          _ -> "this version"
    ok <- H.liftAff (confirmBox ("Log a play of " <> t <> " now: " <> what <> "?\n\nIt goes into the play log, an Obsidian note and a Day One entry."))
    when ok do
      H.modify_ _ { notice = Just "Logging the play…" }
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albump/" <> key)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ of
        Right _ -> do
          -- the page again with the play in its dates, on the same version and tab
          cur <- H.gets (map _.albumID <<< _.album)
          when (cur == Just aid) (showAlbumAt ver aid)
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
  SetPlayFiles b -> H.modify_ _ { playFiles = b, nodeMsg = Nothing }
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
    case S.split (Pattern "\t") saved of
      [ "album", aid ] | aid /= "" -> showAlbum aid
      [ "list", ln, sn, so, fs ] | ln /= "" -> do
        let ffs = A.mapMaybe (\f -> case S.take 1 f of
                                "1" -> Just (Tuple (S.drop 1 f) true)
                                "0" -> Just (Tuple (S.drop 1 f) false)
                                _ -> Nothing) (S.split (Pattern "\n") fs)
        H.modify_ _ { listName = AlbumList (Just ln), loading = true, menu { ln = ln, ffs = ffs, sortName = sn, sso = if so == "Desc" then Desc else Asc } }
        updateAlbumList
      _ -> pure unit
    -- the players, in the background (a player that is off answers late): the one chosen
    -- in this browser last time if it is still there, else the first -- the Node, where it
    -- answers. An older backend has no /api/players; then it is the Node, as before.
    _ <- H.fork do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "players")
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError (Array Player) of
        Right ps | not (A.null ps) -> do
          savedPl <- H.liftEffect (loadSetting "clutter.player")
          let chosen = case A.find (\p -> p.plId == savedPl) ps of
                Just p -> Just p
                Nothing -> A.head ps
          H.modify_ _ { players = ps, player = maybe "" _.plId chosen, nodeName = maybe "Node" _.plName chosen }
          handleAction NowWatch
          handleAction (DacAsk false)
          -- an album opened meanwhile was asked about for the Node: again, for this player
          st <- H.get
          when (st.player /= "node" && isJust st.album) (handleAction (SetPlayer st.player))
        _ -> do
          rn <- H.liftAff $ getUrl (api <> "nodeinfo")
          case (decodeJson =<< parseJson rn) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
            Right { reqInfo: n, reqResult: 1 } -> H.modify_ _ { nodeName = n }
            _ -> H.liftAff $ Console.log ("nodeinfo: " <> rn) -- keep "Node"
          handleAction NowWatch
    handleAction LoadCurated
  SetPlayer pid -> do
    st <- H.modify \s -> s { player = pid, nodeMsg = Nothing
                           , nodeName = maybe s.nodeName _.plName (A.find (\p -> p.plId == pid) s.players) }
    H.liftEffect (saveSetting "clutter.player" pid)
    H.modify_ _ { dacHolder = Nothing, np = Nothing }
    handleAction NowWatch
    handleAction (DacAsk false)
    -- which files ▶ can play depends on the player: the page's details again
    api <- H.gets _.apiUrl
    case st.album of
      Just a -> do
        rx <- H.liftAff $ getUrl (api <> "albumxq/" <> a.albumID <> "?player=" <> pid)
        case (decodeJson =<< parseJson rx) :: Either JsonDecodeError AlbumXJ of
          Right x -> H.modify_ \s -> if map _.albumID s.album == Just a.albumID then s { albumX = Just x } else s
          Left _ -> pure unit
        when (S.take 1 st.version == "J") do
          rv <- H.liftAff $ getUrl (api <> "albumxq/" <> st.version <> "?player=" <> pid)
          case (decodeJson =<< parseJson rv) :: Either JsonDecodeError AlbumXJ of
            Right x -> H.modify_ \s -> if s.version == st.version then s { verX = Just x } else s
            Left _ -> pure unit
      Nothing -> pure unit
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
  NowAlbum k -> H.modify_ _ { npOpen = false } *> handleAction (ShowAlbum k)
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
    H.modify_ _ { album = Nothing, albumX = Nothing, albumT = Nothing, aboutOpen = false, aboutLong = false, tab = "tracks", version = "", verX = Nothing, verA = Nothing, loading = true, listName = AlbumList Nothing }
    now <- H.liftAff getNow
    H.liftAff $ Console.logShow now
    api <- H.gets _.apiUrl
    H.modify_ _ { notice = Just "Updating from Discogs: about a minute…" }
    -- the backend fetches the collection, folders, lists and wants anew and takes them in;
    -- its answer says what came in, or why it failed (the old snapshot stays)
    r <- H.liftAff $ getUrl (api <> "req?event=update")
    let msg = case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String } of
                Right { reqInfo: i } -> i
                Left _ -> "Update from Discogs: no answer"
    -- the menu's lists, folders and locations anew (a new list or shelf position)
    ps <- H.liftAff $ getUrl (api <> "paramsq/all")
    case (decodeJson =<< parseJson ps) :: Either JsonDecodeError ParamsJ of
      Right { params: p } -> H.modify_ \st -> st { menu { params = p { muhq = st.menu.params.muhq } } }
      Left _ -> pure unit
    let alist = AlbumList (Just "Discogs")
    adjustSort "Discogs"
    H.modify_ _ { notice = Just msg, listName = alist, loading = true, menu { ln = fromMaybe "Nothing" <<< unwrap $ alist } }
    updateAlbumList

  SetStreamRef s -> H.modify_ _ { streamRef = s }
  -- a Discogs release or master describes the album (not owned): the backend appends a ref
  -- line to the collection log and answers with the album's row
  AddRef aid ref -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumref/" <> aid <> "?ref=" <> _encodeURIComponent ref)
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { rjInfo :: String, rjResult :: Int, rjRow :: String } of
      Right { rjInfo: i, rjResult: 1, rjRow: row } -> do
        showAlbum row
        H.modify_ _ { notice = Just i, streamRef = "" }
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
          showAlbum row
          H.modify_ _ { notice = Just i }
        Right { rjInfo: i } -> H.modify_ _ { notice = Just i }
        Left _ -> H.modify_ _ { notice = Just "Discogs: no answer" }
  RefreshRefs -> loadRefs true
  -- give the release the Tidal / Apple Music album named in the box (T<id>, A<id> or a
  -- share link; the backend parses it and appends the link to the collection log); a
  -- Discogs address there is a reference (AddRef)
  LinkStream aid -> do
   ref0 <- H.gets _.streamRef
   let low = toLower (trim ref0)
       -- D<id> (r<id>) a release, m<id> a master; "release/…", "master/…"; a discogs.com
       -- address; the code Discogs shows on a page, "[r123]" / "[m456]", also as "D[r123]"
       bare = replaceAll (Pattern "[") (Replacement "") (replaceAll (Pattern "]") (Replacement "") (replaceAll (Pattern " ") (Replacement "") low))
       code = if S.take 2 bare == "dr" || S.take 2 bare == "dm" then S.drop 1 bare else bare
       short = (S.take 1 code == "d" || S.take 1 code == "r" || S.take 1 code == "m") && isJust (fromString (S.drop 1 code))
   if contains (Pattern "discogs") low || S.take 8 low == "release/" || S.take 7 low == "master/" || short
     then handleAction (AddRef aid (if short then code else ref0)) else do
    api <- H.gets _.apiUrl
    ref <- H.gets _.streamRef
    let enc = replaceAll (Pattern " ") (Replacement "%20")
          <<< replaceAll (Pattern "+") (Replacement "%2B")
          <<< replaceAll (Pattern "=") (Replacement "%3D")
          <<< replaceAll (Pattern "&") (Replacement "%26")
          <<< replaceAll (Pattern "#") (Replacement "%23")
          <<< replaceAll (Pattern "?") (Replacement "%3F")
          <<< replaceAll (Pattern "%") (Replacement "%25")
    r <- H.liftAff $ getUrl (api <> "albumstream/" <> aid <> "?ref=" <> enc ref <> "&op=link")
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
      Right { reqInfo: i, reqResult: 1 } -> do
        showAlbum aid
        H.modify_ _ { notice = Just i, streamRef = "" }
      Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Link: no answer" }
  -- from a Tidal / Apple album's page: it is the stream of that release; then show the release
  LinkStreamTo aid s -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumstream/" <> aid <> "?ref=" <> s <> "&op=link")
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
      Right { reqInfo: i, reqResult: 1 } -> do
        pushView
        showAlbum aid
        H.modify_ _ { notice = Just i }
      Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Link: no answer" }
  UnlinkStream aid s -> do
    t <- titleOf aid
    ok <- H.liftAff (confirmBox ("Take " <> streamName s <> " off " <> t <> "?\n\nThe link is taken out of clutter's collection log."))
    when ok do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumstream/" <> aid <> "?ref=" <> s <> "&op=unlink")
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
        Right { reqInfo: i, reqResult: 1 } -> do
          showAlbum aid
          H.modify_ _ { notice = Just i }
        Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
        Left _ -> H.modify_ _ { notice = Just "Unlink: no answer" }
  -- the file album is a version of that album: link them (appended to the collection
  -- log), then show the album, which now stands for the files
  LinkFile aid version -> do
    api <- H.gets _.apiUrl
    r <- H.liftAff $ getUrl (api <> "albumlink/" <> aid <> "?version=" <> version <> "&op=link")
    case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
      Right { reqInfo: i, reqResult: 1 } -> do
        pushView
        showAlbum aid
        H.modify_ _ { notice = Just i }
      Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Link: no answer" }
  -- a wrong match: take the file album off this album (appended to the collection log)
  UnlinkFile aid version -> do
    t <- titleOf aid
    ok <- H.liftAff (confirmBox ("Take these files off " <> t <> "?\n\nThey are no longer a version of this album; to put them back, link them again from the file album's page."))
    when ok do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumlink/" <> aid <> "?version=" <> version <> "&op=unlink")
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
        Right { reqInfo: i, reqResult: 1 } -> do
          showAlbum aid
          H.modify_ _ { notice = Just i }
        Right { reqInfo: i } -> H.modify_ _ { notice = Just i }
        Left _ -> H.modify_ _ { notice = Just "Unlink: no answer" }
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
        ver <- H.gets _.version -- the version on show stays: the heart by the stars is its own
        when (cur == Just aid) (showAlbumAt ver aid)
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
        ver <- H.gets _.version -- the version on show stays: the heart by the stars is its own
        when (cur == Just aid) (showAlbumAt ver aid)
        H.modify_ _ { notice = Just i }
      Left _ -> H.modify_ _ { notice = Just "Tidal favourites: no answer" }
  -- × › "Remove this edition" on a Tidal row: the edition leaves clutter (the store's
  -- "dropped"); the log still has it as this album's version, so its plays stay with the
  -- album. Then the album's page again (its row, if the edition removed was the page's own).
  RemoveEdition aid k -> do
    H.modify_ _ { menuOpen = Nothing }
    t <- titleOf aid
    ok <- H.liftAff (confirmBox ("Remove this Tidal edition (" <> k <> ") of " <> t <> " from clutter?\n\nIts plays stay with the album. Favouriting it again on Tidal brings it back."))
    when ok do
      api <- H.gets _.apiUrl
      name <- H.gets (\st -> st.albumX >>= _.xname)
      r <- H.liftAff $ getUrl (api <> "albumdrop/" <> k)
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError { reqInfo :: String, reqResult :: Int } of
        Right { reqInfo: _, reqResult: 1 } -> do
          showAlbum (if aid == k then fromMaybe aid name else aid)
          H.modify_ _ { notice = Just "Edition removed; its plays stay with the album" }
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
      Right { reqInfo: i, reqResult: 1 } -> do
        let alist = AlbumList (Just "Tidal")
        H.modify_ _ { notice = Just i, album = Nothing, albumX = Nothing, albumT = Nothing
                    , listName = alist, menu { ln = "Tidal", ffs = [], sortName = "Added", sso = Asc }, sortKept = Nothing }
        updateAlbumList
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
          showAlbum row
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
      Right { params: p } -> H.modify_ \st -> st { menu { params = p { muhq = st.menu.params.muhq } } }
      Left _ -> pure unit
    let alist = AlbumList (Just "Tidal")
    H.modify_ _ { notice = Just msg, listName = alist, menu { ln = "Tidal", ffs = [], sortName = "Added", sso = Asc }, sortKept = Nothing }
    updateAlbumList

  where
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
        Right { params: p } -> H.modify_ \st -> st { menu { params = p { muhq = st.menu.params.muhq } } }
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
    inOrder st n = isListened n || n == "CDR" || n == "New Arrivals" || elem n st.menu.params.mlocNames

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
      l, _ -> Just (VList l st.menu.ln st.menu.ffs st.menu.sortName st.menu.sso)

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

    -- the album's title for a question, quoted, if it is the one on show
    titleOf :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' String
    titleOf aid = do
      cur <- H.gets _.album
      pure $ case cur of
        Just c | c.albumID == aid -> "“" <> c.albumTitle <> "”"
        _ -> "this album"
    streamName s = (case S.take 1 s of
                      "T" -> "the Tidal album "
                      "A" -> "the Apple Music album "
                      "Q" -> "the Qobuz album "
                      _ -> "") <> S.drop 1 s

    versionName v = case S.take 1 v of
      "D" -> "the record"
      "T" -> "the Tidal album"
      "A" -> "the Apple Music album"
      "Q" -> "the Qobuz album"
      "J" -> "the file album"
      _ -> "this version"

    -- what the page starts on, by the list it was opened from (Slice 9; LATB 12-24):
    -- the version of the best quality from an album list; from a list of one kind of version
    -- (the server's file albums, Tidal's) the best one of that kind; else the page's own
    autoFrom :: AlbumList -> Start
    autoFrom = case _ of
      AlbumList (Just n)
        | n == "Tidal" -> StartKind "T" ""
        | n == "Server" -> StartKind "J" ""
        | S.take 7 n == "Server " -> StartKind "J" (S.drop 7 n)
        | n == "Apple Music" -> StartOwn -- clutter has no tracks of an Apple Music album yet
        | otherwise -> StartBest
      _ -> StartOwn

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

    -- at: the version to show (Back/Forward: the one that was on show; "" the album's own);
    -- showAlbum ("" and from a list) lets the page choose
    showAlbumAt :: forall output' m'. MonadAff m' => String -> String -> H.HalogenM State Action () output' m' Unit
    showAlbumAt at aid = do
      from <- H.gets _.listName
      H.modify_ _ { album = Nothing, albumX = Nothing, albumT = Nothing, aboutOpen = false, aboutLong = false, version = "", verX = Nothing, verA = Nothing, loading = true, listName = AlbumList Nothing, nodeMsg = Nothing, findQ = "", found = [], streamRef = "" }
      now <- H.liftAff getNow
      H.liftAff $ Console.logShow now
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumq/" <> aid)
      H.liftAff $ Console.logShow ((decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ)
      let aje = (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ
      let am = case aje of
                        Right { aid: _, album: a } -> Just a
                        Left _ -> Nothing
      H.modify_ _ { album = am, now = now, loading = false, result = Just r }
      when (isJust am) (H.liftEffect (saveView ("album\t" <> aid)))
      loadDetail (autoFrom from) at am

    -- the album page's details, once the album itself is there; an older backend
    -- without /api/albumxq just leaves them out. Tracks are asked for at the same time
    -- (they may take seconds: fetched from Tidal, Discogs or Jellyfin the first time), and
    -- a Discogs release is checked with Discogs last (slice 18).
    -- start (Slice 9, autoFrom): opened from an album list, the page starts on the playable version of
    -- the best quality (Quality.bestVersion) once the details say what each version is; the
    -- tracks wait for that choice. A record's page stays on the record (its Discogs
    -- tracklist, as decided 11-22); ▶ there plays the best version (Render). Opened from a
    -- list of one kind of version, it starts on that kind, a record's page too.
    -- at (Back/Forward): the version that was on show; it is shown again, not chosen anew
    loadDetail :: forall output' m'. MonadAff m' => Start -> String -> Maybe Album -> H.HalogenM State Action () output' m' Unit
    loadDetail start at am = case am of
      Nothing -> pure unit
      Just a -> do
        let restore = at /= "" && at /= a.albumID
            choose = not restore && case start of
              StartOwn -> false
              StartBest -> S.take 1 a.albumID /= "D"
              StartKind _ _ -> true
            -- the version back on show, while the page still shows this album
            showAt = do
              st <- H.get
              when (st.version == "" && map _.albumID st.album == Just a.albumID) (handleAction (ShowVersion at))
        when (not choose && not restore) (void (H.fork (loadTracks false)))
        api <- H.gets _.apiUrl
        pl <- H.gets _.player
        r <- H.liftAff $ getUrl (api <> "albumxq/" <> a.albumID <> "?player=" <> pl)
        cur <- H.gets _.album
        case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumXJ, cur of
          Right x, Just c | x.xid == c.albumID -> do
            H.modify_ _ { albumX = Just x }
            _ <- H.fork (loadRefs false)
            -- not over a version the reader picked meanwhile, nor on another album's page
            st <- H.get
            when (choose && st.version == "" && map _.albumID st.album == Just c.albumID) do
              let best = case start of
                    StartKind k storage -> bestOfKind k storage c x
                    _ -> bestVersion c x
              if best == "" then void (H.fork (loadTracks false)) else handleAction (ShowVersion best)
            when restore showAt
          _, _ -> if restore then showAt else when choose (void (H.fork (loadTracks false)))
        when (S.take 1 a.albumID == "D") (refreshFromDiscogs a.albumID)

    -- what the album's Discogs references say (docs/album-layer-plan.md › Discogs
    -- references): asked for once the details name them; refresh: fetched from Discogs again
    loadRefs :: forall output' m'. MonadAff m' => Boolean -> H.HalogenM State Action () output' m' Unit
    loadRefs refresh = do
      st <- H.get
      case st.album, st.albumX of
        Just a, Just x | x.xid == a.albumID ->
          if fromMaybe [] x.xrefs == [] then H.modify_ _ { refsX = Just (Tuple a.albumID []) } else do
            r <- H.liftAff $ getUrl (st.apiUrl <> "albumrefq/" <> a.albumID <> (if refresh then "?refresh=1" else ""))
            case (decodeJson =<< parseJson r) :: Either JsonDecodeError (Array RefJ) of
              Right rs -> H.modify_ \s -> if map _.albumID s.album == Just a.albumID then s { refsX = Just (Tuple a.albumID rs) } else s
              Left _ -> pure unit
        _, _ -> pure unit

    -- has Discogs changed the release since clutter read it? Then show it as it is now
    refreshFromDiscogs :: forall output' m'. MonadAff m' => String -> H.HalogenM State Action () output' m' Unit
    refreshFromDiscogs aid = do
      api <- H.gets _.apiUrl
      r <- H.liftAff $ getUrl (api <> "albumrefresh/" <> aid)
      cur <- H.gets _.album
      case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumJ, cur of
        Right { aid: _, album: a' }, Just c | a'.albumID == c.albumID -> H.modify_ _ { album = Just a' }
        _, _ -> pure unit

    -- tracks, credits and review: from the backend's per-album cache, or fetched by it
    -- (refresh: fetched again)
    loadTracks :: forall output' m'. MonadAff m' => Boolean -> H.HalogenM State Action () output' m' Unit
    loadTracks refresh = do
      am <- H.gets _.album
      case am of
        Nothing -> pure unit
        Just a -> do
          H.modify_ _ { tracksLoading = true }
          api <- H.gets _.apiUrl
          v <- H.gets _.version
          -- a file-album version, or another record of the album, has its own tracks; the
          -- Tidal version of a release is asked for through the release
          let fileV = S.take 1 v == "J" || S.take 1 v == "D" || S.take 1 v == "T"
              key = if fileV then v else a.albumID
              qs = (if refresh then [ "refresh=1" ] else []) <> (if v /= "" && not fileV then [ "source=" <> v ] else [])
          r <- H.liftAff $ getUrl (api <> "albumtq/" <> key <> (if qs == [] then "" else "?" <> joinWith "&" qs))
          cur <- H.gets _.album
          v' <- H.gets _.version
          case (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumTJ, cur of
            Right t, Just c | t.tjId == key && v' == v && (fileV || t.tjId == c.albumID) -> do
              -- the review is on the page, folded: is there more of it than the lines shown?
              H.modify_ _ { albumT = Just t, tracksLoading = false, aboutOpen = false }
              long <- H.liftEffect (isClamped ".av-about-text")
              H.modify_ _ { aboutLong = long }
              -- the first time the tracks of a record or of files are here, their number is
              -- new to the Versions rows: the details again
              x <- H.gets _.albumX
              let known = case x of
                    Just d | d.xid == key -> isJust d.xfacts.afTracks
                    Just d -> maybe true (\i -> isJust i.viTracks) (A.find (\i -> i.viKey == key) (fromMaybe [] d.xvinfo))
                    Nothing -> true
              when (not known && (S.take 1 key == "J" || S.take 1 key == "D")) reloadDetail
            Right _, _ -> pure unit -- another album was opened meanwhile
            Left _, _ -> H.modify_ _ { tracksLoading = false }

    -- each row's versions, from the answer's lversions (row by row)
    withVersions :: Maybe (Array (Array VersionRef)) -> Array Album -> Array Album
    withVersions mvs = A.mapWithIndex (\i a -> a { albumVersions = mvs >>= \vs -> index vs i })

    updateAlbumList :: forall output' m'. MonadAff m' => H.HalogenM State Action () output' m' Unit
    updateAlbumList = do
      H.modify_ _ { loading = true }
      AlbumList mln <- H.gets _.listName
      sn <- H.gets _.menu.sortName
      so <- H.gets _.menu.sso
      ffs <- H.gets _.menu.ffs
      let ln = fromMaybe "" mln
      ls <- fetchAlbumList
      H.modify_ _ { loading = false, albumList = ls, selected = (Set.empty :: Set.Set String), shownMax = pageSize }
      -- remembered for a refresh or restart (not the review, not the album page's list)
      when (ln /= "") $ H.liftEffect $ saveView $ joinWith "\t"
        [ "list", ln, sn, show so, joinWith "\n" (map (\(Tuple t b) -> (if b then "1" else "0") <> t) ffs) ]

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
            Right { lalbums: ls', lplayed: ps, lversions: vs } ->
              withVersions vs (zipWith (\a p -> (fst a) { albumShelf = snd a, albumPlayedAt = Just p }) ls' ps)
            Left _ -> []
        Nothing -> do
          let url = api <> "albumsq/"
                  <>  _encodeURIComponent ln
                  <> (if contains ( Pattern "?" ) ln  then "&" else "?")
                  <> query
          H.liftAff $ Console.log url
          r <- H.liftAff $ getUrl url
          let lje = (decodeJson =<< parseJson r) :: Either JsonDecodeError AlbumsJ
          pure case lje of
            Right { lalbums: ls', lversions: vs } -> withVersions vs (map (\a -> (fst a) { albumShelf = (snd a) } ) ls')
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
