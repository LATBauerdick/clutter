{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- The self-refreshing cache (agreed 2026-11-28; ~/Notes/Claude/2026-11-28-clutter-
-- deployment-architecture.md › Self-refreshing cache). The cache is a cache, not a
-- database: the server starts from the snapshots in cache/ and the stores, never waits for
-- the network, and refreshes each source itself in the background -- when its snapshot is
-- older than the source's interval (checked at start and every 15 minutes), and on demand
-- from the ⋯ menu. A refresh runs the source's script, which replaces the snapshot whole
-- or not at all, and then takes it in through the rebuild, as "Update from Tidal" did.
--
-- Here only the bookkeeping: which source is due, one refresh at a time and never two of
-- the same source, a stamp per source on success, a pause after a failure. What a
-- refresh does is App's (it holds the reloads); it comes in as a function.
module Refresh (
  Source (..),
  sourceName,
  withStoreLock,
  refreshGuarded,
  refreshAfter,
  refreshLoop,
  laterLoop,
  missingSnapshots,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (withMVar)
import Control.Exception (catch, finally)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Jellyfin (storePath)
import Relude
import System.Directory (doesFileExist, getModificationTime)
import System.IO (hPutStrLn)
import System.IO.Unsafe (unsafePerformIO)

data Source = Discogs | Tidal | Jellyfin
  deriving (Eq, Ord, Show, Enum, Bounded)

sourceName :: Source -> Text
sourceName = \case
  Discogs -> "Discogs"
  Tidal -> "Tidal"
  Jellyfin -> "the server"

-- how old a source's snapshot may get. Discogs changes slowly (the collection, folders and
-- shelf lists: once a day); Tidal favourites more often; Jellyfin's quick update asks
-- only for new albums, once a day (the full update stays a menu item: minutes)
interval :: Source -> NominalDiffTime
interval = \case
  Discogs -> 24 * hour
  Tidal -> 6 * hour
  Jellyfin -> 24 * hour

hour :: NominalDiffTime
hour = 3600

-- after a failed refresh the source waits this long before the timer tries again (the menu
-- can always ask at once)
failurePause :: NominalDiffTime
failurePause = hour

-- the stamp a successful refresh leaves; before the first one, the snapshot's own age
stampFile :: Source -> FilePath
stampFile s = "cache/.refreshed-" <> toString (show s :: Text)

snapshotFile :: Source -> IO FilePath
snapshotFile = \case
  Discogs -> pure "cache/draw1.json"
  Tidal -> pure "cache/traw.json"
  Jellyfin -> storePath

-- One store-writing script at a time (the Jellyfin and Tidal stores each have one writer, the
-- scripts; a full update and "Update this album" must not write the same store at once).
{-# NOINLINE storeLock #-}
storeLock :: MVar ()
storeLock = unsafePerformIO (newMVar ())

withStoreLock :: IO a -> IO a
withStoreLock = withMVar storeLock . const

-- One refresh at a time, script and reload together: two reloads at once would each write
-- the albums they read before the other's change.
{-# NOINLINE refreshLock #-}
refreshLock :: MVar ()
refreshLock = unsafePerformIO (newMVar ())

-- the sources being refreshed or waiting for their turn
{-# NOINLINE busyR #-}
busyR :: IORef (Set Source)
busyR = unsafePerformIO (newIORef Set.empty)

-- the last failure of each source
{-# NOINLINE failedR #-}
failedR :: IORef (Map Source UTCTime)
failedR = unsafePerformIO (newIORef M.empty)

-- Refresh one source with the given runner (Right: what to tell, Left: why it failed), unless
-- it is being refreshed already: then Left at once. Waits for any other refresh to end.
-- Nothing it does may throw: the timer's loop would die with it, silently.
refreshGuarded :: (Source -> IO (Either Text Text)) -> Source -> IO (Either Text Text)
refreshGuarded run s = do
  free <- atomicModifyIORef' busyR (\b -> if Set.member s b then (b, False) else (Set.insert s b, True))
  if not free
    then pure (Left ("Already updating from " <> sourceName s))
    else (`finally` atomicModifyIORef' busyR (\b -> (Set.delete s b, ()))) . withMVar refreshLock . const $ do
      t0 <- getCurrentTime
      r0 <- run s `catch` \(e :: SomeException) -> pure (Left (show e))
      t1 <- getCurrentTime
      -- the stamp: a refresh whose stamp cannot be written counts as failed (it would be
      -- due again at once, and the reason belongs in the log)
      r <- case r0 of
        Right msg ->
          (writeFile (stampFile s) (show t1 <> "\n") >> pure (Right msg))
            `catch` \(e :: SomeException) -> pure (Left ("the stamp " <> toText (stampFile s) <> " could not be written: " <> show e))
        Left e -> pure (Left e)
      let took = show (round (realToFrac (diffUTCTime t1 t0) :: Double) :: Int) <> " s"
      case r of
        Right msg -> do
          atomicModifyIORef' failedR (\m -> (M.delete s m, ()))
          logLine ("refresh " <> sourceName s <> ": " <> msg <> " (" <> took <> ")")
        Left e -> do
          atomicModifyIORef' failedR (\m -> (M.insert s t1 m, ()))
          logLine ("refresh " <> sourceName s <> " FAILED: " <> e <> " (" <> took <> ")")
      pure r

-- The same, but when the source is being refreshed already, wait for that to end and then
-- refresh it again: for a caller whose change the running refresh may have missed ("+ Tidal"
-- adds a favourite; a refresh that fetched the favourites before it would not have it).
refreshAfter :: (Source -> IO (Either Text Text)) -> Source -> IO (Either Text Text)
refreshAfter run s = do
  busy <- Set.member s <$> readIORef busyR
  when busy $ waitWhile (Set.member s <$> readIORef busyR)
  refreshGuarded run s >>= \case
    -- another caller got in between: once more
    Left e | "Already updating" `isPrefixOf` toString e -> refreshAfter run s
    r -> pure r
 where
  waitWhile c = c >>= \b -> when b (threadDelay 1000000 >> waitWhile c)

-- how old the source's data is: its stamp, else its snapshot; Nothing if neither exists
age :: UTCTime -> Source -> IO (Maybe NominalDiffTime)
age now s = do
  snap <- snapshotFile s
  let mtime f = doesFileExist f >>= \e -> if e then Just <$> getModificationTime f else pure Nothing
  t <- (<|>) <$> mtime (stampFile s) <*> mtime snap
  pure (diffUTCTime now <$> t)

-- due: older than its interval (or no data at all), not being refreshed, and not failed
-- within the pause
isDue :: UTCTime -> Source -> IO Bool
isDue now s = do
  busy <- Set.member s <$> readIORef busyR
  lastFail <- M.lookup s <$> readIORef failedR
  a <- age now s
  let old = maybe True (>= interval s) a
      resting = maybe False (\t -> diffUTCTime now t < failurePause) lastFail
  pure (old && not busy && not resting)

-- The timer: wait a minute after start (the page serves from the cache meanwhile), then
-- every 15 minutes refresh each source that is due, one after the other. Never returns.
refreshLoop :: (Source -> IO (Either Text Text)) -> IO ()
refreshLoop run = do
  logLine "refresh: Discogs every 24 h, Tidal every 6 h, the server every 24 h (checked every 15 min)"
  threadDelay (60 * usec)
  forever $ do
    forM_ [minBound .. maxBound] $ \s -> do
      now <- getCurrentTime
      due <- isDue now s
      when due . void $ refreshGuarded run s
    threadDelay (15 * 60 * usec)
 where
  usec = 1000000 -- a second

-- Tidal's "Save for later" is the Inbox's way in from the Tidal app (2026-12-23), so it is
-- looked at every two minutes while somebody uses clutter (inUse), else every half hour, and
-- at once when somebody comes back (LATB 2026-12-25: go easy on Tidal; it was every two
-- minutes day and night, 720 a day): one small question to Tidal, and the Tidal refresh only when
-- the list is not the store's. The check says True (changed), False, or Left (not readable:
-- mostly the token, which lives 4 hours; the refresh renews it). Not readable again right
-- after a refresh, or a failed refresh: an hour's rest. Never returns.
laterLoop :: IO Bool -> IO (Either Text Bool) -> (Source -> IO (Either Text Text)) -> IO ()
laterLoop inUse check run = threadDelay (90 * usec) >> go False
 where
  usec = 1000000 -- a second
  -- (asked of the pages only, every ten seconds; Tidal hears nothing of it)
  pause = threadDelay (120 * usec) >> idle (168 :: Int)
  idle n = do
    used <- inUse
    unless (used || n <= 0) $ threadDelay (10 * usec) >> idle (n - 1)
  rest = threadDelay (3600 * usec)
  go refreshed =
    (check `catch` \(e :: SomeException) -> pure (Left (show e))) >>= \case
      Right False -> pause >> go False
      Right True -> refresh >> go False
      Left e
        | refreshed -> logLine ("Save for later not readable, again in an hour: " <> e) >> rest >> go False
        | otherwise -> refresh >> go True
  refresh = do
    r <- refreshAfter run Tidal
    if isLeft r then rest else pause

-- the sources without a snapshot at all: the one case that fetches before serving
missingSnapshots :: IO [Source]
missingSnapshots = filterM (\s -> snapshotFile s >>= fmap not . doesFileExist) [Discogs, Tidal]

logLine :: Text -> IO ()
logLine = hPutStrLn stderr . toString
