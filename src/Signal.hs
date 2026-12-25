-- Telling an open page something (2026-12-23): show this album ("Open in clutter" on the Mac,
-- mac/), or the lists changed (new albums from Tidal: an open Inbox reads itself
-- anew). Every page keeps one request open (/api/signal, at most 25 s); the answer comes as
-- soon as there is something.
--
-- An album goes to one page only: on the machine that asks (the same address), the one used
-- last. Whether it got there is known from the page's next request, which names the number
-- of the last show it had; without that (a closed tab, an unloaded one) the next page is
-- tried, and then the caller is told that nobody listens.
module Signal (
  Said (..),
  listen,
  showOn,
  listsChanged,
  usedWithin,
) where

import qualified Data.Map.Strict as M
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Relude
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

data Page = Page
  { pgHost :: Text
  , pgUsed :: UTCTime -- when somebody last used it
  , pgSeen :: UTCTime -- its last request
  , pgHad :: Int -- the last show it had
  , pgShow :: Maybe (Int, Text) -- the one for it
  }

data Said = Said
  { saNum :: Int -- the show's number, 0: none
  , saShow :: Text -- the album key to show
  , saLists :: Text -- a new one when the lists changed
  }

{-# NOINLINE pages #-}
pages :: TVar (Map Text Page)
pages = unsafePerformIO (newTVarIO mempty)

-- the numbers start with the time of the start, so a page that saw the server before a
-- restart is not ahead of it
{-# NOINLINE counter #-}
counter :: TVar Int
counter = unsafePerformIO (startNumber >>= newTVarIO)

{-# NOINLINE lists #-}
lists :: TVar Int
lists = unsafePerformIO (startNumber >>= newTVarIO)

startNumber :: IO Int
startNumber = round . (* 1000) <$> getPOSIXTime

-- was an open page used in the last so many seconds?
usedWithin :: Double -> IO Bool
usedWithin secs = do
  t <- getCurrentTime
  any ((< realToFrac secs) . diffUTCTime t . pgUsed) <$> readTVarIO pages

listsChanged :: IO ()
listsChanged = atomically (modifyTVar' lists (+ 1))

-- a page's request: its id, its machine, for how many seconds nobody used it, the last show
-- it had, the lists as it knows them ("" at first: answered at once)
listen :: Text -> Text -> Double -> Int -> Text -> IO Said
listen pid host idle had known = do
  t <- getCurrentTime
  atomically . modifyTVar' pages $ \ps ->
    let waiting = M.lookup pid ps >>= pgShow >>= \s -> if fst s > had then Just s else Nothing
     in M.insert pid (Page host (addUTCTime (negate (realToFrac idle)) t) t had waiting)
          (M.filter ((< 120) . diffUTCTime t . pgSeen) ps)
  _ <- timeout 25000000 . atomically $ do
    s <- said
    guard (saNum s /= 0 || saLists s /= known)
  atomically said
 where
  said = do
    ls <- show <$> readTVar lists
    p <- M.lookup pid <$> readTVar pages
    pure $ case p >>= pgShow of
      Just (n, k) -> Said n k ls
      Nothing -> Said 0 "" ls

-- show an album on this machine's page: True once a page has it
showOn :: Text -> Text -> IO Bool
showOn host key = do
  t <- getCurrentTime
  ps <- readTVarIO pages
  let mine = [(pgUsed p, pid) | (pid, p) <- M.toList ps, pgHost p == host, diffUTCTime t (pgSeen p) < 40]
  go (take 3 (map snd (sortOn (Down . fst) mine)))
 where
  go [] = pure False
  go (pid : rest) = do
    n <- atomically $ do
      n <- (+ 1) <$> readTVar counter
      writeTVar counter n
      modifyTVar' pages (M.adjust (\p -> p{pgShow = Just (n, key)}) pid)
      pure n
    got <- timeout 2500000 . atomically $ readTVar pages >>= guard . maybe False ((>= n) . pgHad) . M.lookup pid
    if isJust got
      then pure True
      else do
        atomically $ modifyTVar' pages (M.adjust (\p -> p{pgShow = Nothing}) pid)
        go rest
