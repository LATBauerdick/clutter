{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}
-- {-# LANGUAGE ViewPatterns #-}

module Main where

import Relude
import System.Environment (getArgs, getProgName)
import qualified Relude.Unsafe as Unsafe
-- import qualified Data.Text as T

import App (startApp)
import Config (loadConfig)

main :: IO ()
main = do
  args <- System.Environment.getArgs >>= parse
  -- settings before anything reads one (src/Config.hs)
  loadConfig "clutter.env"
  process False args

parse :: [String] -> IO [String]
parse ["-h"] = usage >> exitSuccess
parse ["-v"] = version >> exitSuccess
parse x = return x :: IO [String]

usage :: IO ()
usage = do
  name <- getProgName
  putStrLn $ "Usage: " <> name <> " [-o] [port]"
  putStrLn "  serves from the snapshots in cache/ and refreshes them itself (src/Refresh.hs)"
  putStrLn "  -o  offline: no refresh at start and no timer (development); the menu still updates"
  putStrLn "  -c  accepted and ignored: the cache is always used"
version :: IO ()
version = putStrLn "clutter v. 0.4.2"

readInt :: String -> Int -- crash if not an integer
readInt = Unsafe.fromJust . readMaybe

process :: Bool -> [String] -> IO ()
process offline args =
  case args of
    [] -> startApp 8080 offline
    "-c" : rest -> process offline rest
    "-o" : rest -> process True rest
    [port] -> startApp (readInt port) offline
    _ -> usage >> exitFailure
