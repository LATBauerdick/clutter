{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}
-- {-# LANGUAGE ViewPatterns #-}

module Main where

import Relude
import System.Environment (getArgs, getProgName)
import System.IO (hPutStrLn)
import qualified Relude.Unsafe as Unsafe
-- import qualified Data.Text as T

import App (startApp)

main :: IO ()
main = System.Environment.getArgs >>= parse >>= process False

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

main' :: IO ()
main' = do
  args <- System.Environment.getArgs
  putStrLn "Clutter app starting... arguments are:"
  name <- getProgName
  hPutStrLn stderr $ "usage: " ++ name ++ " <port number>"

  let p = case args of
         [ps] -> fromMaybe 8080 $ readMaybe ps :: Int
         _ -> 8080

  startApp p False
