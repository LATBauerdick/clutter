{-# LANGUAGE OverloadedStrings #-}

-- The lists LATB edits by hand (places.json, curated-tags.json; 2026-12-28): one entry a line,
-- with or without the commas and brackets of JSON, so that a missed comma is no error. Empty
-- lines and those that begin with # or // do not count. A whole JSON list is read as it is,
-- however it is broken into lines.
module HandList (handList) where

import Data.Aeson (Value (Object), eitherDecodeStrict)
import qualified Data.Text as T
import Relude

-- the lines that cannot be read ("line 3: …"), and the entries of the others
handList :: ByteString -> ([Text], [Value])
handList bs = case eitherDecodeStrict bs of
  Right vs -> ([], vs)
  Left _ -> partitionEithers (mapMaybe entry (zip [1 :: Int ..] (lines (decodeUtf8 bs))))
 where
  entry (n, l0)
    | T.null l || l `elem` ["[", "]"] || any (`T.isPrefixOf` l) ["#", "//"] = Nothing
    | otherwise = Just (maybe (Left ("line " <> show n <> ": " <> T.take 60 l)) Right (asumMap obj [l, bare]))
   where
    l = T.dropWhileEnd (`elem` (", \t\r" :: String)) (T.strip l0)
    -- the first and the last entry with the list's brackets on their line
    bare = T.dropWhileEnd (`elem` ("], \t" :: String)) (T.dropWhile (`elem` ("[ \t" :: String)) l)
    obj :: Text -> Maybe Value
    obj t = case eitherDecodeStrict (encodeUtf8 t) of
      Right v@(Object _) -> Just v
      _ -> Nothing
