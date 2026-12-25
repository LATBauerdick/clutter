-- How good a version sounds, from its quality text as clutter has it: Tidal's ("Hi-Res
-- lossless", "Lossless", "Lossless · Dolby Atmos") or the files' ("FLAC 24/96", "ALAC 16/44.1",
-- "DSD64", "MP3 320", several joined with " · "). Used where a version of the best quality
-- is chosen: by the album page (VersionJ.veRank) and by the lists of one kind of version.
module Quality (qualityRank) where

import qualified Data.Text as T
import Relude

-- 3: Hi-Res (24-bit or above 48 kHz, DSD) › 2: lossless up to 16/48 › 1: lossy › 0: unknown.
-- Several: the lowest counts.
qualityRank :: Text -> Int
qualityRank q = case parts of
  [] -> 0
  _ -> foldl' min 3 (map partRank parts)
 where
  parts = filter (\p -> p /= "" && p /= "Dolby Atmos") (map (T.strip . unEllipsis . T.strip) (T.splitOn " · " q))
  unEllipsis p = fromMaybe p (T.stripSuffix "…" p)

partRank :: Text -> Int
partRank p
  | "Hi-Res" `T.isInfixOf` p = 3
  | "Lossless" `T.isInfixOf` p = 2
  | "DSD" `T.isPrefixOf` T.toUpper p = 3
  | maybe False ((`elem` ["MP3", "AAC", "OGG", "OPUS", "WMAV2"]) . T.toUpper) (viaNonEmpty head ws) = 1
  | otherwise = case ws of
      -- "FLAC 24/96", "PCM 44.1"; no resolution given: lossless
      [_, res] -> case T.splitOn "/" res of
        [b, r] | fromMaybe 0 (readMaybe (toString b)) > (16 :: Int) || khz r > 48 -> 3
        [r] | khz r > 48 -> 3
        _ -> 2
      _ -> 2
 where
  ws = T.splitOn " " p
  khz r = fromMaybe 0 (readMaybe (toString r)) :: Double
