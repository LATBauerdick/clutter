-- | clutter.env: the server's settings, read once at start (2026-12-20).
--
-- One NAME=value per line, in the working directory next to tok.json, git-ignored;
-- clutter.env.example lists every setting. Only CLUTTER_* names are taken, the value is
-- used as written (one pair of surrounding quotes stripped, nothing expanded), and a
-- variable already set in the environment wins over the file. The settings themselves are
-- still read with lookupEnv where they are used, so a module needs no change to take one.
-- Host names and installation paths belong here, not in the code (LATB's portability rule).
module Config (loadConfig) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Text as T
import Relude
import System.Directory (doesFileExist)
import System.Environment.Blank (setEnv)
import System.IO (hPutStrLn)

loadConfig :: FilePath -> IO ()
loadConfig fn = do
  exists <- doesFileExist fn
  if not exists
    then hPutStrLn stderr ("config: no " <> fn <> " -- settings from the environment only")
    else do
      ls <- lines <$> readFileText fn
      rs <- mapM (uncurry entry) (zip [1 :: Int ..] ls)
      let taken = [n | Just (Right (n, True)) <- rs]
          kept = [n | Just (Right (n, False)) <- rs]
      hPutStrLn stderr ("config: " <> fn <> ": " <> show (length taken) <> " settings" <> listed taken)
      unless (null kept) $ hPutStrLn stderr ("config: from the environment instead of " <> fn <> ":" <> listed kept)
      forM_ [e | Just (Left e) <- rs] $ \e -> hPutStrLn stderr ("config: " <> fn <> ": " <> e)
 where
  listed ns = if null ns then "" else " (" <> intercalate ", " ns <> ")"
  -- Nothing: blank or comment; Left: a line not taken; Right (name, taken from the file)
  entry :: Int -> Text -> IO (Maybe (Either String (String, Bool)))
  entry i l0 =
    let l = T.strip (fromMaybe l0' (T.stripPrefix "export " l0'))
        l0' = T.strip l0
        (n, rest) = T.breakOn "=" l
        name = toString (T.strip n)
     in if T.null l || "#" `T.isPrefixOf` l
          then pure Nothing
          else case T.stripPrefix "=" rest of
            Nothing -> pure (Just (Left ("line " <> show i <> ": no '='")))
            Just v
              | not ("CLUTTER_" `T.isPrefixOf` T.strip n) || T.any (\c -> not (nameChar c)) (T.strip n) ->
                  pure (Just (Left ("line " <> show i <> ": only CLUTTER_* names are taken, not " <> name)))
              | otherwise -> do
                  have <- lookupEnv name
                  case have of
                    Just _ -> pure (Just (Right (name, False)))
                    Nothing -> do
                      -- Blank's setEnv keeps an empty value set (CLUTTER_LMS= switches Lyrion off)
                      setEnv name (toString (unquote (T.strip v))) True
                      pure (Just (Right (name, True)))
  unquote v
    | T.length v >= 2, Just (q, _) <- T.uncons v, q `elem` ['"', '\''], T.last v == q = T.init (T.drop 1 v)
    | otherwise = v
  nameChar c = isAsciiUpper c || isAsciiLower c || isDigit c || c == '_'
