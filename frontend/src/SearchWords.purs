-- What a search for words finds: the rule is in SearchWords.js
module SearchWords (searchFor) where

-- what was typed -> does a text have it; apply it to the words once, then to each text
foreign import searchFor :: String -> (String -> Boolean)
