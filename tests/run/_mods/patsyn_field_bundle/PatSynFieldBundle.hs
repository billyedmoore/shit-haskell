{-# LANGUAGE PatternSynonyms, ViewPatterns #-}
module PatSynFieldBundle
  ( LocInfo (.., locFile, locLine)
  , pattern LocInfo
  ) where

data LocInfo = RawLocInfo { rawFile :: String, rawLine :: Int }

pattern LocInfo :: String -> Int -> LocInfo
pattern LocInfo { locFile, locLine } <- RawLocInfo { rawFile = locFile, rawLine = locLine }
  where
    LocInfo f l = RawLocInfo f l
