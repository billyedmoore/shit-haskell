{-# LANGUAGE DeriveDataTypeable, ExistentialQuantification #-}
-- Regression test for hlint-3.11 native runtime crash (nursery soft-start hp
-- rewind + cmdargs-style Flag_/Arg_ record traversal across nursery boundaries).
module Main where

import Data.Data (Data, Typeable, constrFields, gmapQ, showConstr, toConstr)
import Data.List (nub)
import Data.Maybe (mapMaybe)

data AnyData = forall a. Data a => AnyData a

data ColorMode = Never | Always | Auto
  deriving (Eq, Show, Data, Typeable)

data Cmd = CmdMain
  { cmdFiles  :: [FilePath]
  , cmdReport :: [FilePath]
  , cmdColor  :: ColorMode
  , cmdCount  :: Int
  , cmdQuiet  :: Bool
  } deriving (Eq, Show, Data, Typeable)

data FlagRec
  = FlagRec
      { flagField :: String
      , flagName  :: String
      , flagGroup :: Maybe String
      , flagIdx   :: Int
      }
  | ArgRec
      { argPos :: Maybe Int
      , argOpt :: Maybe String
      }
  deriving (Eq, Show)

collapseFlags :: [FlagRec] -> [(Maybe String, [String])]
collapseFlags xs = (Nothing, pick Nothing) : [(Just g, pick (Just g)) | g <- groups]
  where
    pick g = map flagName $ filter ((== g) . flagGroup) xs
    groups = nub $ mapMaybe flagGroup xs

mkFlags :: Int -> [FlagRec]
mkFlags n =
  [ if i `mod` 5 == 0
      then ArgRec (Just i) (Just ("opt" ++ show i))
      else FlagRec ("f" ++ show i) ("--flag-" ++ show i) (grp i) i
  | i <- [1 .. n]
  ]
  where
    grp i
      | i `mod` 3 == 0 = Just "Common flags"
      | i `mod` 7 == 0 = Just "Extra flags"
      | otherwise      = Nothing

main :: IO ()
main = do
  let sample = CmdMain ["a.hs", "b.hs"] ["out.html"] Auto 4 False
  putStrLn $ showConstr (toConstr sample)
  print $ constrFields (toConstr sample)
  print $ length (gmapQ AnyData sample)

  -- Build a large lazy list of FlagRec/ArgRec spanning > 4 MB of nursery
  -- allocation so nursery soft-start and minor GC both execute while retaining
  -- the list across multiple selector passes (matching cmdargs collapseFlags).
  let allRecs = mkFlags 25000
      onlyFlags = [x | x@FlagRec{} <- allRecs]
      onlyArgs  = [x | x@ArgRec{}  <- allRecs]
      grouped   = collapseFlags onlyFlags
  print (length onlyFlags, length onlyArgs)
  print [(g, length ns, take 2 ns) | (g, ns) <- grouped]
  -- Second pass over the retained list after GC to ensure no cells were overwritten.
  print $ sum [flagIdx f | f <- onlyFlags]
