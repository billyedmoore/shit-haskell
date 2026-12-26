{-# LANGUAGE DeriveLift #-}
module P4THLift where

import Language.Haskell.TH.Syntax (Lift)

data Inner a = Leaf a | Node (Inner a) (Inner a) deriving (Show, Lift)

data Config a = Config
  { cfgName :: String
  , cfgTree :: Inner a
  , cfgFlag :: Bool
  } deriving (Show, Lift)
