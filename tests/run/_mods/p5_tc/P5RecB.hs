{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}
module P5RecB (Team(..)) where

data Team = Team { name :: String, score :: Int, active :: Bool } deriving Show
