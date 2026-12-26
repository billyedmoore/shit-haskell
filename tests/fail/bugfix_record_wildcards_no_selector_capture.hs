{-# LANGUAGE RecordWildCards #-}
module Main where
data Rec = Rec { fieldA :: !Int, fieldB :: !Int } deriving Show
-- fieldA is only in scope as a record selector (Rec -> Int), NOT a local Int!
bad :: Int -> Rec
bad fieldB = Rec {..}
main :: IO ()
main = print (bad 1)
