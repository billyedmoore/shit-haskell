{-# LANGUAGE DisambiguateRecordFields, RecordWildCards #-}
module Main (main) where

import qualified Data.Monoid as DM (First(First, getFirst))

extract :: DM.First Int -> Maybe Int
extract (DM.First { getFirst = x }) = x

extractWild :: DM.First Int -> Maybe Int
extractWild (DM.First { .. }) = getFirst

mkWild :: Maybe Int -> DM.First Int
mkWild getFirst = DM.First { .. }

main :: IO ()
main = print (extract (mkWild (Just 1)), extractWild (DM.First (Just 2)))
