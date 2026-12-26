{-# LANGUAGE ExtendedDefaultRules #-}
module Main where

-- With ExtendedDefaultRules, ambiguous Show/Eq/Ord/Foldable constraints default to () / Integer.
main :: IO ()
main = do
  putStrLn (show [])
  print ([] == [])
  print (length [])
  print (compare [] [])
  print (1 + 2)
