{-# LANGUAGE PatternSynonyms #-}
module Main where
pattern Head :: a -> [a]
pattern Head x <- x : _
bad :: [Int]
bad = Head 1
main :: IO ()
main = print bad
