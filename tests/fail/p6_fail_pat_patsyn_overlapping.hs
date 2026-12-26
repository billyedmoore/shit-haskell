{-# LANGUAGE PatternSynonyms #-}
module Main where
pattern Zero :: Int
pattern Zero = 0
f :: Int -> Int
f _ = 1
f Zero = 2
main :: IO ()
main = print (f 0)
