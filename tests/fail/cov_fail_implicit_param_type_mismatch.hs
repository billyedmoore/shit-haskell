{-# LANGUAGE ImplicitParams #-}
module Main where
needsCfg :: (?cfg :: Int) => Int
needsCfg = ?cfg + 1
main :: IO ()
main = let ?cfg = "wrong" in print needsCfg
