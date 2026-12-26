{-# LANGUAGE Haskell2010, NoRecordPuns #-}
module Main where
data R = R { rx :: Int }
mk :: Int -> R
mk rx = R{rx}
main :: IO ()
main = print (rx (mk 1))
