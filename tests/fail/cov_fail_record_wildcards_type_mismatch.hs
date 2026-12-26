{-# LANGUAGE RecordWildCards #-}
module Main where
data Pair = Pair { px :: Int, py :: Int }
bad :: Pair
bad = let px = "not-an-int"; py = 2 in Pair { .. }
main :: IO ()
main = pure ()
