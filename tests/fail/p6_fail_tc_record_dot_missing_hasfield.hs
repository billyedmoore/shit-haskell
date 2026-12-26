{-# LANGUAGE OverloadedRecordDot #-}
module Main where
data R = R { rA :: Int }
bad :: R -> Int
bad r = r.noSuchField
main :: IO ()
main = pure ()
