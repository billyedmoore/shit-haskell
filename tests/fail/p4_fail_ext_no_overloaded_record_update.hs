{-# LANGUAGE NoOverloadedRecordUpdate #-}
module Main where
data R = R { rx :: Int }
bad :: R -> R
bad r = r { noSuchField = 1 }
main :: IO ()
main = pure ()
