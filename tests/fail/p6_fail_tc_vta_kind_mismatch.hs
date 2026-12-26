{-# LANGUAGE TypeApplications #-}
module Main where
bad = id @Maybe
main :: IO ()
main = pure ()
