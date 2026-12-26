{-# LANGUAGE ConstraintKinds #-}
module Main where
bad :: Maybe (Eq Int)
bad = Nothing
main :: IO ()
main = pure ()
