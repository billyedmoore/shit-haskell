{-# LANGUAGE AllowAmbiguousTypes, DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables #-}
module Main where

data Dir = L | R

data Tag (d :: Dir) where
  TagL :: Tag 'L
  TagR :: Tag 'R

bad2 :: forall (d :: Dir) (t :: Tag d). Tag d -> Tag 'L
bad2 x = x

main :: IO ()
main = case bad2 @'R @'TagR TagR of
  TagL -> putStrLn "bad"
