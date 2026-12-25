{-# LANGUAGE DeriveAnyClass, DerivingStrategies #-}
module Main where

-- Opaque has NO Marker or Tag instance; DeriveAnyClass must infer empty context
-- for classes without default signatures / superclasses.
data Opaque = Opaque Int deriving stock Show

class Marker a

class Tag a where
  tagOf :: a -> String
  tagOf _ = "default-tag"

data Wrap a = Wrap a
  deriving stock Show
  deriving anyclass (Marker, Tag)

data Pair a b = Pair a b
  deriving stock Show
  deriving anyclass (Marker, Tag)

useMarker :: Marker a => a -> String
useMarker _ = "marked"

main :: IO ()
main = do
  let w = Wrap (Opaque 7)
      p = Pair (Opaque 1) "abc"
  putStrLn (useMarker w)
  putStrLn (tagOf w)
  putStrLn (useMarker p)
  putStrLn (tagOf p)
  print w
