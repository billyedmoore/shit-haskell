{-# LANGUAGE DataKinds, UndecidableInstances #-}
module Main where
import GHC.TypeLits (ErrorMessage(..), TypeError)

class NoFn a where
  noFn :: a -> String

instance TypeError ('Text "functions forbidden") => NoFn (a -> b) where
  noFn = error "nope"

main :: IO ()
main = putStrLn (noFn (id :: Int -> Int))
