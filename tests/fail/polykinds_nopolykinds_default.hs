{-# LANGUAGE NoPolyKinds #-}
-- Under NoPolyKinds, unconstrained type parameters default to Type.
module Main where

data Mono a = Mono

bad :: Mono Maybe
bad = Mono

main :: IO ()
main = pure ()
