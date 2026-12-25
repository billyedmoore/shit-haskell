{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Data.Coerce (Coercible, coerce)

newtype Age = Age Int deriving Show

-- Must fail: even with `Coercible f g`, the parameter role of `f`/`g` is
-- unknown and must be treated as nominal, so `f Int` cannot coerce to `g Age`.
bad :: Coercible f g => f Int -> g Age
bad = coerce

main :: IO ()
main = putStrLn "unreachable"
