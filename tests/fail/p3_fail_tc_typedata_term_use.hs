{-# LANGUAGE TypeData #-}
module Main where

type data Mode = Fast | Slow

-- Illegal: type data constructors do not exist at the term level.
bad = Fast

main :: IO ()
main = pure ()
