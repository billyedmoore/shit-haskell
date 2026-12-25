{-# LANGUAGE ImplicitParams #-}
-- Regression test for fcf-family-0.2.0.3 (rzk):
-- `(?x ++ ...)` must parse as an implicit parameter expression, not a right
-- operator section `(? ...)`.
module Main where

greet :: (?who :: String) => String
greet = id (?who ++ "!")

main :: IO ()
main = let ?who = "world" in putStrLn greet
