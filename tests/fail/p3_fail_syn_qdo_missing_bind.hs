{-# LANGUAGE QualifiedDo #-}
module Main where
import qualified Data.Maybe as M

-- Data.Maybe does not export `(>>=)`, so `M.do` with bind must fail.
badQDo :: Maybe Int
badQDo = M.do
  x <- Just 1
  Just (x + 1)

main :: IO ()
main = print badQDo
