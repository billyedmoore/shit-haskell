{-# LANGUAGE TemplateHaskell, TypeFamilies #-}
module Main where

import THLib

data LocalT = L1 Int | L2 Bool | L3 | L4 Int Int deriving (Eq, Show)

instance Tag Shape where
  tagVal (Circle r) = r
  tagVal (Rect w h) = w + h
  tagVal Point      = 0

$(pure [])

main :: IO ()
main = do
  let s1 = $(reifySummary ''Shape ''Tag ''Mapped)
      s2 = $(reifySummary ''LocalT ''Tag ''Mapped)
  print (s1, s2, tagVal (Rect 2 10), tagVal True)
