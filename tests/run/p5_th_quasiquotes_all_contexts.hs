{-# LANGUAGE QuasiQuotes #-}
module Main (main) where

import P5QQ (mini)

[mini| qqConst 123 |]

val :: [mini| pair |]
val = ([mini| 21 |], "qq")

classify :: [mini| int |] -> String
classify [mini| 42 |] = "answer"
classify _            = "other"

main :: IO ()
main = do
  print qqConst
  print val
  print (classify (fst val), classify 99)
