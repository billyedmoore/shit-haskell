{-# LANGUAGE QuasiQuotes #-}
module Main where

import P4THQQ

[p4qq| generatedVal |]

matchQQ :: [p4qq| int |] -> [p4qq| bool |]
matchQQ [p4qq| 10 |] = True
matchQQ _            = False

main :: IO ()
main = do
  print ([p4qq| 21 |] :: [p4qq| int |])
  print (matchQQ 10, matchQQ 11)
  print generatedVal
