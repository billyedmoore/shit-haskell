{-# LANGUAGE QuasiQuotes #-}
module Main where

import QQAll4 (qq4)

[qq4| generatedNum 123 |]

typedVal :: [qq4| int |]
typedVal = [qq4| 42 |]

classifyNum :: [qq4| int |] -> [qq4| str |]
classifyNum [qq4| 42 |] = "answer"
classifyNum _           = "other"

main :: IO ()
main = do
  print (generatedNum :: Int)
  print typedVal
  putStrLn (classifyNum typedVal)
  putStrLn (classifyNum 7)
