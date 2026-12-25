module Main where

import Data.Char
  ( chr
  , generalCategory
  , isAlphaNum
  , ord
  , toLower
  , toUpper
  )
import Text.Read (readMaybe)

main :: IO ()
main = do
  let chars = ['A', 'z', '7', ' ', '\x00e9', '\x00c9', '\x03bb', '\x039b', '\x65e5', '\x2603']
  print (map ord chars)
  print (map (chr . ord) chars == chars)
  print (map generalCategory chars)
  print (map isAlphaNum chars)
  print (map toUpper ['a', 'Z', '\x00e9', '\x03bb'])
  print (map toLower ['A', 'z', '\x00c9', '\x039b'])

  let tricky = "line1\nline2\t\"quoted\"\\slash\DEL\x2603end"
      shown = show tricky
  putStrLn shown
  print (readMaybe shown == Just tricky)
  print (reads "12345abc" :: [(Int, String)])
  print (reads "\"hi\\n\\t\\\"!\" rest" :: [(String, String)])
  print (readMaybe "not-an-int" :: Maybe Int)
  print (readMaybe "Just [1, 2, 3]" :: Maybe (Maybe [Int]))
