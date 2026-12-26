{-# LANGUAGE DuplicateRecordFields, OverloadedRecordDot #-}
module Main where

data A = A { tag :: Int, extraA :: String } deriving Show
data B = B { tag :: Bool, extraB :: Int } deriving Show

main :: IO ()
main = do
  let a = A { tag = 42, extraA = "ok" }
      b = B { tag = True, extraB = 9 }
      a2 = a { tag = 99, extraA = "updated" }
      b2 = b { tag = False, extraB = 10 }
  print (a.tag, b.tag, a2, b2)
