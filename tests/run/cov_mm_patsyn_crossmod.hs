{-# LANGUAGE PatternSynonyms #-}
module Main where

import PatLib

desc :: Box -> String
desc (Single n) = "single:" ++ show n
desc (PairSum a b) = "pair:" ++ show (a + b)

checkPos :: Int -> Int
checkPos (Positive n) = n * 2
checkPos _ = 0

main :: IO ()
main = do
  let b1 = Single 7
      b2 = PairSum { fstVal = 3, sndVal = 4 }
      b3 = b2 { sndVal = 10 }
  print (desc b1, desc b2, desc b3)
  print (fstVal b3, sndVal b3)
  print (map checkPos [-3, 0, 1, 5])
  let rp = RevPair 10 20
  print rp
  case rp of
    RevPair x y -> print (x, y)
