{-# LANGUAGE PatternSynonyms, ViewPatterns #-}
module Main where

pattern Single :: a -> [a]
pattern Single x = [x]

pattern Head :: a -> [a]
pattern Head x <- (x : _)

pattern Even :: Int -> Int
pattern Even n <- ((\x -> if even x then Just (x `div` 2) else Nothing) -> Just n) where
  Even n = n * 2

pattern PairRec :: a -> b -> (a, b)
pattern PairRec { fstP, sndP } = (fstP, sndP)

data Color = R | G | B deriving Show
pattern Warm :: Color
pattern Warm = R
pattern Cool :: Color
pattern Cool <- ((\c -> case c of R -> False; _ -> True) -> True)
{-# COMPLETE Warm, Cool #-}

classifyColor :: Color -> String
classifyColor Warm = "warm"
classifyColor Cool = "cool"

main :: IO ()
main = do
  print (Single (5 :: Int))
  let Head h = [9, 8, 7 :: Int]
  print h
  print (Even 7)
  print (case (14 :: Int) of Even k -> k; _ -> -1)
  let p = PairRec { fstP = 1 :: Int, sndP = "ok" }
  print (fstP p, sndP p)
  print (map classifyColor [R, G, B])
