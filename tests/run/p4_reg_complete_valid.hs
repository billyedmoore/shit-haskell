{-# LANGUAGE PatternSynonyms, ViewPatterns #-}
module Main where

data NumTag = NegTag Int | ZeroTag | PosTag Int deriving (Eq, Show)

pattern PNeg :: Int -> NumTag
pattern PNeg n = NegTag n

pattern PZero :: NumTag
pattern PZero = ZeroTag

pattern PPos :: Int -> NumTag
pattern PPos n = PosTag n

{-# COMPLETE PNeg, PZero, PPos :: NumTag #-}
{-# COMPLETE PNeg, ZeroTag, PPos :: NumTag #-}

classifyInt :: Int -> (Int, Int)
classifyInt n
  | n < 0     = (-1, abs n)
  | n == 0    = (0, 0)
  | otherwise = (1, n)

pattern IntNeg :: Int -> Int
pattern IntNeg mag <- (classifyInt -> (-1, mag))

pattern IntZero :: Int
pattern IntZero <- (classifyInt -> (0, _))

pattern IntPos :: Int -> Int
pattern IntPos mag <- (classifyInt -> (1, mag))

{-# COMPLETE IntNeg, IntZero, IntPos #-}

describeTag :: NumTag -> String
describeTag (PNeg n) = "neg:" ++ show n
describeTag PZero    = "zero"
describeTag (PPos n) = "pos:" ++ show n

describeMixed :: NumTag -> Int
describeMixed (PNeg n) = -n
describeMixed ZeroTag  = 0
describeMixed (PPos n) = n

describeInt :: Int -> String
describeInt (IntNeg m) = "N(" ++ show m ++ ")"
describeInt IntZero    = "Z"
describeInt (IntPos m) = "P(" ++ show m ++ ")"

main :: IO ()
main = do
  let tags = [PNeg 5, PZero, PPos 9]
  print (map describeTag tags)
  print (map describeMixed tags)
  print (map describeInt [-7, 0, 12])
