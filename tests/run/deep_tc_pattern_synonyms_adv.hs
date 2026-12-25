{-# LANGUAGE PatternSynonyms, RecordWildCards, ViewPatterns #-}
module Main where

newtype Pt = MkPt (Int, Int) deriving (Eq, Show)

pattern Point :: Int -> Int -> Pt
pattern Point { px, py } = MkPt (px, py)

{-# COMPLETE Point #-}

pattern Singleton :: a -> [a]
pattern Singleton x = [x]

splitEven :: Int -> Maybe Int
splitEven n = if even n then Just (n `div` 2) else Nothing

pattern EvenHalf :: Int -> Int
pattern EvenHalf h <- (splitEven -> Just h)
  where
    EvenHalf h = h * 2

pattern OddHalf :: Int -> Int
pattern OddHalf h <- ((\n -> if odd n then Just ((n - 1) `div` 2) else Nothing) -> Just h)
  where
    OddHalf h = h * 2 + 1

{-# COMPLETE EvenHalf, OddHalf #-}

normSq :: Pt -> Int
normSq Point {..} = px * px + py * py

describeParity :: Int -> String
describeParity (EvenHalf h) = "2*" ++ show h
describeParity (OddHalf h)  = "2*" ++ show h ++ "+1"

describeList :: Show a => [a] -> String
describeList []            = "empty"
describeList (Singleton x) = "one:" ++ show x
describeList xs            = "many:" ++ show (length xs)

main :: IO ()
main = do
  let p1 = Point { px = 3, py = 4 }
      p2 = p1 { px = 6 }
  print (p1, px p1, py p1, normSq p1)
  print (p2, normSq p2)
  print (EvenHalf 7, OddHalf 7)
  print (map describeParity [0, 1, 8, 9, -4])
  print (describeList ([] :: [Int]), describeList [42 :: Int], describeList [1, 2 :: Int])
