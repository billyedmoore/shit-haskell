{-# LANGUAGE EmptyCase, GADTs, PatternSynonyms, ScopedTypeVariables, ViewPatterns #-}
module Main where

import Data.Void (Void)

-- Explicitly bidirectional pattern synonym + COMPLETE pragma
newtype Parity = Parity Int deriving (Show)

pattern Even :: Int -> Parity
pattern Even n <- Parity ((\x -> if even x then Just (x `div` 2) else Nothing) -> Just n)
  where
    Even n = Parity (n * 2)

pattern Odd :: Int -> Parity
pattern Odd n <- Parity ((\x -> if odd x then Just ((x - 1) `div` 2) else Nothing) -> Just n)
  where
    Odd n = Parity (n * 2 + 1)

{-# COMPLETE Even, Odd #-}

describeParity :: Parity -> String
describeParity (Even k) = "2*" ++ show k
describeParity (Odd k)  = "2*" ++ show k ++ "+1"

-- Unidirectional pattern synonym with required & provided constraints
data Showable where
  MkShowable :: Show a => a -> Showable

pattern ShowPair :: (Eq a, Show a) => () => a -> a -> (a, a)
pattern ShowPair x y <- (x, y)

-- Record pattern synonym
data Pair2 a = Pair2 a a deriving (Show)

pattern P2 :: a -> a -> Pair2 a
pattern P2 { pLeft, pRight } = Pair2 pLeft pRight

-- MINIMAL pragma
class Metric a where
  measure :: a -> Int
  scale   :: Int -> a -> Int
  scale k x = k * measure x
  {-# MINIMAL measure #-}

instance Metric Int where
  measure = abs

absurdEmpty :: Void -> a
absurdEmpty v = case v of {}

main :: IO ()
main = do
  putStrLn (describeParity (Even 5))
  putStrLn (describeParity (Odd 5))
  case (3 :: Int, 3 :: Int) of
    ShowPair a b -> print (a == b, show a)
  let p = P2 { pLeft = "L", pRight = "R" }
  print (pLeft p, pRight p)
  print (scale 3 (-7 :: Int))
  print (either absurdEmpty id (Right "alive" :: Either Void String))
