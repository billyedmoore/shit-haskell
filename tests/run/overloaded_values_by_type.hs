{-# LANGUAGE GADTs, RankNTypes #-}
-- Overloaded values: only those whose type, after all their contexts, is a function may be
-- specialised into permanent constants. A GADT-syntax newtype with its parameters swapped, and
-- a synonym hiding a context, both hold lists here.
newtype N a b where
  N :: a -> N b a

type R a = Eq a => [a]

values :: Enum a => N (Int -> Int) [a]
values = N [toEnum 0 ..]

valuesR :: (Enum a, Num a) => R a
valuesR = [0, 3 ..]

unN :: N b a -> a
unN (N x) = x

step :: Num a => N [a] (a -> a)
step = N (+ 1)

main :: IO ()
main = do
  print (take 5 (unN values) :: [Int])
  print (sum (take 100000 (unN values)) :: Int)
  print (take 5 valuesR :: [Integer], takeWhile (< 20) valuesR :: [Int])
  print (unN step (41 :: Int), unN step (1.5 :: Double))
