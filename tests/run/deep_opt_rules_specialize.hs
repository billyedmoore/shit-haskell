module Main where

data Tree a = Leaf a | Node (Tree a) (Tree a) deriving (Eq, Show)

{-# NOINLINE [1] mapTree #-}
mapTree :: (a -> b) -> Tree a -> Tree b
mapTree f (Leaf x)   = Leaf (f x)
mapTree f (Node l r) = Node (mapTree f l) (mapTree f r)

{-# RULES
"mapTree/mapTree" forall f g t. mapTree f (mapTree g t) = mapTree (\x -> f (g x)) t
#-}

{-# INLINE sumTree #-}
sumTree :: Num a => Tree a -> a
sumTree (Leaf x)   = x
sumTree (Node l r) = sumTree l + sumTree r

{-# INLINABLE polyFold #-}
{-# SPECIALIZE polyFold :: (Int -> Int -> Int) -> Int -> [Int] -> Int #-}
{-# SPECIALIZE polyFold :: (Double -> Double -> Double) -> Double -> [Double] -> Double #-}
polyFold :: Num a => (a -> a -> a) -> a -> [a] -> a
polyFold _ acc []       = acc
polyFold f acc (x : xs) = let acc' = f acc x in acc' `seq` polyFold f acc' xs

{-# NOINLINE [1] revList #-}
revList :: [a] -> [a]
revList = go []
  where
    go acc []       = acc
    go acc (x : xs) = go (x : acc) xs

{-# RULES
"revList/revList" forall xs. revList (revList xs) = xs
#-}

main :: IO ()
main = do
  let t = Node (Node (Leaf (1 :: Int)) (Leaf 2)) (Node (Leaf 3) (Leaf 4))
      t2 = mapTree (+ 10) (mapTree (* 3) t)
  print t2
  print (sumTree t2)
  print (polyFold (+) (0 :: Int) [1 .. 100])
  print (polyFold (+) (0.0 :: Double) [0.5, 1.5, 2.5, 3.5])
  print (revList (revList [1, 2, 3, 4, 5 :: Int]))
  print (revList "haskell")
