{-# LANGUAGE BangPatterns #-}
module Main where

import Data.List (foldl')

-- Persistent AVL tree stressing allocation, GC nursery/major collections, and closure layouts
data AVL a
  = Empty
  | Node !Int (AVL a) !a (AVL a)
  deriving Eq

height :: AVL a -> Int
height Empty          = 0
height (Node h _ _ _) = h

mkNode :: AVL a -> a -> AVL a -> AVL a
mkNode l x r = Node (1 + max (height l) (height r)) l x r

balanceFactor :: AVL a -> Int
balanceFactor Empty          = 0
balanceFactor (Node _ l _ r) = height l - height r

rotRight :: AVL a -> AVL a
rotRight (Node _ (Node _ ll lx lr) x r) = mkNode ll lx (mkNode lr x r)
rotRight t                              = t

rotLeft :: AVL a -> AVL a
rotLeft (Node _ l x (Node _ rl rx rr)) = mkNode (mkNode l x rl) rx rr
rotLeft t                              = t

rebalance :: AVL a -> AVL a
rebalance t@(Node _ l x r)
  | bf > 1 =
      if balanceFactor l < 0
        then rotRight (mkNode (rotLeft l) x r)
        else rotRight t
  | bf < -1 =
      if balanceFactor r > 0
        then rotLeft (mkNode l x (rotRight r))
        else rotLeft t
  | otherwise = t
  where
    bf = balanceFactor t
rebalance Empty = Empty

insert :: Ord a => a -> AVL a -> AVL a
insert x Empty = Node 1 Empty x Empty
insert x t@(Node _ l y r)
  | x < y     = rebalance (mkNode (insert x l) y r)
  | x > y     = rebalance (mkNode l y (insert x r))
  | otherwise = t

deleteMin :: AVL a -> (a, AVL a)
deleteMin (Node _ Empty x r) = (x, r)
deleteMin (Node _ l x r)     = let (m, l') = deleteMin l in (m, rebalance (mkNode l' x r))
deleteMin Empty              = error "deleteMin: empty"

delete :: Ord a => a -> AVL a -> AVL a
delete _ Empty = Empty
delete x (Node _ l y r)
  | x < y = rebalance (mkNode (delete x l) y r)
  | x > y = rebalance (mkNode l y (delete x r))
  | otherwise = case (l, r) of
      (Empty, _) -> r
      (_, Empty) -> l
      _          -> let (m, r') = deleteMin r in rebalance (mkNode l m r')

toList :: AVL a -> [a]
toList t = go t []
  where
    go Empty acc          = acc
    go (Node _ l x r) acc = go l (x : go r acc)

isBalanced :: AVL a -> Bool
isBalanced Empty = True
isBalanced t@(Node h l _ r) =
  h == 1 + max (height l) (height r)
    && abs (balanceFactor t) <= 1
    && isBalanced l
    && isBalanced r

isSorted :: Ord a => [a] -> Bool
isSorted []           = True
isSorted [_]          = True
isSorted (a : b : xs) = a < b && isSorted (b : xs)

main :: IO ()
main = do
  -- Deterministic pseudo-random permutation of 2000 keys
  let keys = [(i * 7919 + 104729) `mod` 2000 | i <- [0 .. 1999 :: Int]]
      tFull = foldl' (flip insert) Empty keys
      fullList = toList tFull
      -- Delete every 3rd key in another pseudo-random order
      toDel = [k | k <- keys, k `mod` 3 == 0]
      tAfter = foldl' (flip delete) tFull toDel
      afterList = toList tAfter
      -- Verify persistence: original tFull is untouched!
      checksum xs = foldl' (\acc x -> (acc * 31 + x) `mod` 1000000007) (0 :: Int) xs
  print (length fullList, height tFull, isBalanced tFull, isSorted fullList, checksum fullList)
  print (length afterList, height tAfter, isBalanced tAfter, isSorted afterList, checksum afterList)
  print (length (toList tFull) == 2000)
