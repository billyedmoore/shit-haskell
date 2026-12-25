module Main where

import Data.Function (fix)

-- Circular doubly-linked list via knot-tying
data DLNode a = DLNode
  { dlPrev :: DLNode a
  , dlVal  :: a
  , dlNext :: DLNode a
  }

mkRing :: [a] -> DLNode a
mkRing [] = error "empty ring"
mkRing xs = head nodes
  where
    n = length xs
    nodes =
      [ DLNode
          (nodes !! ((i - 1) `mod` n))
          x
          (nodes !! ((i + 1) `mod` n))
      | (i, x) <- zip [0 ..] xs
      ]

walkFwd :: Int -> DLNode a -> [a]
walkFwd 0 _ = []
walkFwd k node = dlVal node : walkFwd (k - 1) (dlNext node)

walkBwd :: Int -> DLNode a -> [a]
walkBwd 0 _ = []
walkBwd k node = dlVal node : walkBwd (k - 1) (dlPrev node)

-- Classic single-pass repmin via lazy tuple knot-tying
data BTree = Leaf Int | Fork BTree BTree deriving (Eq, Show)

repmin :: BTree -> BTree
repmin t = t'
  where
    (t', globalMin) = go t globalMin
    go (Leaf x) m   = (Leaf m, x)
    go (Fork l r) m =
      let ~(l', ml) = go l m
          ~(r', mr) = go r m
      in (Fork l' r', min ml mr)

-- Lazy ~ pattern preserves laziness even when argument is bottom
lazyPairSum :: (Int, Int) -> Bool -> Int
lazyPairSum ~(a, b) useIt = if useIt then a + b else 42

-- Data.Function.fix recursion
factFix :: Int -> Integer
factFix = fix $ \self n -> if n <= 1 then 1 else toInteger n * self (n - 1)

main :: IO ()
main = do
  let ring = mkRing [10, 20, 30, 40 :: Int]
  print (walkFwd 7 ring)
  print (walkBwd 7 ring)

  let tree = Fork (Fork (Leaf 15) (Leaf 3)) (Fork (Leaf 9) (Leaf 7))
  print (repmin tree)

  print (lazyPairSum (error "should not force") False)
  print (lazyPairSum (13, 29) True)
  print (factFix 12)
  let x = (1 + 2 :: Int) `seq` (10 + 20 :: Int)
  print x
