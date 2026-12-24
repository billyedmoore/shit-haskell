{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE GADTs #-}
module Main where

-- Standard ADT fields default to multiplicity One.
data Box a = Box a deriving Show
data Tree a = Leaf a | Node (Tree a) (Tree a) deriving Show

-- GADT with unrestricted field (Ur) and mixed linear/unrestricted fields.
data Ur a where
  Ur :: a -> Ur a
  deriving Show

data Mixed a b where
  Mixed :: a %1 -> b -> Mixed a b
  deriving Show

data Rec a b = Rec { r1 :: a, r2 :: b } deriving Show

mapBox :: (a %1 -> b) -> Box a %1 -> Box b
mapBox f (Box x) = Box (f x)

mapTree :: (a %1 -> b) -> Tree a %1 -> Tree b
mapTree f (Leaf x) = Leaf (f x)
mapTree f (Node l r) = Node (mapTree f l) (mapTree f r)

-- Matching Ur yields an unrestricted variable (may be duplicated or discarded).
dupUr :: Ur a %1 -> (a, a)
dupUr (Ur x) = (x, x)

dropUr :: Ur a %1 -> ()
dropUr (Ur _) = ()

mapUr :: (a -> b) -> Ur a %1 -> Ur b
mapUr f (Ur x) = Ur (f x)

-- Matching Mixed allows discarding the unrestricted field while using the linear one once.
takeMixed :: Mixed a b %1 -> a
takeMixed (Mixed a _) = a

-- Record construction and pattern matching with linear fields.
mkRec :: a %1 -> b %1 -> Rec a b
mkRec x y = Rec { r1 = x, r2 = y }

swapRec :: Rec a b %1 -> Rec b a
swapRec (Rec { r1 = x, r2 = y }) = Rec { r1 = y, r2 = x }

-- Record update on an unrestricted record with a linear replacement field.
setR1 :: Rec a b -> a %1 -> Rec a b
setR1 r x = r { r1 = x }

main :: IO ()
main = do
  print (mapBox (\x -> (x, ())) (Box (1 :: Int)))
  print (mapTree Box (Node (Leaf (1 :: Int)) (Leaf 2)))
  print (dupUr (Ur (5 :: Int)))
  print (dropUr (Ur (9 :: Int)))
  print (mapUr (+ (1 :: Int)) (Ur 41))
  print (takeMixed (Mixed "hi" (123 :: Int)))
  print (swapRec (mkRec (1 :: Int) True))
  print (setR1 (Rec (0 :: Int) "ok") 99)
