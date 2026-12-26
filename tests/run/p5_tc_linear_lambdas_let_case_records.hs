{-# LANGUAGE LinearTypes, DataKinds, PolyKinds, TypeApplications #-}
module Main where

data LPair a b = LPair a b deriving Show
data LRec a b = LRec { lrFst :: a, lrSnd :: b } deriving Show

swapL :: LPair a b %1 -> LPair b a
swapL (LPair x y) = LPair y x

rotRec :: LRec a b %1 -> LRec b a
rotRec (LRec { lrFst = a, lrSnd = b }) = LRec { lrFst = b, lrSnd = a }

branchL :: Bool -> a %1 -> LPair a Bool
branchL True  x = let y = x in LPair y True
branchL False x = case x of z -> LPair z False

applyPoly :: (a %m -> b) -> a %m -> b
applyPoly f x = f x

composeL :: (b %1 -> c) %1 -> (a %1 -> b) %1 -> a %1 -> c
composeL f g x = f (g x)

main :: IO ()
main = do
  print (swapL (LPair (1 :: Int) "hi"))
  print (rotRec (LRec 'a' (99 :: Int)))
  print (branchL True (10 :: Int), branchL False (10 :: Int))
  print (applyPoly (\x -> x + (1 :: Int)) 5)
  print (composeL (swapL @String @Int) swapL (LPair (7 :: Int) "ok"))
