{-# LANGUAGE GADTs, BangPatterns #-}
module Main where

import Control.Monad.ST (runST)
import Data.STRef (modifySTRef', newSTRef, readSTRef)

data FRec = FRec
  { rfA :: !Int
  , rfB :: Bool
  , rfC :: Int
  } deriving (Eq, Show)

data Node a where
  Leaf :: !Int -> Node Int
  Branch :: Node Int -> Node Int -> Node Int
  Flag :: !Bool -> Node Bool

evalNode :: Node a -> a
evalNode (Leaf n)     = n
evalNode (Branch l r) = evalNode l + evalNode r
evalNode (Flag b)     = b

{-# NOINLINE safeShow #-}
safeShow :: Show a => a -> String
safeShow x = "[" ++ show x ++ "]"

cafCount :: Int
cafCount = runST $ do
  acc <- newSTRef (1 :: Int)
  let step !k = modifySTRef' acc (\s -> s + k * k)
  mapM_ step [1 .. 15]
  readSTRef acc

cafChoice :: FRec
cafChoice =
  let flag = runST $ do
        r <- newSTRef cafCount
        modifySTRef' r (`mod` 7)
        v <- readSTRef r
        pure (v > 2)
  in if flag
       then FRec { rfA = cafCount + 1, rfB = flag, rfC = cafCount - 1 }
       else FRec { rfA = cafCount + 10, rfB = flag, rfC = cafCount - 10 }

cafRecords :: [FRec]
cafRecords =
  let base = rfA cafChoice
  in runST $ do
       acc <- newSTRef []
       mapM_ (\k -> modifySTRef' acc (\xs -> FRec (base + k) (odd k) (k * 3) : xs)) [1 .. 6]
       readSTRef acc

main :: IO ()
main = do
  let tree = Branch (Leaf (rfA cafChoice)) (Branch (Leaf (rfC cafChoice)) (Leaf cafCount))
      fl   = Flag (rfB cafChoice)
  putStrLn (safeShow cafCount)
  putStrLn (safeShow cafChoice)
  putStrLn (safeShow (evalNode tree, evalNode fl))
  putStrLn (safeShow (map rfA cafRecords))
  mapM_ (putStrLn . safeShow) cafRecords
