{-# LANGUAGE GADTs #-}
module Main where

import Control.Monad.ST (runST)
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)

data FRec = FRec
  { rfA :: !Int
  , rfB :: Bool
  , rfC :: Int
  } deriving (Eq, Show)

data GExpr a where
  GInt  :: !Int -> GExpr Int
  GBool :: !Bool -> GExpr Bool
  GAdd  :: GExpr Int -> GExpr Int -> GExpr Int
  GIf   :: GExpr Bool -> GExpr a -> GExpr a -> GExpr a

evalG :: GExpr a -> a
evalG (GInt n)    = n
evalG (GBool b)   = b
evalG (GAdd x y)  = evalG x + evalG y
evalG (GIf c t e) = if evalG c then evalG t else evalG e

{-# NOINLINE safeShow #-}
safeShow :: Show a => a -> String
safeShow x = "<<" ++ show x ++ ">>"

cafSum :: Int
cafSum = runST $ do
  r <- newSTRef (0 :: Int)
  mapM_ (\k -> modifySTRef' r (+ (k * 3 - 1))) [1 .. 20]
  v <- readSTRef r
  writeSTRef r (v + 7)
  readSTRef r

cafFlag :: Bool
cafFlag = runST $ do
  r <- newSTRef (1 :: Int)
  modifySTRef' r (* 11)
  modifySTRef' r (+ 5)
  v <- readSTRef r
  pure (even v)

cafRec :: FRec
cafRec =
  if cafFlag
    then FRec { rfA = cafSum, rfB = True, rfC = cafSum `div` 2 }
    else FRec { rfA = -cafSum, rfB = False, rfC = 0 }

cafList :: [FRec]
cafList = runST $ do
  r <- newSTRef ([] :: [FRec])
  mapM_ (\i -> modifySTRef' r (FRec (i + cafSum) (even i) (i * i) :)) [1 .. 5]
  readSTRef r

main :: IO ()
main = do
  let g1 = GIf (GBool cafFlag) (GAdd (GInt (rfA cafRec)) (GInt (rfC cafRec))) (GInt 0)
  putStrLn (safeShow cafSum)
  putStrLn (safeShow cafFlag)
  putStrLn (safeShow cafRec)
  putStrLn (safeShow (evalG g1))
  mapM_ (putStrLn . safeShow) cafList
