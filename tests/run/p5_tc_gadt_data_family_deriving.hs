{-# LANGUAGE GADTs, TypeFamilies, StandaloneDeriving, FlexibleInstances #-}
module Main where

data family Dyn a

data instance Dyn Int where
  DInt  :: Int -> Dyn Int
  DPair :: Int -> Int -> Dyn Int

data instance Dyn Bool where
  DBool :: Bool -> Dyn Bool

deriving instance Eq (Dyn Int)
deriving instance Show (Dyn Int)
deriving instance Eq (Dyn Bool)
deriving instance Show (Dyn Bool)

evalDyn :: Dyn Int -> Int
evalDyn (DInt n)    = n
evalDyn (DPair a b) = a + b

main :: IO ()
main = do
  let x = DInt 10
      y = DPair 3 7
      b = DBool True
  print (x, y, b, x == y, evalDyn x == evalDyn y)
