{-# LANGUAGE GADTs, StandaloneDeriving #-}
module Main where

data Expr a where
  LitI :: Int -> Expr Int
  LitB :: Bool -> Expr Bool
  Add  :: Expr Int -> Expr Int -> Expr Int

deriving instance Show (Expr a)
deriving instance Eq (Expr a)

data Phantom a = Phantom Int
deriving instance Show (Phantom a)
deriving instance Eq (Phantom a)
deriving instance Ord (Phantom a)

main :: IO ()
main = do
  let e1 = Add (LitI 2) (LitI 3)
      e2 = Add (LitI 2) (LitI 3)
      e3 = LitB True
  print (e1, e1 == e2, e3)
  print (Phantom 1 :: Phantom Int, (Phantom 1 :: Phantom Int) < Phantom 2)
