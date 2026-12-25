{-# LANGUAGE StandaloneDeriving, GADTs #-}
module Main where

data Box a = EmptyBox | FullBox a

deriving instance Show a => Show (Box a)
deriving instance Eq a => Eq (Box a)

data Expr a where
  LitI :: Int -> Expr Int
  LitB :: Bool -> Expr Bool
  AddI :: Expr Int -> Expr Int -> Expr Int
  EqI  :: Expr Int -> Expr Int -> Expr Bool

deriving instance Show (Expr a)

eval :: Expr a -> a
eval (LitI n)   = n
eval (LitB b)   = b
eval (AddI a b) = eval a + eval b
eval (EqI a b)  = eval a == eval b

main :: IO ()
main = do
  let b1 = FullBox (10 :: Int)
      b2 = EmptyBox :: Box Int
      e1 = AddI (LitI 3) (LitI 4)
      e2 = EqI e1 (LitI 7)
  print (b1, b2, b1 == FullBox 10, b1 == b2)
  print (e1, eval e1)
  print (e2, eval e2)
  print (LitB False, eval (LitB False))
