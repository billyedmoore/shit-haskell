module Main where
import Data.Bifunctor
import Data.Functor.Const
import Data.Functor.Identity
import Data.Monoid

main :: IO ()
main = do
  let c1 = Const (Sum (10 :: Int)) :: Const (Sum Int) Bool
      c2 = Const (Sum 32) :: Const (Sum Int) Char
  print (getConst (fmap not c1))
  print (getConst (Const (Sum (1 :: Int)) *> c1 <* c2))
  print (getConst (first (fmap (* 3)) c1))
  let i1 = Identity (20 :: Int)
      i2 = Identity 22
  print (runIdentity (do a <- i1; b <- i2; pure (a + b)))
  print (runIdentity (pure (+ 1) <*> i1))
