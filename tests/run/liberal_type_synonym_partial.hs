{-# LANGUAGE LiberalTypeSynonyms, RankNTypes #-}
-- A type synonym passed unsaturated to another synonym is expanded once the
-- outer one's expansion saturates it (hpack's `Traversal_ WithCommonOptions`).
module Main where

data Product a b = Product a b deriving Show

type Pair x a = Product [x] a

type Lift t = forall m x a. Monad m => (x -> m x) -> t x a -> m (t x a)

liftPair :: Lift Pair
liftPair f (Product xs a) = do
  ys <- mapM f xs
  return (Product ys a)

twice :: Lift Pair
twice f p = liftPair f p >>= liftPair f

main :: IO ()
main = do
  r <- twice (\x -> return (x * 2)) (Product [1, 2, 3 :: Int] "ok")
  print r
  Just q <- return (liftPair Just (Product "ab" True))
  print q
