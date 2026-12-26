{-# LANGUAGE LinearTypes, PolyKinds, RankNTypes, ScopedTypeVariables #-}
module Main where

data Ur a where
  Ur :: a -> Ur a
  deriving (Show)

data LPair a b where
  LPair :: a %1 -> b %1 -> LPair a b
  deriving (Show)

lswap :: LPair a b %1 -> LPair b a
lswap (LPair a b) = LPair b a

lmap :: (a %1 -> b) -> LPair a a %1 -> LPair b b
lmap f (LPair x y) = LPair (f x) (f y)

polyId :: forall m a. a %m -> a
polyId x = x

consumeUr :: Ur Int %1 -> Int
consumeUr (Ur n) = n + n

main :: IO ()
main = do
  print (lswap (LPair (1 :: Int) "hi"))
  print (lmap (\x -> polyId x) (LPair (10 :: Int) 20))
  print (consumeUr (Ur 21))
