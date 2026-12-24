{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeOperators #-}
module Main where

data Void

data Expr a where
  EInt  :: Int -> Expr Int
  EBool :: Bool -> Expr Bool

data EqT a b where
  Refl :: EqT a a

data WrapStrict = WS !Void | SAlive Int
newtype Box a = Box a

evalInt :: Expr Int -> Int
evalInt (EInt n) = n

evalBool :: Expr Bool -> Bool
evalBool = \case
  EBool b -> b

castWith :: EqT a b -> a -> b
castWith Refl x = x

absurdVoid :: Void -> Int
absurdVoid v = case v of {}

unwrapStrict :: WrapStrict -> Int
unwrapStrict (SAlive n) = n

unbox :: Box (Int, Bool) -> Int
unbox (Box (n, True)) = n
unbox (Box (n, False)) = negate n

safeHead :: [Int] -> Int
safeHead [] = 0
safeHead (x : _) = x

guardWithOtherwise :: Int -> Int
guardWithOtherwise n
  | n > 0 = n
  | otherwise = 0

main :: IO ()
main = do
  print (evalInt (EInt 42), evalBool (EBool True))
  print (castWith Refl (7 :: Int))
  print (unwrapStrict (SAlive 9), unbox (Box (3, False)), safeHead [5, 6], guardWithOtherwise (-2))
