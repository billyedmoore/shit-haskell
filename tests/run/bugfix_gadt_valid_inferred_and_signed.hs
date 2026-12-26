{-# LANGUAGE ExistentialQuantification, GADTs #-}
module Main where

data T a where
  TInt  :: Int -> T Int
  TBool :: Bool -> T Bool

data SomeShow = forall a. Show a => SomeShow a

eval :: T a -> a
eval (TInt n) = n
eval (TBool b) = b

concreteUse = let x = TInt 21 in case x of TInt n -> n * 2

showSome (SomeShow x) = show x

showTag x = show (case x of TInt n -> n; TBool b -> if b then 1 else 0)

main :: IO ()
main = do
  print (eval (TInt 10))
  print (eval (TBool True))
  print concreteUse
  putStrLn (showSome (SomeShow (123 :: Int)))
  putStrLn (showTag (TInt 5))
  putStrLn (showTag (TBool False))
