{-# LANGUAGE DeriveDataTypeable #-}
module Main where
import Data.Data

data Expr = Lit Int | Add Expr Expr | Neg Expr deriving (Show, Eq, Data, Typeable)

incInts :: Data a => a -> a
incInts x = case cast x :: Maybe Int of
  Just n  -> maybe x id (cast (n + 1))
  Nothing -> gmapT incInts x

sumInts :: Data a => a -> Int
sumInts x = case cast x :: Maybe Int of
  Just n  -> n
  Nothing -> sum (gmapQ sumInts x)

main :: IO ()
main = do
  let e = Add (Lit 10) (Neg (Lit 5))
  print (toConstr e, dataTypeConstrs (dataTypeOf e))
  print (incInts e)
  print (sumInts e)
  print (sumInts (incInts e))
