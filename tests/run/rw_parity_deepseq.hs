{-# LANGUAGE DeriveGeneric, DeriveAnyClass, DerivingStrategies #-}
module Main where

import Control.DeepSeq (NFData (..), NFData1, ($!!), deepseq, force, rnf1)
import Control.Exception (ErrorCall (..), evaluate, try)
import GHC.Generics (Generic, Generic1)

data Expr
  = Lit Int
  | Add Expr Expr
  | Named String Expr
  deriving stock (Generic, Show)
  deriving anyclass NFData

data Box a = Empty | Full a a
  deriving stock (Generic, Generic1, Show)
  deriving anyclass (NFData, NFData1)

catchErr :: IO a -> IO String
catchErr act = do
  r <- try act
  pure $ case r of
    Left (ErrorCall msg) -> "ERR:" ++ msg
    Right _              -> "OK"

main :: IO ()
main = do
  let good = Named "sum" (Add (Lit 10) (Lit 32))
      badDeep = Named "bad" (Add (Lit 1) (Lit (error "deep-boom")))
      badName = Named (error "name-boom") (Lit 5)
  print (rnf good)
  good `deepseq` print good
  print (force [1 .. 5 :: Int])
  catchErr (evaluate (force badDeep)) >>= putStrLn
  catchErr (evaluate (rnf badName)) >>= putStrLn
  catchErr (evaluate (id $!! Full (1 :: Int) (error "box-boom"))) >>= putStrLn
  print (rnf1 (Full (3 :: Int) 4))
  print (rnf1 (Empty :: Box Int))
