{-# LANGUAGE Safe #-}
{-# LANGUAGE OverlappingInstances #-}
module Main where

import safe Data.List (sort)
import Foreign.C.Types (CInt (..))

newtype Wrapped = Wrapped Int deriving (Eq, Show)

foreign import ccall "abs" c_abs :: CInt -> IO CInt

{-# NOINLINE bump #-}
bump :: Int -> Int
bump x = x + 1

{-# RULES "bump/ignore" forall x. bump x = x + 100 #-}

main :: IO ()
main = do
  print (sort [3, 1, 2 :: Int])
  print (Wrapped 7 == Wrapped 7, Wrapped 7)
  print (bump 5)
  n <- c_abs (-9)
  print n
