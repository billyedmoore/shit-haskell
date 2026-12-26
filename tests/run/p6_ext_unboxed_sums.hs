{-# LANGUAGE UnboxedSums, MagicHash #-}
module Main where
import GHC.Exts

type Tri a = (# a | Int# | Double# #)

evalTri :: Show a => Tri a -> String
evalTri (# x | | #) = "A:" ++ show x
evalTri (# | i | #) = "I:" ++ show (I# i)
evalTri (# | | d #) = "D:" ++ show (D# d)

main :: IO ()
main = do
  let t1 = (# "hello" | | #) :: Tri String
      t2 = (# | 42# | #) :: Tri String
      t3 = (# | | 2.5## #) :: Tri String
  putStrLn (evalTri t1)
  putStrLn (evalTri t2)
  putStrLn (evalTri t3)
