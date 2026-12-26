{-# LANGUAGE UnboxedSums, MagicHash #-}
module Main where
import GHC.Exts

classify :: Int# -> (# Int# | Double# #)
classify n =
  case n ># 10# of
    1# -> (# n *# 3# | #)
    _  -> case n <# 0# of
            1# -> (# | int2Double# n *## 0.5## #)
            _  -> (# n +# 7# | #)

showSum :: Int -> String
showSum (I# n) = case classify n of
  (# i | #) -> "I:" ++ show (I# i)
  (# | d #) -> "D:" ++ show (D# d)

main :: IO ()
main = mapM_ (putStrLn . showSum) [-5, -1, 0, 5, 10, 11, 20]
