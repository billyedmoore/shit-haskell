{-# LANGUAGE UnboxedSums, UnboxedTuples, MagicHash #-}
module Main where
import GHC.Exts

type BigSum = (# Int# | Double# | (# Int#, Int# #) | String | Word# #)

{-# NOINLINE mk #-}
mk :: Int -> BigSum
mk n = case n `mod` 5 of
  0 -> (# 100# | | | | #)
  1 -> (# | 2.5## | | | #)
  2 -> (# | | (# 3#, 4# #) | | #)
  3 -> (# | | | "hi" | #)
  _ -> (# | | | | 99## #)

showBig :: BigSum -> String
showBig s = case s of
  (# i | | | | #) -> "I:" ++ show (I# i)
  (# | d | | | #) -> "D:" ++ show (D# d)
  (# | | (# a, b #) | | #) -> "P:" ++ show (I# a, I# b)
  (# | | | str | #) -> "S:" ++ str
  (# | | | | w #) -> "W:" ++ show (W# w)

main :: IO ()
main = mapM_ (\i -> putStrLn (showBig (mk i))) [0..9]
