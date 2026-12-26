{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums #-}
module Main where

import GHC.Exts

type Sum4 = (# Int# | Double# | Float# | (# Word#, String #) #)

{-# NOINLINE stepSum #-}
stepSum :: Int# -> Sum4 -> Sum4
stepSum 0# s = s
stepSum n s = case s of
  (# i | | | #)        -> stepSum (n -# 1#) (# | int2Double# i +## 0.5## | | #)
  (# | d | | #)        -> stepSum (n -# 1#) (# | | double2Float# d `plusFloat#` 1.0# | #)
  (# | | f | #)        -> stepSum (n -# 1#) (# | | | (# int2Word# (float2Int# f), "tag:" ++ show (I# n) #) #)
  (# | | | (# w, t #) #) ->
    let nextI = word2Int# w +# case length t of I# l -> l
    in stepSum (n -# 1#) (# nextI | | | #)

showSum4 :: Sum4 -> String
showSum4 s = case s of
  (# i | | | #)          -> "I:" ++ show (I# i)
  (# | d | | #)          -> "D:" ++ show (D# d)
  (# | | f | #)          -> "F:" ++ show (F# f)
  (# | | | (# w, t #) #) -> "WS:" ++ show (W# w) ++ ":" ++ t

main :: IO ()
main = do
  mapM_ (\k -> putStrLn (showSum4 (case k of I# n -> stepSum n (# 10# | | | #)))) [0..10]
