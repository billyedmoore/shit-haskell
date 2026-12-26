{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums, BangPatterns #-}
module Main where

import GHC.Exts

{-# NOINLINE unboxedLoop #-}
unboxedLoop :: Int# -> Int# -> Word# -> Double# -> (# Int#, Word#, Double# #)
unboxedLoop n s w d =
  let go :: Int# -> Int# -> Word# -> Double# -> (# Int#, Word#, Double# #)
      go 0# accS accW accD = (# accS, accW, accD #)
      go k  accS accW accD =
        let joinExit :: Int# -> (# Int#, Word#, Double# #)
            joinExit bonus =
              go (k -# 1#) (accS +# bonus) (accW `plusWord#` int2Word# k) (accD +## 0.25##)
        in case remInt# k 3# of
             0# -> joinExit (k *# 2#)
             1# -> joinExit (k +# 5#)
             _  -> joinExit (k -# 1#)
  in go n s w d

{-# NOINLINE searchSum #-}
searchSum :: [Int] -> (# Int# | (# Int#, Int# #) #)
searchSum = go 0# 0#
  where
    go idx acc [] = (# acc | #)
    go idx acc (I# x : xs)
      | isTrue# (x <# 0#) = (# | (# idx, acc #) #)
      | otherwise         = go (idx +# 1#) (acc +# x) xs

main :: IO ()
main = do
  case unboxedLoop 30# 0# 0## 0.0## of
    (# s, w, d #) -> print (I# s, W# w, D# d)
  let showRes r = case r of
        (# total | #)      -> "ALL:" ++ show (I# total)
        (# | (# i, a #) #) -> "NEG@" ++ show (I# i) ++ ":" ++ show (I# a)
  putStrLn (showRes (searchSum [1, 2, 3, 4, 5]))
  putStrLn (showRes (searchSum [10, 20, -1, 30]))
  putStrLn (showRes (searchSum [-5]))
