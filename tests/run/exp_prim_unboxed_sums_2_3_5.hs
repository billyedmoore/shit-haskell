{-# LANGUAGE MagicHash, UnboxedSums, UnboxedTuples #-}
module Main where
import GHC.Exts

type Sum2 = (# Int# | Double# #)
type Sum5 = (# Int# | Double# | String | (# Int#, Int# #) | () #)

mkSum2 :: Bool -> Sum2
mkSum2 True  = (# 42# | #)
mkSum2 False = (# | 3.5## #)

showSum2 :: Sum2 -> String
showSum2 (# n | #) = "I:" ++ show (I# n)
showSum2 (# | d #) = "D:" ++ show (D# d)

mkSum5 :: Int -> Sum5
mkSum5 0 = (# 9# | | | | #)
mkSum5 1 = (# | 2.25## | | | #)
mkSum5 2 = (# | | "hi" | | #)
mkSum5 3 = (# | | | (# 3#, 4# #) | #)
mkSum5 _ = (# | | | | () #)

showSum5 :: Sum5 -> String
showSum5 (# n | | | | #)          = "0:" ++ show (I# n)
showSum5 (# | d | | | #)          = "1:" ++ show (D# d)
showSum5 (# | | s | | #)          = "2:" ++ s
showSum5 (# | | | (# a, b #) | #) = "3:" ++ show (I# a, I# b)
showSum5 (# | | | | () #)         = "4:unit"

main :: IO ()
main = do
  putStrLn (showSum2 (mkSum2 True))
  putStrLn (showSum2 (mkSum2 False))
  mapM_ (\k -> putStrLn (showSum5 (mkSum5 k))) [0..4]
