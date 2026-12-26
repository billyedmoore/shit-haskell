{-# LANGUAGE UnboxedTuples, MagicHash #-}
module Main where
import GHC.Exts

dispatch :: Bool -> Int -> a -> (Int, a)
dispatch flag n x =
  let (# a, b #) =
        case flag of
          True  -> if n > 5 then (# n * 2, x #) else (# n + 1, x #)
          False -> if even n then (# n `div` 2, x #) else (# n - 1, x #)
  in (a, b)

main :: IO ()
main = do
  print [dispatch b n "ok" | b <- [False, True], n <- [0..10]]
