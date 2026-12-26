module Main where

go :: Int -> Int -> Word -> Double -> (Int, Word, Double)
go 0 accI accW accD = (accI, accW, accD)
go n accI accW accD =
  let !i' = accI + n * 3
      !w' = accW + fromIntegral n * 7
      !d' = accD + fromIntegral n * 0.25
  in go (n - 1) i' w' d'

main :: IO ()
main = print (go 1000 0 0 0.0)
