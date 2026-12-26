module Main where
import AbsNT (OpenNT(..), mkSecret, unSecret)
import Data.Coerce (coerce)

main :: IO ()
main = do
  let o :: OpenNT
      o = coerce (42 :: Int)
      n :: Int
      n = coerce o
  print (o, n, unSecret (mkSecret 99))
