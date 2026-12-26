module Main where
import Control.Exception (ArithException(..), catch, evaluate)

catchArith :: Int -> IO String
catchArith x = (show <$> evaluate x) `catch` (\(_ :: ArithException) -> pure "arith-exc")

main :: IO ()
main = do
  let mb = minBound :: Int
  print (div (-7) 3, mod (-7) 3, quot (-7) 3, rem (-7) 3)
  print (div 7 (-3), mod 7 (-3), quot 7 (-3), rem 7 (-3))
  print (div (-7) (-3), mod (-7) (-3), quot (-7) (-3), rem (-7) (-3))
  print (quot mb 1 == mb, div mb 1 == mb, rem mb 1, mod mb 1)
  print (quot mb 2, rem mb 2, div mb 2, mod mb 2)
  putStrLn =<< catchArith (quot mb (-1))
  putStrLn =<< catchArith (div mb (-1))
  putStrLn =<< catchArith (div 1 0)
