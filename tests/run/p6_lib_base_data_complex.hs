module Main where
import Data.Complex

rnd :: Double -> Int
rnd x = round (x * 10000)

rndC :: Complex Double -> (Int, Int)
rndC (a :+ b) = (rnd a, rnd b)

main :: IO ()
main = do
  let z1 = 3.0 :+ 4.0 :: Complex Double
      z2 = 1.0 :+ (-2.0) :: Complex Double
  print (realPart z1, imagPart z1, conjugate z1)
  print (z1 + z2, z1 - z2, z1 * z2, rndC (z1 / z2))
  print (rnd (magnitude z1), rnd (phase z1))
  let (r, t) = polar z1
  print (rnd r, rnd t, rndC (mkPolar r t), rndC (cis (pi / 2)))
  print (rndC (sqrt ((-4.0) :+ 0.0)), rndC (exp (0.0 :+ pi)))
