module Main where

import Data.Ratio ((%), numerator, denominator)
import Data.Complex (Complex((:+)), realPart, imagPart, conjugate, magnitude)
import Data.Fixed (Centi, Milli, div', mod')
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Semigroup (Min(..), Max(..), First(..), Last(..), Endo(..), stimes, sconcat)

main :: IO ()
main = do
  -- Ratio
  let r1 = 2 % 6 + 3 % 4 :: Rational
      r2 = (-5) % 10 * (4 % 3) :: Rational
  print (r1, numerator r1, denominator r1, r2, recip r1)
  -- Complex
  let c1 = (3 :+ 4) :: Complex Double
      c2 = (1 :+ (-2)) :: Complex Double
  print (c1 + c2, c1 * c2, conjugate c1, round (magnitude c1 * 100) :: Int)
  -- Fixed
  let f1 = 12.34 :: Centi
      f2 = 0.005 :: Milli
  print (f1 + 0.66, f1 `div'` (5 :: Centi), f1 `mod'` (5 :: Centi), f2 * 3)
  -- NonEmpty & Semigroup
  let ne = 3 :| [1, 4, 1, 5, 9] :: NonEmpty Int
  print (NE.head ne, NE.last ne, NE.reverse ne, NE.group (NE.sort ne))
  print (sconcat (NE.map (\x -> (Min x, Max x, First x, Last x)) ne))
  print (appEndo (stimes (4 :: Int) (Endo (+ 3))) (10 :: Int))
