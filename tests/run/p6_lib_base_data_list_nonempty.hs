module Main where
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE

main :: IO ()
main = do
  let xs = 1 :| [2, 2, 3, 1, 4 :: Int]
  print (NE.nonEmpty ([] :: [Int]), NE.nonEmpty [10, 20 :: Int])
  print (NE.head xs, NE.tail xs, NE.last xs, NE.init xs)
  print (NE.cons 0 xs, NE.uncons xs)
  print (NE.group xs, NE.group1 xs)
  print (NE.sortWith negate xs)
  print (NE.inits1 (1 :| [2, 3 :: Int]), NE.tails1 (1 :| [2, 3 :: Int]))
  print (NE.take 6 (NE.iterate (+ 3) (1 :: Int)))
  print (NE.unfoldr (\n -> (n, if n > 1 then Just (n - 1) else Nothing)) (5 :: Int))
  print (NE.unzip (NE.zip (1 :| [2, 3 :: Int]) ('a' :| "bc")))
