module Main where
import Data.List.NonEmpty (NonEmpty(..))
import Data.Monoid (All(..), Alt(..), Any(..), Ap(..), Dual(..), Endo(..), First(..), Last(..), Product(..), Sum(..))
import Data.Semigroup (Arg(..), Max(..), Min(..), mtimesDefault, sconcat, stimes)

main :: IO ()
main = do
  print (mconcat [Sum 1, Sum 2, Sum 3 :: Sum Int], mconcat [Product 2, Product 3, Product 4 :: Product Int])
  print (mconcat [Any False, Any True], mconcat [All True, All False])
  print (mconcat [First Nothing, First (Just 1), First (Just 2 :: Maybe Int)])
  print (mconcat [Last (Just 1), Last (Just 2), Last Nothing :: Last Int])
  print (getDual (Dual "ab" <> Dual "cd"))
  print (appEndo (Endo (+ 1) <> Endo (* 3)) (5 :: Int))
  print (getAlt (Alt Nothing <> Alt (Just 7) <> Alt (Just 8 :: Maybe Int)))
  print (getAp (Ap (Just (Sum 3)) <> Ap (Just (Sum (4 :: Int)))))
  print (sconcat (Min 5 :| [Min 2, Min 9 :: Min Int]), sconcat (Max 5 :| [Max 2, Max 9 :: Max Int]))
  print (stimes (5 :: Int) (Sum (7 :: Int)), mtimesDefault (0 :: Int) (Product (9 :: Int)))
  print (Arg (2 :: Int) "a" < Arg 3 "b", Arg (2 :: Int) "x" == Arg 2 "y")
