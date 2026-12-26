module Main where
import Data.Bifunctor
import Data.Bitraversable
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Monoid
import Data.Semigroup (Max(..), Min(..))

main :: IO ()
main = do
  print (bimap (+ 1) (* 10) (3 :: Int, 4 :: Int))
  print (bitraverse Just (\x -> if x > 0 then Just (x * 2) else Nothing) (Left (5 :: Int) :: Either Int Int))
  print (bitraverse Just (\x -> if x > 0 then Just (x * 2) else Nothing) (Right (5 :: Int) :: Either Int Int))
  print (getDual (foldMap (Dual . (:[])) [1, 2, 3, 4 :: Int]))
  print (appEndo (foldMap Endo [(+ 1), (* 2), (+ 10)]) (5 :: Int))
  let ne = 3 :| [1, 4, 1, 5, 9 :: Int]
  print (NE.head ne, getMin (foldMap Min ne), getMax (foldMap Max ne))
