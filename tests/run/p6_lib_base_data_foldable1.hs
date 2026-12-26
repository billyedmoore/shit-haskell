module Main where
import Data.Foldable1
import Data.List.NonEmpty (NonEmpty(..))
import Data.Semigroup (Sum(..), Max(..), Min(..))

data NE a = One a | Two (NE a) (NE a)

instance Foldable NE where
  foldMap f (One x) = f x
  foldMap f (Two l r) = foldMap f l <> foldMap f r

instance Foldable1 NE where
  foldMap1 f (One x) = f x
  foldMap1 f (Two l r) = foldMap1 f l <> foldMap1 f r

main :: IO ()
main = do
  let ne = 10 :| [3, 25, 7, 1 :: Int]
      t  = Two (Two (One 4) (One 9)) (One (2 :: Int))
  print (foldMap1 Sum ne, foldMap1' Max ne, foldMap1 Min ne)
  print (Data.Foldable1.head ne, Data.Foldable1.last ne)
  print (toNonEmpty t, Data.Foldable1.maximum t, Data.Foldable1.minimum t)
  print (foldrMap1 (:[]) (:) t, foldlMap1' (:[]) (flip (:)) t)
