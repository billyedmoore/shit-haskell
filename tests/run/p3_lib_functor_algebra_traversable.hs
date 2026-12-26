module Main where

import Data.Bifunctor
import Data.Foldable (foldMap)
import Data.Functor.Compose
import Data.Functor.Const
import Data.Functor.Identity
import Data.Functor.Product
import Data.Functor.Sum
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Monoid (Alt(..), Ap(..), Dual(..), Endo(..))
import Data.Semigroup (First(..), Last(..), Max(..), Min(..), stimes)
import Data.Traversable

-- Covers Data.Functor.{Identity,Const,Compose,Product,Sum}, Data.Traversable
-- (mapAccumL/mapAccumR/fmapDefault/foldMapDefault), Data.Bifunctor,
-- Data.List.NonEmpty, Data.Semigroup, and Data.Monoid.

data Rose a = Rose a [Rose a] deriving (Eq, Show)

instance Functor Rose where fmap = fmapDefault
instance Foldable Rose where foldMap = foldMapDefault
instance Traversable Rose where
  traverse f (Rose x cs) = Rose <$> f x <*> traverse (traverse f) cs

main :: IO ()
main = do
  -- Functor combinators: Identity, Const, Compose, Product, Sum
  let idv = runIdentity (fmap (+ 10) (Identity (32 :: Int)))
      cv  = getConst (Const "tag" *> Const "-end" :: Const String Int)
      comp = getCompose (fmap (* 3) (Compose [Just (2 :: Int), Nothing, Just 5]))
      prod = Pair (Just (4 :: Int)) [1, 2, 3 :: Int]
      prod' = fmap (+ 1) prod
      s1 = InL (Just (7 :: Int)) :: Sum Maybe [] Int
      s2 = InR [10, 20 :: Int]   :: Sum Maybe [] Int
  print (idv, cv, comp)
  print (prod', fmap (* 2) s1, fmap (* 2) s2)

  -- Traversable: mapAccumL, mapAccumR, sequenceA, fmapDefault, foldMapDefault
  let tree = Rose (1 :: Int) [Rose 2 [], Rose 3 [Rose 4 []]]
      (sL, tL) = mapAccumL (\acc x -> (acc + x, acc + x)) 0 tree
      (sR, tR) = mapAccumR (\acc x -> (acc + x, acc + x)) 0 tree
  print (sL, tL)
  print (sR, tR)
  print (fmap (* 10) tree, foldMap (\x -> [x]) tree)
  print (sequenceA [Just 1, Just 2, Just (3 :: Int)], sequenceA [Just 1, Nothing :: Maybe Int])

  -- Bifunctor, NonEmpty, Semigroup, Monoid
  print (bimap (+ 1) (* 10) (Left 5 :: Either Int Int), bimap (+ 1) (* 10) (Right 5 :: Either Int Int))
  print (first reverse ("abc", 99 :: Int), second negate ("abc", 99 :: Int))
  let ne = 3 :| [1, 4, 1, 5, 9 :: Int]
  print (NE.head ne, NE.last ne, NE.sort ne, NE.group ne)
  print (getMin (Min 5 <> Min 2 <> Min (9 :: Int)), getMax (Max 5 <> Max 2 <> Max (9 :: Int)))
  print (getFirst (First "a" <> First "b"), getLast (Last "a" <> Last "b"))
  print (stimes (4 :: Int) ("xy" :: String))
  print (getDual (Dual "ab" <> Dual "cd"), appEndo (Endo (+ 1) <> Endo (* 3)) (5 :: Int))
  print (getAlt (Alt Nothing <> Alt (Just 7) <> Alt (Just (9 :: Int))))
  print (getAp (Ap (Just (Sum' 3)) <> Ap (Just (Sum' 4))))

newtype Sum' = Sum' Int deriving (Eq, Show)
instance Semigroup Sum' where Sum' a <> Sum' b = Sum' (a + b)
instance Monoid Sum' where mempty = Sum' 0
