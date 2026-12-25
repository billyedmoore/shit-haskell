{-# LANGUAGE RankNTypes #-}
module Main where

import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))

type Lens s t a b = forall f. Functor f => (a -> f b) -> s -> f t
type Lens' s a = Lens s s a a

view :: Lens s t a b -> s -> a
view l s = getConst (l Const s)

over :: Lens s t a b -> (a -> b) -> s -> t
over l f s = runIdentity (l (Identity . f) s)

set :: Lens s t a b -> b -> s -> t
set l b = over l (const b)

_1 :: Lens (a, c) (b, c) a b
_1 f (a, c) = fmap (\b -> (b, c)) (f a)

_2 :: Lens (c, a) (c, b) a b
_2 f (c, a) = fmap (\b -> (c, b)) (f a)

data Addr = Addr { aCity :: String, aZip :: Int } deriving (Eq, Show)
data Person = Person { pName :: String, pAddr :: Addr } deriving (Eq, Show)

addrL :: Lens' Person Addr
addrL f p = fmap (\a -> p { pAddr = a }) (f (pAddr p))

zipL :: Lens' Addr Int
zipL f a = fmap (\z -> a { aZip = z }) (f (aZip a))

-- Church-encoded list with RankNTypes
newtype CList a = CList { unCList :: forall r. (a -> r -> r) -> r -> r }

fromListC :: [a] -> CList a
fromListC xs = CList (\c n -> foldr c n xs)

toListC :: CList a -> [a]
toListC (CList f) = f (:) []

mapC :: (a -> b) -> CList a -> CList b
mapC g (CList f) = CList (\c n -> f (c . g) n)

appendC :: CList a -> CList a -> CList a
appendC (CList f) (CList g) = CList (\c n -> f c (g c n))

main :: IO ()
main = do
  let p = Person "Ada" (Addr "London" 10001)
      personZip :: Lens Person Person Int Int
      personZip = addrL . zipL
  print (view personZip p)
  print (over personZip (+ 5) p)
  print (set (addrL . zipL) 90210 p)
  -- Type-changing lens composition on nested tuples
  let nested = (("hi", 10 :: Int), True)
      nested' = over (_1 . _2) (\n -> show (n * 3)) nested
  print (view (_1 . _1) nested, nested')
  -- Church list operations
  let cl = appendC (mapC (* 2) (fromListC [1, 2, 3 :: Int])) (fromListC [10, 20])
  print (toListC cl)
