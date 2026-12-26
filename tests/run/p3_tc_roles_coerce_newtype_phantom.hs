{-# LANGUAGE RoleAnnotations, ScopedTypeVariables, TypeApplications #-}
module Main where

import Data.Coerce (coerce)
import Data.Functor.Identity (Identity(..))
import Data.Monoid (Dual(..))

type role Tagged phantom representational
newtype Tagged tag a = Tagged { unTagged :: a } deriving (Show)

type role RepBox representational
data RepBox a = RepBox a [a] deriving (Show)

newtype Age = Age Int deriving (Show)

retag :: Tagged a b -> Tagged c b
retag = coerce

liftAges :: RepBox Int -> RepBox Age
liftAges = coerce

unwrapNested :: Dual (Identity Age) -> Int
unwrapNested = coerce

main :: IO ()
main = do
  let t :: Tagged Int String
      t = Tagged "ok"
      t2 :: Tagged Bool String
      t2 = retag t
  print t2
  print (liftAges (RepBox 1 [2, 3]))
  print (unwrapNested (Dual (Identity (Age 42))))
