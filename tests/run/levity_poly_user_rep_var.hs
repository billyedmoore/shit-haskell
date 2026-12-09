{-# LANGUAGE MagicHash, TypeFamilies, DataKinds #-}
-- A user-written representation variable (`r` in `a :: TYPE r`) stays polymorphic,
-- while an inferred one defaults to LiftedRep.
import GHC.Exts
import Data.Kind (Type)

class Describe (a :: TYPE r) where
  describe :: a -> String

instance Describe Int# where
  describe i = "Int# " ++ show (I# i)

instance Describe Bool where
  describe b = "Bool " ++ show b

type family Boxed (a :: TYPE r) :: Type
type instance Boxed Int# = Int
type instance Boxed Double = Double

box :: Int# -> Boxed Int#
box i = I# i

type Fn s = (->) s

main :: IO ()
main = do
  putStrLn (describe 41#)
  putStrLn (describe True)
  print (box 7#, (1.5 :: Boxed Double))
  print ((negate :: Fn Int Int) 3)
