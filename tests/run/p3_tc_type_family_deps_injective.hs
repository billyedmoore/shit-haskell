{-# LANGUAGE AllowAmbiguousTypes, DataKinds, TypeApplications, TypeFamilyDependencies #-}
module Main where

type family Flip a = r | r -> a where
  Flip Int  = Bool
  Flip Bool = Int
  Flip Char = String

class Invertible a where
  invert :: a -> Flip a

instance Invertible Int where
  invert n = n > 0

instance Invertible Bool where
  invert b = if b then 1 else 0

instance Invertible Char where
  invert c = [c, c]

-- Because Flip is injective (r -> a), knowing Flip a uniquely determines a!
roundTrip :: (Invertible a, Invertible (Flip a), Flip (Flip a) ~ a) => Flip a -> Flip a
roundTrip y = invert (invert y)

main :: IO ()
main = do
  print (roundTrip True)
  print (roundTrip (0 :: Int))
  putStrLn (invert 'z')
