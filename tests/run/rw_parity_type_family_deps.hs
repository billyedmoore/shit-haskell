{-# LANGUAGE TypeFamilyDependencies, TypeFamilies, FlexibleContexts #-}
module Main where

newtype IntBox = IntBox Int deriving (Eq, Show)
newtype BoolBox = BoolBox Bool deriving (Eq, Show)
data PairBox a b = PairBox a b deriving (Eq, Show)

type family Unbox b = r | r -> b
type instance Unbox IntBox = Int
type instance Unbox BoolBox = Bool
type instance Unbox (PairBox a b) = (a, b)

class Boxable b where
  rebox :: Unbox b -> b
  unbox :: b -> Unbox b

instance Boxable IntBox where
  rebox = IntBox
  unbox (IntBox n) = n

instance Boxable BoolBox where
  rebox = BoolBox
  unbox (BoolBox b) = b

instance Boxable (PairBox a b) where
  rebox (x, y) = PairBox x y
  unbox (PairBox x y) = (x, y)

-- Injectivity `r -> b` uniquely determines `b` from `Unbox b` with no type annotation!
showReboxed :: (Boxable b, Show b) => Unbox b -> String
showReboxed x = show (rebox x)

roundTrip :: Boxable b => Unbox b -> Unbox b
roundTrip = unbox . rebox

main :: IO ()
main = do
  putStrLn (showReboxed (42 :: Int))
  putStrLn (showReboxed True)
  putStrLn (showReboxed ('a', 99 :: Int))
  print (roundTrip (7 :: Int), roundTrip False, roundTrip ("hi", 3 :: Int))
