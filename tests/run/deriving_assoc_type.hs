{-# LANGUAGE TypeFamilies, DerivingVia, StandaloneDeriving, GeneralizedNewtypeDeriving, UndecidableInstances #-}
-- Newtype and via deriving also derive the class's associated type instances
-- (vector's tests: `deriving via SelfModel Int instance TestData Int`, `Model Int`).

class TestData a where
  type Model a
  model :: a -> Model a

newtype SelfModel a = SelfModel a

instance TestData (SelfModel a) where
  type Model (SelfModel a) = a
  model (SelfModel a) = a

deriving via SelfModel Int instance TestData Int
deriving via SelfModel Bool instance TestData Bool

newtype Age = Age Int
  deriving newtype TestData

newtype Name = Name String
  deriving TestData via (SelfModel String)

class Container f where
  type Elem f x
  cmap :: (Elem f x -> Elem f x) -> f x -> f x

newtype Wrap x = Wrap [x] deriving Show
instance Container Wrap where
  type Elem Wrap x = x
  cmap f (Wrap xs) = Wrap (map f xs)

newtype Wrap2 x = Wrap2 (Wrap x) deriving newtype Container

main :: IO ()
main = do
  print (model (3 :: Int) + 1)
  print (not (model True))
  print (model (Age 4) * 2)
  putStrLn (model (Name "nm") ++ "!")
  case cmap (+ (1 :: Int)) (Wrap2 (Wrap [1, 2])) of Wrap2 w -> print w
