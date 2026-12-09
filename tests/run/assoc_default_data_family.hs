{-# LANGUAGE TypeFamilies, FlexibleContexts, UndecidableInstances, FlexibleInstances, UndecidableSuperClasses #-}
-- An associated type default at a data family instance head (vector tests' TestData).
data family Vec a
newtype instance Vec Int = VI [Int]

class Concl p where
  concl :: p -> String
instance Concl Bool where
  concl b = "bool " ++ show b

class Concl (EqTest a) => TD a where
  type EqTest a
  type instance EqTest a = Bool
  equal :: a -> a -> EqTest a

instance TD (Vec a) where
  equal _ _ = True

instance TD Int where
  equal = (==)

main :: IO ()
main = do
  putStrLn (concl (equal (VI [1]) (VI [2])))
  putStrLn (concl (equal (1::Int) 1))
