{-# LANGUAGE TypeFamilies, TypeFamilyDependencies, DefaultSignatures #-}
module Main where

type family KeyOf a = r | r -> a
type instance KeyOf Int    = String
type instance KeyOf Bool   = Char
type instance KeyOf Double = Integer

class Keyed a where
  toKey   :: a -> KeyOf a
  fromKey :: KeyOf a -> a

instance Keyed Int where
  toKey   = show
  fromKey = read

instance Keyed Bool where
  toKey True  = 'T'
  toKey False = 'F'
  fromKey 'T' = True
  fromKey _   = False

-- Injective type family determines `a` solely from `KeyOf a`!
roundtripKey :: Keyed a => KeyOf a -> KeyOf a
roundtripKey k = toKey (fromKey k)

class Container c where
  type Elem c
  type Elem c = Int
  toElems :: c -> [Elem c]

newtype IntBag = IntBag [Int]
instance Container IntBag where
  toElems (IntBag xs) = xs

newtype StrBag = StrBag [Char]
instance Container StrBag where
  type Elem StrBag = Char
  toElems (StrBag cs) = cs

main :: IO ()
main = do
  putStrLn (roundtripKey "123")
  print (roundtripKey 'T')
  print (toElems (IntBag [1, 2, 3]))
  putStrLn (toElems (StrBag "abc"))
