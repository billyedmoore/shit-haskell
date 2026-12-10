{-# LANGUAGE TypeFamilies, DataKinds, AllowAmbiguousTypes, TypeApplications, ScopedTypeVariables, FlexibleContexts, KindSignatures, MultiParamTypeClasses, FlexibleInstances, GADTs, UndecidableInstances #-}
-- An associated type with a default (`type Encoding a = 'Tagged`) stays unreduced at a type
-- variable, even when no instance defines it: the instance for `a` may (yamlet's `SumEncoding a`).
import Data.Kind (Type)
import Data.Coerce (coerce)

data Enc = Tagged | Flat

class Opts a where
  type Encoding a :: Enc
  type Encoding a = 'Tagged

class KnownEnc (e :: Enc) where encName :: String
instance KnownEnc 'Tagged where encName = "tagged"
instance KnownEnc 'Flat where encName = "flat"

describe :: forall a. (Opts a, KnownEnc (Encoding a)) => String
describe = encName @(Encoding a)

-- Only the given can solve this: there is no instance for `Valid (Wrap e)`.
data Wrap (e :: Enc)
class Valid (s :: Type) where valid :: String
check :: forall a. (Opts a, Valid (Wrap (Encoding a))) => String
check = valid @(Wrap (Encoding a))

-- As in yamlet: the given names the shape through an equality (`Shape a ~ f`).
type family Shape a :: Type
type instance Shape X = Int
type instance Shape Y = Bool
type family Check (e :: Enc) f :: Type where
  Check e Int = ()
  Check e Bool = ()
class Ok s where ok :: String
instance Ok () where ok = "ok"
class Encode (e :: Enc) f where encode :: String
instance Ok (Check 'Tagged f) => Encode 'Tagged f where encode = "tagged " ++ ok @(Check 'Tagged f)
instance Encode 'Flat f where encode = "flat"
encodeWith :: forall a f. (Opts a, Shape a ~ f, Encode (Encoding a) f) => String
encodeWith = encode @(Encoding a) @(Shape a)
viaGiven :: forall a f. (Opts a, Shape a ~ f, Encode (Encoding a) f) => String
viaGiven = encodeWith @a

-- As in yamlet's `ToYaml (GenericYaml a)`: an instance method through `coerce`.
class Render a where render :: a -> String
newtype Generically a = Generically a
renderVia :: forall a f. (Opts a, Shape a ~ f, Encode (Encoding a) f) => a -> String
renderVia _ = encode @(Encoding a) @f
instance (Opts a, Shape a ~ f, Encode (Encoding a) f) => Render (Generically a) where
  render = coerce (renderVia @a)

-- A default over a parameter that is not the class's still applies at a variable there.
class Conv a where
  type Out a b
  type Out a b = b
  conv :: a -> b -> Out a b
instance Conv Int where conv _ b = b
passOn :: forall x. x -> Out Int x
passOn = conv (0 :: Int)

data X = X
data Y = Y
instance Opts X
instance Opts Y
instance Valid (Wrap 'Tagged) where valid = "valid tagged"

main :: IO ()
main = do
  putStrLn (describe @X)
  putStrLn (describe @Y)
  putStrLn (check @X)
  putStrLn (viaGiven @X)
  putStrLn (viaGiven @Y)
  putStrLn (render (Generically X))
  putStrLn (render (Generically Y))
  putStrLn (passOn "out")
