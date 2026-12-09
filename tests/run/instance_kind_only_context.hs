{-# LANGUAGE DataKinds, PolyKinds, FlexibleInstances, MultiParamTypeClasses,
             FunctionalDependencies, UndecidableInstances, TypeApplications,
             ScopedTypeVariables, AllowAmbiguousTypes #-}
-- Instances whose heads differ only in the kind of a variable, fixed by the
-- context (generic-lens's HasAny): not duplicates, and chosen by kind.
import GHC.TypeLits
import Data.Proxy

class HasPos (i :: Nat) s a | s i -> a where pos :: s -> a
class HasFld (f :: Symbol) s a | s f -> a where fld :: s -> a
class HasTy a s where typ :: s -> a

class HasAny sel s a | s sel -> a where the :: s -> a

instance HasPos i s a => HasAny i s a where the = pos @i
instance HasFld f s a => HasAny f s a where the = fld @f
instance HasTy a s => HasAny a s a where the = typ @a

data P = P Int String

instance HasPos 1 P Int where pos (P n _) = n
instance HasPos 2 P String where pos (P _ s) = s
instance HasFld "name" P String where fld (P _ s) = s
instance HasTy Int P where typ (P n _) = n

-- KnownNat/KnownSymbol contexts fix the kind the same way.
class Describe (x :: k) where describe :: Proxy x -> String
instance KnownNat n => Describe n where describe _ = "nat " ++ show (natVal (Proxy @n))
instance KnownSymbol s => Describe s where describe _ = "symbol " ++ symbolVal (Proxy @s)

main :: IO ()
main = do
  let p = P 7 "seven"
  print (the @1 p)
  putStrLn (the @2 p)
  putStrLn (the @"name" p)
  print (the @Int p)
  putStrLn (describe (Proxy @3))
  putStrLn (describe (Proxy @"hi"))
