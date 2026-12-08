{-# LANGUAGE DataKinds, PolyKinds, FlexibleInstances, UndecidableInstances,
             TypeOperators, KindSignatures, TypeApplications, ScopedTypeVariables #-}
-- Instances whose heads differ only in the invisible kind argument of a
-- poly-kinded constructor (servant's HasLink for `sym :> sub`).
import Data.Kind (Type)
import GHC.TypeLits
import Data.Proxy

data (path :: k) :> (a :: Type)
infixr 4 :>
data End
data Cap (a :: Type)
newtype Wrap (f :: Type -> Type) = Wrap ()

class HasLink api where link :: Proxy api -> [String]

instance HasLink End where link _ = []
instance (KnownSymbol sym, HasLink sub) => HasLink (sym :> sub) where
  link _ = symbolVal (Proxy :: Proxy sym) : link (Proxy :: Proxy sub)
instance HasLink sub => HasLink ((arr :: Type -> Type) :> sub) where
  link _ = "<higher>" : link (Proxy :: Proxy sub)
instance HasLink sub => HasLink (Cap a :> sub) where
  link _ = "<cap>" : link (Proxy :: Proxy sub)
instance {-# OVERLAPPABLE #-} HasLink sub => HasLink (ty :> sub) where
  link _ = "<other>" : link (Proxy :: Proxy sub)

type API = "users" :> Cap Int :> Maybe :> 'True :> Bool :> "x" :> End

main :: IO ()
main = print (link (Proxy :: Proxy API))
