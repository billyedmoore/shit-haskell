{-# LANGUAGE ImplicitParams, RankNTypes, TypeApplications, ScopedTypeVariables, DataKinds, KindSignatures, AllowAmbiguousTypes, FunctionalDependencies #-}
-- An implication's context is fixed by its head through a functional dependency:
-- `MagicIP @name k` wants `IP name a0 => IP name a` (th-desugar's bindIP), `Magic k`
-- wants `Reifies Skolem a0 => Reifies Skolem a` (fused-effects' reify).
import GHC.Classes (IP(..))
import GHC.TypeLits (Symbol)
import Unsafe.Coerce (unsafeCoerce)
import Data.Proxy

newtype MagicIP name a r = MagicIP (IP name a => r)

bindIP :: forall name a r. a -> (IP name a => r) -> r
bindIP val k = (unsafeCoerce (MagicIP @name k) :: a -> r) val

class Reifies s a | s -> a where
  reflect :: proxy s -> a
data Skolem
newtype Magic a r = Magic (Reifies Skolem a => r)

reify :: forall a r. a -> (Reifies Skolem a => r) -> r
reify a k = unsafeCoerce (Magic k :: Magic a r) a

reify2 :: forall a r. a -> (Reifies Skolem a => r) -> r
reify2 a k = unsafeCoerce (Magic k) a

main :: IO ()
main = putStrLn "ok"
