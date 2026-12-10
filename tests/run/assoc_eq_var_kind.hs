{-# LANGUAGE DataKinds, GADTs, TypeFamilies, KindSignatures, ScopedTypeVariables, PolyKinds, FlexibleContexts, TypeOperators, UndecidableInstances, FlexibleInstances #-}
-- An associated type equation's variable has the kind its instance fixes: `MkLink (sym :> sub)`
-- (`KnownSymbol sym`) is not an equation for `MkLink (QueryParam' .. :> sub)` (servant's links).
import Data.Proxy
import Data.Kind (Type)
import Data.Type.Bool (If)
import GHC.TypeLits

data SBool (b :: Bool) where
  STrue :: SBool 'True
  SFalse :: SBool 'False

class SBoolI b where sbool :: SBool b
instance SBoolI 'True where sbool = STrue
instance SBoolI 'False where sbool = SFalse

data Required
data Optional
type FoldRequired mods = FoldRequired' 'False mods
type family FoldRequired' (acc :: Bool) (mods :: [Type]) :: Bool where
  FoldRequired' acc '[] = acc
  FoldRequired' acc (Required ': mods) = FoldRequired' 'True mods
  FoldRequired' acc (Optional ': mods) = FoldRequired' 'False mods
  FoldRequired' acc (mod ': mods) = FoldRequired' acc mods

data (path :: k) :> (a :: Type)
infixr 4 :>
data QueryParam' (mods :: [Type]) (sym :: Symbol) (a :: Type)
data End

newtype Link = Link [String] deriving Show
addQueryParam :: String -> Link -> Link
addQueryParam p (Link ps) = Link (p : ps)

class ToP a where toP :: a -> String
instance ToP Int where toP = show

class HasLink endpoint where
  type MkLink endpoint (a :: Type)
  toLink :: (Link -> a) -> Proxy endpoint -> Link -> MkLink endpoint a

instance HasLink End where
  type MkLink End a = a
  toLink toA _ = toA

instance (KnownSymbol sym, HasLink sub) => HasLink (sym :> sub) where
  type MkLink (sym :> sub) a = MkLink sub a
  toLink toA _ l = toLink toA (Proxy :: Proxy sub) (addQueryParam (symbolVal (Proxy :: Proxy sym)) l)

instance (KnownSymbol sym, ToP v, HasLink sub, SBoolI (FoldRequired mods))
    => HasLink (QueryParam' mods sym v :> sub) where
  type MkLink (QueryParam' mods sym v :> sub) a = If (FoldRequired mods) v (Maybe v) -> MkLink sub a
  toLink toA _ l mv =
    toLink toA (Proxy :: Proxy sub) $
      case sbool :: SBool (FoldRequired mods) of
        STrue -> (addQueryParam . (k ++) . toP) mv l
        SFalse -> maybe id (addQueryParam . (k ++) . toP) mv l
    where
      k :: String
      k = symbolVal (Proxy :: Proxy sym)

main :: IO ()
main = do
  print (toLink id (Proxy :: Proxy (QueryParam' '[Required] "a" Int :> End)) (Link []) 5)
  print (toLink id (Proxy :: Proxy ("p" :> QueryParam' '[] "b" Int :> End)) (Link []) (Just 3))
