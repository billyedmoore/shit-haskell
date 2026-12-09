{-# LANGUAGE AllowAmbiguousTypes, DataKinds, FlexibleContexts, FlexibleInstances, FunctionalDependencies, ScopedTypeVariables, TypeFamilies, TypeOperators, UndecidableInstances, TypeApplications, DeriveGeneric, KindSignatures, RankNTypes #-}
-- A closed family whose argument is an unreduced family application: the argument may still
-- match an earlier equation (generic-lens-lite's `Alt (HasFieldPred n l) r` in haskell-ci,
-- massiv's `Ix (n - 1)`).
import Data.Kind (Type)
import Data.Proxy
import GHC.TypeLits (Symbol, Nat, type (-))
import GHC.Generics
import Data.Functor.Identity
import Data.Functor.Const

type Lens' r a = forall f. Functor f => (a -> f a) -> r -> f r

class HasField (name :: Symbol) r a | name r -> a where
  field__ :: Proxy name -> Lens' r a

instance (Generic r, HasFieldPred name (Rep r) ~ 'Just a, GField name (Rep r) a) => HasField name r a where
  field__ pname f s = fmap to (gfield pname f (from s))

field :: forall (name :: Symbol) r a f. (HasField name r a, Functor f) => (a -> f a) -> r -> f r
field = field__ (Proxy :: Proxy name)

class (HasFieldPred name f ~ 'Just a) => GField (name :: Symbol) f a | name f -> a where
  gfield :: Proxy name -> Lens' (f ()) a
instance (GFieldProd name f a, i ~ C, HasFieldPred name f ~ 'Just a) => GField name (M1 D c (M1 i c' f)) a where
  gfield pname f (M1 (M1 x)) = fmap (M1 . M1) (gfieldprod pname f x)

class (HasFieldPred name f ~ 'Just a) => GFieldProd (name :: Symbol) f a | name f -> a where
  gfieldprod :: Proxy name -> Lens' (f ()) a
instance (c ~ 'MetaSel ('Just name) u s l, f ~ Rec0 a, i ~ S) => GFieldProd name (M1 i c f) a where
  gfieldprod _ f (M1 (K1 x)) = fmap (M1 . K1) (f x)
instance GFieldProd' name f g (HasFieldPred name f) a => GFieldProd name (f :*: g) a where
  gfieldprod = gfieldprod' (Proxy :: Proxy (HasFieldPred name f))

class (HasFieldPred name (f :*: g) ~ 'Just a) => GFieldProd' (name :: Symbol) f g (res :: Maybe Type) a where
  gfieldprod' :: Proxy res -> Proxy name -> Lens' ((f :*: g) ()) a
instance (a ~ a', GFieldProd name f a', HasFieldPred name (f :*: g) ~ 'Just a) => GFieldProd' name f g ('Just a') a where
  gfieldprod' _ pname f (x :*: y) = fmap (:*: y) (gfieldprod pname f x)
instance (a ~ a', GFieldProd name g a', HasFieldPred name (f :*: g) ~ 'Just a) => GFieldProd' name f g 'Nothing a where
  gfieldprod' _ pname f (x :*: y) = fmap (x :*:) (gfieldprod pname f y)

type family Alt (m1 :: Maybe Type) (m2 :: Maybe Type) :: Maybe Type where
  Alt ('Just a) _ = 'Just a
  Alt _ b = b

type family HasFieldPred (field :: Symbol) f :: Maybe Type where
  HasFieldPred field (S1 ('MetaSel ('Just field) _ _ _) (Rec0 t)) = 'Just t
  HasFieldPred field (S1 _ _) = 'Nothing
  HasFieldPred field (l :*: r) = Alt (HasFieldPred field l) (HasFieldPred field r)
  HasFieldPred field (C1 _ f) = HasFieldPred field f
  HasFieldPred field (D1 _ f) = HasFieldPred field f

data Rec = Rec { f1 :: String, f2 :: Int, f3 :: Bool, f4 :: [String], f5 :: Bool, f6 :: Bool, f7 :: Bool, f8 :: Bool, f9 :: Bool, f10 :: Bool }
  deriving (Show, Generic)

view :: ((a -> Const a a) -> r -> Const a r) -> r -> a
view l = getConst . l Const

over :: ((a -> Identity a) -> r -> Identity r) -> (a -> a) -> r -> r
over l g = runIdentity . l (Identity . g)

mk :: Bool -> Rec
mk b = Rec "n" 1 b [] b b b b b b

main :: IO ()
main = do
  let r = mk False
  print (view (field @"f1") r, view (field @"f2") r, view (field @"f10") r, view (field @"f9") r)
  print (over (field @"f10") not r)
  print (over (field @"f1") (++ "!") r)
  print ixs

type family Ix (n :: Nat) where
  Ix 0 = ()
  Ix 1 = Int
  Ix n = [Ix (n - 1)]

ixs :: Ix 3
ixs = [[5, 6]]
