{-# LANGUAGE DeriveFunctor              #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE FunctionalDependencies     #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures             #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE RankNTypes                 #-}
{-# LANGUAGE ScopedTypeVariables        #-}
{-# LANGUAGE TypeFamilies               #-}
-- Regression test for:
-- 1. diagrams-core-1.5.1.2: GeneralizedNewtypeDeriving on a newtype wrapping a function type
--    `newtype Measured n a = Measured { unmeasure :: (n,n,n) -> a }` (eta-reducing `Type::Fun`).
-- 2. darcs-2.18.6: unannotated local `where` helper matching a GADT constructor (`NilFL :: FL p wX wX`)
--    alongside a general clause (`showEffect ps = ...`), keeping `wX ~ wY` local to the `NilFL` clause.
module Main where

import Control.Applicative (liftA2)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))

-- Bug 1: GND on newtype wrapping a function type `(n, n, n) -> a`

class Monad m => MyReader r m | m -> r where
  myAsk :: m r

instance MyReader r ((->) r) where
  myAsk = id

class ArrowTag (f :: Type -> Type) where
  arrowTag :: Proxy f -> String

instance ArrowTag ((->) r) where
  arrowTag _ = "arrow"

class C (f :: Type -> Type) where
  applyWith :: (Int, Int, Int) -> f a -> a

instance C ((->) (Int, Int, Int)) where
  applyWith env g = g env

newtype Measured n a = Measured { unmeasure :: (n, n, n) -> a }
  deriving (Functor, Applicative, Monad, MyReader (n, n, n), ArrowTag)

newtype MeasuredInt a = MeasuredInt { unmeasureInt :: (Int, Int, Int) -> a }
  deriving (Functor, Applicative, Monad, C)

instance Semigroup a => Semigroup (Measured n a) where
  (<>) = liftA2 (<>)

instance Monoid a => Monoid (Measured n a) where
  mempty = pure mempty

testMeasured :: (Int, Int, Int) -> (Int, String, String, Int)
testMeasured env =
  let m1 :: Measured Int [Int]
      m1 = do
        (x, y, z) <- myAsk
        pure [x + y, z]
      m2 :: Measured Int [Int]
      m2 = fmap (map (* 2)) m1
      m3 :: Measured Int [Int]
      m3 = m1 <> m2 <> mempty
      mi :: MeasuredInt Int
      mi = do
        a <- MeasuredInt (\(x, y, _) -> x + y)
        b <- pure 10
        pure (a + b)
  in ( sum (unmeasure m3 env)
     , arrowTag (Proxy :: Proxy (Measured Int))
     , show (unmeasure m3 env)
     , applyWith env mi
     )

-- Bug 2: Unannotated GADT helper (`showEffect NilFL = ...; showEffect ps = ...`)

data FL p wX wY where
  NilFL :: FL p wX wX
  (:>:) :: p wX wY -> FL p wY wZ -> FL p wX wZ

infixr 5 :>:

mapFL :: (forall wA wB. p wA wB -> a) -> FL p wX wY -> [a]
mapFL _ NilFL = []
mapFL f (x :>: xs) = f x : mapFL f xs

data Prim wX wY where
  Prim :: String -> Prim wX wY

data RepoPatch p wX wY where
  Normal     :: p wX wY -> RepoPatch p wX wY
  Conflictor :: FL p wX wY -> String -> RepoPatch p wX wY

data ShowFmt = ForDisplay | ForStorage

showPrim :: ShowFmt -> Prim wX wY -> String
showPrim ForDisplay (Prim s) = s
showPrim ForStorage (Prim s) = "<" ++ s ++ ">"

showRepoPatch :: forall wX wY. ShowFmt -> RepoPatch Prim wX wY -> String
showRepoPatch fmt rp =
  case rp of
    Normal p -> showPrim fmt p
    Conflictor r ctx ->
      case fmt of
        ForStorage -> "conflictor " ++ showContent r ctx
        ForDisplay -> "display " ++ showContent r ctx
  where
    showContent r ctx = showEffect r ++ " " ++ ctx
    showEffect NilFL = "[]"
    showEffect ps = "[" ++ unwords (mapFL (showPrim fmt) ps) ++ "]"

-- Top-level unannotated function clauses matching `NilFL` + wildcard (exercises `fun_clauses_body`
-- directly without `MonoLocalBinds` deferral).
isEmptyTop NilFL = True
isEmptyTop _     = False

-- Also test bare-meta pre-shaping when the fallback clause does not constrain `FL` at all
-- (both in function clauses and in a `case` expression), and when `showEffect` is declared
-- before `showContent`, called with distinct rigid `wX` and `wY`.
checkEmptyDistinct :: forall wX wY. FL Prim wX wY -> (Bool, Bool, Bool, String)
checkEmptyDistinct xs = (isEmptyClauses xs, isEmptyCase xs, isEmptyTop xs, showWrap xs)
  where
    showEff NilFL = "empty"
    showEff ps    = unwords (mapFL (showPrim ForDisplay) ps)
    showWrap ps   = "(" ++ showEff ps ++ ")"
    isEmptyClauses NilFL = True
    isEmptyClauses _     = False
    isEmptyCase ys = case ys of
      NilFL -> True
      _     -> False

data W0
data W1
data W2

main :: IO ()
main = do
  print (testMeasured (1, 2, 3))
  let p1 :: Prim W0 W1
      p1 = Prim "a"
      p2 :: Prim W1 W2
      p2 = Prim "b"
      flNonEmpty :: FL Prim W0 W2
      flNonEmpty = p1 :>: p2 :>: NilFL
      flEmpty :: FL Prim W0 W0
      flEmpty = NilFL
  putStrLn (showRepoPatch ForStorage (Conflictor flEmpty "ctx0"))
  putStrLn (showRepoPatch ForStorage (Conflictor flNonEmpty "ctx1"))
  putStrLn (showRepoPatch ForDisplay (Conflictor flNonEmpty "ctx2"))
  print (checkEmptyDistinct flEmpty)
  print (checkEmptyDistinct flNonEmpty)
