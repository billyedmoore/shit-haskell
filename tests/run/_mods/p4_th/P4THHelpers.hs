{-# LANGUAGE TemplateHaskell, RoleAnnotations, TypeFamilies, DataKinds #-}
module P4THHelpers where

import qualified Data.Kind as K
import Language.Haskell.TH
import Language.Haskell.TH.Syntax

-- Used for splice contexts
mkConstExp :: Int -> Q Exp
mkConstExp n = [| n * 10 + 1 |]

mkPairPat :: Q Pat
mkPairPat = [p| (a, b) |]

mkIntPairTy :: Q Type
mkIntPairTy = [t| (Int, Int) |]

mkHelperDec :: Q [Dec]
mkHelperDec = [d| generatedAdd :: Int -> Int -> Int; generatedAdd x y = x + y + 100 |]

-- Typed TH combinators
tAdd :: Code Q Int -> Code Q Int -> Code Q Int
tAdd x y = [|| $$x + $$y ||]

tPow :: Int -> Code Q Int -> Code Q Int
tPow 0 _ = [|| 1 ||]
tPow n x = [|| $$x * $$(tPow (n - 1) x) ||]

-- Reification targets
type role RoleDemo nominal representational phantom
data RoleDemo (a :: K.Type) (b :: K.Type) (c :: K.Type) = RoleDemo a b deriving Show

data ReifyADT = RC1 Int | RC2 { rField :: String } deriving Show
newtype ReifyNew = ReifyNew Int
type ReifySyn a = (a, Int)
class ReifyCls a where
  reifyMethod :: a -> Int
instance ReifyCls Int where
  reifyMethod = id
type family OpenTF a
type instance OpenTF Int = Bool
type family ClosedTF a where
  ClosedTF Int = String
  ClosedTF _   = ()
data family DataFam a
data instance DataFam Int = DFInt Int

reifyVal :: Int
reifyVal = 42

-- Hygiene test: binds a fresh `x` that must not capture caller's `x`
hygienicWrap :: Q Exp -> Q Exp
hygienicWrap body = do
  nx <- newName "x"
  lamE [varP nx] [| $(varE nx) + $(body) |]

-- Q state + addTopDecls + location + addModFinalizer
newtype Counter = Counter Int

genStateAndFinalizer :: Q [Dec]
genStateAndFinalizer = do
  loc <- location
  putQ (Counter 7)
  mc <- getQ
  let n = case mc of Just (Counter k) -> k; Nothing -> 0
      mname = loc_module loc
  addTopDecls =<< [d| addedByTopDecls :: Int; addedByTopDecls = 55 |]
  addModFinalizer (putQ (Counter (n + 1)))
  [d| thLocMod :: String; thLocMod = mname
      thQCount :: Int; thQCount = n |]
