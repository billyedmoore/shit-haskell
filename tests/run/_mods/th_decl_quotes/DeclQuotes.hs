{-# LANGUAGE TemplateHaskell, GADTs, DerivingStrategies, DerivingVia,
             GeneralizedNewtypeDeriving, StandaloneDeriving, TypeFamilies,
             FunctionalDependencies, FlexibleInstances, MultiParamTypeClasses #-}
module DeclQuotes where

import Data.Monoid (Sum(..))
import Language.Haskell.TH

mkEmpty :: Q [Dec]
mkEmpty = [d| |]

mkFuncs :: Int -> Q [Dec]
mkFuncs delta = [d|
  addDelta :: Int -> Int
  addDelta x = x + delta

  classify :: Int -> String
  classify 0 = "zero"
  classify n
    | n < 0     = "neg"
    | otherwise = label
    where label = "pos:" ++ show n

  pairVal :: (Int, Int)
  pairVal = (10, 20)

  (firstVal, secondVal) = pairVal
  |]

mkTypes :: Q [Dec]
mkTypes = [d|
  data Box a = Box { unBox :: a, boxTag :: !Int }
    deriving stock (Show, Eq)

  newtype Score = Score { getScore :: Int }
    deriving stock (Show, Eq)
    deriving newtype (Num)

  newtype Tally = Tally Int
    deriving stock (Show, Eq)
    deriving (Semigroup, Monoid) via (Sum Int)

  type BoxPair a = (Box a, Box a)

  data Vec2 = Int :*: Int
    deriving (Show, Eq)

  infixl 6 <+>
  (<+>) :: Vec2 -> Vec2 -> Vec2
  (a :*: b) <+> (c :*: d) = (a + c) :*: (b + d)

  mapBox :: (a -> b) -> Box a -> Box b
  mapBox f b = Box { unBox = f (unBox b), boxTag = boxTag b }

  bumpTag :: Box a -> Box a
  bumpTag b = b { boxTag = boxTag b + 1 }
  |]

mkGadt :: Q [Dec]
mkGadt = [d|
  data Expr a where
    LitInt :: Int -> Expr Int
    LitBool :: Bool -> Expr Bool
    Add :: Expr Int -> Expr Int -> Expr Int
    If :: Expr Bool -> Expr a -> Expr a -> Expr a

  evalExpr :: Expr a -> a
  evalExpr (LitInt n) = n
  evalExpr (LitBool b) = b
  evalExpr (Add x y) = evalExpr x + evalExpr y
  evalExpr (If c t e) = if evalExpr c then evalExpr t else evalExpr e
  |]

mkClassAndInst :: Name -> Q [Dec]
mkClassAndInst ty = [d|
  class Describe a where
    describe :: a -> String
    describe _ = "default-desc"

  instance Describe Int where
    describe n = "int:" ++ show n

  instance Describe $(conT ty) where
    describe _ = "custom-tag"

  class Extract c e | c -> e where
    extract :: c -> e

  instance Extract [a] (Maybe a) where
    extract [] = Nothing
    extract (x : _) = Just x
  |]

mkFamilies :: Q [Dec]
mkFamilies = [d|
  type family ElemOf a where
    ElemOf [a] = a
    ElemOf (Maybe a) = a

  type family OpenF a
  type instance OpenF Int = String
  type instance OpenF Bool = Int

  firstElem :: [a] -> ElemOf [a]
  firstElem (x : _) = x
  firstElem [] = error "empty"

  openInt :: OpenF Int
  openInt = "from-open-family"
  |]

mkStandaloneDeriv :: Name -> Q [Dec]
mkStandaloneDeriv ty = [d|
  deriving stock instance Show $(conT ty)
  |]

mkWithInnerSplices :: Int -> Q [Dec]
mkWithInnerSplices k = [d|
  splicedFn :: (Int, Int) -> Int
  splicedFn $([p| (a, b) |]) = $([| a + b + k |])
  |]
