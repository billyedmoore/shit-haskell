{-# LANGUAGE TemplateHaskell, TypeFamilies #-}
module THLib where

import Language.Haskell.TH
import HiddenCls (Hidden)

data Shape = Circle Int | Rect Int Int | Point deriving (Eq, Show)

class Tag a where
  tagVal :: a -> Int

instance Tag Int where
  tagVal x = x

instance Tag Bool where
  tagVal b = if b then 1 else 0

type family Mapped a where
  Mapped Int = Bool
  Mapped a   = Int

reifySummary :: Name -> Name -> Name -> Q Exp
reifySummary dtName clsName famName = do
  i1 <- reify dtName
  let nCons = case i1 of
        TyConI (DataD _ _ _ _ cs _)   -> length cs
        TyConI (NewtypeD _ _ _ _ _ _) -> 1
        _                             -> -1
  i2 <- reify clsName
  let nInsts = case i2 of
        ClassI _ insts -> length insts
        _              -> -1
  i3 <- reify famName
  let isFam = case i3 of
        FamilyI _ _ -> True
        _           -> False
  showInsts <- reifyInstances ''Show [ConT ''Int]
  let hasShow = not (null showInsts)
  hiddenInsts <- reifyInstances ''Hidden [ConT ''Int]
  let hasHidden = not (null hiddenInsts)
  eqName <- lookupTypeName "Eq"
  hasEq <- case eqName of
    Just n  -> not . null <$> reifyInstances n [ConT ''Int]
    Nothing -> pure False
  [| (nCons, nInsts, isFam, hasShow, hasHidden, hasEq) |]
