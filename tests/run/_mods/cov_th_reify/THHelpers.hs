{-# LANGUAGE TemplateHaskell #-}
module THHelpers where

import Language.Haskell.TH

class ImportedCls a where
  impMethod :: a -> Int
instance ImportedCls Int where impMethod = id
instance ImportedCls Bool where impMethod b = if b then 1 else 0

describeName :: Name -> Q Exp
describeName n = do
  info <- reify n
  let tag = case info of
        TyConI (DataD _ _ _ _ cons _) -> "Data:" ++ show (length cons)
        TyConI (NewtypeD _ _ _ _ _ _) -> "Newtype"
        ClassI (ClassD _ _ _ _ decs) insts -> "Class:" ++ show (length decs) ++ ":" ++ show (length insts)
        FamilyI (OpenTypeFamilyD _) insts -> "OpenTF:" ++ show (length insts)
        FamilyI (ClosedTypeFamilyD _ eqs) _ -> "ClosedTF:" ++ show (length eqs)
        FamilyI (DataFamilyD _ _ _) insts -> "DataFam:" ++ show (length insts)
        VarI _ _ _ -> "Var"
        _ -> "Other"
  litE (stringL tag)

checkFixity :: Name -> Q Exp
checkFixity n = do
  fx <- reifyFixity n
  litE (stringL (show fx))

checkIsInst :: Name -> TypeQ -> Q Exp
checkIsInst cls tyQ = do
  ty <- tyQ
  ok <- isInstance cls [ty]
  conE (if ok then 'True else 'False)

hygienicDouble :: ExpQ -> ExpQ
hygienicDouble e = do
  x <- newName "x"
  lamE [varP x] [| $(varE x) + $(e) |]
