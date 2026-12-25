{-# LANGUAGE TemplateHaskell #-}
module GenHelpers (conCount, fieldNames, mkTagFn, typedStep) where

import Language.Haskell.TH

conCount :: Name -> Q Exp
conCount t = do
  info <- reify t
  n <- case info of
    TyConI (DataD _ _ _ _ cons _) -> pure (toInteger (length cons))
    TyConI (NewtypeD _ _ _ _ _ _) -> pure 1
    _                             -> fail "conCount: expected data/newtype"
  litE (integerL n)

fieldNames :: Name -> Q Exp
fieldNames t = do
  info <- reify t
  case info of
    TyConI (DataD _ _ _ _ [RecC _ fields] _) ->
      listE [stringE (nameBase f) | (f, _, _) <- fields]
    _ -> fail "fieldNames: expected single-constructor record"

mkTagFn :: Name -> Q [Dec]
mkTagFn t = do
  info <- reify t
  case info of
    TyConI (DataD _ tn _ _ cons _) -> do
      let fnName = mkName ("tagOf_" ++ nameBase tn)
          mkClause (NormalC cn args) =
            clause [conP cn (replicate (length args) wildP)] (normalB (stringE (nameBase cn))) []
          mkClause (RecC cn fields) =
            clause [conP cn (replicate (length fields) wildP)] (normalB (stringE (nameBase cn))) []
          mkClause _ = fail "mkTagFn: unsupported constructor"
      clauses <- mapM mkClause cons
      pure [FunD fnName clauses]
    _ -> fail "mkTagFn: expected data type"

typedStep :: Code Q (Int -> Int)
typedStep = [|| \x -> x * 2 + 1 ||]
