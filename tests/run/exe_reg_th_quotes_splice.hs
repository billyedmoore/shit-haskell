{-# LANGUAGE TemplateHaskellQuotes #-}
-- Regression test for TemplateHaskellQuotes allowing splices nested inside TH quotes
-- (e.g., pcre2's `[t| Ptr $(conT blockName) -> IO $(fieldTypeQ) |]`).
module Main where

import Foreign.Ptr (Ptr)
import Language.Haskell.TH

getter :: String -> Q Type -> Q Type
getter blockSuffix fieldTypeQ = do
  let blockName = mkName $ "Pcre2_" ++ blockSuffix
  [t| Ptr $(conT blockName) -> IO $(fieldTypeQ) |]

mkExpr :: Q Exp -> Q Type -> Q Exp
mkExpr e t = [| id $(e) :: $(t) |]

mkPat :: Q Pat -> Q Pat
mkPat p = [p| Just $(p) |]

mkDecls :: Q Type -> Q Exp -> Q [Dec]
mkDecls t e =
  [d|
    val :: $(t)
    val = $(e)
  |]

-- Unparenthesized variable splice `$t` inside type quote and nested quote-in-splice-in-quote.
mkSimple :: Q Type -> Q Type
mkSimple t = [t| Maybe $t -> $( [t| IO $t |] ) |]

showTy :: Type -> String
showTy (AppT (AppT ArrowT a) b) = "(" ++ showTy a ++ " -> " ++ showTy b ++ ")"
showTy (AppT f x) = "(" ++ showTy f ++ " " ++ showTy x ++ ")"
showTy (ConT n) = nameBase n
showTy (VarT n) = nameBase n
showTy _ = "<other>"

main :: IO ()
main = do
  t1 <- runQ (getter "compile_context" [t| Int |])
  t2 <- runQ (mkSimple [t| Bool |])
  e1 <- runQ (mkExpr [| 41 :: Int |] [t| Int |])
  p1 <- runQ (mkPat [p| x |])
  ds <- runQ (mkDecls [t| Int |] [| 7 |])
  putStrLn (showTy t1)
  putStrLn (showTy t2)
  case e1 of
    SigE (AppE (VarE fn) (SigE (LitE (IntegerL 41)) tInner)) tOuter ->
      putStrLn (nameBase fn ++ ":" ++ showTy tInner ++ ":" ++ showTy tOuter)
    _ -> putStrLn "unexpected expr"
  case p1 of
    ConP con [] [VarP v] -> putStrLn (nameBase con ++ ":" ++ nameBase v)
    _ -> putStrLn "unexpected pat"
  case ds of
    [SigD s ty, ValD (VarP v) (NormalB (LitE (IntegerL 7))) []] ->
      putStrLn (nameBase s ++ ":" ++ showTy ty ++ ":" ++ nameBase v)
    _ -> putStrLn "unexpected decls"
