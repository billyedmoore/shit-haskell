{-# LANGUAGE TemplateHaskell #-}
module LookupHelper where

import Language.Haskell.TH

data Widget = MkWidget { widgetId :: Int } deriving Show

helperVal :: Int
helperVal = 123

showLookupType :: String -> Q Exp
showLookupType s = do
  m <- lookupTypeName s
  let desc = case m of
        Nothing -> "Nothing"
        Just n  -> "Just:" ++ nameBase n
  litE (stringL desc)

showLookupVal :: String -> Q Exp
showLookupVal s = do
  m <- lookupValueName s
  let desc = case m of
        Nothing -> "Nothing"
        Just n  -> "Just:" ++ nameBase n
  litE (stringL desc)

useLookedUpVal :: String -> Q Exp
useLookedUpVal s = do
  Just n <- lookupValueName s
  varE n

useLookedUpCon :: String -> Q Exp
useLookedUpCon s = do
  Just n <- lookupValueName s
  conE n

mkConstOfType :: String -> String -> Q Exp -> Q [Dec]
mkConstOfType fnName tyName rhs = do
  Just tn <- lookupTypeName tyName
  let n = mkName fnName
  s <- sigD n (conT tn)
  d <- valD (varP n) (normalB rhs) []
  pure [s, d]

reifyLookedUpType :: String -> Q Exp
reifyLookedUpType s = do
  Just n <- lookupTypeName s
  info <- reify n
  let tag = case info of
        TyConI _ -> "TyConI:" ++ nameBase n
        ClassI _ _ -> "ClassI:" ++ nameBase n
        _ -> "Other"
  litE (stringL tag)

reifyLookedUpCon :: String -> Q Exp
reifyLookedUpCon s = do
  Just n <- lookupValueName s
  info <- reify n
  let tag = case info of
        DataConI _ _ _ -> "DataConI:" ++ nameBase n
        VarI _ _ _ -> "VarI:" ++ nameBase n
        _ -> "Other"
  litE (stringL tag)
