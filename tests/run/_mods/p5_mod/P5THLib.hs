{-# LANGUAGE TemplateHaskell, QualifiedDo, DeriveDataTypeable #-}
module P5THLib
  ( QCounter(..)
  , setCounterDec
  , readCounterExp
  , callTopDeclHelper
  , emitHelperAndInspect
  , spower
  , spowerDo
  ) where

import Data.Data (Typeable)
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addTopDecls, getQ, putQ)
import qualified Language.Haskell.TH.CodeDo as CodeDo

newtype QCounter = QCounter Int deriving (Typeable)

setCounterDec :: Int -> Q [Dec]
setCounterDec n = do
  putQ (QCounter n)
  [d| addedBySplice :: Int -> Int
      addedBySplice x = x * 10 + $(litE (integerL (fromIntegral n)))
    |]

callTopDeclHelper :: Int -> Q Exp
callTopDeclHelper arg = do
  fnName <- newName "topDeclHelper"
  xName  <- newName "x"
  mc <- getQ
  let bonus = case mc of
                Just (QCounter n) -> n
                Nothing           -> 0
  s <- sigD fnName [t| Int -> Int |]
  d <- funD fnName [clause [varP xName] (normalB [| ($(varE xName) + bonus) * 2 |]) []]
  addTopDecls [s, d]
  [| $(varE fnName) arg |]

readCounterExp :: Q Exp
readCounterExp = do
  mc <- getQ
  let v = case mc of
            Just (QCounter n) -> n
            Nothing           -> -1
  litE (integerL (fromIntegral v))

emitHelperAndInspect :: Name -> Name -> Name -> Q Exp
emitHelperAndInspect className opName tyName = do
  insts <- reifyInstances className [ConT ''Int]
  mfix  <- reifyFixity opName
  roles <- reifyRoles tyName
  let nInst = length insts
      fixStr = show mfix
      rolesStr = show roles
      pprStr = pprint (AppE (VarE (mkName "f")) (LitE (IntegerL 7)))
  [| (nInst > 0, fixStr, rolesStr, pprStr) |]

-- Staged power using Typed Template Haskell (Code Q Int)
spower :: Int -> Code Q Int -> Code Q Int
spower 0 _ = [|| 1 ||]
spower 1 x = x
spower n x
  | even n    = [|| let y = $$(spower (n `div` 2) x) in y * y ||]
  | otherwise = [|| $$x * $$(spower (n - 1) x) ||]

-- Typed TH with QualifiedDo (Language.Haskell.TH.CodeDo)
spowerDo :: Int -> Code Q Int -> Code Q Int
spowerDo n x = CodeDo.do
  [|| $$(spower n x) + 1 ||]
