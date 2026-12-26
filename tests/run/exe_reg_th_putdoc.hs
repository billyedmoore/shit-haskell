{-# LANGUAGE TemplateHaskell #-}
-- Regression test for `qPutDoc` / `qGetDoc` (`putDoc`, `getDoc`, `withDecDoc`)
-- in `Quasi IO` (e.g. sbv's `mkSymbolic` using `withDecDoc` / `putDoc`).
module Main where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax (DocLoc (..), getDoc, putDoc)

-- `withDecDoc` registers a module finalizer calling `qPutDoc (DeclDoc nm) doc`.
$(do
  d <- withDecDoc "documented value" $
         valD (varP (mkName "docVal")) (normalB [| 42 :: Int |]) []
  pure [d])

-- Direct `putDoc` + `getDoc` round-trip (insert, update, missing) in a splice.
modDocRoundTrip :: (Maybe String, Maybe String, Maybe String)
modDocRoundTrip = $(do
  before <- getDoc ModuleDoc
  putDoc ModuleDoc "first module doc"
  first <- getDoc ModuleDoc
  putDoc ModuleDoc "updated module doc"
  updated <- getDoc ModuleDoc
  [| (before, first, updated) |])

-- `putDoc` / `getDoc` on a declaration and argument location.
helperFn :: Int -> Int
helperFn x = x + 1

declAndArgDocs :: (Maybe String, Maybe String, Maybe String)
declAndArgDocs = $(do
  putDoc (DeclDoc 'helperFn) "helper function doc"
  putDoc (ArgDoc 'helperFn 0) "first arg doc"
  d <- getDoc (DeclDoc 'helperFn)
  a0 <- getDoc (ArgDoc 'helperFn 0)
  a1 <- getDoc (ArgDoc 'helperFn 1)
  [| (d, a0, a1) |])

main :: IO ()
main = do
  print docVal
  print modDocRoundTrip
  print declAndArgDocs
  print (helperFn 41)
