{-# LANGUAGE TemplateHaskell #-}
-- lookupTypeName and lookupValueName for Prelude, imported, qualified, local top-level,
-- and local expression-bound names, plus passing looked-up names to conT/varE/conE/reify.
module Main where

import LookupHelper
import qualified LookupHelper as LH
import Prelude
import qualified Prelude as P

data SameName = SameName Int deriving Show

localTop :: Int
localTop = 50

$(mkConstOfType "generatedInt" "Int" [| 42 |])
$(mkConstOfType "generatedSame" "SameName" [| SameName 9 |])

withParam :: Int -> Int
withParam p = $(useLookedUpVal "p") + 1

withLet :: Int
withLet =
  let loc = 77 :: Int
  in $(useLookedUpVal "loc")

withWhere :: Int
withWhere = $(useLookedUpVal "wvar")
  where wvar = 88 :: Int

withCase :: Maybe Int -> Int
withCase m = case m of
  Just cv -> $(useLookedUpVal "cv")
  Nothing -> 0

withLam :: Int -> Int
withLam = \lv -> $(useLookedUpVal "lv") * 2

main :: IO ()
main = do
  -- Type lookups (unqualified, qualified, missing, wrong namespace)
  putStrLn $(showLookupType "Int")
  putStrLn $(showLookupType "P.Bool")
  putStrLn $(showLookupType "Widget")
  putStrLn $(showLookupType "LH.Widget")
  putStrLn $(showLookupType "SameName")
  putStrLn $(showLookupType "Show")
  putStrLn $(showLookupType "NoSuchTypeXYZ")
  putStrLn $(showLookupType "not")
  putStrLn $(showLookupType "Just")
  -- Value lookups (unqualified, qualified, constructor, field, local top, missing, wrong namespace)
  putStrLn $(showLookupVal "not")
  putStrLn $(showLookupVal "P.length")
  putStrLn $(showLookupVal "Just")
  putStrLn $(showLookupVal "MkWidget")
  putStrLn $(showLookupVal "LH.helperVal")
  putStrLn $(showLookupVal "widgetId")
  putStrLn $(showLookupVal "SameName")
  putStrLn $(showLookupVal "localTop")
  putStrLn $(showLookupVal "noSuchVarXYZ")
  putStrLn $(showLookupVal "Int")
  putStrLn $(showLookupVal "Show")
  -- Using looked-up names in expressions and declarations
  print generatedInt
  print generatedSame
  print ($(useLookedUpVal "localTop") :: Int)
  print ($(useLookedUpCon "SameName") (3 :: Int))
  print ($(useLookedUpVal "not") False)
  -- Local variable lookup in function, let, where, case, lambda, do
  print (withParam 9, withLet, withWhere, withCase (Just 12), withLam 6)
  doVar <- pure (33 :: Int)
  print ($(useLookedUpVal "doVar") :: Int)
  -- Reifying looked-up names (type vs constructor with same name, plus class)
  putStrLn $(reifyLookedUpType "SameName")
  putStrLn $(reifyLookedUpCon "SameName")
  putStrLn $(reifyLookedUpType "Widget")
  putStrLn $(reifyLookedUpType "Show")
