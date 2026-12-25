{-# LANGUAGE TemplateHaskell, TypeFamilies #-}
module Main where

import Language.Haskell.TH
import TFLib

type family LocClosed a b where
  LocClosed Int  Bool = String
  LocClosed Char a    = Maybe a
  LocClosed a    b    = (a, b)

type family LocOpen a
type instance LocOpen Int    = String
type instance LocOpen Bool   = Int
type instance LocOpen Double = Bool

$(pure [])

main :: IO ()
main = do
  let summarize :: Info -> String
      summarize info = case info of
        FamilyI (ClosedTypeFamilyD (TypeFamilyHead n tvbs _ _) eqns) insts ->
          "closed:" ++ nameBase n ++ ":arity=" ++ show (length tvbs)
            ++ ":eqns=" ++ show (length eqns) ++ ":insts=" ++ show (length insts)
        FamilyI (OpenTypeFamilyD (TypeFamilyHead n tvbs _ _)) insts ->
          "open:" ++ nameBase n ++ ":arity=" ++ show (length tvbs)
            ++ ":insts=" ++ show (length insts)
        other -> "unexpected:" ++ show other
  let _ = summarize -- keep helper signature checked at runtime too
  putStrLn $(do
    info <- reify ''ImpClosed
    case info of
      FamilyI (ClosedTypeFamilyD (TypeFamilyHead n tvbs _ _) eqns) insts ->
        stringE ("closed:" ++ nameBase n ++ ":arity=" ++ show (length tvbs)
          ++ ":eqns=" ++ show (length eqns) ++ ":insts=" ++ show (length insts))
      _ -> fail "expected ClosedTypeFamilyD for ImpClosed")
  putStrLn $(do
    info <- reify ''ImpOpen
    case info of
      FamilyI (OpenTypeFamilyD (TypeFamilyHead n tvbs _ _)) insts ->
        stringE ("open:" ++ nameBase n ++ ":arity=" ++ show (length tvbs)
          ++ ":insts=" ++ show (length insts))
      _ -> fail "expected OpenTypeFamilyD for ImpOpen")
  putStrLn $(do
    info <- reify ''LocClosed
    case info of
      FamilyI (ClosedTypeFamilyD (TypeFamilyHead n tvbs _ _) eqns) insts ->
        stringE ("closed:" ++ nameBase n ++ ":arity=" ++ show (length tvbs)
          ++ ":eqns=" ++ show (length eqns) ++ ":insts=" ++ show (length insts))
      _ -> fail "expected ClosedTypeFamilyD for LocClosed")
  putStrLn $(do
    info <- reify ''LocOpen
    case info of
      FamilyI (OpenTypeFamilyD (TypeFamilyHead n tvbs _ _)) insts ->
        stringE ("open:" ++ nameBase n ++ ":arity=" ++ show (length tvbs)
          ++ ":insts=" ++ show (length insts))
      _ -> fail "expected OpenTypeFamilyD for LocOpen")
