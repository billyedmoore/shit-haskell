{-# LANGUAGE DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}
module Main where

import Data.Kind (Type)

data Dir = L | R
data Method (d :: Dir) = ML | MR

data Tag (d :: Dir) where
  TagL :: Int -> Tag 'L
  TagR :: String -> Tag 'R

type SMethod :: forall (d :: Dir). Method d -> Type
data SMethod m where
  SML :: SMethod ('ML :: Method 'L)
  SMR :: SMethod ('MR :: Method 'R)

useRefined :: forall (d :: Dir) (m :: Method d). SMethod m -> Tag d -> String
useRefined SML (TagL n) = "L:" ++ show n
useRefined SMR (TagR s) = "R:" ++ s

data Method2 (d :: Dir) where
  M2L :: Method2 'L
  M2R :: Method2 'R
  M2Any :: Method2 d

type SMethod2 :: forall (d :: Dir). Method2 d -> Type
data SMethod2 m where
  SM2L :: SMethod2 'M2L
  SM2R :: SMethod2 'M2R
  SM2Any :: SMethod2 'M2Any

data SDir (d :: Dir) where
  SL :: SDir 'L
  SR :: SDir 'R
  SBoth :: SDir d

dirOf :: forall (d :: Dir) (m :: Method2 d). SMethod2 m -> SDir d
dirOf SM2L = SL
dirOf SM2R = SR
dirOf SM2Any = SBoth

showDir :: SDir d -> String
showDir SL = "L"
showDir SR = "R"
showDir SBoth = "Both"

-- Kind-only (`!used && in_kind`) variable `d` refined inside GADT branches and
-- used in scoped type annotations within each branch.
scopedKindOnly :: forall (d :: Dir) (m :: Method d). SMethod m -> String
scopedKindOnly sm = case sm of
  SML ->
    let t = TagL 7 :: Tag d
    in case t of TagL n -> "scoped-L:" ++ show n
  SMR ->
    let t = TagR "hi" :: Tag d
    in case t of TagR s -> "scoped-R:" ++ s

scopedKindOnly2 :: forall (d :: Dir) (m :: Method2 d). SMethod2 m -> String
scopedKindOnly2 sm = case sm of
  SM2L -> showDir (SL :: SDir d)
  SM2R -> showDir (SR :: SDir d)
  SM2Any -> showDir (SBoth :: SDir d)

main :: IO ()
main = do
  putStrLn (useRefined SML (TagL 42))
  putStrLn (useRefined SMR (TagR "ok"))
  putStrLn (showDir (dirOf SM2L))
  putStrLn (showDir (dirOf SM2R))
  putStrLn (showDir (dirOf (SM2Any :: SMethod2 ('M2Any :: Method2 'L))))
  putStrLn (scopedKindOnly SML)
  putStrLn (scopedKindOnly SMR)
  putStrLn (scopedKindOnly2 SM2L)
  putStrLn (scopedKindOnly2 SM2R)
  putStrLn (scopedKindOnly2 (SM2Any :: SMethod2 ('M2Any :: Method2 'L)))
