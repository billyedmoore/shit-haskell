{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoMonoLocalBinds #-}
-- Regression test for darcs-2.18.6 `src/Darcs/Patch/Match.hs:436`:
-- `No instance for 'Ident p' arising from a use of 'ident'`.
-- Under `NoMonoLocalBinds`, an unsigned `where`-binding `tm (Sealed2 p) = ... piTag (ident p) ...`
-- emits both `Ident p` and a deferred type-family equality `PatchId p ~ PatchInfo`.
-- `infer_group` must quantify the deferred equality into `tm`'s inferred scheme
-- `forall p. (Ident p, PatchId p ~ PatchInfo) => Sealed2 p -> Bool` rather than pinning `p`
-- monomorphic and floating `Ident p` out of the rank-2 `MatchFun tm` argument.
module Main where

import Data.Kind (Type)
import Data.List (isInfixOf)

data Sealed2 a where
  Sealed2 :: !(a wX wY) -> Sealed2 a

seal2 :: a wX wY -> Sealed2 a
seal2 = Sealed2

data PatchInfo = PatchInfo
  { piName :: String
  , piTag :: Maybe String
  }
  deriving (Eq, Ord, Show)

type family PatchId (p :: Type -> Type -> Type)

class Ord (PatchId p) => Ident p where
  ident :: p wX wY -> PatchId p

class Apply p where
  applyTag :: p wX wY -> String

class PatchInspect p where
  inspectTag :: p wX wY -> String

type Matchable p =
  ( Apply p
  , PatchInspect p
  , Ident p
  , PatchId p ~ PatchInfo
  )

data MatchFun = MatchFun (forall p. Matchable p => Sealed2 p -> Bool)

data Matcher = MATCH String MatchFun

makeMatcher :: String -> MatchFun -> Matcher
makeMatcher = MATCH

applyMatcher :: Matchable p => Matcher -> p wX wY -> Bool
applyMatcher (MATCH _ (MatchFun m)) = m . seal2

-- Direct lambda inside MatchFun (baseline).
namematch :: String -> MatchFun
namematch r = MatchFun $ \(Sealed2 hp) -> r `isInfixOf` piName (ident hp)

-- Exact darcs `tagmatch` pattern: unsigned `where`-binding passed to rank-2 `MatchFun`.
tagmatch :: String -> Matcher
tagmatch r = makeMatcher ("tag-name " ++ r) (MatchFun tm)
  where
    tm (Sealed2 p) =
      case piTag (ident p) of
        Just t -> r `isInfixOf` t
        Nothing -> False

-- Unsigned local helper that does not capture outer locals (closed even under MonoLocalBinds).
hasAnyTag :: Matcher
hasAnyTag = makeMatcher "any-tag" (MatchFun tm)
  where
    tm (Sealed2 p) =
      case piTag (ident p) of
        Just _ -> True
        Nothing -> False

-- Unsigned top-level helper with inferred `(Ident p, PatchId p ~ PatchInfo) => Sealed2 p -> Bool`.
topTagMatch r (Sealed2 p) =
  case piTag (ident p) of
    Just t -> r `isInfixOf` t
    Nothing -> False

topMatcher :: String -> Matcher
topMatcher r = makeMatcher ("top " ++ r) (MatchFun (topTagMatch r))

data MockPatchA wX wY = MockPatchA PatchInfo
data MockPatchB wX wY = MockPatchB PatchInfo Int

type instance PatchId MockPatchA = PatchInfo
type instance PatchId MockPatchB = PatchInfo

instance Ident MockPatchA where
  ident (MockPatchA i) = i

instance Apply MockPatchA where
  applyTag _ = "A"

instance PatchInspect MockPatchA where
  inspectTag _ = "A"

instance Ident MockPatchB where
  ident (MockPatchB i _) = i

instance Apply MockPatchB where
  applyTag _ = "B"

instance PatchInspect MockPatchB where
  inspectTag _ = "B"

main :: IO ()
main = do
  let p1 :: MockPatchA () ()
      p1 = MockPatchA (PatchInfo "init" (Just "v1.0-release"))
      p2 :: MockPatchA () ()
      p2 = MockPatchA (PatchInfo "fix bug" Nothing)
      p3 :: MockPatchB () ()
      p3 = MockPatchB (PatchInfo "release" (Just "v2.0-beta")) 7

  print (applyMatcher (tagmatch "1.0") p1)
  print (applyMatcher (tagmatch "2.0") p1)
  print (applyMatcher (tagmatch "1.0") p2)
  print (applyMatcher (tagmatch "beta") p3)
  print (applyMatcher hasAnyTag p1)
  print (applyMatcher hasAnyTag p2)
  print (applyMatcher hasAnyTag p3)
  print (applyMatcher (topMatcher "release") p1)
  print (applyMatcher (topMatcher "beta") p3)
  print (applyMatcher (makeMatcher "name" (namematch "fix")) p2)
