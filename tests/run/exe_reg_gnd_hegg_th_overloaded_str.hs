{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UnicodeSyntax #-}
-- Regression test for three Hackage blockers:
--   1. casing: GND over `[a]` with `Monad` listed before `Functor`/`Applicative`.
--   2. hegg: quantified `Ord` instance with both `∀ a. Eq a => Eq (l a)` and `∀ a. Ord a => Ord (l a)`.
--   3. jose: TH-lifted strings (`ListE [LitE (CharL ...)]` / `lift`) under `OverloadedStrings`.
module Main where

import Data.String (IsString (..))
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (lift)

-- 1. casing-0.1.4.1: GND over `[a]` with Monad before Functor/Applicative
newtype Identifier a = Identifier { unIdentifier :: [a] }
  deriving (Monad, Functor, Applicative, Show, Foldable, Traversable, Eq)

-- 2. hegg-0.7.0.0: quantified Ord instance needing direct Eq quantified given
data Pattern l
  = NonVarPat (l (Pattern l))
  | VarPat Int

instance (∀ a. Eq a => Eq (l a)) => (Eq (Pattern l)) where
  NonVarPat a == NonVarPat b = a == b
  VarPat a == VarPat b = a == b
  _ == _ = False

instance (∀ a. Eq a => Eq (l a), ∀ a. (Ord a) => Ord (l a)) => (Ord (Pattern l)) where
  compare (NonVarPat a) (NonVarPat b) = compare a b
  compare (NonVarPat _) (VarPat _) = LT
  compare (VarPat _) (NonVarPat _) = GT
  compare (VarPat a) (VarPat b) = compare a b

data PatternRev l
  = NonVarPatRev (l (PatternRev l))
  | VarPatRev Int

instance (∀ a. Eq a => Eq (l a)) => (Eq (PatternRev l)) where
  NonVarPatRev a == NonVarPatRev b = a == b
  VarPatRev a == VarPatRev b = a == b
  _ == _ = False

instance (∀ a. (Ord a) => Ord (l a), ∀ a. Eq a => Eq (l a)) => (Ord (PatternRev l)) where
  compare (NonVarPatRev a) (NonVarPatRev b) = compare a b
  compare (NonVarPatRev _) (VarPatRev _) = LT
  compare (VarPatRev _) (NonVarPatRev _) = GT
  compare (VarPatRev a) (VarPatRev b) = compare a b

-- 3. jose-0.13: TH-lifted strings (`lift` / `ListE [LitE (CharL ...)]`) under OverloadedStrings
newtype Val = Val String
  deriving (Eq, Show)

instance IsString Val where
  fromString = Val

data Alg = RSA1_5 | HS256 | A128GCM
  deriving (Eq, Show)

parseAlg :: Val -> Maybe Alg
parseAlg s
  | $(let guardPred str = [e| $(varE (mkName "s")) == $(lift (str :: String)) |]
      in guardPred "RSA1_5") = Just RSA1_5
  | s == $(return (ListE [LitE (CharL 'H'), LitE (CharL 'S'), LitE (CharL '2'), LitE (CharL '5'), LitE (CharL '6')])) = Just HS256
  | s == $(litE (stringL "A128GCM")) = Just A128GCM
  | otherwise = Nothing

main :: IO ()
main = do
  -- 1. GND Identifier
  let id1 = Identifier [1 :: Int, 2, 3]
      id2 = do
        x <- id1
        y <- pure (x * 10)
        return (y + 1)
  print id2
  print (fmap (+ 1) id1 == Identifier [2, 3, 4])
  print (foldr (+) 0 id2)
  print (traverse (\n -> Just (n + 1)) (Identifier [1 :: Int, 2]))

  -- 2. hegg Pattern / PatternRev quantified Eq & Ord
  let p1, p2, p3 :: Pattern []
      p1 = NonVarPat [VarPat 1, VarPat 2]
      p2 = NonVarPat [VarPat 1, VarPat 3]
      p3 = VarPat 0
  print (p1 == p1, p1 == p2, compare p1 p2, compare p2 p3, p1 < p2, p3 > p2)
  let pm1, pm2 :: Pattern Maybe
      pm1 = NonVarPat (Just (VarPat 4))
      pm2 = NonVarPat Nothing
  print (pm1 == pm1, compare pm2 pm1, min pm1 pm2 == pm2)
  let pr1, pr2 :: PatternRev []
      pr1 = NonVarPatRev [VarPatRev 1]
      pr2 = VarPatRev 2
  print (pr1 == pr1, compare pr1 pr2, pr1 <= pr2)

  -- 3. jose TH lifted strings under OverloadedStrings
  let v1, v2, v3 :: Val
      v1 = $(lift ("RSA1_5" :: String))
      v2 = $(return (ListE [LitE (CharL 'H'), LitE (CharL 'S'), LitE (CharL '2'), LitE (CharL '5'), LitE (CharL '6')]))
      v3 = $(litE (stringL "A128GCM"))
  print (v1, v2, v3)
  print (map parseAlg [v1, v2, v3, Val "other"])
  -- Empty ListE remains a polymorphic list, not an overloaded empty string.
  print ($(return (ListE [])) :: [Int])
