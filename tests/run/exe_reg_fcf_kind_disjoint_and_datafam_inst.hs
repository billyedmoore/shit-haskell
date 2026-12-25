{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
module Main where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))

--------------------------------------------------------------------------------
-- Part 1: Kind-disjoint open poly-kinded type family instances
-- (first-class-families-0.8.2.0 / Fcf.Class.Monoid pattern)
--------------------------------------------------------------------------------

data LocalOpt a = LNone | LSome a
data LocalDir = LLeft | LMid | LRight

type family (<>) (x :: a) (y :: a) :: a
type instance (<>) 'Nothing b = b
type instance (<>) a 'Nothing = a
type instance (<>) ('Just a) ('Just b) = 'Just (a <> b)
type instance (<>) 'EQ b = b
type instance (<>) a 'EQ = a
type instance (<>) 'LT _ = 'LT
type instance (<>) 'GT _ = 'GT
type instance (<>) '[] b = b
type instance (<>) (a ': as) bs = a ': (as <> bs)
type instance (<>) '() '() = '()
type instance (<>) '(a1, a2) '(b1, b2) = '(a1 <> b1, a2 <> b2)
type instance (<>) 'LNone b = b
type instance (<>) a 'LNone = a
type instance (<>) 'LMid b = b
type instance (<>) a 'LMid = a

type family Mempty :: a
type instance Mempty = 'Nothing
type instance Mempty = 'EQ
type instance Mempty = '[]
type instance Mempty = '()

proofMaybeL :: ('Nothing <> 'Just 'EQ) :~: 'Just 'EQ
proofMaybeL = Refl

proofMaybeR :: ('Just 'LT <> 'Nothing) :~: 'Just 'LT
proofMaybeR = Refl

proofMaybeBoth :: ('Just 'EQ <> 'Just 'GT) :~: 'Just 'GT
proofMaybeBoth = Refl

proofOrdL :: ('EQ <> 'LT) :~: 'LT
proofOrdL = Refl

proofOrdR :: ('GT <> 'EQ) :~: 'GT
proofOrdR = Refl

proofList :: (('LT ': '[]) <> ('GT ': '[])) :~: ('LT ': 'GT ': '[])
proofList = Refl

proofPair :: ('( 'Nothing, 'EQ) <> '( 'Just 'LT, 'GT)) :~: '( 'Just 'LT, 'GT)
proofPair = Refl

proofLocal :: ('LSome 'LMid <> 'LNone) :~: 'LSome 'LMid
proofLocal = Refl

checkProof :: a :~: b -> String -> String
checkProof Refl tag = tag

--------------------------------------------------------------------------------
-- Part 2: Data/newtype family partial representation (`R:...`) class lookup
-- after GADT refinement (comfort-array-0.5.5 / Data.Array.Comfort.Shape)
--------------------------------------------------------------------------------

data Checked = MkChecked
data Unchecked = MkUnchecked

data Check check where
  Unchecked :: Check Unchecked
  Checked :: Check Checked

class Checking check where
  data Result check a
  withCheck :: (Check check -> Result check a) -> Result check a
  throwRes :: String -> Result check a

instance Checking Checked where
  newtype Result Checked a = CheckedResult { runChecked :: Either String a }
  withCheck f = f Checked
  throwRes msg = CheckedResult (Left msg)

instance Checking Unchecked where
  newtype Result Unchecked a = UncheckedResult { runUnchecked :: a }
  withCheck f = f Unchecked
  throwRes msg = error msg

instance Checking check => Functor (Result check) where
  fmap f r = withCheck $ \check ->
    case check of
      Unchecked -> UncheckedResult (f (runUnchecked r))
      Checked -> CheckedResult (fmap f (runChecked r))

instance Checking check => Applicative (Result check) where
  pure a = withCheck $ \check ->
    case check of
      Unchecked -> UncheckedResult a
      Checked -> CheckedResult (Right a)
  rf <*> ra = withCheck $ \check ->
    case check of
      Unchecked -> UncheckedResult (runUnchecked rf (runUnchecked ra))
      Checked -> CheckedResult (runChecked rf <*> runChecked ra)

instance Checking check => Monad (Result check) where
  ra >>= k = withCheck $ \check ->
    case check of
      Unchecked -> k (runUnchecked ra)
      Checked -> CheckedResult (runChecked ra >>= (runChecked . k))

class HasErr e f | f -> e where
  raiseErr :: e -> f a

instance Checking check => HasErr String (Result check) where
  raiseErr = throwRes

assertRes :: Checking check => String -> Bool -> Result check ()
assertRes msg cond = withCheck $ \check ->
  case check of
    Unchecked -> UncheckedResult ()
    Checked -> if cond then pure () else raiseErr msg

assertAndMap :: Checking check => String -> Bool -> Int -> Result check Int
assertAndMap msg cond n = withCheck $ \check ->
  case check of
    Unchecked -> UncheckedResult (n + 1)
    Checked ->
      if cond
        then fmap (+ 1) (pure n)
        else throwRes msg

-- Standalone `data family` (non-newtype) with partial application after GADT refinement.
data family Box check a
data instance Box Checked a = CheckedBox (Either String a) deriving (Eq, Show)
data instance Box Unchecked a = UncheckedBox a deriving (Eq, Show)

class BoxOps check where
  withBoxCheck :: (Check check -> Box check a) -> Box check a

instance BoxOps Checked where
  withBoxCheck f = f Checked

instance BoxOps Unchecked where
  withBoxCheck f = f Unchecked

instance BoxOps check => Functor (Box check) where
  fmap f bx = withBoxCheck $ \check ->
    case check of
      Unchecked -> case bx of UncheckedBox a -> UncheckedBox (f a)
      Checked -> case bx of CheckedBox e -> CheckedBox (fmap f e)

class WrapBox f where
  wrapBox :: a -> f a

instance BoxOps check => WrapBox (Box check) where
  wrapBox a = withBoxCheck $ \check ->
    case check of
      Unchecked -> UncheckedBox a
      Checked -> CheckedBox (Right a)

mkBoxChecked :: BoxOps check => Bool -> Int -> Box check Int
mkBoxChecked ok n = withBoxCheck $ \check ->
  case check of
    Unchecked -> UncheckedBox (n + 1)
    Checked -> if ok then fmap (+ 1) (wrapBox n) else CheckedBox (Left "bad box")

main :: IO ()
main = do
  putStrLn $ unwords
    [ checkProof proofMaybeL "mL"
    , checkProof proofMaybeR "mR"
    , checkProof proofMaybeBoth "mB"
    , checkProof proofOrdL "oL"
    , checkProof proofOrdR "oR"
    , checkProof proofList "lst"
    , checkProof proofPair "pair"
    , checkProof proofLocal "loc"
    ]
  print (runChecked (assertRes "boom" True :: Result Checked ()))
  print (runChecked (assertRes "boom" False :: Result Checked ()))
  print (runUnchecked (assertRes "ignored" False :: Result Unchecked ()))
  print (runChecked (assertAndMap "err" True 41 :: Result Checked Int))
  print (runChecked (assertAndMap "err" False 41 :: Result Checked Int))
  print (runUnchecked (assertAndMap "err" False 41 :: Result Unchecked Int))
  print (mkBoxChecked True 7 :: Box Checked Int)
  print (mkBoxChecked False 7 :: Box Checked Int)
  print (mkBoxChecked False 7 :: Box Unchecked Int)
  let _ = Proxy :: Proxy ('Nothing <> 'Just 'EQ)
  putStrLn "ok"
