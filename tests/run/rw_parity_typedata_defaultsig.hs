{-# LANGUAGE TypeData, DefaultSignatures, DeriveGeneric, DeriveAnyClass, DerivingStrategies,
             DataKinds, GADTs, TypeFamilies, TypeOperators, FlexibleContexts #-}
module Main where

import Data.Kind (Type)
import GHC.Generics

type data Phase = Raw | Checked

type family PhaseTag (p :: Phase) :: Type where
  PhaseTag Raw     = String
  PhaseTag Checked = Int

data Doc (p :: Phase) where
  RawDoc     :: PhaseTag Raw -> Doc Raw
  CheckedDoc :: PhaseTag Checked -> Doc Checked

describeDoc :: Doc p -> String
describeDoc (RawDoc s)     = "raw:" ++ s
describeDoc (CheckedDoc n) = "checked:" ++ show n

class Checksum a where
  checksum :: a -> Int
  default checksum :: (Generic a, GChecksum (Rep a)) => a -> Int
  checksum = gchecksum . from

class GChecksum f where
  gchecksum :: f p -> Int

instance GChecksum U1 where
  gchecksum U1 = 1

instance Checksum c => GChecksum (K1 i c) where
  gchecksum (K1 x) = checksum x

instance GChecksum f => GChecksum (M1 i t f) where
  gchecksum (M1 x) = gchecksum x

instance (GChecksum a, GChecksum b) => GChecksum (a :*: b) where
  gchecksum (a :*: b) = gchecksum a * 31 + gchecksum b

instance (GChecksum a, GChecksum b) => GChecksum (a :+: b) where
  gchecksum (L1 a) = 1 + gchecksum a
  gchecksum (R1 b) = 2 + gchecksum b

instance Checksum Int where
  checksum n = n

instance Checksum Bool where
  checksum True  = 7
  checksum False = 3

data Record = Record Int Bool Int
  deriving stock (Generic, Show)
  deriving anyclass Checksum

data Choice = CA Int | CB Bool
  deriving stock (Generic, Show)
  deriving anyclass Checksum

data Override = Override Int
  deriving stock Show

instance Checksum Override where
  checksum (Override n) = n * 100

main :: IO ()
main = do
  putStrLn (describeDoc (RawDoc "draft"))
  putStrLn (describeDoc (CheckedDoc 200))
  print (checksum (Record 1 True 2))
  print (checksum (CA 10), checksum (CB False))
  print (checksum (Override 5))
