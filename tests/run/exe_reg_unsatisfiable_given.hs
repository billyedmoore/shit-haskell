{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test for GHC.TypeError.Unsatisfiable given entailment (GHC Proposal #433),
-- modelled on kdl-hs-1.2.2's `KDL.Applicative` `NoBind` instance.
module Main where

import Data.Coerce (coerce)
import GHC.TypeError (ErrorMessage (..), Unsatisfiable, unsatisfiable)

-- Exact shape of `kdl-hs-1.2.2` `KDL.Applicative`:
class NoBind a where
  noBind :: a

instance Unsatisfiable (Text ">>= is not allowed in an Applicative block") => NoBind a where
  noBind = unsatisfiable

-- Explicit different message under an `Unsatisfiable` given:
rethrowMsg :: Unsatisfiable (Text "outer") => a
rethrowMsg = unsatisfiable @(Text "inner")

-- Discharging an arbitrary wanted class constraint under an `Unsatisfiable` given:
class NeedsShow a where
  needsShow :: a -> String

instance Unsatisfiable (Text "cannot show") => NeedsShow a where
  needsShow x = show x

-- Discharging a missing superclass constraint on an instance with `Unsatisfiable`:
class Super a where
  superVal :: a

class Super a => Sub a where
  subVal :: a

data Ghost = Ghost

instance Unsatisfiable (Text "no Sub Ghost") => Sub Ghost where
  subVal = unsatisfiable

-- Reaching `Unsatisfiable` through a constraint synonym and tuple:
type Forbidden = Unsatisfiable (Text "via synonym")

fromSynonym :: Forbidden => a -> String
fromSynonym x = show x

fromSynonymUnsat :: Forbidden => b
fromSynonymUnsat = unsatisfiable

fromTuple :: (Eq a, Unsatisfiable (Text "in tuple")) => a -> String
fromTuple x = show x

-- Discharging impossible `Coercible` and nominal equality constraints:
coerceImpossible :: Unsatisfiable (Text "no coerce") => Int -> Bool
coerceImpossible = coerce

-- Discharging a quantified constraint whose context has `Unsatisfiable`:
useQuant :: (forall a. Unsatisfiable (Text "q") => Show a) => Int
useQuant = 42

-- A usable value alongside the unsatisfiable declarations so we verify codegen/execution:
data OK = OK deriving (Show)

main :: IO ()
main = do
  print OK
  print useQuant
  putStrLn "unsatisfiable-given-ok"
