{-# LANGUAGE DeriveLift, TemplateHaskell #-}
module MkDecls
  ( Color (..)
  , mkModeDecls
  , typedFormula
  , zeroSndPat
  ) where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Lift)

data Color = Red | Green | Blue
  deriving (Eq, Show, Lift)

mkModeDecls :: Q [Dec]
mkModeDecls =
  [d|
    data Mode = Fast | Safe | Custom Int
      deriving (Eq, Show)

    modeScore :: Mode -> Int
    modeScore Fast       = 100
    modeScore Safe       = 50
    modeScore (Custom n) = n * 2
  |]

typedFormula :: Code Q (Int -> Int -> Int)
typedFormula = [|| \x y -> x * x + y * 3 ||]

zeroSndPat :: Q Pat
zeroSndPat = [p| (_, 0) |]
