{-# LANGUAGE DeriveLift, TemplateHaskell #-}
module LiftHelper where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Lift(..))

data Config a
  = Simple Int
  | Detailed { cfgName :: String, cfgVal :: a, cfgFlags :: [Bool] }
  deriving (Eq, Show, Lift)

-- Hygienic lambda builder using newName that must not capture an outer `x`.
makeAdder :: Int -> Q Exp
makeAdder k = do
  v <- newName "x"
  pure (LamE [VarP v] (InfixE (Just (VarE v)) (VarE '(+)) (Just (LitE (IntegerL (fromIntegral k))))))
