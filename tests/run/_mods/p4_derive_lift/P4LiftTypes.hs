{-# LANGUAGE DeriveLift #-}
module P4LiftTypes where
import Language.Haskell.TH.Syntax (Lift)

data Shape = Circle Int | Rect { w :: Int, h :: Int } deriving (Show, Eq, Lift)
newtype Tag = Tag String deriving (Show, Eq, Lift)
