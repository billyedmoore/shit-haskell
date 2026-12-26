{-# LANGUAGE DataKinds, GADTs, PolyKinds, StandaloneKindSignatures, TypeData, TypeFamilies #-}
module Main where

import Data.Kind (Type)

type data Phase = Raw | Checked | Emitted

type NextPhase :: Phase -> Phase
type family NextPhase p where
  NextPhase Raw     = Checked
  NextPhase Checked = Emitted
  NextPhase Emitted = Emitted

type Token :: Phase -> Type
data Token p where
  MkRaw     :: String -> Token Raw
  MkChecked :: String -> Int -> Token Checked
  MkEmitted :: String -> Token Emitted

advance :: Token Raw -> Token (NextPhase Raw)
advance (MkRaw s) = MkChecked s (length s)

emit :: Token Checked -> Token (NextPhase Checked)
emit (MkChecked s n) = MkEmitted (s ++ ":" ++ show n)

render :: Token Emitted -> String
render (MkEmitted s) = s

main :: IO ()
main = putStrLn (render (emit (advance (MkRaw "hello"))))
