{-# LANGUAGE TemplateHaskell #-}
module TypedTHHelper where

import Language.Haskell.TH

-- Classic staged power function using typed TH quotes/splices.
stagedPow :: Int -> Code Q Int -> Code Q Int
stagedPow 0 _ = [|| 1 ||]
stagedPow 1 x = x
stagedPow n x
  | even n    = [|| let y = $$(stagedPow (n `div` 2) x) in y * y ||]
  | otherwise = [|| $$x * $$(stagedPow (n - 1) x) ||]
