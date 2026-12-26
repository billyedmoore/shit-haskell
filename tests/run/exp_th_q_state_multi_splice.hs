{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (getQ, putQ)
import ThStateTypes (MyCounter(..))

-- First declaration splice stores two distinct types in Q state.
$(do
  putQ (MyCounter 10)
  putQ ("alpha" :: String)
  pure [ValD (VarP (mkName "stage1")) (NormalB (LitE (IntegerL 1))) []]
  )

-- Second declaration splice reads both, updates MyCounter, leaves String intact.
$(do
  Just (MyCounter n) <- getQ :: Q (Maybe MyCounter)
  putQ (MyCounter (n + 5))
  pure [ValD (VarP (mkName "stage2")) (NormalB (LitE (IntegerL (fromIntegral n)))) []]
  )

-- Third declaration splice updates MyCounter again.
$(do
  Just (MyCounter n) <- getQ :: Q (Maybe MyCounter)
  putQ (MyCounter (n * 2))
  pure [ValD (VarP (mkName "stage3")) (NormalB (LitE (IntegerL (fromIntegral n)))) []]
  )

-- Expression splice observes final MyCounter and preserved String.
finalPair :: (Int, String)
finalPair = $(do
  mc <- getQ :: Q (Maybe MyCounter)
  ms <- getQ :: Q (Maybe String)
  let n = maybe (-1) (\(MyCounter k) -> k) mc
      s = maybe "missing" id ms
  [| (n, s) |]
  )

main :: IO ()
main = print (stage1 :: Integer, stage2 :: Integer, stage3 :: Integer, finalPair)
