{-# LANGUAGE DeriveLift, TemplateHaskell #-}
module Main where
import P4LiftTypes

main :: IO ()
main = do
  let s1 = $( let c = Circle 5 in [| c |] )
      s2 = $( let r = Rect 3 4 in [| r |] )
      t  = $( let tg = Tag "ok" in [| tg |] )
  print (s1, s2, t)
