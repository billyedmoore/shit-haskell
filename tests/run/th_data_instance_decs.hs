{-# LANGUAGE TemplateHaskell, TypeFamilies #-}
-- Declaration splices producing `NewtypeInstD`/`DataInstD`, at top level and inside an
-- instance (statistics' derivingUnbox), and the same from a `[d| .. |]` quotation.
module Main where

import FamGen

boxes
quoted

main :: IO ()
main = do
  print (BoxInt 3)
  print [BoxNo, BoxYes 'y']
  print (BoxNo == BoxNo, BoxYes 'a' == BoxYes 'b')
  print (unBoxList (BoxList "abc"))
  print (unwrapE (wrap 41 :: Elem Bool))
  print (BoxDouble 1.5)
  case BoxJust 'j' of
    BoxJust c -> print c
    BoxNothing -> putStrLn "nothing"
  print (unwrapE (wrap 21 :: Elem Char))
