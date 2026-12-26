{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Text as T
import qualified Data.Text.Read as TR

main :: IO ()
main = do
  let r1 = TR.decimal "12345abc" :: Either String (Int, T.Text)
      r2 = TR.signed TR.decimal "-987!" :: Either String (Int, T.Text)
      r3 = TR.hexadecimal "0x2a_rest" :: Either String (Int, T.Text)
      r4 = TR.double "3.5e2x" :: Either String (Double, T.Text)
      r5 = TR.rational "-7.25z" :: Either String (Double, T.Text)
      r6 = TR.decimal "nope" :: Either String (Int, T.Text)
  print (r1, r2, r3, r4, r5, either (const True) (const False) r6)
