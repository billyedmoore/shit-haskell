{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB

main :: IO ()
main = do
  let b = TB.fromString "caf\xe9" <> TB.singleton '-' <> TB.fromText "λx" <> TB.fromLazyText (TL.replicate 3 "!")
      lt = TB.toLazyText b
      st = TL.toStrict lt
      bs = TE.encodeUtf8 st
      decOk = TE.decodeUtf8' bs
      decBad = TE.decodeUtf8' (BS.pack [0xff, 0xfe])
  print (TL.length lt, BS.length bs, either (const "err") T.unpack decOk, either (const True) (const False) decBad)
