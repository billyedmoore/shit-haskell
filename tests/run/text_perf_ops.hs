{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Builder.Prim as BP
import Data.Char (isSpace, isAlpha, toUpper)
import Data.Word (Word8)

escapeHtml :: BP.BoundedPrim Word8
escapeHtml =
  BP.condB (== 60) (BP.liftFixedToBounded ((\_ -> (38,(108,(116,59)))) BP.>$< BP.word8 BP.>*< BP.word8 BP.>*< BP.word8 BP.>*< BP.word8)) $
  BP.condB (== 62) (BP.liftFixedToBounded ((\_ -> (38,(103,(116,59)))) BP.>$< BP.word8 BP.>*< BP.word8 BP.>*< BP.word8 BP.>*< BP.word8)) $
  BP.condB (== 38) (BP.liftFixedToBounded ((\_ -> (38,(97,(109,(112,59))))) BP.>$< BP.word8 BP.>*< BP.word8 BP.>*< BP.word8 BP.>*< BP.word8 BP.>*< BP.word8)) $
  BP.liftFixedToBounded BP.word8

main :: IO ()
main = do
  let ascii = T.pack "  Hello, World! 12345  "
      uni   = T.pack "  Héllo, Straße, ΙΣΟΣ, 日本語, 😀🎉!  "
      empty = T.empty
      big   = T.pack (take 5000 (cycle "<a>&b é€😀 "))

  -- uncons / unsnoc / last / takeWhile / dropWhile / takeWhileEnd / dropWhileEnd / span / break / groupBy
  print (T.uncons empty, T.uncons ascii, T.uncons (T.pack "😀x"))
  print (T.unsnoc empty, T.unsnoc ascii, T.unsnoc (T.pack "x😀"))
  print (T.last ascii, T.last (T.pack "a😀"))
  print (T.takeWhile isSpace ascii, T.dropWhile isSpace ascii)
  print (T.takeWhileEnd isSpace uni, T.dropWhileEnd isSpace uni)
  print (T.strip ascii, T.strip uni)
  print (T.span (/= ',') uni, T.break (== '日') uni)
  print (T.group (T.pack "aaabbb😀😀cc"))

  -- spanM / spanEndM
  print (T.spanM (\c -> Just (c /= '!')) uni)
  print (T.spanEndM (\c -> Just (c /= '日')) uni)

  -- map / toLower / toUpper / toCaseFold / toTitle / filter
  print (T.map toUpper ascii)
  print (T.map (\c -> if c == 'a' then '😀' else c) (T.pack "abac"))
  print (T.toLower uni)
  print (T.toUpper uni)
  print (T.toCaseFold uni)
  print (T.toTitle (T.pack "hello WORLD! straße test"))
  print (T.filter isAlpha uni)
  print (T.filter (/= ' ') (T.replicate 40 (T.pack "a é 😀 ")))

  -- Encoding & Escaped Builder (including multi-chunk buffer flush!)
  let encEmpty = BL.toStrict (BB.toLazyByteString (TE.encodeUtf8Builder empty))
      encEsc   = BL.toStrict (BB.toLazyByteString (TE.encodeUtf8BuilderEscaped escapeHtml big))
      encNorm  = BL.toStrict (BB.toLazyByteString (TE.encodeUtf8Builder uni))
  print (B.null encEmpty, TE.decodeUtf8' encNorm == Right uni)
  print (B.length encEsc, B.take 60 encEsc, B.drop (B.length encEsc - 40) encEsc)

  -- UTF-8 validation
  print (TE.decodeUtf8' (B.pack [0x61, 0xC3, 0xA9, 0xE2, 0x82, 0xAC, 0xF0, 0x9F, 0x98, 0x80]))
  print (either (const "ERR") (const "OK") (TE.decodeUtf8' (B.pack [0x80])))
  print (either (const "ERR") (const "OK") (TE.decodeUtf8' (B.pack [0xC0, 0xAF])))
  print (either (const "ERR") (const "OK") (TE.decodeUtf8' (B.pack [0xE0, 0x80, 0xAF])))
  print (either (const "ERR") (const "OK") (TE.decodeUtf8' (B.pack [0xED, 0xA0, 0x80])))
  print (either (const "ERR") (const "OK") (TE.decodeUtf8' (B.pack [0xF4, 0x90, 0x80, 0x80])))

  -- Text Builder fromString + append
  let tb = TB.fromString "prefix:" <> TB.fromString (take 1000 (cycle "abcé€😀")) <> TB.fromText uni
  let tl = TB.toLazyText tb
  print (TL.length tl, TL.take 30 tl, TL.drop (TL.length tl - 20) tl)
