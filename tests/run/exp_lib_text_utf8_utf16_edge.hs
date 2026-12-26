{-# LANGUAGE OverloadedStrings #-}
module Main where
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

main :: IO ()
main = do
  -- ASCII + 2-byte + 3-byte (CJK) + 4-byte (supplementary plane)
  let sample = T.pack ("Hi " ++ ['\x00E9', '\x4E2D', '\x1F600', '!'])
      u8  = TE.encodeUtf8 sample
      u16le = TE.encodeUtf16LE sample
      u16be = TE.encodeUtf16BE sample
  print (BS.length u8, BS.length u16le, BS.length u16be)
  print (TE.decodeUtf8' u8 == Right sample)
  print (TE.decodeUtf16LE u16le == sample)
  print (TE.decodeUtf16BE u16be == sample)
  -- Invalid UTF-8 rejected by decodeUtf8'
  case TE.decodeUtf8' (BS.pack [0xFF, 0xFE]) of
    Left _  -> putStrLn "invalid-utf8"
    Right _ -> putStrLn "unexpected-ok"
  print (T.length sample, T.reverse sample == T.pack (reverse (T.unpack sample)))
