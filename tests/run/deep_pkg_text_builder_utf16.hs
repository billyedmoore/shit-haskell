{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB

main :: IO ()
main = do
  -- Data.Text.Lazy.Builder
  let bld = mconcat
        [ TB.fromText "Header:"
        , TB.singleton ' '
        , TB.fromString "caf\x00e9"
        , TB.singleton '|'
        , TB.fromText "\x03bb\x65e5\x1f680"
        ]
      builtLazy = TB.toLazyText bld
      builtStrict = TL.toStrict builtLazy
  print (T.length builtStrict, TL.length builtLazy)
  print (T.unpack builtStrict)

  -- UTF-16LE and UTF-32BE round-trips
  let u16 = TE.encodeUtf16LE builtStrict
      u32 = TE.encodeUtf32BE builtStrict
  print (BS.length u16, TE.decodeUtf16LE u16 == builtStrict)
  print (BS.length u32, TE.decodeUtf32BE u32 == builtStrict)

  -- Data.Text transformations
  let src = "  foo::bar::baz::foo  " :: T.Text
  print (T.strip src)
  print (T.splitOn "::" (T.strip src))
  print (T.replace "foo" "QUX" (T.strip src))
  print (T.justifyLeft 10 '.' "hi")
  print (T.chunksOf 3 "abcdefghij")
