{-# LANGUAGE OverloadedStrings #-}
module Main where
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Short as BSS

main :: IO ()
main = do
  let bs = BSC.pack "alpha--beta--gamma"
      sh = BSS.toShort bs
  print (BSS.length sh, BSS.fromShort sh == bs, BSS.index sh 0, BSS.index sh 7)
  print (BS.breakSubstring (BSC.pack "--") bs)
  print (BS.stripPrefix (BSC.pack "alpha") bs, BS.stripSuffix (BSC.pack "gamma") bs)
  print (BSC.split '-' (BSC.pack "a-b--c"))
  print (BS.intercalate (BSC.pack ":") [BSC.pack "x", BSC.pack "y", BSC.pack "z"])
  let lazy = BSL.fromChunks [BSC.pack "ab", BSC.pack "", BSC.pack "cde"]
  print (BSL.length lazy, BSL.toStrict lazy, length (BSL.toChunks lazy))
