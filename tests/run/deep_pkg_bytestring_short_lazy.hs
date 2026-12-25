module Main where

import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.ByteString.Short as SBS

main :: IO ()
main = do
  -- Data.ByteString.Short
  let strictBs = BS.pack "alpha,beta,gamma,delta"
      shortBs = SBS.toShort strictBs
  print (SBS.null SBS.empty, SBS.length shortBs, SBS.index shortBs 0, SBS.index shortBs 6)
  print (SBS.fromShort shortBs == strictBs)

  -- Data.ByteString.Char8
  print (BS.split ',' strictBs)
  print (BS.break (== ',') strictBs)
  print (BS.intersperse '-' (BS.pack "ABCD"))
  print (BS.breakSubstring (BS.pack "gamma") strictBs)
  print (BS.breakSubstring (BS.pack "missing") strictBs)

  -- Data.ByteString.Lazy.Char8
  let lazyBs = LBS.fromChunks [BS.pack "one:", BS.pack "two:", BS.pack "three"]
  print (LBS.length lazyBs, length (LBS.toChunks lazyBs))
  print (LBS.split ':' lazyBs)
  print (LBS.break (== ':') lazyBs)
  print (LBS.unpack (LBS.intersperse '|' (LBS.pack "xyz")))
