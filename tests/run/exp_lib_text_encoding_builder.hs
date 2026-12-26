module Main where
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.Builder.Int as TB

main :: IO ()
main = do
  let t = T.pack "héllo-λ-world"
      bs = TE.encodeUtf8 t
      rt = TE.decodeUtf8 bs
      b  = TB.toLazyText (TB.fromText (T.pack "sum=") <> TB.decimal (12345 :: Int) <> TB.singleton '!')
  print (t == rt, T.length t, BS.length bs)
  print (T.splitOn (T.pack "-") t)
  print (TL.unpack b)
