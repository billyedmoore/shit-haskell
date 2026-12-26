module Main where
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.Builder.Int as TBI
import qualified Data.Text.Lazy.Builder.RealFloat as TBF

main :: IO ()
main = do
  let b = mconcat
        [ TB.fromString "vals:"
        , TBI.decimal (-12345 :: Int)
        , TB.singleton ','
        , TBI.hexadecimal (0xdeadbeef :: Word)
        , TB.singleton ','
        , TBF.formatRealFloat TBF.Fixed (Just 2) (3.14159 :: Double)
        , TB.fromText (T.pack "-\x03b1")
        ]
  putStrLn (TL.unpack (TB.toLazyText b))
