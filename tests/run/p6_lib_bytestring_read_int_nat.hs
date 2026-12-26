module Main where
import qualified Data.ByteString.Char8 as BC

main :: IO ()
main = do
  let inputs = ["0", "42", "-42", "+99", "2147483647", "-2147483648", "9223372036854775807", "99999999999999999999999", "abc", "", "123rest"]
  print [BC.readInt (BC.pack s) | s <- inputs]
  print [BC.readInteger (BC.pack s) | s <- inputs]
