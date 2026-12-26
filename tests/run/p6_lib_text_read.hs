module Main where
import qualified Data.Text as T
import qualified Data.Text.Read as TR

main :: IO ()
main = do
  print (TR.decimal (T.pack "12345rest") :: Either String (Int, T.Text))
  print (TR.signed TR.decimal (T.pack "-987!") :: Either String (Int, T.Text))
  print (TR.hexadecimal (T.pack "1a2B!") :: Either String (Word, T.Text))
  print (TR.double (T.pack "-3.25e2xyz"))
  print (TR.rational (T.pack "12.5rem") :: Either String (Double, T.Text))
  print (TR.decimal (T.pack "notnum") :: Either String (Int, T.Text))
