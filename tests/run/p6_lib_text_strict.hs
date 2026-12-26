module Main where
import qualified Data.Text as T

main :: IO ()
main = do
  let t = T.pack "Hello, \x03b1\x03b2\x03b3 World! \x00df"
  print (T.length t, T.null t, T.head t, T.last t)
  print (T.toUpper (T.pack "abc\x03b1\x00df"), T.toLower (T.pack "ABC\x03a9"))
  print (T.toCaseFold (T.pack "STRASSE") == T.toCaseFold (T.pack "Stra\x00dfe"))
  print (T.splitOn (T.pack "::") (T.pack "a::bb::::c"))
  print (T.replace (T.pack "oo") (T.pack "000") (T.pack "foobar boo"))
  print (T.breakOn (T.pack "World") t)
  print (T.strip (T.pack "  \t hi \n "), T.justifyLeft 6 '.' (T.pack "hi"), T.justifyRight 6 '.' (T.pack "hi"))
  print (T.chunksOf 3 (T.pack "abcdefg"))
