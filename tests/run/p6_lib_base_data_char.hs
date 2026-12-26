module Main where
import Data.Char

main :: IO ()
main = do
  let cs = ['a', 'Z', '0', ' ', '\t', '\n', '!', '\x03b1', '\x03a9', '\x00df', '\x01c5']
  print (map generalCategory cs)
  print (map isAlpha cs)
  print (map isDigit cs)
  print (map isSpace cs)
  print (map isUpper cs)
  print (map isLower cs)
  print (map toUpper "abcZ0\x03b1")
  print (map toLower "ABCz0\x03a9")
  print (map toTitle ['a', 'A', '\x01c6'])
  print (map digitToInt "09afAF", map intToDigit [0, 9, 10, 15])
