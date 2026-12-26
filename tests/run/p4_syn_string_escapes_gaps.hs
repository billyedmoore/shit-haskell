{-# LANGUAGE MultilineStrings #-}
module Main where

sGap :: String
sGap = "hello \
       \world"

sEmptyEsc :: String
sEmptyEsc = "\65\&6\o102\&7\x43\&8"

sCtrl :: String
sCtrl = "\NUL\SOH\^A\DEL\a\b\f\n\r\t\v\\\"'"

sMulti :: String
sMulti = """
  line1
  line2\t!
  """

main :: IO ()
main = do
  putStrLn sGap
  putStrLn sEmptyEsc
  print (map fromEnum sCtrl)
  print sMulti
