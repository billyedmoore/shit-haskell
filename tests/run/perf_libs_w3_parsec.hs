{-# LANGUAGE FlexibleContexts #-}
module Main where

import Text.Parsec
import Text.Parsec.Pos

type P = Parsec String Int

pItem :: P String
pItem = do
  p0 <- getPosition
  modifyState (+ 1)
  c <- oneOf "abcxyz"
  rest <- many (noneOf ",;\n\t")
  p1 <- getPosition
  st <- getState
  return (show (sourceLine p0) ++ ":" ++ show (sourceColumn p0) ++ "-" ++
          show (sourceLine p1) ++ ":" ++ show (sourceColumn p1) ++
          "@" ++ show st ++ "=" ++ (c : rest))

pDoc :: P [String]
pDoc = do
  skipMany (oneOf " \t\n")
  xs <- sepBy pItem (char ',' >> skipMany (char ' '))
  skipMany (oneOf " \t\n")
  eof
  return xs

pStateOps :: P (Int, String, Int, Int)
pStateOps = do
  putState 10
  modifyState (* 3)
  u1 <- getState
  _ <- char 'h'
  rem1 <- getInput
  setInput ("X" ++ rem1)
  c <- anyChar
  pos0 <- getPosition
  setPosition (incSourceLine (incSourceColumn pos0 4) 2)
  pos1 <- getPosition
  return (u1, c : take 2 rem1, sourceLine pos1, sourceColumn pos1)

main :: IO ()
main = do
  let pos0 = initialPos "test.txt"
      pos1 = updatePosString pos0 "abc\ndef\tgh\n\tx"
  print (sourceName pos1, sourceLine pos1, sourceColumn pos1)
  print (updatePosChar (newPos "f" 1 1) '\t')
  print (updatePosChar (newPos "f" 1 8) '\t')
  print (updatePosChar (newPos "f" 1 9) '\t')
  print (runParser pDoc 0 "doc" "  a12, b34, c56  \n")
  print (runParser pStateOps 0 "st" "hello")
  print (runParser (label (char 'a') "letter a") () "err" "b")
  print (runParser (try (string "foo") <|> string "fob") () "try" "fob")
  print (runParser (many (char 'a') <* eof) () "many" "aaaaa")
  print (runParser (skipMany (char 'z') *> char '!') () "skip" "zzzz!")
  print (runParser (lookAhead (string "hi") *> string "hi!") () "la" "hi!")
