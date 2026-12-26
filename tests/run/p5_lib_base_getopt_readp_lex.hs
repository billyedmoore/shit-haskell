module Main (main) where

import System.Console.GetOpt
import Text.ParserCombinators.ReadP
import Text.ParserCombinators.ReadPrec (ReadPrec, readPrec_to_S, prec, step, lift)
import Text.Read (parens)
import Text.Read.Lex (lex, readDecP, readHexP, readOctP)
import Data.Char (isDigit)

data Flag = Verbose | Output String | Level (Maybe String)
  deriving (Eq, Show)

options :: [OptDescr Flag]
options =
  [ Option ['v'] ["verbose"] (NoArg Verbose) "verbose output"
  , Option ['o'] ["output"]  (ReqArg Output "FILE") "output file"
  , Option ['l'] ["level"]   (OptArg Level "LVL") "opt level"
  ]

-- ReadP expression parser with chainl1 & (<++)
exprP :: ReadP Int
exprP = termP `chainl1` addOp
  where
    termP = factorP `chainl1` mulOp
    factorP = between (char '(') (char ')') exprP
          <++ (read <$> munch1 isDigit)
    addOp = (char '+' >> pure (+)) +++ (char '-' >> pure (-))
    mulOp = char '*' >> pure (*)

-- ReadPrec with precedence
data Expr = Val Int | Add Expr Expr | Mul Expr Expr deriving (Eq, Show)

readExpr :: ReadPrec Expr
readExpr = parens $
  (prec 6 $ do
    a <- step readExpr
    _ <- lift (char '+')
    b <- step readExpr
    pure (Add a b))
  `seq`
  (prec 10 $ Val <$> lift (read <$> munch1 isDigit))

main :: IO ()
main = do
  -- GetOpt: Permute, RequireOrder, ReturnInOrder
  print (getOpt Permute options ["-v", "pos1", "-o", "out.txt", "--level=3", "pos2"])
  print (getOpt RequireOrder options ["-v", "pos1", "-o", "out.txt"])
  print (getOpt (ReturnInOrder (\s -> Output ("arg:" ++ s))) options ["-v", "foo", "--level"])
  print (getOpt Permute options ["--unknown"])
  print (length (lines (usageInfo "Usage:" options)) >= 4)

  -- ReadP
  print (readP_to_S (exprP <* eof) "2+3*(4+5)-1")
  print (readP_to_S (sepBy (munch1 isDigit) (char ',') <* eof) "10,20,30")
  print (readP_to_S (do c <- look; _ <- char 'a'; pure (length c)) "abc")

  -- ReadPrec & Text.Read.Lex
  print (readPrec_to_S readExpr 0 "((42))")
  print (readP_to_S (Text.Read.Lex.lex <* eof) "\"hello\"")
  print (readP_to_S (readDecP <* eof) "12345" :: [(Int, String)])
  print (readP_to_S (readHexP <* eof) "1aF" :: [(Int, String)])
  print (readP_to_S (readOctP <* eof) "755" :: [(Int, String)])
