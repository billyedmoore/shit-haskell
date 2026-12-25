module Main where

import Text.Parsec
import Text.Parsec.String (Parser)

data Expr
  = Num Int
  | Var String
  | Neg Expr
  | Bin Char Expr Expr
  | Let String Expr Expr
  deriving (Eq, Show)

ws :: Parser ()
ws = skipMany (oneOf " \t\n")

lexeme :: Parser a -> Parser a
lexeme p = p <* ws

sym :: String -> Parser String
sym s = lexeme (string s)

keyword :: String -> Parser String
keyword kw = try (lexeme (string kw <* notFollowedBy alphaNum))

ident :: Parser String
ident = lexeme ((:) <$> letter <*> many alphaNum)

exprP :: Parser Expr
exprP = letP <|> addP

letP :: Parser Expr
letP = do
  _ <- keyword "let"
  x <- ident
  _ <- sym "="
  e1 <- exprP
  _ <- keyword "in"
  e2 <- exprP
  pure (Let x e1 e2)

addP :: Parser Expr
addP = mulP `chainl1` addOp
  where
    addOp = (sym "+" >> pure (Bin '+')) <|> (sym "-" >> pure (Bin '-'))

mulP :: Parser Expr
mulP = powP `chainl1` mulOp
  where
    mulOp = (sym "*" >> pure (Bin '*')) <|> (sym "/" >> pure (Bin '/'))

powP :: Parser Expr
powP = unaryP `chainr1` (sym "^" >> pure (Bin '^'))

unaryP :: Parser Expr
unaryP = (sym "-" >> Neg <$> unaryP) <|> atomP

atomP :: Parser Expr
atomP =
  (Num . read <$> lexeme (many1 digit))
    <|> between (sym "(") (sym ")") exprP
    <|> (Var <$> ident)
    <?> "expression"

fullP :: Parser Expr
fullP = ws *> exprP <* eof

eval :: [(String, Int)] -> Expr -> Either String Int
eval _ (Num n) = Right n
eval env (Var x) = maybe (Left ("unbound:" ++ x)) Right (lookup x env)
eval env (Neg e) = negate <$> eval env e
eval env (Bin op a b) = do
  x <- eval env a
  y <- eval env b
  case op of
    '+' -> Right (x + y)
    '-' -> Right (x - y)
    '*' -> Right (x * y)
    '/' -> if y == 0 then Left "div0" else Right (x `div` y)
    '^' -> Right (x ^ y)
    _   -> Left "op"
eval env (Let x e1 e2) = do
  v <- eval env e1
  eval ((x, v) : env) e2

runCase :: String -> IO ()
runCase input = case parse fullP "expr" input of
  Left err ->
    let pos = errorPos err
     in putStrLn ("PARSE_ERR@" ++ show (sourceLine pos) ++ ":" ++ show (sourceColumn pos))
  Right ast ->
    putStrLn (show ast ++ " => " ++ show (eval [] ast))

main :: IO ()
main = do
  runCase "2 + 3 * 4 - 5"
  runCase "2 ^ 3 ^ 2"
  runCase "-(3 + 4) * 2"
  runCase "let x = 10 in let y = x + 5 in y * 2 - x"
  runCase "let letter = 7 in letter + 1"
  runCase "1 + * 2"
  runCase "let x = 1 in (x +"
  print (parse (ws *> sepBy1 (lexeme (many1 digit)) (sym ",") <* eof) "csv" "10, 20, 30")
