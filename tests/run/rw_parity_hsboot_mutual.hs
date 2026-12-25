module Main where

import TreeA (Expr (..), evalExpr)
import TreeB (Stmt (..), evalStmt)

main :: IO ()
main = do
  let s1 = AddStmt (Return (Lit 12)) (Return (Neg (Lit 5)))
      e1 = Block (AddStmt s1 DefaultStmt)
      e2 = Neg (Block (Return (Lit 42)))
  print (evalStmt s1)
  print (evalExpr e1)
  print (evalExpr e2)
  print (evalStmt DefaultStmt)
