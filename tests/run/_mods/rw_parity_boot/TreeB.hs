module TreeB (Stmt (..), evalStmt) where

import {-# SOURCE #-} TreeA (Expr, evalExpr, mkLit)

data Stmt
  = Return Expr
  | AddStmt Stmt Stmt
  | DefaultStmt

evalStmt :: Stmt -> Int
evalStmt (Return e)      = evalExpr e
evalStmt (AddStmt s1 s2) = evalStmt s1 + evalStmt s2
evalStmt DefaultStmt     = evalExpr (mkLit 100)
