module TreeA (Expr (..), evalExpr, mkLit) where

import TreeB (Stmt (..), evalStmt)

data Expr
  = Lit Int
  | Neg Expr
  | Block Stmt

mkLit :: Int -> Expr
mkLit = Lit

evalExpr :: Expr -> Int
evalExpr (Lit n)   = n
evalExpr (Neg e)   = negate (evalExpr e)
evalExpr (Block s) = evalStmt s
