module TreeA (Expr, evalExpr, mkLit) where

data Expr

evalExpr :: Expr -> Int
mkLit :: Int -> Expr
