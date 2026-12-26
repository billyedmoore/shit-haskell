{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH

infixl 7 `myOp`
myOp :: Int -> Int -> Int
myOp a b = a * b + 1

$(pure [])

summary :: String
summary = $(do
  mf <- reifyFixity 'myOp
  insts <- reifyInstances ''Eq [ConT ''Int]
  okEq <- isInstance ''Eq [ConT ''Int]
  ty <- reifyType 'myOp
  let isFn = case ty of
        AppT (AppT ArrowT _) _ -> True
        _ -> False
  litE (stringL (show mf ++ "|inst=" ++ show (not (null insts)) ++ "|isInst=" ++ show okEq ++ "|isFn=" ++ show isFn))
  )

main :: IO ()
main = do
  putStrLn summary
  print (3 `myOp` 4)
