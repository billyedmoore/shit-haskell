{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH

class Eq a => LocalClass a where
  localOp :: a -> Int
  localTag :: a -> String

instance LocalClass Int where
  localOp x = x + 1
  localTag = show

$(pure [])

infoSummary :: String
infoSummary = $(do
  info <- reify ''LocalClass
  case info of
    ClassI (ClassD ctx nm tvs _ decs) insts -> do
      let methNames = [nameBase n | SigD n _ <- decs]
          s = nameBase nm
              ++ "|ctx=" ++ show (length ctx)
              ++ "|tvs=" ++ show (length tvs)
              ++ "|meths=" ++ show methNames
              ++ "|insts=" ++ show (length insts)
      litE (stringL s)
    other -> fail ("unexpected info: " ++ show other)
  )

main :: IO ()
main = do
  putStrLn infoSummary
  print (localOp (41 :: Int), localTag (41 :: Int))
