module Main (main) where

import qualified Text.PrettyPrint as PP
import qualified Text.PrettyPrint.Annotated.HughesPJ as PPA
import Text.PrettyPrint.HughesPJClass (Pretty(..), prettyShow, maybeParens)

data Arith = Lit Int | Add Arith Arith | Mul Arith Arith

instance Pretty Arith where
  pPrintPrec _ _ (Lit n) = pPrint n
  pPrintPrec l p (Add a b) = maybeParens (p > 6) $
    pPrintPrec l 6 a PP.<+> PP.text "+" PP.<+> pPrintPrec l 7 b
  pPrintPrec l p (Mul a b) = maybeParens (p > 7) $
    pPrintPrec l 7 a PP.<+> PP.text "*" PP.<+> pPrintPrec l 8 b

main :: IO ()
main = do
  -- Annotated PrettyPrint: annotate, nest, hang, vcat, renderDecorated, renderSpans
  let doc :: PPA.Doc String
      doc = PPA.vcat
        [ PPA.annotate "kw" (PPA.text "let") PPA.<+> PPA.text "x = 1"
        , PPA.hang (PPA.annotate "kw" (PPA.text "in")) 2
            (PPA.sep [PPA.text "alpha", PPA.annotate "num" (PPA.int 42), PPA.text "omega"])
        ]
      decorated = PPA.renderDecorated (\a -> "<" ++ a ++ ">") (\a -> "</" ++ a ++ ">") doc
      (plain, spans) = PPA.renderSpans doc
  putStrLn decorated
  putStrLn plain
  print spans

  -- HughesPJClass Pretty with precedence
  let expr = Mul (Add (Lit 1) (Lit 2)) (Add (Lit 3) (Mul (Lit 4) (Lit 5)))
  putStrLn (prettyShow expr)
