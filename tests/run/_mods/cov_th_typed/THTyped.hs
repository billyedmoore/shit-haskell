{-# LANGUAGE TemplateHaskell, DeriveLift #-}
module THTyped where

import Language.Haskell.TH
import Language.Haskell.TH.Quote
import Language.Haskell.TH.Syntax (Lift(..))

data Config = Config { cfgName :: String, cfgPort :: Int, cfgFlags :: [Bool] }
  deriving (Eq, Show, Lift)

powerCode :: Int -> Code Q Int -> Code Q Int
powerCode 0 _ = [|| 1 ||]
powerCode 1 x = x
powerCode n x = [|| $$x * $$(powerCode (n - 1) x) ||]

genAddHelper :: String -> Q [Dec]
genAddHelper name = do
  let fn = mkName name
  a <- newName "a"
  b <- newName "b"
  s <- sigD fn [t| Int -> Int -> Int |]
  d <- funD fn [clause [varP a, varP b] (normalB (infixE (Just (infixE (Just (varE a)) (varE '(*)) (Just (litE (integerL 10))))) (varE '(+)) (Just (varE b)))) []]
  pure [s, d]

pairQQ :: QuasiQuoter
pairQQ = QuasiQuoter
  { quoteExp = \s -> case break (== ',') s of
      (a, ',':b) -> tupE [litE (integerL (read a)), litE (integerL (read b))]
      _ -> fail "expected a,b"
  , quotePat = \s -> case break (== ',') s of
      (a, ',':b) -> tupP [varP (mkName (filter (/= ' ') a)), varP (mkName (filter (/= ' ') b))]
      _ -> fail "expected a,b"
  , quoteType = \_ -> fail "no type"
  , quoteDec = \_ -> fail "no dec"
  }
