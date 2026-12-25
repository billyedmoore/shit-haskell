{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
-- Regression test for two TH expression-quote constructor scope bugs:
-- 1. yesod-core: unqualified out-of-scope constructors in untyped TH quotes
--    (`[e| show . WithParentArgs () |]`, `[e| 1 :+ 2 |]`, `[e| (10 :+) |]`)
--    emit `UnboundVarE` and resolve as data constructors at the splice site.
-- 2. hell: expression splices (`$( ... [| ... |] ... )`) referencing same-module
--    GADT constructors, functions, types, DataKinds promoted constructors, and
--    name quotes declared in the same declaration group (both before and after).
module Main where

import Data.Proxy (Proxy (..))
import Language.Haskell.TH (litE, nameBase, stringL)
import QuoteHelper (mkWrap, mkPair, mkSec)

-- Bug 1 splice-site constructors (not in scope in QuoteHelper):
data WithParentArgs a = WithParentArgs () a deriving (Show)
data Pair = Int :+ Int deriving (Show)
infixr 5 :+

-- Bug 2 declarations BEFORE the expression splice (mirrors hell's Term / typed):
data Term a where
  Term :: a -> Term a

typed :: a -> a
typed x = x

-- Expression splices referencing same-module decls before AND after this binding,
-- including types, DataKinds promoted constructors, and name quotes.
mkTermVal :: Int -> Term Int
mkTermVal = $( let build = [| \x -> Term (typed (unLater (Later (x + 1)))) |] in build )

tagProxy :: Proxy ('ConsTag 'NilTag)
tagProxy = $( let build = [| Proxy :: Proxy ('ConsTag 'NilTag) |] in build )

quotedNames :: String
quotedNames = $( let s = nameBase 'Term ++ ":" ++ nameBase 'Later ++ ":" ++ nameBase ''TagList in litE (stringL s) )

-- Bug 2 declarations AFTER the expression splice:
data Later a = Later { unLater :: a }
data TagList = NilTag | ConsTag TagList

showTag :: Proxy ('ConsTag 'NilTag) -> String
showTag _ = "ConsTag NilTag"

main :: IO ()
main = do
  putStrLn ($mkWrap (42 :: Int))
  print $mkPair
  print ($mkSec (20 :: Int))
  case mkTermVal 40 of
    Term n -> print n
  putStrLn (showTag tagProxy)
  putStrLn quotedNames
