{-# LANGUAGE TemplateHaskell #-}
module InterpQQ
  ( interp
  , RemoteRec(..)
  ) where

import Data.Char (isAlphaNum)
import Language.Haskell.TH
import Language.Haskell.TH.Quote

data RemoteRec = RemoteRec
  { _rhost :: String
  , _rport :: String
  }

-- Interpolating quasiquoter matching neat-interpolation's lookupValueName strategy:
-- `$ident` resolves via `lookupValueName` so local bindings (including RecordWildCards)
-- must shadow top-level record field selectors.
interp :: QuasiQuoter
interp = QuasiQuoter
  { quoteExp = interpExp
  , quotePat = \_ -> fail "interp: pattern quotes not supported"
  , quoteType = \_ -> fail "interp: type quotes not supported"
  , quoteDec = \_ -> fail "interp: declaration quotes not supported"
  }

interpExp :: String -> Q Exp
interpExp s = do
  parts <- mapM toExp (parseParts s)
  [| concat $(listE (map pure parts)) |]
  where
    toExp (Left lit) = litE (stringL lit)
    toExp (Right name) = do
      m <- lookupValueName name
      case m of
        Just n -> varE n
        Nothing -> fail ("interp: variable not in scope: " ++ name)

parseParts :: String -> [Either String String]
parseParts [] = []
parseParts ('$':rest) =
  let (ident, after) = span isIdentChar rest
  in if null ident
       then Left "$" : parseParts rest
       else Right ident : parseParts after
parseParts s =
  let (lit, after) = break (== '$') s
  in Left lit : parseParts after

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''
