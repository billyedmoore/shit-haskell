{-# LANGUAGE LambdaCase, NamedFieldPuns, QuasiQuotes, RecordWildCards, TemplateHaskell #-}
-- Regression test: RecordWildCards + QuasiQuotes / TH lookupValueName / mkName
-- (reproducer for nvfetcher's `\case FetchGitHub {..} -> [trimming|...$_fowner/$_frepo...|]`).
module Main where

import InterpQQ (RemoteRec(..), interp)
import qualified InterpQQ as IQ
import Language.Haskell.TH (lookupValueName, mkName, varE)

data Fresh
data NixFetcher k = FetchGitHub
  { _fowner :: String
  , _frepo  :: String
  , _frev   :: String
  }

-- Exact nvfetcher pattern: \case + RecordWildCards + interpolating QQ
runFetcher :: NixFetcher Fresh -> String
runFetcher = \case
  FetchGitHub {..} ->
    [interp|https://github.com/$_fowner/$_frepo@$_frev|]

-- Function equation with RecordWildCards
fromFun :: NixFetcher Fresh -> String
fromFun (FetchGitHub {..}) = [interp|fun:$_fowner/$_frepo|]

-- `do` pattern bind with RecordWildCards
fromDo :: NixFetcher Fresh -> IO String
fromDo nf = do
  FetchGitHub {..} <- pure nf
  pure [interp|do:$_fowner/$_frepo|]

-- `let` and `where` pattern binds with RecordWildCards
fromLet :: NixFetcher Fresh -> String
fromLet nf =
  let FetchGitHub {..} = nf
  in [interp|let:$_fowner/$_frepo|]

fromWhere :: NixFetcher Fresh -> String
fromWhere nf = [interp|where:$_fowner/$_frepo|]
  where
    FetchGitHub {..} = nf

-- Explicit `$(varE (mkName ...))` and `$(lookupValueName ...)` inside RecordWildCards
fromSplice :: NixFetcher Fresh -> String
fromSplice (FetchGitHub {..}) =
  $(varE (mkName "_fowner")) ++ ":" ++ $(lookupValueName "_frepo" >>= maybe (fail "missing") varE)

-- NamedFieldPuns with interpolating QQ
fromPuns :: NixFetcher Fresh -> String
fromPuns (FetchGitHub { _fowner, _frepo }) = [interp|puns:$_fowner/$_frepo|]

-- Explicit field override + RecordWildCards: overridden field name must NOT be treated as local
fromOverride :: NixFetcher Fresh -> String
fromOverride nf@(FetchGitHub { _fowner = custom, .. }) =
  [interp|override:$custom/$_frepo|] ++ ":" ++ $(lookupValueName "_fowner" >>= maybe (fail "missing") varE) nf

-- Nested pattern + lambda + case with RecordWildCards
fromNested :: Maybe (NixFetcher Fresh) -> String
fromNested = \case
  Just FetchGitHub {..} -> [interp|just:$_fowner|]
  Nothing               -> "nothing"

fromLam :: NixFetcher Fresh -> String
fromLam = \(FetchGitHub {..}) -> [interp|lam:$_fowner/$_frepo|]

-- Imported record type, both unqualified and qualified
fromImported :: RemoteRec -> String
fromImported (RemoteRec {..}) = [interp|imp:$_rhost:$_rport|]

fromQualified :: IQ.RemoteRec -> String
fromQualified (IQ.RemoteRec {..}) = [interp|qual:$_rhost:$_rport|]

main :: IO ()
main = do
  let gh = FetchGitHub "berberman" "nvfetcher" "v0.8"
      rr = RemoteRec "localhost" "8080"
  putStrLn (runFetcher gh)
  putStrLn (fromFun gh)
  fromDo gh >>= putStrLn
  putStrLn (fromLet gh)
  putStrLn (fromWhere gh)
  putStrLn (fromSplice gh)
  putStrLn (fromPuns gh)
  putStrLn (fromOverride gh)
  putStrLn (fromNested (Just gh))
  putStrLn (fromLam gh)
  putStrLn (fromImported rr)
  putStrLn (fromQualified rr)
