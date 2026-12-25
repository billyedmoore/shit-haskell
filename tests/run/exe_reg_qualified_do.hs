{-# LANGUAGE BlockArguments, ImportQualifiedPost, QualifiedDo, RecordWildCards #-}
-- Regression test for QualifiedDo (`Term.do`, fourmolu Ormolu.Diff.Text pattern):
-- - custom non-Monad qualified do module without `fail`
-- - `RecordWildCards` + `= Term.do`
-- - irrefutable binds (vars, tuples, single-constructor data/record) without `fail`
-- - refutable binds using `M.fail` when qualified with Prelude
-- - `BlockArguments` with `Term.do`
-- - `let` bindings inside `Term.do`
module Main where

import Prelude
import Prelude qualified as P
import TermDo (Term (..), bold, newline, put, yield)
import TermDo qualified as Term

data TextDiff = TextDiff {textDiffPath :: String, textDiffBody :: String}

data Box a = Box a

printTextDiff :: TextDiff -> Term ()
printTextDiff TextDiff {..} = Term.do
  (bold . put) textDiffPath
  newline
  let prefix = ">> "
  Box label <- yield (Box (prefix ++ textDiffBody))
  (a, b) <- yield ("[" ++ label, "]")
  put a
  put b
  newline

withBlockArg :: Term () -> String
withBlockArg t = fst (runTerm t)

refutableFail :: Maybe (Maybe Int) -> Maybe Int
refutableFail mx = P.do
  Just n <- mx
  pure (n + 1)

main :: IO ()
main = do
  let td = TextDiff "src/Main.hs" "changed"
  putStr (fst (runTerm (printTextDiff td)))
  putStr $ withBlockArg Term.do
    put "block"
    put "-arg"
    newline
  print (refutableFail (Just (Just 41)))
  print (refutableFail (Just Nothing))
  print (refutableFail Nothing)
