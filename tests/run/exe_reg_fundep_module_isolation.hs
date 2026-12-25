-- Regression test for helf-1.0.20240318: two sibling modules (MonoVal and ClosVal)
-- each define a local `Val` type and a non-orphan functional-dependency instance of
-- `Value.MonadEval` without importing each other. Neither instance declaration nor
-- fundep improvement in `UseClos` may see `MonoVal`'s non-imported instance, and a
-- downstream `Main` importing both `UseMono` and `UseClos` (plus both `MonoVal` and
-- `ClosVal` without invoking `MonadEval`) must compile and run cleanly.
module Main where

import UseMono (useMono)
import UseClos (useClos)
import qualified MonoVal
import qualified ClosVal

main :: IO ()
main = do
  putStrLn useMono
  putStrLn useClos
  print (MonoVal.MVal "direct" 1, ClosVal.CVal 2 3)
