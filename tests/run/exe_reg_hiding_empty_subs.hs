-- Regression test for Agda/Syntax/Concrete/Definitions/Types.hs:
-- `import M hiding (T())` hides only the type constructor `T`, keeping the
-- same-named data constructor `T` in scope.
module Main where

import Data.Monoid hiding (Sum())
import qualified Data.Monoid as M

type Sum = M.Sum Int

mkSum :: Int -> Sum
mkSum n = Sum n

main :: IO ()
main = print (getSum (mkSum 19 <> mkSum 23))
