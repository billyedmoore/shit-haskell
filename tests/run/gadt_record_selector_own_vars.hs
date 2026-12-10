{-# LANGUAGE GADTs, KindSignatures #-}
-- A GADT record selector is over its constructor's own variables (dejafu's
-- `wsSetup :: Program (WithSetup x) n a -> ModelConc n x`).
import Data.Kind

data Basic
data WithSetup (x :: Type)
data WithSetupAndTeardown (x :: Type) (y :: Type)

type ModelConc = Program Basic

data Program (pty :: Type) (n :: Type -> Type) a where
  ModelConc :: { runModelConc :: n a } -> Program Basic n a
  WithSetup :: { wsSetup :: ModelConc n x, wsProgram :: x -> ModelConc n a } -> Program (WithSetup x) n a
  WithSetupAndTeardown ::
    { wstSetup :: ModelConc n x, wstProgram :: x -> ModelConc n y, wstTeardown :: x -> Either String y -> ModelConc n a }
    -> Program (WithSetupAndTeardown x y) n a

withTeardown :: (x -> Either String y -> Program Basic n a) -> Program (WithSetup x) n y -> Program (WithSetupAndTeardown x y) n a
withTeardown teardown ws = WithSetupAndTeardown
  { wstSetup = wsSetup ws
  , wstProgram = wsProgram ws
  , wstTeardown = teardown
  }

run :: Program (WithSetupAndTeardown x y) IO a -> IO a
run p = do
  x <- runModelConc (wstSetup p)
  y <- runModelConc (wstProgram p x)
  runModelConc (wstTeardown p x (Right y))

-- A field of several GADT constructors (with one result type).
data T a where
  A :: { f :: Int } -> T a
  B :: { f :: Int, g :: b } -> T b

main :: IO ()
main = do
  print (f (A 1 :: T Char), f (B 2 True), g (B 3 'x'))
  let ws = WithSetup (ModelConc (pure (3 :: Int))) (\x -> ModelConc (pure (x * 2)))
  r <- run (withTeardown (\x ey -> ModelConc (pure (show x ++ " " ++ show ey))) ws)
  putStrLn r
