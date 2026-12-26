module Main where
import Control.Monad.Except

main :: IO ()
main = do
  let prog :: Int -> Except String Int
      prog n = catchError
        (if n < 0 then throwError "neg" else pure (n * 2))
        (\e -> if e == "neg" then pure 0 else throwError ("re:" ++ e))
  print (runExcept (prog 5), runExcept (prog (-3)))
  let e2 = runExceptT $ do
        x <- liftEither (Right (10 :: Int) :: Either String Int)
        y <- withExceptT ("wrapped:" ++) (throwError "boom") `catchError` (\msg -> pure (length msg))
        pure (x + y)
  print (e2 :: Maybe (Either String Int))
