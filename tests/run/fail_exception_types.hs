{-# LANGUAGE LambdaCase, MultiWayIf #-}
import Control.Exception
import Data.List (isSuffixOf)
import Data.Typeable

data R = A { rx :: Int } | B

class C a where
  cm :: a -> Int

instance C Int

guarded :: Int -> Int
guarded x | x > 10 = 1

showEx :: String -> IO a -> IO ()
showEx lbl a =
  catch (a >> putStrLn (lbl ++ ": none"))
        (\(SomeException e) -> putStrLn (lbl ++ ": " ++ show (typeOf e)))

main :: IO ()
main = do
  showEx "multiway" (evaluate (if | False -> 1 :: Int))
  r <- try (evaluate (if | False -> 1 :: Int))
  print $ case r of
    Left (PatternMatchFail s) -> "Non-exhaustive guards in multi-way if\n" `isSuffixOf` s
    _ -> False
  showEx "case"     (evaluate (case False of True -> 1 :: Int))
  showEx "lamcase"  (evaluate ((\case True -> 1 :: Int) False))
  showEx "lambda"   (evaluate ((\True -> 1 :: Int) False))
  showEx "guardfn"  (evaluate (guarded 0))
  showEx "irrefut"  (evaluate (let Just x = Nothing :: Maybe Int in x))
  showEx "recsel"   (evaluate (rx B))
  showEx "reccon"   (evaluate (rx (A {})))
  showEx "nomethod" (evaluate (cm (1 :: Int)))
  showEx "recupd"   (evaluate (let b = B in b { rx = 1 }))
