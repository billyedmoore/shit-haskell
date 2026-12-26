{-# LANGUAGE Strict #-}
module Main where
import Control.Exception (SomeException, catch, evaluate)

data StrictBox = StrictBox Int
newtype LazyWrap = LazyWrap Int

expectBoom :: a -> IO String
expectBoom x = (evaluate x >> pure "ok") `catch` (\(_ :: SomeException) -> pure "boom")

-- Strict `where` binding vs `~` opt-out.
strictWhere :: Int -> Int
strictWhere n = n + 1
  where
    unused = error "where-boom"

lazyWhere :: Int -> Int
lazyWhere n = n + 1
  where
    ~unused = error "where-lazy"

-- Strict `case` pattern vs `~` opt-out.
strictCase :: Maybe Int -> Int
strictCase m = case m of
  Just x  -> 10
  Nothing -> 0

lazyCase :: Maybe Int -> Int
lazyCase m = case m of
  Just ~x -> 10
  Nothing -> 0

-- Strict `do`-bind pattern vs `~` opt-out.
strictDo :: IO Int
strictDo = do
  x <- pure (error "do-boom" :: Int)
  pure 42

lazyDo :: IO Int
lazyDo = do
  ~x <- pure (error "do-lazy" :: Int)
  pure 42

main :: IO ()
main = do
  putStrLn =<< expectBoom (strictWhere 5)
  print (lazyWhere 5)
  putStrLn =<< expectBoom (strictCase (Just (error "case-boom")))
  print (lazyCase (Just (error "case-lazy")))
  putStrLn =<< (strictDo >>= \n -> pure (show n)) `catch` (\(_ :: SomeException) -> pure "boom")
  print =<< lazyDo
  -- Strict makes `data` fields strict, while `newtype` remains a zero-cost lazy wrapper.
  putStrLn =<< expectBoom (StrictBox (error "data-boom"))
  putStrLn =<< expectBoom (LazyWrap (error "newtype-lazy"))
