{-# LANGUAGE BlockArguments, LambdaCase #-}
-- Several block arguments, each closed by layout (stylish-haskell's putCond).
both :: IO () -> IO () -> IO ()
both a b = a >> b

pick :: Bool -> (Int -> String) -> (Int -> String) -> Int -> String
pick c f g = if c then f else g

main :: IO ()
main = do
  both
    do
      putStrLn "first"
    do
      putStrLn "second"
  let f = pick False
        \case
          0 -> "zero"
          _ -> "other"
        \n -> "n=" ++ show n
  putStrLn (f 3)
  mapM_ print do [1, 2 :: Int]
