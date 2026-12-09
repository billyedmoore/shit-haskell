-- `seq` is infixr 0, as in GHC.Prim (ghc-events: h == h `seq` EventLog h . Data . f $ x).
main :: IO ()
main = do
  let h = 3 :: Int
  print (h == h `seq` Just . negate $ h)
  print (undefined `seq` 1 `seq` 2 :: Int) `seq` putStrLn "lazy"
  print ((1 :: Int) `seq` 2 + 3 :: Int)
