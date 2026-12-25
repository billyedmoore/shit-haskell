{-# LANGUAGE ExistentialQuantification, RankNTypes, GADTs #-}
module Main where

data ShowBox = forall a. Show a => ShowBox a

data GShowBox where
  GShowBox :: Show a => a -> GShowBox

showBox :: ShowBox -> String
showBox (ShowBox x) = show x

withShowBox :: ShowBox -> (forall a. Show a => a -> r) -> r
withShowBox (ShowBox x) k = k x

repack :: ShowBox -> ShowBox
repack (ShowBox x) = ShowBox x

showGBox :: GShowBox -> String
showGBox (GShowBox x) = "G:" ++ show x

main :: IO ()
main = do
  let xs = [ShowBox (42 :: Int), ShowBox True, ShowBox "hello", ShowBox [1, 2 :: Int]]
  mapM_ (putStrLn . showBox . repack) xs
  print (map (\b -> withShowBox b (length . show)) xs)
  let gs = [GShowBox ('z'), GShowBox (Just (9 :: Int))]
  mapM_ (putStrLn . showGBox) gs
