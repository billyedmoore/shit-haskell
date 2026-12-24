module Main where

demo :: Int -> Int
demo n =
  let dead = 1 :: Int
      selfRec :: Int -> Int
      selfRec x = selfRec x
      mutA :: Int
      mutA = mutB
      mutB :: Int
      mutB = mutA
      _ignored = 2 :: Int
      (patLive, patDead) = (n, 3 :: Int)
      outer = 10 :: Int
  in let inner = outer
     in let a = 1 :: Int
            b = a
        in patLive + liveWhere
  where
    deadWhere = 99 :: Int
    liveWhere = 42 :: Int

main :: IO ()
main = print (demo 5)
