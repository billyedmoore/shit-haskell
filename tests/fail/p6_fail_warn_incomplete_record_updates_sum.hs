module Main where
data R = R1 { rX :: Int } | R2 { rY :: Bool }
upd :: R -> R
upd r = r { rX = 42 }
main :: IO ()
main = case upd (R1 1) of
  R1 x -> print x
  R2 _ -> print (0 :: Int)
