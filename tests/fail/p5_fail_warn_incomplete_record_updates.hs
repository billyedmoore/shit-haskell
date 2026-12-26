module Main (main) where

data Rec
  = RecA { fieldX :: Int }
  | RecB Int

upd :: Rec -> Rec
upd r = r { fieldX = 42 }

main :: IO ()
main = case upd (RecA 1) of
  RecA x -> print x
  RecB y -> print y
