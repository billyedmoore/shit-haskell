{-# LANGUAGE DataKinds, DisambiguateRecordFields, DuplicateRecordFields, FlexibleContexts, OverloadedRecordDot #-}
module Main where
import GHC.Records (HasField(..))
import RecA
import RecB

greet :: HasField "name" r String => r -> String
greet r = "hi " ++ r.name

main :: IO ()
main = do
  let u = User { name = "Ada", age = 36 }
      p = Pet  { name = "Rex", legs = 4 }
  putStrLn (greet u)
  putStrLn (greet p)
  print (u.age, p.legs)
