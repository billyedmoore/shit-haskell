{-# LANGUAGE DuplicateRecordFields, DisambiguateRecordFields, OverloadedRecordDot, NamedFieldPuns #-}
module Main where

import ModA
import ModB

showUser :: User -> String
showUser User{idNum, title} = "U:" ++ show idNum ++ ":" ++ title

showPost :: Post -> String
showPost Post{idNum, title, likes} = "P:" ++ show idNum ++ ":" ++ title ++ "(" ++ show likes ++ ")"

main :: IO ()
main = do
  let u = User { idNum = 1, title = "Ada" }
      p = Post { idNum = 2, title = "Notes", likes = 15 }
      p2 = (p :: Post) { likes = 20, title = "Updated" }
  putStrLn (showUser u)
  putStrLn (showPost p)
  putStrLn (showPost p2)
  print (u.idNum, u.title, p2.idNum, p2.title, p2.likes)
