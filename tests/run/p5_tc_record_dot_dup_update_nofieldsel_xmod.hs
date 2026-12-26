{-# LANGUAGE OverloadedRecordDot, DuplicateRecordFields, NoFieldSelectors,
             DisambiguateRecordFields, RecordWildCards, NamedFieldPuns,
             OverloadedRecordUpdate, RebindableSyntax, DataKinds,
             MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances,
             AllowAmbiguousTypes #-}
module Main where

import Prelude
import GHC.Records (getField)
import GHC.TypeLits (Symbol)
import P5RecA
import P5RecB

class SetField (x :: Symbol) r a | x r -> a where
  setField :: r -> a -> r

instance SetField "score" Person Int where
  setField (Person n _) s = Person n s

instance SetField "score" Team Int where
  setField (Team n _ a) s = Team n s a

fmtPerson :: Person -> String
fmtPerson Person{name, score} = name ++ ":" ++ show score

fmtTeam :: Team -> String
fmtTeam Team{..} = name ++ ":" ++ show score ++ ":" ++ show active

main :: IO ()
main = do
  let p = Person { name = "Ada", score = 10 }
      t = Team { name = "Core", score = 20, active = True }
      p' = p { score = 99 }
      t' = t { score = 88 }
  putStrLn (p.name ++ "/" ++ show p'.score ++ "/" ++ fmtPerson p')
  putStrLn (t.name ++ "/" ++ show t'.score ++ "/" ++ fmtTeam t')
