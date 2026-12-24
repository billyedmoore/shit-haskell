{-# LANGUAGE RecordWildCards, NamedFieldPuns, OverloadedRecordDot #-}

data Rec = Rec { usedField :: Int, dotField :: Int, deadField :: Int }
data Derived = Derived Int deriving (Eq, Show)
data UnusedTy = UnusedCon Int
data Mark = MkMark

deadVal :: Mark
deadVal = MkMark

deadA :: Int
deadA = 1

deadB :: Int
deadB = deadA + 1

wildHelper :: Int
wildHelper = 7

_ = wildHelper

_ignoredTop :: Int
_ignoredTop = 99

live :: Int
live = let r = Rec 10 20 30 in usedField r + r.dotField

main :: IO ()
main = print (live, Derived 1 == Derived 1)
