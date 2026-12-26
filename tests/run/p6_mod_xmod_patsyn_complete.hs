{-# LANGUAGE PatternSynonyms #-}
module Main where
import PatLib

describe :: Flag -> String
describe On  = "on"
describe Off = "off"

main :: IO ()
main = print (describe On, describe Off)
