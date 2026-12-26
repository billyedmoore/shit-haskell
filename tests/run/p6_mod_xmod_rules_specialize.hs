module Main where
import RuleLib

main :: IO ()
main = print [triple (twice x) | x <- [1..10]]
