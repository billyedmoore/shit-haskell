{-# LANGUAGE TemplateHaskell #-}
module Main where

import P4THHelpers

$(genStateAndFinalizer)
$(pure [])

main :: IO ()
main = print (thLocMod, thQCount, addedByTopDecls)
