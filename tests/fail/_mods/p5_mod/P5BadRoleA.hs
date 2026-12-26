module P5BadRoleA (wrapR) where

import {-# SOURCE #-} P5BadRoleB (R(..))

wrapR :: a -> R a
wrapR = R
