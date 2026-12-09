-- Qualified names in an export's member list (vector's `MVector(U.MVector)`).
module QualSubReexport (B.Shape(B.Circle, B.Square), B.area) where

import qualified QualSubBase as B
