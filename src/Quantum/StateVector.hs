module Quantum.StateVector
    (
        VectorSpace(..),
        StateVector(..),
    ) where

import Quantum.VectorSpace
import Data.Complex

-- Quantum state vectors are described using CC^2 which is trivially
-- a complex vector space of dimension 2
newtype StateVector = StateVector (Complex Double, Complex Double)
    deriving (Show, Eq)

instance VectorSpace StateVector (Complex Double) where
    zeroVector = StateVector (0, 0)
    addVectors (StateVector (a, b)) (StateVector (c, d))
        = StateVector (a + c, b + d)
    scaleVector k (StateVector (a, b))
        = StateVector (k * a, k * b)
