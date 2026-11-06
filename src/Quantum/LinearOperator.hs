module Quantum.LinearOperator where

import Data.Complex
import Quantum.StateVector

-- We define a linear operator based upon the images of the basis vectors
-- LinearOperator (image of e1, image of e2)
newtype LinearOperator = LinearOperator (StateVector, StateVector)
    deriving (Show)

-- Linear operators form a vector space
instance VectorSpace LinearOperator (Complex Double) where
    zeroVector = LinearOperator (zeroVector, zeroVector)
    addVectors (LinearOperator (e1, e2)) (LinearOperator (f1, f2))
        = LinearOperator (addVectors e1 f1, addVectors e2 f2)
    scaleVector k (LinearOperator (e1, e2))
        = LinearOperator (scaleVector k e1, scaleVector k e2)

-- Application of a linear operator to a state vector
applyLinearOperator :: LinearOperator -> StateVector -> StateVector
applyLinearOperator (LinearOperator (e1, e2)) (StateVector (v1, v2)) =
    addVectors
        (scaleVector v1 e1)
        (scaleVector v2 e2)

-- Composition of linear operators
composeLinearOperators :: LinearOperator -> LinearOperator -> LinearOperator
composeLinearOperators f (LinearOperator (e1, e2)) =
    LinearOperator
        (
            applyLinearOperator f e1,
            applyLinearOperator f e2
        )

idOperator :: LinearOperator
idOperator = LinearOperator (StateVector (1, 0), StateVector (0, 1))
