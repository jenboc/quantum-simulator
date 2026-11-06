module TestUtils.ApproxEq where

import Data.Complex
import Quantum.StateVector
import Quantum.LinearOperator

approxStateVectorEq :: StateVector -> StateVector -> Bool
approxStateVectorEq (StateVector (a, b)) (StateVector (c, d)) = (approxComplex a c) && (approxComplex b d)
    where
        approxComplex :: Complex Double -> Complex Double -> Bool
        approxComplex x y = magnitude (x - y) < 1e-8

approxLinearOperatorEq :: LinearOperator -> LinearOperator -> Bool
approxLinearOperatorEq (LinearOperator (u1, u2)) (LinearOperator (v1, v2)) =
    approxStateVectorEq u1 v1 &&
    approxStateVectorEq u2 v2
