module TestUtils.ApproxEq where

import Data.Complex
import Quantum.StateVector

approxStateVectorEq :: StateVector -> StateVector -> Bool
approxStateVectorEq (StateVector (a, b)) (StateVector (c, d)) = (approxComplex a c) && (approxComplex b d)
    where
        approxComplex :: Complex Double -> Complex Double -> Bool
        approxComplex x y = magnitude (x - y) < 1e-8
