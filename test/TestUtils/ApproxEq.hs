module TestUtils.ApproxEq where

import Data.Complex

import Quantum.StateVector
import Quantum.LinearOperator

type ApproxEq a = a -> a -> Bool

approxComplexEq :: Complex Double -> Complex Double -> Bool
approxComplexEq x y = magnitude (x - y) < 1e-8

approxStateVectorEq :: ApproxEq (StateVector n)
approxStateVectorEq x y =
    let
        xs = stateComponents x
        ys = stateComponents y
    in
        and $ zipWith approxComplexEq xs ys

approxLinearOperatorEq :: ApproxEq (LinearOperator n)
approxLinearOperatorEq x y =
    let
        xs = linOpBasisImage x
        ys = linOpBasisImage y
    in
        and $ zipWith approxStateVectorEq xs ys
