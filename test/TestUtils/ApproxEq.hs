module TestUtils.ApproxEq where

import Data.Complex

import Maths

type ApproxEq a = a -> a -> Bool

epsilon :: Double
epsilon = 1e-8

approxDoubleEq :: Double -> Double -> Bool
approxDoubleEq x y = abs (x - y) < epsilon

approxComplexEq :: Complex Double -> Complex Double -> Bool
approxComplexEq x y = magnitude (x - y) < epsilon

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
