module TestUtils.ApproxEq where

import GHC.TypeNats
import Data.Complex

import Maths
import Quantum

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

approxUnitaryCircEq :: forall n. KnownNat n => ApproxEq (UnitaryCircuit n)
approxUnitaryCircEq c1 c2 =
    let
        basis = linOpBasisImage $ idOperator @n
        r1 = map (execCircuit c1) basis
        r2 = map (execCircuit c2) basis
    in
        and $ zipWith approxStateVectorEq r1 r2
