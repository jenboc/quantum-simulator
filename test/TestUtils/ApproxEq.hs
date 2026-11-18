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

approxStdBasisMeasurementResultEq :: forall n . KnownNat n => ApproxEq (StdBasisMeasurementResult n)
approxStdBasisMeasurementResultEq a b = length a == length b && go a b
    where
        go gs [] = null gs
        go gs (w:ws) = case break (same w) gs of
            (_, []) -> False
            (pre, _:post) -> go (pre ++ post) ws
        same r1 r2 = 
            approxDoubleEq (probability r1) (probability r2)
            && outcome r1 == outcome r2
            && approxStateVectorEq (resultingState r1) (resultingState r2)

approxObservationMeasurementResultEq :: forall n . KnownNat n => ApproxEq (ObservationMeasurementResult n)
approxObservationMeasurementResultEq a b = length a == length b && go a b
    where
        go gs [] = null gs
        go gs (w:ws) = case break (same w) gs of
            (_, []) -> False
            (pre, _:post) -> go (pre ++ post) ws
        same r1 r2 = 
            approxDoubleEq (probability r1) (probability r2)
            && approxComplexEq (outcome r1) (outcome r2)
            && approxStateVectorEq (resultingState r1) (resultingState r2)

approxUnitaryCircEq :: forall n. KnownNat n => ApproxEq (UnitaryCircuit n)
approxUnitaryCircEq c1 c2 =
    let
        basis = linOpBasisImage $ idOperator @n
        r1 = map (execCircuit c1) basis
        r2 = map (execCircuit c2) basis
    in
        and $ zipWith approxStateVectorEq r1 r2

approxCircuitResEq :: forall n. KnownNat n => ApproxEq (CircuitResult n)
approxCircuitResEq (CircuitResult s1 b1 o1) (CircuitResult s2 b2 o2) =
    approxStateVectorEq s1 s2
    && and (zipWith (==) b1 b2)
    && and (zipWith approxComplexEq o1 o2)
