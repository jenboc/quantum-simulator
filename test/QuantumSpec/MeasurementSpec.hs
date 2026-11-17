module QuantumSpec.MeasurementSpec (tests) where

import Test.QuickCheck
import Data.Complex

import TestUtils.ApproxEq
import TestUtils.Generators ()
import TestUtils.Constructors

import Quantum
import Maths

tests :: [(String, Property)]
tests = 
    [
        ("std measurement rejects too many indices", property prop_stdBasisRejectsTooManyIndices),
        ("std measurement rejects out of range indices", property prop_stdBasisRejectsOutOfRangeIndices),
        ("std measurement has empty indices list fallback", property prop_stdBasisEmptyIndicesFallback)
    {-
        ("Std. Basis Measurement Correctness (2D)", property prop_stdBasisCorrectness2D),
        ("Std. Basis Measurement Correctness (4D)", property prop_stdBasisCorrectness4D),
        ("Unnormalised Std. Measurement Fallback", property prop_stdNormalisationFallback),
        ("Pauli X Observation Correctness", property prop_pauliXMeasurement),
        ("Degenerate Observation Correctness", property prop_degenerateMeasurement),
        ("Cannot observe non-hermitian", property prop_nonHermitianRejection),
        ("Unnormalised Observation Fallback", property prop_obsNormalisationFallback)
    -}
    ]

prop_stdBasisRejectsTooManyIndices :: Bool
prop_stdBasisRejectsTooManyIndices =
    let
        v = stateVector @3 [0, 0, 0, 0, 0, 0, 1, 0]
        is = [0, 1, 2, 3, 4, 5, 6, 7, 8]
    in case (stdMeasure is v) of
        Left "Too many indices given" -> True
        _ -> False

prop_stdBasisRejectsOutOfRangeIndices :: Bool
prop_stdBasisRejectsOutOfRangeIndices = rejects [10] && rejects [-1]
    where
        v = stateVector @2 [0, 0, 1, 0]
        rejects is = case (stdMeasure is v) of
            Left "Indices were invalid" -> True
            _ -> False

prop_stdBasisEmptyIndicesFallback :: StateVector 4 -> Bool
prop_stdBasisEmptyIndicesFallback v =
    let
        expected = MeasurementOutcome 1.0 [] v
    in case (stdMeasure [] v) of
        Right [actual] -> expected == actual
        _ -> False

{-
resultsMatch :: MeasurementResult n -> MeasurementResult n -> Bool
resultsMatch a b = length a == length b && go a b
    where
        go gs [] = null gs
        go gs (w:ws) = case break (same w) gs of
            (_, []) -> False
            (pre, _:post) -> go (pre ++ post) ws
        same (p, s) (q, t) = approxDoubleEq p q && approxStateVectorEq s t

prop_stdBasisCorrectness2D :: Bool
prop_stdBasisCorrectness2D =
    let
        v = stateVector @1 [3/5, 0 :+ 4/5]
        expected =
            [
                (0.36, stateVector @1 [1, 0]),
                (0.64, stateVector @1 [0, 1])
            ]
    in
        resultsMatch (stdMeasure v) expected

prop_stdBasisCorrectness4D :: Bool
prop_stdBasisCorrectness4D =
    let
        v = stateVector @2 [0.5, 0, 0.5 :+ 0.5, 0.5]
        expected =
            [
                (0.25, stateVector @2 [1, 0, 0, 0]),
                (0.5, stateVector @2 [0, 0, 1, 0]),
                (0.25, stateVector @2 [0, 0, 0, 1])
            ]
    in
        resultsMatch (stdMeasure v) expected

prop_stdNormalisationFallback :: Bool
prop_stdNormalisationFallback =
    let
        v = stateVector @1 [2, 0]
        expected = [(1, stateVector @1 [1, 0])]
    in
        resultsMatch (stdMeasure v) expected

prop_pauliXMeasurement :: Bool
prop_pauliXMeasurement =
    let
        x = linearOperator @1
            [
                [0, 1],
                [1, 0]
            ]
        v = stateVector @1 [1, 0]

        invSqrt2 = 1 / sqrt 2
        plus = stateVector @1 [invSqrt2, invSqrt2]
        minus = stateVector @1 [invSqrt2, -invSqrt2]

        expected =
            [
                (0.5, plus),
                (0.5, minus)
            ]
    in
        case obsMeasure x v of
            Left _ -> False
            Right res -> resultsMatch res expected

prop_degenerateMeasurement :: Bool
prop_degenerateMeasurement =
    let
        op = linearOperator @2
            [
                [1, 0, 0, 0],
                [0, 1, 0, 0],
                [0, 0, 2, 0],
                [0, 0, 0, 2]
            ]
        v = stateVector @2 [0.5, 0.5, 0.5, 0.5]

        invSqrt2 = 1 / sqrt 2
        expected =
            [
                (0.5, stateVector @2 [invSqrt2, invSqrt2, 0, 0]),
                (0.5, stateVector @2 [0, 0, invSqrt2, invSqrt2])
            ]
    in
        case obsMeasure op v of
            Left _ -> False
            Right res -> resultsMatch res expected

prop_nonHermitianRejection :: Bool
prop_nonHermitianRejection =
    let
        op = linearOperator @1
            [
                [0, 1],
                [0, 0]
            ]
        v = stateVector @1 [1, 0]
    in
        case obsMeasure op v of
            Left "Operator is not hermitian" -> True
            _ -> False

prop_obsNormalisationFallback :: Bool
prop_obsNormalisationFallback =
    let
        x = linearOperator @1
            [
                [0, 1],
                [1, 0]
            ]
        v = stateVector @1 [1 :+ 5, 0]

        invSqrt2 = 1 / sqrt 2
        plus = stateVector @1 [invSqrt2, invSqrt2]
        minus = stateVector @1 [invSqrt2, -invSqrt2]

        expected =
            [
                (0.5, plus),
                (0.5, minus)
            ]
    in
        case obsMeasure x v of
            Left _ -> False
            Right res -> resultsMatch res expected
-}
