module QuantumSpec.MeasurementSpec (tests) where

import Test.QuickCheck
import Data.Complex

import TestUtils.ApproxEq
import TestUtils.Constructors

import Quantum
import Maths

tests :: [(String, Property)]
tests = 
    [
        ("Std. Basis Measurement Correctness (2D)", property prop_stdBasisCorrectness2D),
        ("Std. Basis Measurement Correctness (4D)", property prop_stdBasisCorrectness4D),
        ("Unnormalised Measurement Fallback", property prop_normalisationFallback)
    ]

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

prop_normalisationFallback :: Bool
prop_normalisationFallback =
    let
        v = stateVector @1 [2, 0]
        expected = [(1, stateVector @1 [1, 0])]
    in
        resultsMatch (stdMeasure v) expected
