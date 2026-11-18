module QuantumSpec.MeasurementSpec (tests) where

import Test.QuickCheck
import Data.Complex
import GHC.TypeNats
import Data.List (nub, sortBy, elemIndex)
import Data.Maybe (fromJust)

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
        ("std measurement has empty indices list fallback", property prop_stdBasisEmptyIndicesFallback),
        ("std measurement has duplicate indices fallback", property prop_stdBasisDuplicateIndicesFallback),
        ("std measurement return values are valid", prop_stdBasisReturnsAreValid),
        ("std measurement 1 qubit correctness", property prop_stdBasisCorrectness1Qubit),
        ("std measurement 2 qubit correctness", property prop_stdBasisCorrectness2Qubits),
        ("std measurement ordering doesn't matter", prop_stdBasisOrderingInvariant),
        ("std measurement phase and length doesn't matter", property prop_stdBasisMagAndPhaseInvariant),

        ("observation measurement rejects non-hermitian operators", property prop_obsRejectsNonHermitian)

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

tol :: Double
tol = 1e-12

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
        expected = MeasurementOutcome 1.0 [] (removeGlobalPhase $ normaliseVector v)
    in case (stdMeasure [] v) of
        Right [actual] -> expected == actual
        _ -> False

prop_stdBasisDuplicateIndicesFallback :: StateVector 4 -> Bool
prop_stdBasisDuplicateIndicesFallback v =
    let
        dupInds = stdMeasure [2, 2] v
        singInd = stdMeasure [2] v
        sortRes = sortBy (\a b -> compare (probability a) (probability b))
    in case dupInds of
        Left _ -> False
        Right dupRes -> 
            case singInd of
                Left _ -> False
                Right singRes -> sortRes dupRes == sortRes singRes

prop_stdBasisReturnsAreValid :: Property
prop_stdBasisReturnsAreValid =
    forAll genMeasuredQubits $ \qs ->
    forAll (arbitrary::Gen (StateVector 4)) $ \v ->
        case stdMeasure qs v of
            Left _ -> counterexample "Measurement failed" False
            Right outcomes -> property $
                not (null outcomes)
                && approxDoubleEq 1 (sum (map probability outcomes))
                && all (validMeasurementOutcome $ length qs) outcomes
                && noDuplicateOutcomes outcomes
    where
        genMeasuredQubits :: Gen [Int]
        genMeasuredQubits = do
            qs <- sublistOf [0..3]
            if null qs
                then elements [[0], [1], [2], [3]]
                else pure qs

        -- A single measurement outcome is valid if its probability is in (0, 1]
        -- and its associated outcome vector is normalised
        -- and its associated classical outcome is valid
        validMeasurementOutcome :: KnownNat n => Int -> StdBasisMeasurementOutcome n -> Bool
        validMeasurementOutcome m o =
            let
                p = probability o
                c = outcome o
                v = resultingState o
            in
                p > 0 && p <= 1 + tol && magnitude (vectorMag v - 1) <= tol
                    && validClassicalOutcome m c

        -- A classical outcome is valid if we have a binary value for every
        -- qubit measured
        validClassicalOutcome :: Int -> [Int] -> Bool
        validClassicalOutcome m outcome =
            length outcome == m
            && all (`elem` [0, 1]) outcome

        -- All MeasurementOutcomes in the list must be unique, and their classical
        -- outcomes must also be unique
        noDuplicates :: Eq a => [a] -> Bool
        noDuplicates xs = length xs == length (nub xs)
        
        noDuplicateOutcomes :: KnownNat n => StdBasisMeasurementResult n -> Bool
        noDuplicateOutcomes outcomes = noDuplicates outcomes
            && noDuplicates (map outcome outcomes)

prop_stdBasisCorrectness1Qubit :: Bool
prop_stdBasisCorrectness1Qubit =
    let
        invRoot5 = 1 / (sqrt 5)
        invRoot3 = 1 / (sqrt 3)
        invRoot2 = 1 / (sqrt 2)
        v = scaleVector invRoot5 $
            stateVector @3 [1, 0 :+ 1, 1, 0, 1, 0 :+ 1, 0, 0]
        expected =
            [
                MeasurementOutcome
                    0.6
                    [0]
                    (scaleVector invRoot3 $ stateVector @3 [1, 0, 1, 0, 1, 0, 0, 0]),
                MeasurementOutcome
                    0.4
                    [1]
                    (scaleVector invRoot2 $ stateVector @3 [0, 0 :+ 1, 0, 0, 0, 0 :+ 1, 0, 0])
            ]
    in case (stdMeasure [0] v) of
        Left _ -> False
        Right res -> approxMeasurementResultEq expected res

prop_stdBasisCorrectness2Qubits :: Bool
prop_stdBasisCorrectness2Qubits =
    let
        invRoot5 = 1 / sqrt 5
        invRoot2 = 1 / sqrt 2
        v = scaleVector invRoot5 $
            stateVector @3 [1, 0 :+ 1, 1, 0, 1, 0 :+ 1, 0, 0]
        expected =
            [
                MeasurementOutcome
                    0.4
                    [0, 0]
                    (scaleVector invRoot2 $
                        stateVector @3 [1, 0, 0, 0, 1, 0, 0, 0]),
                MeasurementOutcome
                    0.4
                    [1, 0]
                    (scaleVector invRoot2 $
                        stateVector @3 [0, 0 :+ 1, 0, 0, 0, 0 :+ 1, 0, 0]),
                MeasurementOutcome
                    0.2
                    [0, 1]
                    (stateVector @3 [0, 0, 1, 0, 0, 0, 0, 0])
            ]
    in case stdMeasure [0, 1] v of
        Left _ -> False
        Right res -> approxMeasurementResultEq res expected        

prop_stdBasisOrderingInvariant :: Property
prop_stdBasisOrderingInvariant =
    forAll genOrderingCase $ \(v, is, permuted) ->
        let
            reorderOutcome (MeasurementOutcome p o s) =
                MeasurementOutcome
                    p
                    [o !! fromJust (elemIndex i is) | i <- permuted]
                    s
            reorderResult = map reorderOutcome
        in case (stdMeasure is v, stdMeasure permuted v) of
            (Right r1, Right r2) ->
                counterexample
                    ("Original Indices: " ++ show is ++ "\nPermuted Indices: " ++ show permuted)
                    (approxMeasurementResultEq (reorderResult r1) r2)
            _ -> counterexample "Failed Measurement" False
    where
        genOrderingCase :: Gen (StateVector 4, [Int], [Int])
        genOrderingCase = do
            v <- arbitrary
            k <- choose (2, 4)
            indices <- take k <$> shuffle [0..3]
            permuted <- shuffle indices
            return (v, indices, permuted)

prop_stdBasisMagAndPhaseInvariant :: Bool
prop_stdBasisMagAndPhaseInvariant =
    let
        u = stateVector @3 [0 :+ 1, 0 :+ 1, 0 :+ 1, 0, 0 :+ 1, 0 :+ 1, 0, 0]
        v = scaleVector (1 / sqrt 5) $ stateVector @3 [1, 1, 1, 0, 1, 1, 0, 0]
        qs = [0, 1]
    in case (stdMeasure qs u, stdMeasure qs v) of
        (Right r1, Right r2) -> approxMeasurementResultEq r1 r2
        _ -> False

prop_obsRejectsNonHermitian :: Bool
prop_obsRejectsNonHermitian =
    let
        m = linearOperator @1 [[0 :+ 1, 0], [0, 0 :+ 1]]
        v = stateVector @1 [0, 1]
    in case obsMeasure m v of
        Left "Operator is not hermitian" -> True
        _ -> False

{-
resultsMatch :: StdBasisMeasurementResult n -> MeasurementResult n -> Bool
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
