module Quantum.Measurement 
    (
        MeasurementOutcome(..),
        MeasurementResult,
        stdMeasure,
        stdMeasureAll,
        obsMeasure
    ) where

import GHC.TypeNats
import Data.Complex
import Data.Proxy
import Data.Bits (Bits(testBit))
import Data.List (sortBy)
import Data.Ord

import Quantum.Helpers
import Maths

-- Tolerance for double comparison
tol :: Double
tol = 1e-12

-- Each outcome is (probability, post-measurement state)
data MeasurementOutcome (n::Nat) = MeasurementOutcome
    {
        probability :: Double,
        outcome :: [Int],
        resultingState :: StateVector n
    }
    deriving (Show, Eq)
type MeasurementResult (n::Nat) = [MeasurementOutcome n]

-- StateVectors must be normalised and be without global phase
cleanVector :: KnownNat n => StateVector n -> StateVector n
cleanVector = removeGlobalPhase . normaliseVector

-- Measure wrt. standard basis
stdMeasure :: forall n. KnownNat n => [Int] -> StateVector n -> Either String (MeasurementResult n)
stdMeasure is v
    | length is == 0 = Right [MeasurementOutcome 1.0 [] v]
    | length is > n' = Left "Too many indices given"
    | anyInvalidIndices is = Left "Indices were invalid"
    | otherwise = Left "Not implemented"
    where
        n' = fromIntegral . natVal $ Proxy @n
        anyInvalidIndices = any (\i -> i < 0 || i >= n')

stdMeasureAll :: forall n. KnownNat n => StateVector n -> Either String (MeasurementResult n)
stdMeasureAll v =
    let
        n' = fromIntegral . natVal $ Proxy @n
        is = [0..(n'-1)]
    in
        stdMeasure is v

-- Measure wrt. the eigenbasis of a hermitian linear operator
obsMeasure :: forall n. KnownNat n => LinearOperator n -> StateVector n -> Either String (MeasurementResult n)
obsMeasure op v
    | not (isHermitian op) = Left "Operator is not hermitian"
    | otherwise = case findEigenbasis tol op of
        Left x -> Left x
        Right partitioned -> Right []

{-
-- StateVector is Nothing if probability is ~0
normaliseResult :: KnownNat n => [(Double, Maybe (StateVector n))] -> MeasurementResult n
normaliseResult = sortOutcomes . dropNothing
    where
        dropNothing :: [(Double, Maybe (StateVector n))] -> MeasurementResult n
        dropNothing xs = [(a, b) | (a, Just b) <- xs]

        sortOutcomes :: MeasurementResult n -> MeasurementResult n
        sortOutcomes = sortBy (comparing (Down . fst) <> comparing (map realPart . stateComponents . snd))

-- StateVectors must be normalised and without global phase
cleanVector :: KnownNat n => StateVector n -> StateVector n
cleanVector = removeGlobalPhase . normaliseVector

-- Measure a vector against a partition of an orthonormal basis
projectMeasure :: KnownNat n => [[StateVector n]] -> StateVector n -> MeasurementResult n
projectMeasure blocks v = normaliseResult $ map outcome blocks
    where
        outcome block =
            let
                amps = [(innerProduct b v, b) | b <- block]
                p = sum [(magnitude a)^(2::Int) | (a, _) <- amps]
                proj = foldr addVectors zeroVector [scaleVector a b | (a, b) <- amps]
            in
                if p < tol
                    then (p, Nothing)
                    else (p, Just (scaleVector (1 / sqrt p :+ 0) proj))

-- Measure wrt. std. computational basis
stdMeasure :: forall n. KnownNat n => StateVector n -> MeasurementResult n
stdMeasure v =
    let
        nq = fromIntegral (natVal $ Proxy @n)
        bits i = [if testBit i k then '1' else '0' | k <- [nq - 1, nq - 2 .. 0]]
        v' = cleanVector v
    in
        normaliseResult [
            (p, if p < tol then Nothing else basisVector @n (bits i))
            | (i, a) <- zip [0::Int ..] (stateComponents v'),
              let p = magnitude a^(2::Int)
        ]

-- Measure wrt. an observable
-- Recall that observables are just Hermitian Operators on the Hilbert Space
obsMeasure :: forall n. KnownNat n => LinearOperator n -> StateVector n -> Either String (MeasurementResult n)
obsMeasure op v
    | not (isHermitian op) = Left "Operator is not hermitian"
    | otherwise = case findEigenbasis tol op of
        Left x -> Left x
        Right partitioned -> Right . projectMeasure (map eigenvectors partitioned) $ cleanVector v
-}
