-- |
-- Module: Quantum.Measurement
-- Description: Some functions which perform projection measurements on state vectors
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- This module contains functions which apply projection measurements on arbitrary
-- state vectors.
module Quantum.Measurement 
    (
        MeasurementOutcome(..),
        MeasurementResult,

        StdBasisMeasurementOutcome,
        StdBasisMeasurementResult,

        ObservationMeasurementOutcome,
        ObservationMeasurementResult,

        stdMeasure,
        obsMeasure
    ) where

import GHC.TypeNats
import Data.Complex
import Data.Proxy
import Data.Bits (Bits(testBit))
import Data.List (sortBy, nub)
import Data.Maybe (fromJust, catMaybes)

import qualified Data.Map as M

import Maths

-- Tolerance for double comparison
tol :: Double
tol = 1e-12

-- | Represents a single potential outcome from a measurement
data MeasurementOutcome a (n::Nat) = MeasurementOutcome
    {
        probability :: Double,
        outcome :: a,
        resultingState :: StateVector n
    }
    deriving (Show, Eq)

-- | Represents the set of all possible results from a measurement
type MeasurementResult a (n::Nat) = [MeasurementOutcome a n]

-- | Represents an outcome of a standard basis measurement which are
-- the bit representations of the measured basis state
type StdBasisMeasurementOutcome (n::Nat) = MeasurementOutcome [Int] n

-- | A set of all possible outcomes from a standard basis measurement
type StdBasisMeasurementResult (n::Nat) = MeasurementResult [Int] n

-- | Represents an outcome of an observation. Observables are equivalent to
-- Hermitian linear operators and the only measureable features are their eigenvalues.
type ObservationMeasurementOutcome (n::Nat) = MeasurementOutcome (Complex Double) n

-- | A set of all possible outcomes from an observation
type ObservationMeasurementResult (n::Nat) = MeasurementResult (Complex Double) n

-- StateVectors must be normalised and be without global phase
cleanVector :: KnownNat n => StateVector n -> StateVector n
cleanVector = removeGlobalPhase . normaliseVector

-- Returned MeasurementResults must only contain outcomes with non-zero probability
-- and they should be sorted
cleanResult :: KnownNat n => MeasurementResult a n -> MeasurementResult a n
cleanResult rs = sortBy (\a b -> compare (probability a) (probability b)) $
    filter (\o -> probability o > tol) rs

-- | Performs a projective measurement with respect to the computational basis
stdMeasure :: forall n. KnownNat n => [Int] -> StateVector n -> Either String (StdBasisMeasurementResult n)
stdMeasure uncleanIs uncleanV
    | m == 0 = Right [MeasurementOutcome 1.0 [] v]
    | m > n' = Left "Too many indices given"
    | anyInvalidIndices is = Left "Indices were invalid"
    | otherwise = Right . cleanResult $ mkResult calcProbabilities
    where
        -- Clean inputs by removing duplicates and normalising / removing global phase
        is = nub uncleanIs
        v = cleanVector uncleanV
        
        -- Used for validity checking
        n' = fromIntegral . natVal $ Proxy @n
        m = length is
        anyInvalidIndices = any (\i -> i < 0 || i >= n')

        -- Extract bits that we want to measure from an idx
        extractBits :: Int -> [Int]
        extractBits idx = map (\i -> if testBit idx i then 1 else 0) is

        -- Construct MeasurementResult n from calculated probability map
        mkResult :: M.Map [Int] Double -> StdBasisMeasurementResult n
        mkResult = map snd . M.toList . M.mapWithKey mkOutcome . M.filter (> 0)

        mkOutcome :: [Int] -> Double -> StdBasisMeasurementOutcome n
        mkOutcome o p = MeasurementOutcome
            {
                probability = p,
                outcome = o,
                resultingState = projState o
            }

        -- Calculate probabilities
        calcProbabilities :: M.Map [Int] Double
        calcProbabilities = foldl' accProbabilities M.empty (zip [0..] (stateComponents v))
       
        accProbabilities :: M.Map [Int] Double -> (Int, Complex Double) -> M.Map [Int] Double
        accProbabilities probs (idx, amp) =
            let
                res = extractBits idx
                p = (magnitude amp)**2
            in
                M.insertWith (+) res p probs

        -- Project to resulting states
        projState :: [Int] -> StateVector n
        projState outcome =
            normaliseVector . fromJust $ mkStateVector [
                if extractBits idx == outcome
                    then amp
                    else 0
                | (idx, amp) <- zip [0..] (stateComponents v)
            ]

-- | Performs a projective measurement wrt. the eigenbasis of a hermitian linear operator
obsMeasure :: forall n. KnownNat n => LinearOperator n -> StateVector n -> Either String (ObservationMeasurementResult n)
obsMeasure op uncleanV
    | not (isHermitian op) = Left "Operator is not hermitian"
    | otherwise = case findHermitianEigenbasis tol op of
        Left x -> Left x
        Right partitioned -> Right . cleanResult $ projMeasure partitioned
    where
        v = cleanVector uncleanV

        projMeasure :: PartitionedEigenbasis n -> ObservationMeasurementResult n
        projMeasure = catMaybes . map outcome 

        outcome :: Eigenspace n -> Maybe (ObservationMeasurementOutcome n)
        outcome (Eigenspace val vecs) =
            let
                amps = [(innerProduct u v, u) | u <- vecs]
                p = sum [(magnitude a)^(2::Int) | (a, _) <- amps]
                proj = foldr addVectors zeroVector [scaleVector a b | (a, b) <- amps]
            in
                if p < tol
                    then Nothing
                    else Just $ MeasurementOutcome p val (normaliseVector proj)
