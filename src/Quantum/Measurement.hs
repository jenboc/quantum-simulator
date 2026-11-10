module Quantum.Measurement 
    (
        stdMeasure,
        MeasurementResult
    ) where

import GHC.TypeNats
import Data.Complex
import Data.Proxy
import Data.Bits (Bits(testBit))
import Data.List (sortBy)
import Data.Ord

import Quantum.Helpers
import Maths

-- Each outcome is (probability, post-measurement state)
type MeasurementResult (n::Nat) = [(Double, StateVector n)]

-- StateVector is Nothing if probability is ~0
normaliseResult :: KnownNat n => [(Double, Maybe (StateVector n))] -> MeasurementResult n
normaliseResult = sortOutcomes . dropNothing
    where
        dropNothing :: [(Double, Maybe (StateVector n))] -> MeasurementResult n
        dropNothing xs = [(a, b) | (a, Just b) <- xs]

        sortOutcomes :: MeasurementResult n -> MeasurementResult n
        sortOutcomes = sortBy (comparing (Down . fst) <> comparing (map realPart . stateComponents . snd))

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
                if p < 1e-12
                    then (p, Nothing)
                    else (p, Just (scaleVector (1 / sqrt p :+ 0) proj))

-- Measure wrt. std. computational basis
stdMeasure :: forall n. KnownNat n => StateVector n -> MeasurementResult n
stdMeasure v =
    let
        nq = fromIntegral (natVal $ Proxy @n)
        bits i = [if testBit i k then '1' else '0' | k <- [nq - 1, nq - 2 .. 0]]
        v' = normaliseVector v
    in
        normaliseResult [
            (p, if p < 1e-12 then Nothing else basisVector @n (bits i))
            | (i, a) <- zip [0::Int ..] (stateComponents v'),
              let p = magnitude a^(2::Int)
        ]
