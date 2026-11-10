module Quantum.Measurement 
    (
        stdMeasure
    ) where

import GHC.TypeNats
import Data.Complex
import Data.Proxy
import Data.Maybe

import Quantum.Helpers
import Maths
import Data.Bits (Bits(testBit))

-- Each outcome is (probability, post-measurement state)
-- State is Nothing when p = 0, since no state results
type MeasurementResult (n::Nat) = [(Double, Maybe (StateVector n))]

-- Measure a vector against a partition of an orthonormal basis
projectMeasure :: KnownNat n => [[StateVector n]] -> StateVector n -> MeasurementResult n
projectMeasure blocks v = map outcome blocks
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
    in
        [
            (p, if p < 1e-12 then Nothing else basisVector @n (bits i))
            | (i, a) <- zip [0::Int ..] (stateComponents v),
              let p = magnitude a^(2::Int)
        ]
