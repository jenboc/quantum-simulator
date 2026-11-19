{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise
                -fplugin GHC.TypeLits.KnownNat.Solver #-}

-- |
-- Module: Quantum.QuantumCircuit
-- Description: Types and functions supporting the representation of general quantum circuits
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- This module contains the definitions and functions for users to create more
-- general quantum circuits
module Quantum.QuantumCircuit
    (
        QuantumCircuit,
        CircuitResult(..),
        mkStdMeasurement,
        mkObservation
    ) where

import GHC.TypeNats
import Data.Proxy
import Data.Complex
import Data.List (nub)
import System.Random (randomRIO)

import Maths
import Quantum.Circuit
import Quantum.UnitaryCircuit
import Quantum.Measurement

-- | A general quantum circuit which allows for both projection measurements
-- and unitary operations, and operates on n qubits
data QuantumCircuit (n::Nat) where
    -- | A unitary circuits allows for a natural embedding of UnitaryCircuit
    -- in QuantumCircuit.
    UnitarySubcircuit :: UnitaryCircuit n -> QuantumCircuit n
    
    -- | Represents a projection measurement wrt. the computational basis on
    -- the provided qubits
    StandardMeasurement :: [Int] -> QuantumCircuit n

    -- | Represents a projection measurement based upon the eigenbasis
    -- of a hermitian linear operator
    Observation 
        :: KnownNat n
        => String
        -> LinearOperator n
        -> QuantumCircuit n
   
    -- | Represents the sequential composition of other QuantumCircuit blocks
    Sequential 
        :: KnownNat n
        => QuantumCircuit n
        -> QuantumCircuit n
        -> QuantumCircuit n

-- | Represents the result gained from running a quantum circuit, including the
-- resulting quantum state, and the measured classical outcomes
data CircuitResult (n::Nat) = CircuitResult
    {
        outputState :: StateVector n,
        basisMeasurements :: [[Int]],
        observations :: [Complex Double]
    }

-- | Constructs a measurement gate representing the measurement of the given qubits
-- wrt. the computational basis. Returns Nothing if the provided indices are invalid.
--
-- We use the convention that qubit 0 is the LSB
mkStdMeasurement :: forall n. KnownNat n => [Int] -> Maybe (QuantumCircuit n)
mkStdMeasurement is
    | null is || any (\idx -> idx < 0 || idx >= n) is = Nothing
    | otherwise = Just $ StandardMeasurement (nub is)
    where
        n = fromIntegral . natVal $ Proxy @n

-- | Constructs a measurement gate representing the observation of n qubits
-- wrt. a hermitian operator acting on these qubits. Returns Nothing if the provided
-- operator is not hermitian
mkObservation
    :: KnownNat n
    => String
    -> LinearOperator n
    -> Maybe (QuantumCircuit n)
mkObservation label op
    | not (isHermitian op) = Nothing
    | otherwise = Just (Observation label op)

{- The SequentialCircuit instances are split into cases to allow for easy
 - composition of QuantumCircuits and UnitaryCircuits via the natural embedding -}

instance KnownNat n => SequentialCircuit
    (QuantumCircuit n)
    (QuantumCircuit n)
    (QuantumCircuit n)
    where
        sequential = Sequential

instance KnownNat n => SequentialCircuit
    (UnitaryCircuit n)
    (QuantumCircuit n)
    (QuantumCircuit n)
    where
        sequential u q = Sequential (UnitarySubcircuit u) q

instance KnownNat n => SequentialCircuit
    (QuantumCircuit n)
    (UnitaryCircuit n)
    (QuantumCircuit n)
    where
        sequential q u = Sequential q (UnitarySubcircuit u)

-- Take a random sample taking a measurement result as a distribution
sampleMeasurementRes :: MeasurementResult a n -> IO (MeasurementOutcome a n)
sampleMeasurementRes [] = error "Cannot sample empty MeasurementResult"
sampleMeasurementRes res = do
    p <- randomRIO (0.0, 1.0)
    return $ select p res
    where
        select :: Double -> MeasurementResult a n -> MeasurementOutcome a n
        select _ [x] = x
        select p (x:xs)
            | p < probability x = x
            | otherwise = select (p - probability x) xs
        select _ [] = error "Invalid measurement probabilities"

-- Executing a QuantumCircuit is done via case analysis
instance KnownNat n => ExecutableCircuit
    (QuantumCircuit n)
    (StateVector n)
    (IO (CircuitResult n))
    where
        execCircuit (UnitarySubcircuit c) inp = return CircuitResult
            {
                outputState = execCircuit c inp,
                basisMeasurements = [],
                observations = []
            }

        execCircuit (Sequential c1 c2) inp = do
            r1 <- execCircuit c1 inp
            r2 <- execCircuit c2 (outputState r1)
            return CircuitResult
                {
                    outputState = outputState r2,
                    basisMeasurements = basisMeasurements r1 ++ basisMeasurements r2,
                    observations = observations r1 ++ observations r2
                }

        -- We throw errors here since they shouldn't occur (in theory)
        -- provided that our previous validation (e.g. smart constructors)
        -- are correct

        execCircuit (StandardMeasurement is) inp =
            let
                dist = case stdMeasure is inp of
                    Left err -> error err
                    Right r -> r
            in do
                sampledOutcome <- sampleMeasurementRes dist
                return CircuitResult
                    {
                        outputState = resultingState sampledOutcome,
                        basisMeasurements = [outcome sampledOutcome],
                        observations = []
                    }

        execCircuit (Observation _ op) inp =
            let
                dist = case obsMeasure op inp of
                    Left err -> error err
                    Right r -> r
            in do
                sampledOutcome <- sampleMeasurementRes dist
                return CircuitResult
                    {
                        outputState = resultingState sampledOutcome,
                        basisMeasurements = [],
                        observations = [outcome sampledOutcome]
                    }
