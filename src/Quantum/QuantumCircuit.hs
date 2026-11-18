{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise
                -fplugin GHC.TypeLits.KnownNat.Solver #-}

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

data QuantumCircuit (n::Nat) where
    -- A unitary subcircuit ONLY outputs qubits
    UnitarySubcircuit :: UnitaryCircuit n -> QuantumCircuit n
    
    -- A standard measurement collapses a single qubit
    StandardMeasurement :: [Int] -> QuantumCircuit n

    -- An observation is a measurement based upon the eigenbasis of a linear operator
    Observation 
        :: KnownNat n
        => String
        -> LinearOperator n
        -> QuantumCircuit n
   
    -- Combine the above blocks
    Sequential 
        :: KnownNat n
        => QuantumCircuit n
        -> QuantumCircuit n
        -> QuantumCircuit n

data CircuitResult (n::Nat) = CircuitResult
    {
        outputState :: StateVector n,
        basisMeasurements :: [[Int]],
        observations :: [Complex Double]
    }

mkStdMeasurement :: forall n. KnownNat n => [Int] -> Maybe (QuantumCircuit n)
mkStdMeasurement is
    | null is || any (\idx -> idx < 0 || idx >= n) is = Nothing
    | otherwise = Just $ StandardMeasurement (nub is)
    where
        n = fromIntegral . natVal $ Proxy @n

mkObservation
    :: KnownNat n
    => String
    -> LinearOperator n
    -> Maybe (QuantumCircuit n)
mkObservation label op
    | not (isHermitian op) = Nothing
    | otherwise = Just (Observation label op)

-- Combination of 2 Quantum Circuits
instance KnownNat n => SequentialCircuit
    (QuantumCircuit n)
    (QuantumCircuit n)
    (QuantumCircuit n)
    where
        sequential = Sequential

-- UnitaryCircuit is embedded in QuantumCircuit via the UnitarySubcircuit constructor
-- but we have to give instances in both directions to keep a single function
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

-- Execution is only ever sequential, but measurement involves some random
-- sampling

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

instance KnownNat n => ExecutableCircuit
    (QuantumCircuit n)
    (StateVector n)
    (IO (CircuitResult n))
    where
        -- A unitary subcircuit just executes itself, with no measurements
        execCircuit (UnitarySubcircuit c) inp = return CircuitResult
            {
                outputState = execCircuit c inp,
                basisMeasurements = [],
                observations = []
            }

        -- Sequential just accumulates measurement results and feeds state forward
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
