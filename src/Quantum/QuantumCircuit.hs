{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise
                -fplugin GHC.TypeLits.KnownNat.Solver #-}

module Quantum.QuantumCircuit
    (
        QuantumCircuit,
        mkStdMeasurement,
        mkObservation
    ) where

import GHC.TypeNats
import Data.Proxy
import Data.Maybe

import Maths
import Quantum.Circuit
import Quantum.UnitaryCircuit

data QuantumCircuit (n::Nat) where
    -- A unitary subcircuit ONLY outputs qubits
    UnitarySubcircuit :: UnitaryCircuit n -> QuantumCircuit n
    
    -- A standard measurement collapses a single qubit
    StandardMeasurement :: [Int] -> QuantumCircuit n

    -- An observation is a measurement based upon the eigenbasis of a linear operator
    Observation 
        :: (KnownNat n, KnownNat q)
        => String
        -> LinearOperator q
        -> QuantumCircuit n
   
    -- Combine the above blocks
    Sequential 
        :: KnownNat n
        => QuantumCircuit n
        -> QuantumCircuit n
        -> QuantumCircuit n

mkStdMeasurement :: forall n. KnownNat n => [Int] -> Maybe (QuantumCircuit n)
mkStdMeasurement is
    | any (\idx -> idx < 0 || idx >= n) is = Nothing
    | otherwise = Just $ StandardMeasurement is
    where
        n = fromIntegral . natVal $ Proxy @n

mkObservation
    :: forall q c n. (KnownNat q, KnownNat n)
    => String
    -> LinearOperator q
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

instance KnownNat n => ExecutableCircuit
    (QuantumCircuit n)
    (StateVector n)
    (IO (StateVector n, [Int]))
    where
        -- A unitary subcircuit just executes itself, with no measurements
        execCircuit (UnitarySubcircuit c) inp = return (execCircuit c inp, [])

        -- Sequential just accumulates measurement results and feeds state forward
        execCircuit (Sequential c1 c2) inp = do
            (inp1, res1) <- execCircuit c1 inp
            (finalState, res2) <- execCircuit c2 inp1
            return (finalState, res1 ++ res2)

        execCircuit _ _ = error "Not Implemented"

        -- Measurement and Observations call the respective helper functions
        -- and samples from the returned distribution
        -- execCircuit (StandardMeasurement k) inp = return (inp, [])

        -- execCircuit (Observation _ op ks) inp = return (inp, [])
