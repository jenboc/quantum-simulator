{-# LANGUAGE UndecidableInstances #-}

module Quantum.QuantumCircuit
    (
        QuantumCircuit,
        mkStdMeasurement,
        mkObservation
    ) where

import GHC.TypeNats
import Data.Proxy

import Maths
import Quantum.Circuit
import Quantum.UnitaryCircuit

data QuantumCircuit (i::Nat) (q::Nat) (c::Nat) where
    -- A unitary subcircuit ONLY outputs qubits
    UnitarySubcircuit :: UnitaryCircuit n -> QuantumCircuit n n 0
    -- A standard measurement collapses a single qubit
    StandardMeasurement :: (KnownNat q, KnownNat c) => Int -> QuantumCircuit (q + c) (q - 1) (c + 1)
    -- An observation is a measurement based upon the eigenbasis of a linear operator
    Observation 
        :: (KnownNat q, KnownNat c, KnownNat n)
        => String
        -> LinearOperator n 
        -> [Int] 
        -> QuantumCircuit (q + c) (q - n) (c + n)
   
    -- Combine the above blocks
    Sequential :: QuantumCircuit i q1 c1 -> QuantumCircuit q1 q2 c2 -> QuantumCircuit i q2 (c1 + c2)

mkStdMeasurement :: forall q c. (KnownNat q, KnownNat c) => Int -> Maybe (QuantumCircuit (q + c) (q - 1) (c + 1))
mkStdMeasurement idx
    | idx < 0 || idx >= n = Nothing
    | otherwise = Just $ StandardMeasurement idx
    where
        q' = natVal $ Proxy @q
        c' = natVal $ Proxy @c
        n = fromIntegral (q' + c')

mkObservation
    :: forall q c n. (KnownNat q, KnownNat c, KnownNat n)
    => String
    -> LinearOperator n
    -> [Int]
    -> Maybe (QuantumCircuit (q + c) (q - n) (c + n))
mkObservation label op xs
    | length xs /= n' || any outOfRange xs || not (isHermitian op) = Nothing
    | otherwise = Just (Observation label op xs)
    where
        n' = fromIntegral (natVal $ Proxy @n)
        q' = natVal $ Proxy @q
        c' = natVal $ Proxy @c
        xMax = fromIntegral (q' + c')
        outOfRange x = x < 0 || x >= xMax

-- Combination of 2 Quantum Circuits
instance (c ~ c1 + c2) => SequentialCircuit
    (QuantumCircuit i q1 c1)
    (QuantumCircuit q1 q2 c2)
    (QuantumCircuit i q2 c)
    where
        sequential = Sequential

-- UnitaryCircuit is embedded in QuantumCircuit via the UnitarySubcircuit constructor
-- but we have to give instances in both directions to keep a single function
instance SequentialCircuit
    (UnitaryCircuit i)
    (QuantumCircuit i q c)
    (QuantumCircuit i q c)
    where
        sequential u q = Sequential (UnitarySubcircuit u) q

instance SequentialCircuit
    (QuantumCircuit i q c)
    (UnitaryCircuit q)
    (QuantumCircuit i q c)
    where
        sequential q u = Sequential q (UnitarySubcircuit u)
