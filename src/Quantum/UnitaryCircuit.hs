module Quantum.UnitaryCircuit
    (
        UnitaryCircuit,
        mkGate,
        mkParallel,
        execCircuit
    ) where

import GHC.TypeNats

import Maths

data UnitaryCircuit (n::Nat) where
    Gate :: String -> LinearOperator n -> UnitaryCircuit n
    Sequential :: UnitaryCircuit n -> UnitaryCircuit n -> UnitaryCircuit n
    Parallel :: (KnownNat n, KnownNat m) => UnitaryCircuit n -> UnitaryCircuit m -> UnitaryCircuit (n + m)

mkGate :: KnownNat n => String -> LinearOperator n -> Maybe (UnitaryCircuit n)
mkGate label op
    | isUnitary op = Just $ Gate label op
    | otherwise = Nothing

mkParallel :: (KnownNat n, KnownNat m) => UnitaryCircuit n -> UnitaryCircuit m -> UnitaryCircuit (n + m)
mkParallel = Parallel

-- Unitary operators form a group with composition, so it is definitely a monoid
instance Semigroup (UnitaryCircuit n) where
    (<>) = Sequential

instance KnownNat n => Monoid (UnitaryCircuit n) where
    mempty = Gate "I" idOperator

-- Parse the circuit as a single linear operator
asLinearOperator :: KnownNat n => UnitaryCircuit n -> LinearOperator n
asLinearOperator (Gate _ op) = op
asLinearOperator (Sequential a b) = composeLinearOperators (asLinearOperator b) (asLinearOperator a)
asLinearOperator (Parallel a b) = tensorOps (asLinearOperator a) (asLinearOperator b)

-- Execute a circuit
execCircuit :: KnownNat n => UnitaryCircuit n -> StateVector n -> StateVector n
execCircuit c v = applyLinearOperator (asLinearOperator c) v
