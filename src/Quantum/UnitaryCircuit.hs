{-# LANGUAGE AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise
                -fplugin GHC.TypeLits.KnownNat.Solver #-}

module Quantum.UnitaryCircuit
    (
        UnitaryCircuit,
        mkGate,
        mkParallel,
        mkControlledGate,
        mkSwap,
        execCircuit
    ) where

import GHC.TypeNats
import Data.Proxy
import Data.Maybe (fromJust)
import Data.List (sort)

import Maths
import Quantum.Circuit
import Quantum.CommonOperators (swap)
import Quantum.Helpers (controlledOperator)

data UnitaryCircuit (n::Nat) where
    -- A gate is a linear operator along with a label
    Gate :: String -> LinearOperator n -> UnitaryCircuit n
    Sequential :: UnitaryCircuit n -> UnitaryCircuit n -> UnitaryCircuit n
    Parallel :: (KnownNat n, KnownNat m) => UnitaryCircuit n -> UnitaryCircuit m -> UnitaryCircuit (n + m)
    Swap :: Int -> Int -> UnitaryCircuit n
    ControlledGate :: (KnownNat c, KnownNat k) => String -> [Int] -> LinearOperator k -> UnitaryCircuit (k + c)

mkGate :: KnownNat n => String -> LinearOperator n -> Maybe (UnitaryCircuit n)
mkGate label op
    | isUnitary op = Just $ Gate label op
    | otherwise = Nothing

mkParallel :: (KnownNat n, KnownNat m) => UnitaryCircuit n -> UnitaryCircuit m -> UnitaryCircuit (n + m)
mkParallel = Parallel

mkControlledGate :: forall c k. (KnownNat c, KnownNat k) => String -> [Int] -> LinearOperator k -> Maybe (UnitaryCircuit (k + c))
mkControlledGate label qs op
    | invalidIndices || listMismatch = Nothing
    | c' == 0 = Nothing
    | otherwise = Just $ ControlledGate @c label (sort qs) op
    where
        k' = fromIntegral . natVal $ Proxy @k
        c' = fromIntegral . natVal $ Proxy @c
        listMismatch = c' /= length qs
        invalidIndices = any (\q -> q < 0 || q >= k' + c') qs

mkSwap :: forall n. KnownNat n => Int -> Int -> Maybe (UnitaryCircuit n)
mkSwap a b = let n' = fromIntegral . natVal $ Proxy @n in
    if a < 0 || b < 0 || a >= n' || b >= n' || a == b
        then Nothing
        else Just $ Swap a b

-- Unitary operators form a group with composition, so it is definitely a monoid
instance Semigroup (UnitaryCircuit n) where
    (<>) = Sequential

instance KnownNat n => Monoid (UnitaryCircuit n) where
    mempty = Gate "I" idOperator

instance SequentialCircuit (UnitaryCircuit n) (UnitaryCircuit n) (UnitaryCircuit n) where
    sequential = (<>)

-- Parse the circuit as a single linear operator
asLinearOperator :: forall n. KnownNat n => UnitaryCircuit n -> LinearOperator n
asLinearOperator (Gate _ op) = op
asLinearOperator (Sequential a b) = composeLinearOperators (asLinearOperator b) (asLinearOperator a)
asLinearOperator (Parallel a b) = tensorOps (asLinearOperator a) (asLinearOperator b)
asLinearOperator (Swap a b) = fromJust $ swap a b
asLinearOperator (ControlledGate @c _ qs op) = conjugatedControlOp
    where
        c' = fromIntegral . natVal $ Proxy @c
        n' = fromIntegral . natVal $ Proxy @n
        swaps = foldl1 composeLinearOperators $ reverse
            [
                fromJust $ swap @n
                (toBitIndex (qs !! k))
                (toBitIndex k)
                | k <- [0..c' - 1]
            ]
        toBitIndex q = n' - 1 - q
        controlOp = controlledOperator @c op
        conjugatedControlOp = composeLinearOperators (composeLinearOperators swaps controlOp) swaps

-- Two circuits are equivalent if they carry out the same unitary operation
instance KnownNat n => Eq (UnitaryCircuit n) where
    a == b = (asLinearOperator a) == (asLinearOperator b)

-- Execute a circuit
instance KnownNat n => ExecutableCircuit (UnitaryCircuit n) (StateVector n) (StateVector n) where
    execCircuit c v = applyLinearOperator (asLinearOperator c) v
