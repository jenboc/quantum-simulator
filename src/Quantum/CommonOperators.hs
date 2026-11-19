-- |
-- Module: Quantum.CommonOperators
-- Description: A set of common linear operators used in quantum circuits
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- Contains frequently used linear operators that are used as gates in quantum
-- circuits
module Quantum.CommonOperators where

import GHC.TypeNats
import Data.Complex
import Data.Maybe (fromJust)
import Data.Proxy
import Data.Bits

import Maths

-- | The Pauli X operator
pauliX :: LinearOperator 1
pauliX = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [0, 1],
        fromJust $ mkStateVector [1, 0]
    ]

-- | The Pauli Y operator
pauliY :: LinearOperator 1
pauliY = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [0, 0 :+ 1],
        fromJust $ mkStateVector [0 :+ (-1), 0]
    ]

-- | The Pauli Z operator
pauliZ :: LinearOperator 1
pauliZ = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [1, 0],
        fromJust $ mkStateVector [0, -1]
    ]

-- | The Hadamard operator
hadamard :: LinearOperator 1
hadamard = scaleVector (1 / (sqrt 2) :+ 0) $ fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [1, 1],
        fromJust $ mkStateVector [1, -1]
    ]

-- | The CNOT operator
cnot :: LinearOperator 2
cnot = fromJust $ mkLinearOperator $ map fromJust
    [
        mkStateVector [1, 0, 0, 0],
        mkStateVector [0, 1, 0, 0],
        mkStateVector [0, 0, 0, 1],
        mkStateVector [0, 0, 1, 0]
    ]

-- | The Bell state preparation operator
bell :: LinearOperator 2
bell = composeLinearOperators cnot (tensorOps hadamard (idOperator @1))

-- | The SWAP operator
swap :: forall n. KnownNat n => Int -> Int -> Maybe (LinearOperator n)
swap a b
    | a < 0 || a >= n' || b < 0 || b >= n' = Nothing
    | a == b = Just idOperator
    | otherwise = mkLinearOperator
        [
            fromJust $ mkStateVector [if i == swapIdx j then 1 else 0 | j <- [0..d-1]]
            | i <- [0..d-1]
        ]
    where
        n' = fromIntegral . natVal $ Proxy @n
        d = 2^n'

        swapIdx :: Int -> Int
        swapIdx x
            | testBit x a == testBit x b = x
            | otherwise = x `xor` (bit a .|. bit b)
