module Quantum.CommonOperators where

import GHC.TypeNats
import Data.Complex
import Data.Maybe (fromJust)
import Data.Proxy
import Data.Bits

import Maths

pauliX :: LinearOperator 1
pauliX = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [0, 1],
        fromJust $ mkStateVector [1, 0]
    ]

pauliY :: LinearOperator 1
pauliY = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [0, 0 :+ 1],
        fromJust $ mkStateVector [0 :+ (-1), 0]
    ]

pauliZ :: LinearOperator 1
pauliZ = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [1, 0],
        fromJust $ mkStateVector [0, -1]
    ]

hadamard :: LinearOperator 1
hadamard = scaleVector (1 / (sqrt 2) :+ 0) $ fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [1, 1],
        fromJust $ mkStateVector [1, -1]
    ]

cnot :: LinearOperator 2
cnot = fromJust $ mkLinearOperator $ map fromJust
    [
        mkStateVector [1, 0, 0, 0],
        mkStateVector [0, 1, 0, 0],
        mkStateVector [0, 0, 0, 1],
        mkStateVector [0, 0, 1, 0]
    ]

bell :: LinearOperator 2
bell = composeLinearOperators cnot (tensorOps hadamard (idOperator @1))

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
