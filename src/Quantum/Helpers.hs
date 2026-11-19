{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise
                -fplugin GHC.TypeLits.KnownNat.Solver #-}

-- |
-- Module: Quantum.Helpers
-- Description: Some convenient helper functions for users
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- Contains useful helper functions which allow users to create "controlled operators"
-- and easily form vectors in the computational basis.
module Quantum.Helpers where

import Control.Monad
import GHC.TypeNats
import Data.Proxy
import Data.Maybe (fromJust)
import Data.Complex

import Maths

-- | Forms a computational basis vector from a string
basisVector :: forall n. KnownNat n => String -> Maybe (StateVector n)
basisVector s = let n' = (fromIntegral $ natVal $ Proxy @n) in
    do
        guard (length s == n')
        idx <- foldM step 0 s
        mkStateVector [if i == idx then 1 else 0 | i <- [0..2^(length s) - 1]]
    where
        step :: Int -> Char -> Maybe Int
        step acc '0' = Just (2 * acc)
        step acc '1' = Just (2 * acc + 1)
        step _ _ = Nothing

-- | Forms a controlled operator (C^n-U where U acts on q qubits)
controlledOperator :: forall n q. (KnownNat n, KnownNat q) => LinearOperator q -> (LinearOperator (n + q))
controlledOperator op = fromJust . mkLinearOperator $ map (fromJust . mkStateVector) matrixTransp
    where
        d :: Int
        d = 2^(natVal $ Proxy @q)

        k :: Int
        k = 2^(natVal $ Proxy @n)

        finalDim :: Int
        finalDim = d * k

        matrixTransp :: [[Complex Double]] 
        matrixTransp = [[entry i j | j <- [0..finalDim - 1]] | i <- [0..finalDim - 1]]

        images :: [StateVector q]
        images = linOpBasisImage op

        entry :: Int -> Int -> Complex Double
        entry i j
            | i `div` d == k - 1 && j `div` d == k - 1
                = stateComponents (images !! (i `mod` d)) !! (j `mod` d)
            | i == j = 1
            | otherwise = 0
