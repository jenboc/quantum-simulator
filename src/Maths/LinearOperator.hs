{-# LANGUAGE AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise
                -fplugin GHC.TypeLits.KnownNat.Solver #-}

-- |
-- Module: Maths.LinearOperator
-- Description: Contains the definition of LinearOperator and their interactions with StateVectors
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- This module contains the definition of the LinearOperator type alongside functions
-- which allows users to easily create and manipulate them, and use them to manipulate
-- StateVectors
module Maths.LinearOperator
    (
        LinearOperator,
        mkLinearOperator,
        linOpBasisImage,
        applyLinearOperator,
        composeLinearOperators,
        idOperator,
        tensorOps,
        liftOperator,
        isHermitian,
        isUnitary,
        adjoint
    ) where

import GHC.TypeNats
import Data.Complex
import Data.List (transpose)
import Data.Maybe (fromJust)
import Data.Proxy

import Maths.VectorSpace
import Maths.StateVector

-- | A linear operator on n qubits is uniquely defined by the images of the 2^n
-- basis vectors under the operator. Equivalently, we store the LinearOperator using
-- the transpose of its respective matrix.
newtype LinearOperator (qubitCount::Nat) = LinearOperator [StateVector qubitCount]
    deriving (Show)

-- | Two linear operators are equal if and only if their images are the same
instance KnownNat n => Eq (LinearOperator n) where
    (LinearOperator us) == (LinearOperator vs) = and (zipWith (==) us vs)

-- | A smart constructor for constructing linear operators which ensures the correct
-- number of images is provided.
mkLinearOperator :: forall n. KnownNat n => [StateVector n] -> Maybe (LinearOperator n)
mkLinearOperator xs
    | length xs /= 2^(natVal $ Proxy @n) = Nothing
    | otherwise = Just $ LinearOperator xs

-- | Returns the images of the basis vectors under this linear operator
linOpBasisImage :: LinearOperator n -> [StateVector n]
linOpBasisImage (LinearOperator xs) = xs

-- | The set of linear operators on a vector space form a vector space in its own right,
-- with matrix addition.
instance KnownNat n => VectorSpace (LinearOperator n) (Complex Double) where
    zeroVector = LinearOperator $ replicate (2^(natVal $ Proxy @n)) zeroVector

    addVectors (LinearOperator x) (LinearOperator y)
        = LinearOperator $ zipWith addVectors x y

    scaleVector k (LinearOperator x)
        = LinearOperator $ map (scaleVector k) x

-- | Applies a linear operator to a state vector
applyLinearOperator :: KnownNat n => LinearOperator n -> StateVector n -> StateVector n
applyLinearOperator (LinearOperator h) v = let v' = stateComponents v in
    foldl addVectors zeroVector $ zipWith (scaleVector) v' h

-- | Composes two linear operators
composeLinearOperators :: KnownNat n => LinearOperator n -> LinearOperator n -> LinearOperator n
composeLinearOperators f (LinearOperator g) =
    LinearOperator $ map (applyLinearOperator f) g

-- | Constructs the identity operator on n qubits I_n
idOperator :: forall n. KnownNat n => LinearOperator n
idOperator = let n'::Int = 2^(natVal $ Proxy @n) in
    LinearOperator
    [
        fromJust $ mkStateVector [if i == j then 1 else 0 | j <- [1..n']]
        | i <- [1..n']
    ]

-- | Tensors together two linear operators
tensorOps :: (KnownNat n, KnownNat m, KnownNat (n + m))
    => LinearOperator n -> LinearOperator m -> LinearOperator (n + m)
tensorOps (LinearOperator xs) (LinearOperator ys) =
    LinearOperator [tensorStates x y | x <- xs, y <- ys]

-- | Lifts a linear operator which acts on m qubits to act on a larger quantum system.
-- The lifted operator acts on qubits k .. k+m-1, with r qubits after.
liftOperator
  :: forall k r m. (KnownNat k, KnownNat r, KnownNat m)
  => LinearOperator m -> LinearOperator (k + m + r)
liftOperator u =
    tensorOps (tensorOps (idOperator @k) u) (idOperator @r)

-- | Forms the adjoint linear operator which is given by the complex conjugate of its matrix.
adjoint :: forall n. KnownNat n => LinearOperator n -> LinearOperator n
adjoint (LinearOperator images) = 
    LinearOperator
    [
        fromJust $ mkStateVector (map conjugate row)
        | row <- transpose (map stateComponents images)
    ]

-- | Checks if a linear operator is hermitian
isHermitian :: KnownNat n => LinearOperator n -> Bool
isHermitian u = u == adjoint u

-- | Checks if a linear operator is unitary
isUnitary :: forall n. KnownNat n => LinearOperator n -> Bool
isUnitary u = composeLinearOperators u (adjoint u) == idOperator @n
