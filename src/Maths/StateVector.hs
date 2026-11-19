-- |
-- Module: Maths.StateVector
-- Description: Definitions and helper functions for handling StateVectors
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- This module contains the definition of a StateVector and some helper
-- functions which allow library users to construct and manipulate them.
module Maths.StateVector
    (
        StateVector,
        mkStateVector,
        stateComponents,
        removeGlobalPhase,
        tensorStates
    ) where

import GHC.TypeNats
import Data.Complex
import Data.Proxy
import Data.List

import Maths.VectorSpace

-- | An n-qubit state vector is a vector in CC^(2^n).
-- Dimension is handled at the type level.
newtype StateVector (qubitCount::Nat) = StateVector [Complex Double]
    deriving Show

-- | Since we are using floating point arithmetic, we take equality to be
-- approximate equality.
instance KnownNat n => Eq (StateVector n) where
    (StateVector xs) == (StateVector ys) = all (1e-15 >) $ 
        zipWith (\x y -> magnitude (x - y)) xs ys

-- | A smart constructor which ensures that all StateVectors contain the correct
-- number of components.
mkStateVector :: forall n. KnownNat n => [Complex Double] -> Maybe (StateVector n)
mkStateVector xs
    | length xs /= 2^(natVal $ Proxy @n) = Nothing
    | otherwise = Just $ StateVector xs

-- | Returns the components of a given state vector
stateComponents :: StateVector n -> [Complex Double]
stateComponents (StateVector xs) = xs

-- | StateVector n is simply an element of the vector space CC^(2^n)
-- so naturally implement the typeclass from Maths.VectorSpace
instance KnownNat n => VectorSpace (StateVector n) (Complex Double) where
    zeroVector = StateVector $ replicate (2^(natVal $ Proxy @n)) 0

    addVectors (StateVector x) (StateVector y)
        = StateVector $ zipWith (+) x y

    scaleVector k (StateVector x)
        = StateVector $ map (k *) x

-- | StateVector n also has the obvious inner product
instance KnownNat n => InnerProductSpace (StateVector n) (Complex Double) where
    innerProduct (StateVector v) (StateVector u) =
        sum $ zipWith (\x y -> x * conjugate y) u v

    vectorMagSqr v = innerProduct v v

    vectorMag = sqrt . vectorMagSqr

    normaliseVector v = scaleVector (1 / vectorMag v) v

-- | Removes the phase of a StateVector n
removeGlobalPhase :: KnownNat n => StateVector n -> StateVector n
removeGlobalPhase v =
    case find (/= 0) (stateComponents v) of
        Nothing -> v
        Just z -> scaleVector (conjugate z / (magnitude z :+ 0)) v

-- | Tensor two state vectors together to achieve a combined state vector for
-- the whole quantum state.
tensorStates :: (KnownNat n, KnownNat m, KnownNat (n + m)) 
    => StateVector n -> StateVector m -> StateVector (n + m)
tensorStates (StateVector xs) (StateVector ys) =
    StateVector [x * y | x <- xs, y <- ys]
