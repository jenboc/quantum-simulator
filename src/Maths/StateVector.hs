-- |
-- Module: Maths.StateVector
-- Description: The state vector representation and associated functions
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

-- | A state vector representing the state of n qubits
newtype StateVector (n::Nat) = StateVector [Complex Double]
    deriving Show

instance KnownNat n => Eq (StateVector n) where
    -- | Checks the approximate equality of two state vectors up to 1e-15.
    (StateVector xs) == (StateVector ys) = all (1e-15 >) $ 
        zipWith (\x y -> magnitude (x - y)) xs ys

-- | Construct an n-qubit state vector using the given components. Returns Nothing
-- if too many, or too few, components are provided
mkStateVector :: forall n. KnownNat n => [Complex Double] -> Maybe (StateVector n)
mkStateVector xs
    | length xs /= 2^(natVal $ Proxy @n) = Nothing
    | otherwise = Just $ StateVector xs

-- | Returns the components of a given state vector
stateComponents :: StateVector n -> [Complex Double]
stateComponents (StateVector xs) = xs

instance KnownNat n => VectorSpace (StateVector n) (Complex Double) where
    zeroVector = StateVector $ replicate (2^(natVal $ Proxy @n)) 0

    addVectors (StateVector x) (StateVector y)
        = StateVector $ zipWith (+) x y

    scaleVector k (StateVector x)
        = StateVector $ map (k *) x

instance KnownNat n => InnerProductSpace (StateVector n) (Complex Double) where
    innerProduct (StateVector v) (StateVector u) =
        sum $ zipWith (\x y -> x * conjugate y) u v

    vectorMagSqr v = innerProduct v v

    vectorMag = sqrt . vectorMagSqr

    normaliseVector v = scaleVector (1 / vectorMag v) v

-- | Removes the global phase from a state vector
removeGlobalPhase :: KnownNat n => StateVector n -> StateVector n
removeGlobalPhase v =
    case find (/= 0) (stateComponents v) of
        Nothing -> v
        Just z -> scaleVector (conjugate z / (magnitude z :+ 0)) v

-- | Combines two qubit state vectors via the tensor product
tensorStates :: (KnownNat n, KnownNat m, KnownNat (n + m)) 
    => StateVector n -> StateVector m -> StateVector (n + m)
tensorStates (StateVector xs) (StateVector ys) =
    StateVector [x * y | x <- xs, y <- ys]
