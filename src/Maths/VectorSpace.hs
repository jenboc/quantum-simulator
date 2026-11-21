{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}

-- |
-- Module: Maths.VectorSpace
-- Description: The abstract interfaces for linear operators and state vectors 
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- This module contains the definitions of VectorSpace and InnerProductSpaces
-- which will allow for a unified interface for handling both StateVectors and
-- LinearOperators.
module Maths.VectorSpace where

-- | An abstract vector space V over a field K
class VectorSpace v k | v -> k where
    -- | The zero vector in the space
    zeroVector :: v
    -- | Add two vectors together, function alias for `.+.'
    addVectors :: v -> v -> v
    -- | Scale the vector using a member of the field, function alias for '*.'
    scaleVector :: k -> v -> v
    -- | Add two vectors together, operator alias for 'addVectors'
    (.+.) :: v -> v -> v
    (.+.) = addVectors
    -- | Scale a vector using a member of the field, operator alias for 'scaleVector'
    (*.) :: k -> v -> v
    (*.) = scaleVector

-- Operators should be treated as left-associative infix
infixl 6 .+.
infixl 7 *.

-- | An inner product space V over a field K, these are simply extensions of
-- abstract vector spaces
class VectorSpace v k => InnerProductSpace v k | v -> k where
    -- | The definition of the inner product
    innerProduct :: v -> v -> k
    -- | The square magnitude, or norm, of a vector
    vectorMagSqr :: v -> k
    -- | The magnitude, or norm, of a vector
    vectorMag :: v -> k
    -- | Normalise a vector s.t. it has magnitude 1
    normaliseVector :: v -> v
