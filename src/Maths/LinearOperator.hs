{-# LANGUAGE AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise
                -fplugin GHC.TypeLits.KnownNat.Solver #-}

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
        eigenspaces
    ) where

import GHC.TypeNats
import Data.Complex
import Data.List (transpose)
import Data.Maybe (fromJust)
import Data.Proxy

import qualified Numeric.LinearAlgebra as LA

import Maths.VectorSpace
import Maths.StateVector

-- We define a linear operator based upon the images of the basis vectors
-- LinearOperator (image of e1, image of e2)
newtype LinearOperator (qubitCount::Nat) = LinearOperator [StateVector qubitCount]
    deriving (Show)

mkLinearOperator :: forall n. KnownNat n => [StateVector n] -> Maybe (LinearOperator n)
mkLinearOperator xs
    | length xs /= 2^(natVal $ Proxy @n) = Nothing
    | otherwise = Just $ LinearOperator xs

linOpBasisImage :: LinearOperator n -> [StateVector n]
linOpBasisImage (LinearOperator xs) = xs

-- Linear operators form a vector space
instance KnownNat n => VectorSpace (LinearOperator n) (Complex Double) where
    zeroVector = LinearOperator $ replicate (2^(natVal $ Proxy @n)) zeroVector

    addVectors (LinearOperator x) (LinearOperator y)
        = LinearOperator $ zipWith addVectors x y

    scaleVector k (LinearOperator x)
        = LinearOperator $ map (scaleVector k) x

instance KnownNat n => Eq (LinearOperator n) where
    (LinearOperator us) == (LinearOperator vs) = and (zipWith (==) us vs)

-- Application of a linear operator to a state vector
applyLinearOperator :: KnownNat n => LinearOperator n -> StateVector n -> StateVector n
applyLinearOperator (LinearOperator h) v = let v' = stateComponents v in
    foldl addVectors zeroVector $ zipWith (scaleVector) v' h

-- Composition of linear operators
composeLinearOperators :: KnownNat n => LinearOperator n -> LinearOperator n -> LinearOperator n
composeLinearOperators f (LinearOperator g) =
    LinearOperator $ map (applyLinearOperator f) g

idOperator :: forall n. KnownNat n => LinearOperator n
idOperator = let n'::Int = 2^(natVal $ Proxy @n) in
    LinearOperator
    [
        fromJust $ mkStateVector [if i == j then 1 else 0 | j <- [1..n']]
        | i <- [1..n']
    ]

-- Tensor Products are important
tensorOps :: (KnownNat n, KnownNat m, KnownNat (n + m))
    => LinearOperator n -> LinearOperator m -> LinearOperator (n + m)
tensorOps (LinearOperator xs) (LinearOperator ys) =
    LinearOperator [tensorStates x y | x <- xs, y <- ys]

-- Act on qubits k .. k+m-1, with r qubits after.
liftOperator
  :: forall k r m. (KnownNat k, KnownNat r, KnownNat m)
  => LinearOperator m -> LinearOperator (k + m + r)
liftOperator u =
  tensorOps (tensorOps (idOperator @k) u) (idOperator @r)

-- Check properties of a linear operator
conjTranspose :: forall n. KnownNat n => LinearOperator n -> LinearOperator n
conjTranspose (LinearOperator images) = 
    LinearOperator
    [
        fromJust $ mkStateVector (map conjugate row)
        | row <- transpose (map stateComponents images)
    ]

isHermitian :: KnownNat n => LinearOperator n -> Bool
isHermitian u = u == conjTranspose u

isUnitary :: forall n. KnownNat n => LinearOperator n -> Bool
isUnitary u = composeLinearOperators u (conjTranspose u) == idOperator @n

-- Get the eigenspaces of a linear operator
eigenspaces :: forall n. KnownNat n => LinearOperator n -> Maybe [(Double, [StateVector n])]
eigenspaces (LinearOperator vs) = Nothing
