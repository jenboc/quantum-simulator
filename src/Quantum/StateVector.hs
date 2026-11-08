module Quantum.StateVector
    (
        StateVector,
        mkStateVector,
        stateComponents,
        tensorStates
    ) where

import GHC.TypeNats
import Data.Complex
import Data.Proxy

import Quantum.VectorSpace

-- Quantum state vectors are described using CC^2 which is trivially
-- a complex vector space of dimension 2
newtype StateVector (qubitCount::Nat) = StateVector [Complex Double]
    deriving (Show, Eq)

mkStateVector :: forall n. KnownNat n => [Complex Double] -> Maybe (StateVector n)
mkStateVector xs
    | length xs /= 2^(natVal $ Proxy @n) = Nothing
    | otherwise = Just $ StateVector xs

stateComponents :: StateVector n -> [Complex Double]
stateComponents (StateVector xs) = xs

-- Naturally, StateVectors are elements of a vector space
instance KnownNat n => VectorSpace (StateVector n) (Complex Double) where
    zeroVector = StateVector $ replicate (2^(natVal $ Proxy @n)) 0

    addVectors (StateVector x) (StateVector y)
        = StateVector $ zipWith (+) x y

    scaleVector k (StateVector x)
        = StateVector $ map (k *) x

-- Tensor products are important
tensorStates :: (KnownNat n, KnownNat m, KnownNat (n + m)) 
    => StateVector n -> StateVector m -> StateVector (n + m)
tensorStates (StateVector xs) (StateVector ys) =
    StateVector [x * y | x <- xs, y <- ys]
