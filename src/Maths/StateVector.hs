module Maths.StateVector
    (
        StateVector,
        mkStateVector,
        stateComponents,
        tensorStates
    ) where

import GHC.TypeNats
import Data.Complex
import Data.Hashable
import Data.Proxy

import Maths.VectorSpace

-- Maths state vectors are described using CC^2 which is trivially
-- a complex vector space of dimension 2
newtype StateVector (qubitCount::Nat) = StateVector [Complex Double]
    deriving (Show, Eq)

mkStateVector :: forall n. KnownNat n => [Complex Double] -> Maybe (StateVector n)
mkStateVector xs
    | length xs /= 2^(natVal $ Proxy @n) = Nothing
    | otherwise = Just $ StateVector xs

stateComponents :: StateVector n -> [Complex Double]
stateComponents (StateVector xs) = xs

-- Naturally, StateVectors are elements of a vector space with an inner product
instance KnownNat n => VectorSpace (StateVector n) (Complex Double) where
    zeroVector = StateVector $ replicate (2^(natVal $ Proxy @n)) 0

    addVectors (StateVector x) (StateVector y)
        = StateVector $ zipWith (+) x y

    scaleVector k (StateVector x)
        = StateVector $ map (k *) x

instance KnownNat n => InnerProductSpace (StateVector n) (Complex Double) where
    innerProduct (StateVector v) (StateVector u) =
        sum $ zipWith (\x y -> conjugate x * y) u v

-- Tensor products are important
tensorStates :: (KnownNat n, KnownNat m, KnownNat (n + m)) 
    => StateVector n -> StateVector m -> StateVector (n + m)
tensorStates (StateVector xs) (StateVector ys) =
    StateVector [x * y | x <- xs, y <- ys]

-- Needs to be hashable so we can use it in hashmaps
instance KnownNat n => Hashable (StateVector n) where
    hashWithSalt salt (StateVector l) = hashWithSalt salt l
