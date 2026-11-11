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

-- Maths state vectors are described using CC^2 which is trivially
-- a complex vector space of dimension 2
newtype StateVector (qubitCount::Nat) = StateVector [Complex Double]
    deriving Show

instance KnownNat n => Eq (StateVector n) where
    (StateVector xs) == (StateVector ys) = all (1e-15 >) $ 
        zipWith (\x y -> magnitude (x - y)) xs ys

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

    vectorMagSqr v = innerProduct v v

    vectorMag = sqrt . vectorMagSqr

    normaliseVector v = scaleVector (1 / vectorMag v) v

-- State Vectors are equal up to global phase
removeGlobalPhase :: KnownNat n => StateVector n -> StateVector n
removeGlobalPhase v =
    case find (/= 0) (stateComponents v) of
        Nothing -> v
        Just z -> scaleVector (conjugate z / (magnitude z :+ 0)) v

-- Tensor products are important
tensorStates :: (KnownNat n, KnownNat m, KnownNat (n + m)) 
    => StateVector n -> StateVector m -> StateVector (n + m)
tensorStates (StateVector xs) (StateVector ys) =
    StateVector [x * y | x <- xs, y <- ys]
