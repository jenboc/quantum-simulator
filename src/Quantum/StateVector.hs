module Quantum.StateVector
    (
        StateVector,
        mkStateVector,
        stateComponents,
        basisVector,
        tensorStates
    ) where

import Control.Monad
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

-- Basis Vector Helpers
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

-- Tensor products are important
tensorStates :: (KnownNat n, KnownNat m, KnownNat (n + m)) 
    => StateVector n -> StateVector m -> StateVector (n + m)
tensorStates (StateVector xs) (StateVector ys) =
    StateVector [x * y | x <- xs, y <- ys]
