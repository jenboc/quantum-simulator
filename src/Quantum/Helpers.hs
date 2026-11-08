module Quantum.Helpers where

import Control.Monad
import GHC.TypeNats
import Data.Proxy

import Maths.StateVector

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
