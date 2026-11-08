{-# OPTIONS_GHC -Wno-orphans #-}

module TestUtils.Generators where

import Control.Monad (replicateM)
import Data.Complex
import Data.Maybe (fromJust)
import Data.Proxy
import GHC.TypeNats
import Test.QuickCheck

import Quantum.StateVector
import Quantum.LinearOperator

genComplex :: Gen (Complex Double)
genComplex = do
    r <- choose (-10, 10)
    i <- choose (-10, 10)
    return (r :+ i)

instance KnownNat n => Arbitrary (StateVector n) where
    arbitrary = do
        comps <- replicateM (2^(natVal $ Proxy @n)) genComplex
        return $ fromJust $ mkStateVector comps

instance KnownNat n => Arbitrary (LinearOperator n) where
    arbitrary = do
        images <- replicateM (2^(natVal $ Proxy @n)) arbitrary
        return $ fromJust $ mkLinearOperator images
