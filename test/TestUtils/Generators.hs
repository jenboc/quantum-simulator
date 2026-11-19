{-# OPTIONS_GHC -Wno-orphans #-}

module TestUtils.Generators where

import Control.Monad (replicateM)
import Data.Complex
import Data.Maybe (fromJust)
import Data.Proxy
import GHC.TypeNats
import Test.QuickCheck

import Maths
import Test.QuickCheck.Gen (genDouble)

genComplex :: Gen (Complex Double)
genComplex = do
    r <- choose (-10, 10)
    i <- choose (-10, 10)
    return (r :+ i)

genHermitian :: forall n. KnownNat n => Gen (LinearOperator n)
genHermitian = do
    op <- arbitrary :: Gen (LinearOperator n)
    return . scaleVector 0.5 . addVectors op $ adjoint op

instance KnownNat n => Arbitrary (StateVector n) where
    arbitrary = do
        comps <- replicateM (2^(natVal $ Proxy @n)) genComplex
        return $ fromJust $ mkStateVector comps

instance KnownNat n => Arbitrary (LinearOperator n) where
    arbitrary = do
        images <- replicateM (2^(natVal $ Proxy @n)) arbitrary
        return $ fromJust $ mkLinearOperator images
