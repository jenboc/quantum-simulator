{-# OPTIONS_GHC -Wno-orphans #-}

module TestUtils.Generators where

import Quantum.StateVector
import Quantum.LinearOperator
import Test.QuickCheck
import Data.Complex

genComplex :: Gen (Complex Double)
genComplex = do
    r <- choose (-10, 10)
    i <- choose (-10, 10)
    return (r :+ i)

instance Arbitrary StateVector where
    arbitrary = do
        a <- genComplex
        b <- genComplex
        return $ StateVector (a, b)

instance Arbitrary LinearOperator where
    arbitrary = do
        a <- arbitrary
        b <- arbitrary
        return $ LinearOperator (a, b)
