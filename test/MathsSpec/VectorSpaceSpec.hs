{-# LANGUAGE ConstraintKinds #-}

module MathsSpec.VectorSpaceSpec (vectorSpaceLaws) where

import Test.QuickCheck
import Data.Complex

import TestUtils.Generators ()
import TestUtils.ApproxEq

import Maths.VectorSpace

type VectorSpaceTest a = (VectorSpace a (Complex Double), Arbitrary a, Show a)
type VectorSpaceProp a = VectorSpaceTest a => ApproxEq a -> Property

vectorSpaceLaws :: VectorSpaceTest a => ApproxEq a -> [(String, Property)]
vectorSpaceLaws eq = 
    [
        ("addition associativity", prop_addAssociativity eq),
        ("addition commutativity", prop_addCommutativity eq),
        ("addition identity", prop_addIdentity eq),
        ("addition inverse", prop_addInverse eq),
        ("scalar multiplication identity", prop_scalarIdentity eq),
        ("scalar multiplication associativity", prop_scalarAssociativity eq),
        ("scalar multiplication distributive over vector addition", prop_scalarDistribOverVectors eq),
        ("scalar multiplication distributive over scalar addition", prop_vectorDistribOverScalars eq)
    ]

-- u + (v + w) = (u + v) + w
prop_addAssociativity :: VectorSpaceProp a
prop_addAssociativity eq =
    forAll arbitrary $ \u ->
    forAll arbitrary $ \v ->
    forAll arbitrary $ \w ->
        eq
            (addVectors u (addVectors v w))
            (addVectors (addVectors u v) w)

-- u + v = v + w
prop_addCommutativity :: VectorSpaceProp a
prop_addCommutativity eq =
    forAll arbitrary $ \u ->
    forAll arbitrary $ \v ->
        eq
            (addVectors u v)
            (addVectors v u)

-- v + 0 = v = 0 + v
prop_addIdentity :: VectorSpaceProp a
prop_addIdentity eq =
    forAll arbitrary $ \v ->
        eq
            (addVectors zeroVector v)
            v

-- v - v = 0
prop_addInverse :: VectorSpaceProp a
prop_addInverse eq = 
    forAll arbitrary $ \v ->
        let 
            inv = scaleVector (-1) v
        in
            eq
                (addVectors v inv)
                zeroVector

-- 1v = v
prop_scalarIdentity :: VectorSpaceProp a
prop_scalarIdentity eq =
    forAll arbitrary $ \v ->
        eq
            (scaleVector 1 v)
            v

-- a(bv) = (ab)v
prop_scalarAssociativity :: VectorSpaceProp a
prop_scalarAssociativity eq =
    forAll arbitrary $ \v ->
    forAll arbitrary $ \a ->
    forAll arbitrary $ \b ->
        eq
            (scaleVector a $ scaleVector b v)
            (scaleVector (a * b) v)

-- a(u + v) = au + av
prop_scalarDistribOverVectors :: VectorSpaceProp a
prop_scalarDistribOverVectors eq =
    forAll arbitrary $ \u ->
    forAll arbitrary $ \v ->
    forAll arbitrary $ \a ->
        eq
            (scaleVector a (addVectors u v))
            (addVectors (scaleVector a u) (scaleVector a v))

-- (a + b)v = av + bv
prop_vectorDistribOverScalars :: VectorSpaceProp a
prop_vectorDistribOverScalars eq =
    forAll arbitrary $ \v ->
    forAll arbitrary $ \a ->
    forAll arbitrary $ \b ->
        eq
            (scaleVector (a + b) v)
            (addVectors (scaleVector a v) (scaleVector b v))
