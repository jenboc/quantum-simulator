module StateVectorSpec (tests) where

import Data.Complex
import Quantum.StateVector
import Test.QuickCheck
import TestUtils.Generators ()
import TestUtils.ApproxEq

tests :: [(String, Property)]
tests = 
    [
        ("addition correctness", property prop_addCorrectness),
        ("scalar multiplication correctness", property prop_scalarCorrectness),
        ("addition associativity", property prop_addAssociativity),
        ("addition commutativity", property prop_addCommutativity),
        ("addition identity", property prop_addIdentity),
        ("addition inverse", property prop_addInverse),
        ("scalar multiplication identity", property prop_scalarIdentity),
        ("scalar multiplication associativity", property prop_scalarAssociativity),
        ("scalar multiplication distributive over vector addition", property prop_scalarDistribOverVectors),
        ("scalar multiplication distributive over scalar addition", property prop_vectorDistribOverScalars)
    ]

prop_addCorrectness :: Bool
prop_addCorrectness =
    let
        u = StateVector (1 :+ 2, 3 :+ 4)
        v = StateVector (5 :+ 6, 7 :+ 8)
        expected = StateVector (6 :+ 8, 10 :+ 12)
    in
        approxStateVectorEq (addVectors u v) expected

prop_scalarCorrectness :: Bool
prop_scalarCorrectness =
    let
        v = StateVector (1 :+ 2, 3 :+ 4)
        k = 5 :+ 6
        expected = StateVector ((-7) :+ 16, (-9) :+ 38)
    in
        approxStateVectorEq (scaleVector k v) expected 

-- u + (v + w) = (u + v) + w
prop_addAssociativity :: StateVector -> StateVector -> StateVector -> Bool
prop_addAssociativity u v w =
    approxStateVectorEq
        (addVectors u (addVectors v w))
        (addVectors (addVectors u v) w)

-- u + v = v + w
prop_addCommutativity :: StateVector -> StateVector -> Bool
prop_addCommutativity u v =
    approxStateVectorEq
        (addVectors u v)
        (addVectors v u)

-- v + 0 = v = 0 + v
prop_addIdentity :: StateVector -> Bool
prop_addIdentity v =
    approxStateVectorEq
        (addVectors zeroVector v)
        v

-- v - v = 0
prop_addInverse :: StateVector -> Bool
prop_addInverse v = let inv = scaleVector (-1) v in
    approxStateVectorEq
        (addVectors v inv)
        zeroVector

-- 1v = v
prop_scalarIdentity :: StateVector -> Bool
prop_scalarIdentity v =
    approxStateVectorEq
        (scaleVector 1 v)
        v

-- a(bv) = (ab)v
prop_scalarAssociativity :: Complex Double -> Complex Double -> StateVector -> Bool
prop_scalarAssociativity a b v =
    approxStateVectorEq
        (scaleVector a $ scaleVector b v)
        (scaleVector (a * b) v)

-- a(u + v) = au + av
prop_scalarDistribOverVectors :: Complex Double -> StateVector -> StateVector -> Bool
prop_scalarDistribOverVectors a u v =
    approxStateVectorEq
        (scaleVector a (addVectors u v))
        (addVectors (scaleVector a u) (scaleVector a v))

-- (a + b)v = av + bv
prop_vectorDistribOverScalars :: Complex Double -> Complex Double -> StateVector -> Bool
prop_vectorDistribOverScalars a b v =
    approxStateVectorEq
        (scaleVector (a + b) v)
        (addVectors (scaleVector a v) (scaleVector b v))
