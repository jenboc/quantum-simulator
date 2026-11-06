module StateVectorSpec (tests) where

import Data.Complex
import Quantum.StateVector
import Test.QuickCheck
import TestUtils.Generators ()
import TestUtils.ApproxEq

import VectorSpaceSpec

tests :: [(String, Property)]
tests = 
    [
        ("addition correctness", property prop_addCorrectness),
        ("scalar multiplication correctness", property prop_scalarCorrectness)
    ] ++ vectorSpaceLaws approxStateVectorEq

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
