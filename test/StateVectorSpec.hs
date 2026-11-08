module StateVectorSpec (tests) where

import Data.Complex
import Test.QuickCheck

import TestUtils.Generators ()
import TestUtils.ApproxEq
import TestUtils.Constructors
import VectorSpaceSpec

import Quantum.VectorSpace
import Quantum.StateVector

tests :: [(String, Property)]
tests = 
    [
        ("addition correctness", property prop_addCorrectness),
        ("scalar multiplication correctness", property prop_scalarCorrectness)
    ] ++ vectorSpaceLaws (approxStateVectorEq @1)

prop_addCorrectness :: Bool
prop_addCorrectness =
    let
        u = stateVector @1 [1 :+ 2, 3 :+ 4]
        v = stateVector @1 [5 :+ 6, 7 :+ 8]
        expected = stateVector @1 [6 :+ 8, 10 :+ 12]
    in
        approxStateVectorEq (addVectors u v) expected

prop_scalarCorrectness :: Bool
prop_scalarCorrectness =
    let
        v = stateVector @1 [1 :+ 2, 3 :+ 4]
        k = 5 :+ 6
        expected = stateVector @1 [(-7) :+ 16, (-9) :+ 38]
    in
        approxStateVectorEq (scaleVector k v) expected 
