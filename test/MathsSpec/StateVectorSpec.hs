module MathsSpec.StateVectorSpec (tests) where

import Test.QuickCheck
import Data.Complex
import Data.Maybe

import TestUtils.Generators ()
import TestUtils.ApproxEq
import TestUtils.Constructors
import MathsSpec.VectorSpaceSpec
import MathsSpec.InnerProductSpaceSpec

import Maths.VectorSpace
import Maths.StateVector

tests :: [(String, Property)]
tests = let eq = approxStateVectorEq @1 in
    [
        ("incorrect construction returns nothing", property prop_nothingConstructor),
        ("correct construction returns just", property prop_justConstructor),
        ("addition correctness", property prop_addCorrectness),
        ("scalar multiplication correctness", property prop_scalarCorrectness)
    ] ++ vectorSpaceLaws eq ++ innerProductLaws eq

prop_nothingConstructor :: Bool
prop_nothingConstructor = isNothing (mkStateVector @1 [])
    && isNothing (mkStateVector @2 [1, 1])

prop_justConstructor :: Bool
prop_justConstructor = isJust (mkStateVector @1 [1, 1])
    && isJust (mkStateVector @2 [1, 1, 1, 1])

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
