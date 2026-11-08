module QuantumSpec.HelpersSpec (tests) where

import Test.QuickCheck
import Data.Maybe

import TestUtils.ApproxEq
import TestUtils.Constructors

import Quantum.Helpers
import Maths.StateVector

tests :: [(String, Property)]
tests = 
    [
        ("basis helper correctness", property prop_basisHelperCorrectness)
    ]

prop_basisHelperCorrectness :: Bool
prop_basisHelperCorrectness =
    let
        z = stateVector @1 [1, 0]
        o = stateVector @1 [0, 1]
    in
        -- Gives correct |0>, |1> and |01>
        approxStateVectorEq z (fromJust $ basisVector "0")
        && approxStateVectorEq o (fromJust $ basisVector "1")
        && approxStateVectorEq (tensorStates z o) (fromJust $ basisVector "01")
        -- Invalid bit strings returns nothing
        && isNothing (basisVector @2 "womp womp")
        -- Invalid length returns nothing
        && isNothing (basisVector @1 "01")
