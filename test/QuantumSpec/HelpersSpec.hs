module QuantumSpec.HelpersSpec (tests) where

import Test.QuickCheck
import Data.Maybe

import TestUtils.ApproxEq
import TestUtils.Generators ()
import TestUtils.Constructors

import Quantum.Helpers
import Maths

tests :: [(String, Property)]
tests = 
    [
        ("basis helper correctness", property prop_basisHelperCorrectness),
        ("c^0-U = U", property prop_c0doesNothing),
        ("CX = CNOT", property prop_cnotCheck),
        ("C^2-X = Toffoli", property prop_toffoliCheck)
    ]

pauliX :: LinearOperator 1
pauliX = linearOperator @1
    [
        [0, 1],
        [1, 0]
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

prop_c0doesNothing :: LinearOperator 2 -> Bool
prop_c0doesNothing u = approxLinearOperatorEq u (controlledOperator @0 u)

prop_cnotCheck :: Bool
prop_cnotCheck =
    let
        cnot = linearOperator @2
            [
                [1, 0, 0, 0],
                [0, 1, 0, 0],
                [0, 0, 0, 1],
                [0, 0, 1, 0]
            ]
    in
        approxLinearOperatorEq cnot (controlledOperator @1 pauliX)

prop_toffoliCheck :: Bool
prop_toffoliCheck =
    let
        toffoli = linearOperator @3
            [
                [1, 0, 0, 0, 0, 0, 0, 0],
                [0, 1, 0, 0, 0, 0, 0, 0],
                [0, 0, 1, 0, 0, 0, 0, 0],
                [0, 0, 0, 1, 0, 0, 0, 0],
                [0, 0, 0, 0, 1, 0, 0, 0],
                [0, 0, 0, 0, 0, 1, 0, 0],
                [0, 0, 0, 0, 0, 0, 0, 1],
                [0, 0, 0, 0, 0, 0, 1, 0]
            ]
    in
        approxLinearOperatorEq toffoli (controlledOperator @2 pauliX)
