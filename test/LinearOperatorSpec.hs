module LinearOperatorSpec (tests) where

import Test.QuickCheck
import Data.Complex

import Quantum.LinearOperator
import Quantum.StateVector
import TestUtils.Generators ()
import TestUtils.ApproxEq
import VectorSpaceSpec (vectorSpaceLaws)

tests :: [(String, Property)]
tests =
    [
        ("addition correctness", property prop_addCorrectness),
        ("scalar multiplication correctness", property prop_scalarCorrectness),
        ("composition correctness", property prop_compositionCorrectness),
        ("application correctness", property prop_applicationCorrectness),
        ("composition associativity", property prop_compositionAssociativity),
        ("composition identity", property prop_compositionIdentity),
        ("composition/application compatibility", property prop_compositionApplication)
    ] ++ vectorSpaceLaws approxLinearOperatorEq

operatorA :: LinearOperator
operatorA = LinearOperator
    (
        StateVector (1 :+ 0, 0 :+ 1),
        StateVector (0 :+ 1, 1 :+ 0)
    )

operatorB :: LinearOperator
operatorB = LinearOperator
    (
        StateVector (2 :+ 0, 1 :+ 0),
        StateVector (0 :+ 0, 3 :+ 0)
    )

prop_addCorrectness :: Bool
prop_addCorrectness =
    let
        expected = LinearOperator
            (
                StateVector (3 :+ 0, 1 :+ 1),
                StateVector (0 :+ 1, 4 :+ 0)
            )
    in
        approxLinearOperatorEq
            (addVectors operatorA operatorB)
            expected

prop_scalarCorrectness :: Bool
prop_scalarCorrectness =
    let
        k = 2 :+ 0
        expected = LinearOperator
            (
                StateVector (2 :+ 0, 0 :+ 2),
                StateVector (0 :+ 2, 2 :+ 0)
            )
    in
        approxLinearOperatorEq
            (scaleVector k operatorA)
            expected

prop_compositionCorrectness :: Bool
prop_compositionCorrectness =
    let
        expected = LinearOperator
            (
                StateVector (2 :+ 1, 1 :+ 2),
                StateVector (0 :+ 3, 3 :+ 0)
            )
    in
        approxLinearOperatorEq
            (composeLinearOperators operatorA operatorB)
            expected

prop_applicationCorrectness :: Bool
prop_applicationCorrectness =
    let
        v = StateVector (1 :+ 0, 0 :+ 1)
        expected = StateVector (0 :+ 0, 0 :+ 2)
    in
        approxStateVectorEq
            (applyLinearOperator operatorA v)
            expected

prop_compositionAssociativity :: LinearOperator -> LinearOperator -> LinearOperator -> Bool
prop_compositionAssociativity a b c =
    approxLinearOperatorEq
        (composeLinearOperators a (composeLinearOperators b c))
        (composeLinearOperators (composeLinearOperators a b) c)

prop_compositionIdentity :: LinearOperator -> Bool
prop_compositionIdentity h =
    approxLinearOperatorEq (composeLinearOperators idOperator h) h
    && approxLinearOperatorEq (composeLinearOperators h idOperator) h

prop_compositionApplication :: LinearOperator -> LinearOperator -> StateVector -> Bool
prop_compositionApplication t s v =
    approxStateVectorEq
        (applyLinearOperator t (applyLinearOperator s v))
        (applyLinearOperator (composeLinearOperators t s) v)
