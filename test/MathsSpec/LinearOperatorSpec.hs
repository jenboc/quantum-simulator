module MathsSpec.LinearOperatorSpec (tests) where

import Test.QuickCheck
import Data.Complex
import Data.Maybe

import TestUtils.Generators ()
import TestUtils.ApproxEq
import TestUtils.Constructors
import MathsSpec.VectorSpaceSpec (vectorSpaceLaws)

import Maths.LinearOperator
import Maths.StateVector
import Maths.VectorSpace

tests :: [(String, Property)]
tests =
    [
        ("incorrect construction returns nothing", property prop_nothingConstructor),
        ("correct construction returns just", property prop_justConstructor),
        ("addition correctness", property prop_addCorrectness),
        ("scalar multiplication correctness", property prop_scalarCorrectness),
        ("composition correctness", property prop_compositionCorrectness),
        ("application correctness", property prop_applicationCorrectness),
        ("composition associativity", property prop_compositionAssociativity),
        ("composition identity", property prop_compositionIdentity),
        ("composition/application compatibility", property prop_compositionApplication),
        ("hermitian check correctness", property prop_hermitianCorrectness),
        ("unitary check correctness", property prop_unitaryCorrectness)
    ] ++ vectorSpaceLaws (approxLinearOperatorEq @1)

prop_nothingConstructor :: Bool
prop_nothingConstructor = isNothing (mkLinearOperator @1 []) 
    && isNothing (mkLinearOperator @2 [stateVector [1, 1, 1, 1], stateVector [1, 1, 1, 1]])

prop_justConstructor :: Bool
prop_justConstructor = isJust (mkLinearOperator @1 [stateVector [1, 1], stateVector [1, 1]])
    && isJust (mkLinearOperator @2
        [
            stateVector [1, 1, 1, 1],
            stateVector [1, 1, 1, 1],
            stateVector [1, 1, 1, 1],
            stateVector [1, 1, 1, 1]
        ])

operatorA :: LinearOperator 1
operatorA = linearOperator
    [
        [1 :+ 0, 0 :+ 1],
        [0 :+ 1, 1 :+ 0]
    ]

operatorB :: LinearOperator 1
operatorB = linearOperator
    [
        [2 :+ 0, 1 :+ 0],
        [0 :+ 0, 3 :+ 0]
    ]

prop_addCorrectness :: Bool
prop_addCorrectness =
    let
        expected = linearOperator @1
            [
                [3 :+ 0, 1 :+ 1],
                [0 :+ 1, 4 :+ 0]
            ]
    in
        approxLinearOperatorEq
            (addVectors operatorA operatorB)
            expected

prop_scalarCorrectness :: Bool
prop_scalarCorrectness =
    let
        k = 2 :+ 0
        expected = linearOperator @1
            [
                [2 :+ 0, 0 :+ 2],
                [0 :+ 2, 2 :+ 0]
            ]
    in
        approxLinearOperatorEq
            (scaleVector k operatorA)
            expected

prop_compositionCorrectness :: Bool
prop_compositionCorrectness =
    let
        expected = linearOperator @1
            [
                [2 :+ 1, 1 :+ 2],
                [0 :+ 3, 3 :+ 0]
            ]
    in
        approxLinearOperatorEq
            (composeLinearOperators operatorA operatorB)
            expected

prop_applicationCorrectness :: Bool
prop_applicationCorrectness =
    let
        v = stateVector @1 [1 :+ 0, 0 :+ 1]
        expected = stateVector @1 [0 :+ 0, 0 :+ 2]
    in
        approxStateVectorEq
            (applyLinearOperator operatorA v)
            expected

prop_compositionAssociativity :: LinearOperator 1 -> LinearOperator 1 -> LinearOperator 1 -> Bool
prop_compositionAssociativity a b c =
    approxLinearOperatorEq
        (composeLinearOperators a (composeLinearOperators b c))
        (composeLinearOperators (composeLinearOperators a b) c)

prop_compositionIdentity :: LinearOperator 1 -> Bool
prop_compositionIdentity h =
    approxLinearOperatorEq (composeLinearOperators idOperator h) h
    && approxLinearOperatorEq (composeLinearOperators h idOperator) h

prop_compositionApplication :: LinearOperator 1 -> LinearOperator 1 -> StateVector 1 -> Bool
prop_compositionApplication t s v =
    approxStateVectorEq
        (applyLinearOperator t (applyLinearOperator s v))
        (applyLinearOperator (composeLinearOperators t s) v)

prop_hermitianCorrectness :: Bool
prop_hermitianCorrectness =
    let
        herm = scaleVector (1 / sqrt 2) $ linearOperator @1
            [
                [1, 1],
                [1, -1]
            ]
        notHerm = linearOperator @1
            [
                [0 :+ 1, 0],
                [0, 1]
            ]
    in
        isHermitian herm && not (isHermitian notHerm)

prop_unitaryCorrectness :: Bool
prop_unitaryCorrectness =
    let
        unit = scaleVector (1 / sqrt 2) $ linearOperator @1
            [
                [1, 1],
                [1, -1]
            ]
        notUnit = linearOperator @1
            [
                [3, 4],
                [5, 6]
            ]
    in
        isUnitary unit && not (isUnitary notUnit)
