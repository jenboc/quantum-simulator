module MathsSpec.TensorProductSpec (tests) where

import Test.QuickCheck
import Data.Complex

import TestUtils.Generators ()
import TestUtils.ApproxEq
import TestUtils.Constructors

import Maths.StateVector
import Maths.LinearOperator

tests :: [(String, Property)]
tests =
    [
        ("tensorStates left associative", property prop_tensorStatesAssociative),
        ("tensorOps left associative", property prop_tensorOpsAssociative),
        ("tensorStates correctness", property prop_tensorStatesCorrectness),
        ("tensorOps correctness", property prop_tensorOpsCorrectness),
        ("I_2 x I_2 = I_4", property prop_tensorIdentity),
        ("liftOperator correctness", property prop_liftOperatorCorrectness)
    ]


prop_tensorStatesAssociative :: StateVector 1 -> StateVector 1 -> StateVector 1 -> Bool
prop_tensorStatesAssociative u v w =
    approxStateVectorEq
        (tensorStates u (tensorStates v w))
        (tensorStates (tensorStates u v) w)

prop_tensorOpsAssociative :: LinearOperator 1 -> LinearOperator 1 -> LinearOperator 1 -> Bool
prop_tensorOpsAssociative u t s =
    approxLinearOperatorEq
        (tensorOps u (tensorOps t s))
        (tensorOps (tensorOps u t) s)

prop_tensorStatesCorrectness :: Bool
prop_tensorStatesCorrectness =
    let
        u = stateVector @1 [1, 0 :+ 1]
        v = stateVector @1 [0, 1]
        expected = stateVector @2 [0, 1, 0, 0 :+ 1]
    in
        approxStateVectorEq
            (tensorStates u v)
            expected

prop_tensorOpsCorrectness :: Bool
prop_tensorOpsCorrectness =
    let
        u = linearOperator @1 [[1, 0 :+ 1], [0, 1]]
        v = linearOperator @1 [[0 :+ 1, 1], [0, 0 :+ 1]]
        expected = linearOperator @2
            [
                [0 :+ 1, 1, -1, 0 :+ 1],
                [0, 0 :+ 1, 0, -1],
                [0, 0, 0 :+ 1, 1],
                [0, 0, 0, 0 :+ 1]
            ]
    in
        approxLinearOperatorEq
            (tensorOps u v)
            expected

prop_tensorIdentity :: Bool
prop_tensorIdentity =
    let
        i2 = idOperator @1
        i4 = idOperator @2
    in
        approxLinearOperatorEq
            (tensorOps i2 i2)
            i4

prop_liftOperatorCorrectness :: Bool
prop_liftOperatorCorrectness =
    let
        u = linearOperator @1 [[1, 1], [1, -1]]
        expected = tensorOps (tensorOps (idOperator @2) u) (idOperator @1)
    in
        approxLinearOperatorEq
            (liftOperator @2 @1 u)
            expected
