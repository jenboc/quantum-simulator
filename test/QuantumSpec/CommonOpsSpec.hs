module QuantumSpec.CommonOpsSpec (tests) where

import Test.QuickCheck
import Data.Complex
import Data.Maybe (isNothing, isJust)

import TestUtils.ApproxEq
import TestUtils.Constructors

import Maths
import Quantum.CommonOperators

tests :: [(String, Property)]
tests =
    [
        ("Pauli X Correctness", property prop_pauliXCorrectness),
        ("Pauli Y Correctness", property prop_pauliYCorrectness),
        ("Pauli Z Correctness", property prop_pauliZCorrectness),
        ("Hadamard Correctness", property prop_hadamardCorrectness),
        ("CNOT Correctness", property prop_cnotCorrectness),
        ("Bell Correctness", property prop_bellCorrectness),
        ("HXH = Z", property prop_hadamardSandwich),
        ("HH = I", property prop_hadamardSquared),
        ("XYZ = iI", property prop_pauliProduct),
        ("Invalid swap returns nothing", property prop_invalidSwapIsNothing),
        ("Valid swap returns just", property prop_validSwapIsJust),
        ("Swap Correctness", property prop_swapCorrectness)
    ]

e11 :: StateVector 1
e11 = stateVector [1, 0]

e12 :: StateVector 1
e12 = stateVector [0, 1]

root2inv :: Complex Double
root2inv = (1 / (sqrt 2)) :+ 0

prop_pauliXCorrectness :: Bool
prop_pauliXCorrectness = e11Correct && e12Correct
    where
        e11Correct = approxStateVectorEq
            (applyLinearOperator pauliX e11)
            (stateVector @1 [0, 1])
        e12Correct = approxStateVectorEq
            (applyLinearOperator pauliX e12)
            (stateVector @1 [1, 0])

prop_pauliYCorrectness :: Bool
prop_pauliYCorrectness = e11Correct && e12Correct
    where
        e11Correct = approxStateVectorEq
            (applyLinearOperator pauliY e11)
            (stateVector @1 [0, 0 :+ 1])
        e12Correct = approxStateVectorEq
            (applyLinearOperator pauliY e12)
            (stateVector @1 [0 :+ (-1), 0])

prop_pauliZCorrectness :: Bool
prop_pauliZCorrectness = e11Correct && e12Correct
    where
        e11Correct = approxStateVectorEq
            (applyLinearOperator pauliZ e11)
            (stateVector @1 [1, 0])
        e12Correct = approxStateVectorEq
            (applyLinearOperator pauliZ e12)
            (stateVector @1 [0, -1])

prop_hadamardCorrectness :: Bool
prop_hadamardCorrectness = e11Correct && e12Correct
    where
        e11Correct = approxStateVectorEq
            (applyLinearOperator hadamard e11)
            (scaleVector root2inv (stateVector @1 [1, 1]))
        e12Correct = approxStateVectorEq
            (applyLinearOperator hadamard e12)
            (scaleVector root2inv (stateVector @1 [1, -1]))

-- Computational Basis: |0> = (1, 0), |1> = (0, 1) if qubit 0 is |1> then we flip
prop_cnotCorrectness :: Bool
prop_cnotCorrectness = sameOnZero && flipsOnOne
    where
        z = stateVector @1 [1, 0]
        o = stateVector @1 [0, 1]

        sameOnZero =
            let
                a = tensorStates z o
                b = tensorStates z z
            in
                approxStateVectorEq (applyLinearOperator cnot a) a
                && approxStateVectorEq (applyLinearOperator cnot b) b
        
        flipsOnOne =
            let
                a = tensorStates o o
                b = tensorStates o z
            in
                approxStateVectorEq (applyLinearOperator cnot a) b
                && approxStateVectorEq (applyLinearOperator cnot b) a

prop_bellCorrectness :: Bool
prop_bellCorrectness = and $ zipWith approxStateVectorEq
    [b00, b01, b10, b11] (map (applyLinearOperator bell) [s00, s01, s10, s11])
    where
        z = stateVector @1 [1, 0]
        o = stateVector @1 [0, 1]

        s00 = tensorStates z z
        s01 = tensorStates z o
        s10 = tensorStates o z
        s11 = tensorStates o o

        b00 = scaleVector root2inv
            (addVectors s00 s11)
        b10 = scaleVector root2inv
            (addVectors s00 (scaleVector (-1) s11))
        b01 = scaleVector root2inv
            (addVectors s01 s10)
        b11 = scaleVector root2inv
            (addVectors s01 (scaleVector (-1) s10))

prop_hadamardSandwich :: Bool
prop_hadamardSandwich =
    approxLinearOperatorEq
        (composeLinearOperators hadamard (composeLinearOperators pauliX hadamard))
        pauliZ

prop_hadamardSquared :: Bool
prop_hadamardSquared =
    approxLinearOperatorEq
        (composeLinearOperators hadamard hadamard)
        idOperator

prop_pauliProduct :: Bool
prop_pauliProduct =
    approxLinearOperatorEq
        (composeLinearOperators (composeLinearOperators pauliX pauliY) pauliZ)
        (scaleVector (0 :+ 1) (idOperator @1))

prop_invalidSwapIsNothing :: Bool
prop_invalidSwapIsNothing =
    isNothing (swap @1 (-1) 0)
    && isNothing (swap @1 0 (-1))
    && isNothing (swap @1 2 0)
    && isNothing (swap @1 0 2)

prop_validSwapIsJust :: Bool
prop_validSwapIsJust =
    isJust (swap @2 0 1)
    && isJust (swap @2 1 0)

prop_swapCorrectness :: Bool
prop_swapCorrectness =
    let
        v = stateVector @2 [0, 1, 0, 0]
        expected = stateVector @2 [0, 0, 1, 0]
    in case (swap @2 0 1) of
        Nothing -> False
        Just s -> approxStateVectorEq expected (applyLinearOperator s v)
