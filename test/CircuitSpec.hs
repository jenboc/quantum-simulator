module CircuitSpec (tests) where

import Data.Complex
import GHC.Float
import Test.QuickCheck

import TestUtils.Generators ()
import TestUtils.ApproxEq
import TestUtils.Constructors

import Quantum.Circuit
import Quantum.LinearOperator
import Quantum.StateVector
import Quantum.VectorSpace

tests :: [(String, Property)]
tests =
    [
        ("Pauli X Correctness", property prop_pauliXCorrectness),
        ("Pauli Y Correctness", property prop_pauliYCorrectness),
        ("Pauli Z Correctness", property prop_pauliZCorrectness),
        ("Hadamard Correctness", property prop_hadamardCorrectness),
        ("CNOT Correctness", property prop_cnotCorrectness),
        ("Bell Correctness", property prop_bellCorrectness),
        ("Composition Correctness", property prop_compositionCorrectness),
        ("Composition Identity", property prop_compositionIdentity),
        ("Composition Order", property prop_compositionOrder),
        ("HXH = Z", property prop_hadamardSandwich),
        ("HH = I", property prop_hadamardSquared),
        ("XYZ = iI", property prop_pauliProduct)
    ]

e11 :: StateVector 1
e11 = stateVector [1, 0]

e12 :: StateVector 1
e12 = stateVector [0, 1]

root2inv :: Complex Double
root2inv = (1 / (sqrtDouble 2)) :+ 0

prop_pauliXCorrectness :: Bool
prop_pauliXCorrectness = e11Correct && e12Correct
    where
        e11Correct = approxStateVectorEq
            (runCircuit pauliX e11)
            (stateVector @1 [0, 1])
        e12Correct = approxStateVectorEq
            (runCircuit pauliX e12)
            (stateVector @1 [1, 0])

prop_pauliYCorrectness :: Bool
prop_pauliYCorrectness = e11Correct && e12Correct
    where
        e11Correct = approxStateVectorEq
            (runCircuit pauliY e11)
            (stateVector @1 [0, 0 :+ 1])
        e12Correct = approxStateVectorEq
            (runCircuit pauliY e12)
            (stateVector @1 [0 :+ (-1), 0])

prop_pauliZCorrectness :: Bool
prop_pauliZCorrectness = e11Correct && e12Correct
    where
        e11Correct = approxStateVectorEq
            (runCircuit pauliZ e11)
            (stateVector @1 [1, 0])
        e12Correct = approxStateVectorEq
            (runCircuit pauliZ e12)
            (stateVector @1 [0, -1])

prop_hadamardCorrectness :: Bool
prop_hadamardCorrectness = e11Correct && e12Correct
    where
        e11Correct = approxStateVectorEq
            (runCircuit hadamard e11)
            (scaleVector root2inv (stateVector @1 [1, 1]))
        e12Correct = approxStateVectorEq
            (runCircuit hadamard e12)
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
                approxStateVectorEq (runCircuit cnot a) a
                && approxStateVectorEq (runCircuit cnot b) b
        
        flipsOnOne =
            let
                a = tensorStates o o
                b = tensorStates o z
            in
                approxStateVectorEq (runCircuit cnot a) b
                && approxStateVectorEq (runCircuit cnot b) a

prop_bellCorrectness :: Bool
prop_bellCorrectness = and $ zipWith approxStateVectorEq
    [b00, b01, b10, b11] (map (runCircuit bell) [s00, s01, s10, s11])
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

-- Remember: circuit composition is left to right NOT right to left
prop_compositionCorrectness :: Bool
prop_compositionCorrectness =
    approxLinearOperatorEq
        (pauliX >>> hadamard)
        (
            scaleVector root2inv $ linearOperator @1
            [
                [1, -1],
                [1, 1]
            ]
        )

prop_compositionIdentity :: Circuit 2 -> Bool
prop_compositionIdentity c = idFirst && idSecond
    where
        idFirst = approxLinearOperatorEq (idOperator >>> c) c
        idSecond = approxLinearOperatorEq (c >>> idOperator) c

prop_compositionOrder :: Circuit 2 -> Circuit 2 -> Bool
prop_compositionOrder a b =
    approxLinearOperatorEq
        (a >>> b)
        (composeLinearOperators b a)

prop_hadamardSandwich :: Bool
prop_hadamardSandwich =
    approxLinearOperatorEq
        (hadamard >>> pauliX >>> hadamard)
        pauliZ

prop_hadamardSquared :: Bool
prop_hadamardSquared =
    approxLinearOperatorEq
        (hadamard >>> hadamard)
        idOperator

prop_pauliProduct :: Bool
prop_pauliProduct =
    approxLinearOperatorEq
        (pauliZ >>> pauliY >>> pauliX)
        (scaleVector (0 :+ 1) (idOperator @1))
