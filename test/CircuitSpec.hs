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
        ("Composition Correctness", property prop_compositionCorrectness),
        ("Composition Identity", property prop_compositionIdentity),
        ("Composition Order", property prop_compositionOrder),
        ("HXH = Z", property prop_hadamardSandwich),
        ("HH = I", property prop_hadamardSquared),
        ("XYZ = iI", property prop_pauliProduct)
    ]

e1 :: StateVector 1
e1 = stateVector [1, 0]

e2 :: StateVector 1
e2 = stateVector [0, 1]

root2inv :: Complex Double
root2inv = (1 / (sqrtDouble 2)) :+ 0

prop_pauliXCorrectness :: Bool
prop_pauliXCorrectness = e1Correct && e2Correct
    where
        e1Correct = approxStateVectorEq
            (runCircuit pauliX e1)
            (stateVector @1 [0, 1])
        e2Correct = approxStateVectorEq
            (runCircuit pauliX e2)
            (stateVector @1 [1, 0])

prop_pauliYCorrectness :: Bool
prop_pauliYCorrectness = e1Correct && e2Correct
    where
        e1Correct = approxStateVectorEq
            (runCircuit pauliY e1)
            (stateVector @1 [0, 0 :+ 1])
        e2Correct = approxStateVectorEq
            (runCircuit pauliY e2)
            (stateVector @1 [0 :+ (-1), 0])

prop_pauliZCorrectness :: Bool
prop_pauliZCorrectness = e1Correct && e2Correct
    where
        e1Correct = approxStateVectorEq
            (runCircuit pauliZ e1)
            (stateVector @1 [1, 0])
        e2Correct = approxStateVectorEq
            (runCircuit pauliZ e2)
            (stateVector @1 [0, -1])

prop_hadamardCorrectness :: Bool
prop_hadamardCorrectness = e1Correct && e2Correct
    where
        e1Correct = approxStateVectorEq
            (runCircuit hadamard e1)
            (scaleVector root2inv (stateVector @1 [1, 1]))
        e2Correct = approxStateVectorEq
            (runCircuit hadamard e2)
            (scaleVector root2inv (stateVector @1 [1, -1]))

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
