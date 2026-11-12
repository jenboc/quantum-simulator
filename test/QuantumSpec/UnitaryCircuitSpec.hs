module QuantumSpec.UnitaryCircuitSpec (tests) where

import Data.Complex
import Data.Maybe
import Test.QuickCheck

import TestUtils.Generators ()
import TestUtils.ApproxEq
import TestUtils.Constructors

import Maths
import Quantum.UnitaryCircuit
import Quantum.CommonOperators

tests :: [(String, Property)]
tests =
    [
        ("Gate operators must be unitary", property prop_gatesMustBeUnitary),
        ("Executing gate applies operator", property prop_execGateAppliesOp),
        ("Executing sequential composes operators", property prop_execSeqComposesOps),
        ("Executing parallel tensors operators", property prop_execParaTensorsOps)
    ]

prop_gatesMustBeUnitary :: LinearOperator 2 -> Bool
prop_gatesMustBeUnitary op
    | isUnitary op = isJust $ mkGate "label" op
    | otherwise = isNothing $ mkGate "label" op

prop_execGateAppliesOp :: Bool
prop_execGateAppliesOp =
    let
        y = gate "Y" pauliY
        initial = stateVector @1 [2, 3]
        expected = stateVector @1 [0 :+ (-3), 0 :+ 2]
    in
        approxStateVectorEq expected
            (execCircuit y initial)

prop_execSeqComposesOps :: Bool
prop_execSeqComposesOps =
    let
        y = gate "Y" pauliY
        x = gate "X" pauliX
        circ = y <> x
        initial = stateVector @1 [2, 3]
        expected = stateVector @1 [0 :+ 2, 0 :+ (-3)]
    in
        approxStateVectorEq expected
            (execCircuit circ initial)

prop_execParaTensorsOps :: Bool
prop_execParaTensorsOps =
    let
        cnotGate = gate "CNOT" cnot
        prepGate = mkParallel (gate "H" hadamard) (gate "I" (idOperator @1))
        circ = prepGate <> cnotGate
        initial = stateVector @2 [1, 0, 1, 0]
        expected = applyLinearOperator bell initial
    in
        approxStateVectorEq expected
            (execCircuit circ initial)
