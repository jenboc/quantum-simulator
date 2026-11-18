module QuantumSpec.UnitaryCircuitSpec (tests) where

import Data.Complex
import Data.Maybe
import Test.QuickCheck

import TestUtils.Generators ()
import TestUtils.ApproxEq
import TestUtils.Constructors

import Maths
import Quantum.Circuit
import Quantum.UnitaryCircuit
import Quantum.CommonOperators
import Quantum.Helpers (basisVector)

tests :: [(String, Property)]
tests =
    [
        ("Gate operators must be unitary", property prop_gatesMustBeUnitary),
        ("Executing gate applies operator", property prop_execGateAppliesOp),
        ("Executing sequential composes operators", property prop_execSeqComposesOps),
        ("Executing parallel tensors operators", property prop_execParaTensorsOps),
        ("Swap indices mut be in range", property prop_swapMustBeInRange),
        ("Swap becomes swap operation", property prop_execSwapAppliesSwap),
        ("Control indices must be in range", property prop_controlMustBeInRange),
        ("Control type must match length", property prop_controlTypeMustMatchLength),
        ("Can construct toffoli and CNOT", property prop_constructToffoliAndCnot),
        ("Control gates prefaced by correct swaps", property prop_controlReordersAsRequired),
        ("Control gates become controlled operator", property prop_execControlGateControlsOp)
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
        circ = y >>> x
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
        circ = prepGate >>> cnotGate
        initial = stateVector @2 [1, 0, 1, 0]
        expected = applyLinearOperator bell initial
    in
        approxStateVectorEq expected
            (execCircuit circ initial)

prop_swapMustBeInRange :: Bool
prop_swapMustBeInRange =
    isNothing (mkSwap @2 (-1) 0)
    && isNothing (mkSwap @2 0 2)
    && isJust (mkSwap @3 0 2)

prop_execSwapAppliesSwap :: Bool
prop_execSwapAppliesSwap =
    let
        circ = fromJust $ mkSwap @2 0 1
        initial = fromJust $ basisVector "10"
        expected = fromJust $ basisVector "01"
    in
        approxStateVectorEq expected
            (execCircuit circ initial)

prop_controlMustBeInRange :: Bool
prop_controlMustBeInRange =
    let 
        op = idOperator @1
        l = "label"
    in
        isNothing (mkControlledGate @2 l [-1, 0] op)
        && isNothing (mkControlledGate @2 l [0, -1] op)
        && isNothing (mkControlledGate @2 l [0, 3] op)
        && isJust (mkControlledGate @2 l [1, 2] op)

prop_controlTypeMustMatchLength :: Bool
prop_controlTypeMustMatchLength =
    let
        op = idOperator @1
        l = "label"
    in
        isNothing (mkControlledGate @2 l [1, 2, 3] op)
        && isNothing (mkControlledGate @4 l [1, 2, 3] op)
        && isJust (mkControlledGate @3 l [1, 2, 3] op)

prop_constructToffoliAndCnot :: Bool
prop_constructToffoliAndCnot =
    let
        cnotGate = fromJust . mkGate "CX" $ linearOperator @2
            [
                [1, 0, 0, 0],
                [0, 1, 0, 0],
                [0, 0, 0, 1],
                [0, 0, 1, 0]
            ]
        toffoliGate = fromJust . mkGate "T" $ linearOperator @3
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
        pauliX' = linearOperator @1
            [
                [0, 1],
                [1, 0]
            ]
        cnotCirc = fromJust $ mkControlledGate @1 "CX2" [0] pauliX'
        toffCirc = fromJust $ mkControlledGate @2 "T2" [0, 1] pauliX'
    in
        approxUnitaryCircEq cnotCirc cnotGate
        && approxUnitaryCircEq toffCirc toffoliGate


prop_controlReordersAsRequired :: Bool
prop_controlReordersAsRequired =
    let
        -- Can we construct Toffoli with controls [0, 2] and operator qubit 1
        gateRep = fromJust . mkGate "T" $ linearOperator @3
            [
                [1, 0, 0, 0, 0, 0, 0, 0],
                [0, 1, 0, 0, 0, 0, 0, 0],
                [0, 0, 1, 0, 0, 0, 0, 0],
                [0, 0, 0, 1, 0, 0, 0, 0],
                [0, 0, 0, 0, 1, 0, 0, 0],
                [0, 0, 0, 0, 0, 0, 0, 1],
                [0, 0, 0, 0, 0, 0, 1, 0],
                [0, 0, 0, 0, 0, 1, 0, 0]
            ]
        pauliX' = linearOperator @1
            [
                [0, 1],
                [1, 0]
            ]
        circRep = fromJust $ mkControlledGate @2 "T2" [0, 2] pauliX'
    in
        approxUnitaryCircEq gateRep circRep        

prop_execControlGateControlsOp :: Bool
prop_execControlGateControlsOp =
    let
        pauliX' = linearOperator @1 [[0, 1], [1, 0]]
        cnot0 = fromJust $ mkControlledGate @1 "CX0" [0] pauliX'
        cnot1 = fromJust $ mkControlledGate @1 "CX1" [1] pauliX'
        b01 = fromJust $ basisVector "01"
        b10 = fromJust $ basisVector "10"
        b11 = fromJust $ basisVector "11"
    in
        approxStateVectorEq (execCircuit cnot0 b01) b01
        && approxStateVectorEq (execCircuit cnot0 b10) b11
        && approxStateVectorEq (execCircuit cnot1 b01) b11
        && approxStateVectorEq (execCircuit cnot1 b10) b10
