module QuantumSpec.QuantumCircuitSpec (tests) where

import Test.QuickCheck
import Data.Maybe
import Data.Complex

import TestUtils.Constructors

import Quantum
import Maths

tests :: [(String, Property)]
tests =
    [
        ("stdMeasure is nothing if out of range", property prop_stdMeasureOORIsNothing),
        ("stdMeasure is just if in range", property prop_stdMeasureInRangeIsJust),
        ("observation is nothing if not hermitian", property prop_nonHermitianObsIsNothing),
        ("observation is just if meets conditions", property prop_obsIsJust)
    ]

prop_stdMeasureOORIsNothing :: Bool
prop_stdMeasureOORIsNothing =
    isNothing (mkStdMeasurement @2 [2])
    && isNothing (mkStdMeasurement @2 [-1])

prop_stdMeasureInRangeIsJust :: Bool
prop_stdMeasureInRangeIsJust = 
    isJust (mkStdMeasurement @2 [0])
    && isJust (mkStdMeasurement @2 [1])

op :: LinearOperator 1
op = linearOperator [[0, 1], [1, 0]]

prop_nonHermitianObsIsNothing :: Bool
prop_nonHermitianObsIsNothing =
    let 
        nonHermitOp = linearOperator @1 [[0 :+ 1, 0], [0, 0 :+ 1]]
    in
        isNothing (mkObservation "N" nonHermitOp)

prop_obsIsJust :: Bool
prop_obsIsJust =
    isJust (mkObservation "X" op)
