module QuantumSpec.QuantumCircuitSpec (tests) where

import Test.QuickCheck
import Control.Monad (replicateM)
import Data.Maybe
import Data.Complex
import GHC.TypeNats

import TestUtils.Constructors
import TestUtils.ApproxEq

import Quantum
import Maths

tests :: [(String, Property)]
tests =
    [
        -- mkStdMeasurement smart constructor
        ("stdMeasure is nothing if empty", property prop_stdMeasureEmptyIsNothing),
        ("stdMeasure is nothing if out of range", property prop_stdMeasureOORIsNothing),
        ("stdMeasure is just if in range", property prop_stdMeasureInRangeIsJust),

        -- mkObservation smart constructor
        ("observation is nothing if not hermitian", property prop_nonHermitianObsIsNothing),
        ("observation is just if meets conditions", property prop_obsIsJust),

        -- execCircuit definition checks
        ("standard measurement result", ioProperty prop_stdMeasurementResult),
        ("standard measurement sample", ioProperty prop_stdMeasurementSample),

        ("observation result", ioProperty prop_obsResult),
        ("observation sample", ioProperty prop_obsSample),

        ("subcircuit -> std measure result", ioProperty prop_subcircuitMeasureResult),
        ("subcircuit -> observation result", ioProperty prop_subcircuitObservationResult),
        ("std measure -> std measure result", ioProperty prop_stdMeasureTwiceResult),
        ("observation -> observation result", ioProperty prop_observeTwiceResult)
    ]

-- Some tests require sampling of circuits
nSamples :: Int
nSamples = 1000

sampleCircuit :: KnownNat n => QuantumCircuit n -> StateVector n -> IO [CircuitResult n]
sampleCircuit c i = replicateM nSamples (execCircuit c i)

op :: LinearOperator 1
op = linearOperator [[0, 1], [1, 0]]

prop_stdMeasureEmptyIsNothing :: Bool
prop_stdMeasureEmptyIsNothing = isNothing (mkStdMeasurement @2 [])

prop_stdMeasureOORIsNothing :: Bool
prop_stdMeasureOORIsNothing =
    isNothing (mkStdMeasurement @2 [2])
    && isNothing (mkStdMeasurement @2 [-1])

prop_stdMeasureInRangeIsJust :: Bool
prop_stdMeasureInRangeIsJust = 
    isJust (mkStdMeasurement @2 [0])
    && isJust (mkStdMeasurement @2 [1])

prop_nonHermitianObsIsNothing :: Bool
prop_nonHermitianObsIsNothing =
    let 
        nonHermitOp = linearOperator @1 [[0 :+ 1, 0], [0, 0 :+ 1]]
    in
        isNothing (mkObservation "N" nonHermitOp)

prop_obsIsJust :: Bool
prop_obsIsJust =
    isJust (mkObservation "X" op)

prop_stdMeasurementResult :: IO Bool
prop_stdMeasurementResult =
    let
        m = fromJust $ mkStdMeasurement @1 [0]
        inp = stateVector @1 [1, 0]
        expected = CircuitResult inp [[0]] []
    in
        execCircuit m inp >>= return . approxCircuitResEq expected

prop_stdMeasurementSample :: IO Bool
prop_stdMeasurementSample = do
    let inp = stateVector @1 [sqrt 0.8, sqrt 0.2]
        c = fromJust $ mkStdMeasurement [0]

    results <- sampleCircuit c inp

    let zeros = length $ filter ((== [[0]]) . basisMeasurements) results
        ones = length $ filter ((== [[1]]) . basisMeasurements) results
        pZero = fromIntegral zeros / fromIntegral nSamples :: Double
        pOne = fromIntegral ones / fromIntegral nSamples :: Double

    return $
        abs (pZero - 0.8) < 0.07
        && abs (pOne - 0.2) < 0.07

prop_obsResult :: IO Bool
prop_obsResult = 
    let
        m = fromJust . mkObservation "X" $ linearOperator @1 [[0, 1], [1, 0]]
        inp = scaleVector (1 / sqrt 2) $ stateVector @1 [1, 1]
        expected = CircuitResult inp [] [1]
    in
        execCircuit m inp >>= return . approxCircuitResEq expected

prop_obsSample :: IO Bool
prop_obsSample = do
    let plus = scaleVector (1 / sqrt 2) $ stateVector @1 [1, 1]
        minus = scaleVector (1 / sqrt 2) $ stateVector @1 [1, -1]
        inp = addVectors (scaleVector (sqrt 0.8) plus) (scaleVector (sqrt 0.2) minus)
        c = fromJust $ mkObservation "X" pauliX

    results <- sampleCircuit c inp

    let isPlus [x] = approxComplexEq 1 x
        isPlus _ = False
        isMinus [x] = approxComplexEq (-1) x
        isMinus _ = False
        pluses = length $ filter (isPlus . observations) results
        minuses = length $ filter (isMinus . observations) results
        pPlus = fromIntegral pluses / fromIntegral nSamples :: Double
        pMinus = fromIntegral minuses / fromIntegral nSamples :: Double

    return $
        abs (pPlus - 0.8) < 0.07
        && abs (pMinus - 0.2) < 0.07

prop_subcircuitMeasureResult :: IO Bool
prop_subcircuitMeasureResult =
    let
        h = fromJust $ mkGate "H" hadamard
        sm = fromJust $ mkStdMeasurement @1 [0]
        c = h >>> sm
        inp = scaleVector (1 / sqrt 2) $ stateVector @1 [1, 1]
        expectedOutput = stateVector @1 [1, 0]
        expected = CircuitResult expectedOutput [[0]] []
    in
        execCircuit c inp >>= return . approxCircuitResEq expected

prop_subcircuitObservationResult :: IO Bool
prop_subcircuitObservationResult = 
    let
        h = fromJust $ mkGate "H" hadamard
        pauliXObs = fromJust $ mkObservation "X" pauliX
        c = h >>> pauliXObs
        inp = stateVector @1 [1, 0]
        expectedOutput = scaleVector (1 / sqrt 2) $ stateVector @1 [1, 1]
        expected = CircuitResult expectedOutput [] [1]
    in
        execCircuit c inp >>= return . approxCircuitResEq expected

prop_stdMeasureTwiceResult :: IO Bool
prop_stdMeasureTwiceResult =
    let
        x = fromJust $ mkGate "X" pauliX
        sm = fromJust $ mkStdMeasurement @1 [0]
        c = sm >>> x >>> sm
        inp = stateVector @1 [1, 0]
        expected = CircuitResult (stateVector @1 [0, 1]) [[0], [1]] []
    in
        execCircuit c inp >>= return . approxCircuitResEq expected

prop_observeTwiceResult :: IO Bool
prop_observeTwiceResult = 
    let
        xGate = fromJust $ mkGate "X" pauliX
        hGate = fromJust $ mkGate "H" hadamard
        xObs = fromJust $ mkObservation "X" pauliX
        c = hGate >>> xObs >>> hGate >>> xGate >>> hGate >>> xObs
        inp = stateVector @1 [1, 0]
        expectedState = scaleVector (1 / sqrt 2) $ stateVector @1 [1, -1]
        expected = CircuitResult expectedState [] [1, -1]
    in
        execCircuit c inp >>= return . approxCircuitResEq expected
