{- A demonstration of setting up a superdense coding "experiment" using the
 - library.
 -
 - See README for an explanation of superdense coding
 - Run the example: `cabal run superdense-coding`
-}

import Maths
import Quantum
import Data.Complex
import Data.Maybe (fromJust)

-- Initial 2 qubit state is |00_B>
initialState :: StateVector 2
initialState = applyLinearOperator bell (fromJust $ basisVector "00")

-- Alice chooses a gate depending on what qubit she wishes to send
chooseGate :: String -> UnitaryCircuit 1
chooseGate intended = fromJust $ case intended of
    "00" -> mkGate "I" idOperator
    "01" -> mkGate "X" pauliX
    "10" -> mkGate "Z" pauliZ
    "11" -> mkGate "iY" ((0 :+ 1) *. pauliY)
    _ -> error "Invalid 2 bit state"

-- However, mathematically, Alice is additionally "applying" I_2 to the 2nd
-- qubit
aliceCircuit :: String -> UnitaryCircuit 2
aliceCircuit intended =
    let
        aliceGate = chooseGate intended
        idGate = fromJust $ mkGate @1 "I" idOperator
    in
        mkParallel aliceGate idGate

-- Library at this stage doesn't have a built in bell measurement, but we can
-- simply map back to standard basis and do std. measurement
-- In measurement 0 = LSB, we reverse the indices from what one might expect
bobCircuit :: QuantumCircuit 2
bobCircuit =
    let
        hGate = fromJust $ mkGate "H" hadamard
        idGate = fromJust $ mkGate @1 "I" idOperator
        cxGate = fromJust $ mkGate "CX" cnot

        toStdBasis = cxGate >>> (mkParallel hGate idGate)
        measurement = fromJust $ mkStdMeasurement @2 [1, 0]
    in
        toStdBasis >>> measurement

superdenseWith :: String -> IO ()
superdenseWith intended = do
    putStrLn $ "==== Using superdense coding to send " ++ intended ++ " ===="

    -- Alice's part is unitary and so returns a flat state vector
    let aliceResult = execCircuit (aliceCircuit intended) initialState

    putStrLn $ "Alice applies her circuit to get:"
    putStrLn (show aliceResult)

    -- Bob's part is NOT unitary, so returns an IO-wrapped result
    bobResult <- execCircuit bobCircuit aliceResult

    putStrLn $ "Bob measures wrt. bell basis to get:"
    putStrLn (show . head $ basisMeasurements bobResult)


-- Demonstrate superdense coding with each possible 2 bit state
main :: IO ()
main = mapM_ superdenseWith ["00", "01", "10", "11"]
