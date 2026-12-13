{- A demonstration of setting up a quantum teleportation "experiment" using
 - the library.
 -
 - See README for an explanation of quantum teleportation
 - Run the example: `cabal run quantum-teleportation`
-}

import Maths
import Quantum
import Data.Maybe (fromJust)
import Data.Complex

-- Setup gates
cnotGate :: UnitaryCircuit 2
cnotGate = fromJust $ mkGate "CX" cnot

hGate :: UnitaryCircuit 1
hGate = fromJust $ mkGate "H" hadamard

idGate :: UnitaryCircuit 1
idGate = fromJust $ mkGate "I" idOperator

xGate :: UnitaryCircuit 1
xGate = fromJust $ mkGate "X" pauliX

zGate :: UnitaryCircuit 1
zGate = fromJust $ mkGate "Z" pauliZ

-- Alice's circuit
aliceCircuit :: QuantumCircuit 3
aliceCircuit =
    let
        unitaryPart = mkParallel
            (cnotGate >>> mkParallel hGate idGate)
            idGate
        -- Qubit 2 is the MSB under our convention, hence we flip the indices
        measurement = fromJust $ mkStdMeasurement @3 [2, 1]
    in
        unitaryPart >>> measurement

-- Bob's Circuit
chooseGate :: [Int] -> UnitaryCircuit 1
chooseGate bs = case bs of
    [0, 0] -> idGate
    [0, 1] -> xGate
    [1, 0] -> zGate
    [1, 1] -> xGate >>> zGate
    _ -> error "Invalid 2 bit state"

bobCircuit :: [Int] -> UnitaryCircuit 3
bobCircuit measured = 
    mkParallel
        (mkParallel idGate idGate)
        (chooseGate measured)

-- Initial State is separated into |00_B> (entangled state) and |psi> (transmitted state)
b00 :: StateVector 2
b00 = applyLinearOperator bell (fromJust $ basisVector "00")

psi :: StateVector 1
psi = removeGlobalPhase . normaliseVector . fromJust $ mkStateVector [1 :+ 1, 3 :+ 5]

main :: IO ()
main = do
    putStrLn "Alice wishes to send:"
    putStrLn (show psi)
    putStrLn "Alice applies her circuit"
    
    aliceResult <- execCircuit aliceCircuit (tensorStates psi b00)
    let measured = head $ basisMeasurements aliceResult
    putStrLn $ "State Output: " ++ show (outputState aliceResult)
    putStrLn $ "Classical Measurement: " ++ show measured

    putStrLn "Bob applies his circuit"
    
    let bobResult = execCircuit (bobCircuit measured) (outputState aliceResult)
    putStrLn $ "State Output: " ++ show bobResult
