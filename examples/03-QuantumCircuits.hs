{- A demonstration of how to setup and execute quantum circuits using the
 - library. At this current stage the following is supported:
 - 1) The full defnition and execution of unitary circuits (i.e. circuits fully
 -    composed of unitary operations
 - 2) Projection measurements wrt. the computational basis
 - 3) Observations of hermitian operators (i.e. projection measurements wrt.
 -    the eigenbasis of a hermitian operator)
 -
 -  Run the example: `cabal run quantum-circuits`
-}

import Maths
import Quantum
import Data.Maybe (fromJust)

-- Our aim will be to setup the bell basis state |00_B> = 1/sqrt(2) (|00> + |11>)
-- To show the general work flow, we will define all linear operators from
-- scratch.

-- However: Quantum.CommonOps has some predefined linear operators (e.g. hadamard, cnot)
-- which means you don't have to do all the work in practice. It even has "bell"
-- which is the circuit we are trying to build as a linear operator.

hadamardOp :: LinearOperator 1
hadamardOp = (1 / sqrt 2) *. fromJust (mkLinearOperator 
    [
        fromJust $ mkStateVector [1, 1],
        fromJust $ mkStateVector [1, -1]
    ])

xOp :: LinearOperator 1
xOp = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [0, 1],
        fromJust $ mkStateVector [1, 0]
    ]

-- Gate smart constructor takes in a label and the linear operator
-- It returns Nothing if the passed operator is NOT unitary
hGate :: UnitaryCircuit 1
hGate = fromJust $ mkGate "H" hadamardOp

iGate :: UnitaryCircuit 1
iGate = fromJust $ mkGate "I" idOperator

-- Controlled gate constructor also takes in a label but also a list of indices
-- These are the qubit indices of the control qubits, it is assumed that the operator
-- will act on all other qubits.
-- This will return Nothing if
-- (a) The wrong number of qubit indices were given
-- (b) A qubit index is out of range
-- (c) xOp is not unitary
-- We take qubit 0 to be the LSB
cnotGate :: UnitaryCircuit 2
cnotGate = fromJust $ mkControlledGate "CX" [0] xOp

-- Alternatively, we can make the operator itself a "controlled operator".
-- Rather than specifying the qubit indices, controlledOperator will always use
-- the MSBs as the controlled qubits
cnotGateAlt :: UnitaryCircuit 2
cnotGateAlt = fromJust . mkGate "CX" $ controlledOperator @1 xOp

-- We can perform gates in parallel using "mkParallel" and sequentially either using
-- "sequential" or the >>> operator
bellCircuit :: UnitaryCircuit 2
bellCircuit = (mkParallel hGate iGate) >>> cnotGate

-- We will also carry out a measurement of the 0th qubit (LSB)
-- Measurement is a 50/50 between [0] w/ state |00> and [1] w/ state |11>
-- Critically: this is no longer a UNITARY circuit
measuredBellCircuit :: QuantumCircuit 2
measuredBellCircuit = bellCircuit >>> (fromJust $ mkStdMeasurement @2 [0])

main :: IO ()
main = do
    let inp = fromJust $ basisVector @2 "00"
        outp = execCircuit bellCircuit inp

    putStrLn $ "==== WITHOUT MEASUREMENT ===="
    putStrLn $ "Input: " ++ show inp
    putStrLn $ "Output: " ++ show outp

    -- Quantum Circuits may have to sample from measurement outcomes and so
    -- their return type wrapped in the IO monad
    -- Therefore, running this example many times may give different measurement
    -- results
    sampledOutp <- execCircuit measuredBellCircuit inp
    putStrLn $ "==== WITH MEASUREMENT ===="
    putStrLn $ "Input: " ++ show inp
    putStrLn $ "Measurement Outcome: " ++ show (basisMeasurements sampledOutp)
    putStrLn $ "Output: " ++ show (outputState sampledOutp)
