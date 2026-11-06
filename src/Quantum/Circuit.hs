module Quantum.Circuit where

import Data.Complex
import GHC.Float
import Quantum.LinearOperator
import Quantum.StateVector

-- Circuits and Linear Operators are one and the same
type Circuit = LinearOperator

-- Except we usually compose circuits left to right rather than right to left
(>>>) :: Circuit -> Circuit -> Circuit
(>>>) = flip composeLinearOperators
infixl 5 >>>

-- Thus running a circuit is precisely the same as evaluating an operator
runCircuit :: Circuit -> StateVector -> StateVector
runCircuit = applyLinearOperator

-- Some common gates
pauliX :: Circuit
pauliX = LinearOperator
    (
        StateVector (0, 1),
        StateVector (1, 0)
    )

pauliY :: Circuit
pauliY = LinearOperator
    (
        StateVector (0, 0 :+ 1),
        StateVector (0 :+ (-1), 0)
    )

pauliZ :: Circuit
pauliZ = LinearOperator
    (
        StateVector (1, 0),
        StateVector (0, -1)
    )

hadamard :: Circuit
hadamard = scaleVector (1 / (sqrtDouble 2) :+ 0) $ LinearOperator
    (
        StateVector (1, 1),
        StateVector (1, -1)
    )
