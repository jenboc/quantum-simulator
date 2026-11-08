module Quantum.Circuit 
    (
        Circuit,
        mkCircuit,
        (>>>),
        (.*.),
        runCircuit,
        pauliX,
        pauliY,
        pauliZ,
        hadamard,
        cnot,
        bell
    ) where

import GHC.Float
import GHC.TypeNats
import Data.Complex
import Data.Maybe (fromJust)

import Quantum.VectorSpace
import Quantum.StateVector
import Quantum.LinearOperator

-- Circuits and Linear Operators are one and the same
type Circuit = LinearOperator

mkCircuit :: forall n. KnownNat n => [StateVector n] -> Maybe (Circuit n)
mkCircuit = mkLinearOperator

-- Except we usually compose circuits left to right rather than right to left
(>>>) :: KnownNat n => Circuit n -> Circuit n -> Circuit n
(>>>) = flip composeLinearOperators
infixl 5 >>>

(.*.) :: (KnownNat n, KnownNat m, KnownNat (n + m))
    => LinearOperator n -> LinearOperator m -> LinearOperator (n + m)
(.*.) = tensorOps
infixr 6 .*.

-- Thus running a circuit is precisely the same as evaluating an operator
runCircuit :: KnownNat n => Circuit n -> StateVector n -> StateVector n
runCircuit = applyLinearOperator

-- Some common gates
pauliX :: Circuit 1
pauliX = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [0, 1],
        fromJust $ mkStateVector [1, 0]
    ]

pauliY :: Circuit 1
pauliY = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [0, 0 :+ 1],
        fromJust $ mkStateVector [0 :+ (-1), 0]
    ]

pauliZ :: Circuit 1
pauliZ = fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [1, 0],
        fromJust $ mkStateVector [0, -1]
    ]

hadamard :: Circuit 1
hadamard = scaleVector (1 / (sqrtDouble 2) :+ 0) $ fromJust $ mkLinearOperator
    [
        fromJust $ mkStateVector [1, 1],
        fromJust $ mkStateVector [1, -1]
    ]

cnot :: Circuit 2
cnot = fromJust $ mkLinearOperator $ map fromJust
    [
        mkStateVector [1, 0, 0, 0],
        mkStateVector [0, 1, 0, 0],
        mkStateVector [0, 0, 0, 1],
        mkStateVector [0, 0, 1, 0]
    ]

bell :: Circuit 2
bell = hadamard .*. (idOperator @1)
    >>> cnot
