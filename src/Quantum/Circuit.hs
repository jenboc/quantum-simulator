module Quantum.Circuit 
    (
        Circuit,
        mkCircuit,
        (>>>),
        (.*.),
        runCircuit
    ) where

import GHC.Float
import GHC.TypeNats
import Data.Complex
import Data.Maybe (fromJust)

import Maths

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
