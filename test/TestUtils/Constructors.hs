module TestUtils.Constructors where

import Data.Complex
import Data.Maybe (fromJust)
import GHC.TypeNats

import Maths
import Quantum

stateVector :: KnownNat n => [Complex Double] -> StateVector n
stateVector = fromJust . mkStateVector

linearOperator :: KnownNat n => [[Complex Double]] -> LinearOperator n
linearOperator = fromJust . mkLinearOperator . map stateVector

gate :: KnownNat n => String -> LinearOperator n -> UnitaryCircuit n
gate s op = fromJust $ mkGate s op
