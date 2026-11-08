module TestUtils.Constructors where

import Data.Complex
import Data.Maybe (fromJust)
import GHC.TypeNats

import Quantum.StateVector
import Quantum.LinearOperator

stateVector :: KnownNat n => [Complex Double] -> StateVector n
stateVector = fromJust . mkStateVector

linearOperator :: KnownNat n => [[Complex Double]] -> LinearOperator n
linearOperator = fromJust . mkLinearOperator . map stateVector
