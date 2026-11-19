-- |
-- Module: Maths
-- Description: The mathematical foundations of the simulator
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- The Maths module contains the definitions of StateVector and LinearOperator
-- types. It does the mathematical heavy lifting so that the Quantum module
-- can focus on making circuit declarations simple.
module Maths
    (
        module Maths.VectorSpace,
        module Maths.StateVector,
        module Maths.LinearOperator,
        module Maths.Eigen
    ) where

import Maths.VectorSpace
import Maths.StateVector
import Maths.LinearOperator
import Maths.Eigen
