-- |
-- Module: Maths.Eigen
-- Description: This module uses hmatrix in order to find the eigenspaces of linear operators
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- This module provides functions which allow the user to find the eigenvalues
-- and eigenvectors of a linear operator.
module Maths.Eigen 
    (
        Eigenspace(..),
        PartitionedEigenbasis,
        findEigenbasis,
        findHermitianEigenbasis
    ) where

import GHC.TypeNats
import Data.Complex
import qualified Numeric.LinearAlgebra as LA

import Maths.LinearOperator
import Maths.StateVector

-- | The t-eigenspace of a linear operator is the subspace spanned by the
-- eigenvectors of the operator, with associated eigenvalue t.
data Eigenspace (n::Nat) = Eigenspace
    {
        eigenvalue :: Complex Double,
        eigenvectors :: [StateVector n]
    }

-- | Contains all of the eigenvectors of a linear operator, partitioned based
-- upon their associated eigenvalue.
type PartitionedEigenbasis (n::Nat) = [Eigenspace n]

-- Two possible eigensolver
type Eigensolver = LA.Matrix (Complex Double) -> (LA.Vector (Complex Double), LA.Matrix (Complex Double))

generalSolver :: Eigensolver
generalSolver = LA.eig

hermSolver :: Eigensolver
hermSolver = (\(a, b) -> (LA.fromList [v :+ 0 | v <- LA.toList a], b)) . LA.eigSH . LA.trustSym

-- Helper functions for forming a PartitionedEigenbasis
calcEigenbasisAux 
    :: KnownNat n
    => Double
    -> LinearOperator n
    -> Eigensolver
    -> Either String (PartitionedEigenbasis n)
calcEigenbasisAux tol op solver = do
    let mat = LA.fromColumns [LA.fromList (stateComponents v) | v <- linOpBasisImage op]
        (evalues, evectors) = solver mat
    pairs <- traverse makeEigenpair
        (zip (LA.toList evalues) (LA.toColumns evectors))
    return $ foldl' (insertEigenpair tol) [] pairs

makeEigenpair 
    :: forall n. KnownNat n
    => (Complex Double, LA.Vector (Complex Double))
    -> Either String (Complex Double, StateVector n)
makeEigenpair (lambda, vector) = 
    case mkStateVector @n (LA.toList vector) of
        Just v -> Right (lambda, v)
        Nothing -> Left "Eigenvector has an unexpected dimension"

insertEigenpair
    :: KnownNat n
    => Double
    -> PartitionedEigenbasis n
    -> (Complex Double, StateVector n)
    -> PartitionedEigenbasis n
insertEigenpair _ [] (lambda, vector) = [Eigenspace lambda [vector]]
insertEigenpair tolerance (space:rest) (lambda, vector)
    | magnitude (lambda - eigenvalue space) <= tolerance =
        space { eigenvectors = vector:(eigenvectors space) } : rest
    | otherwise = space:(insertEigenpair tolerance rest (lambda, vector))

-- | Finds the PartitionedEigenbasis of a general linear operator
findEigenbasis :: forall n. KnownNat n => Double -> LinearOperator n -> Either String (PartitionedEigenbasis n)
findEigenbasis tolerance op
    | tolerance < 0 = Left "Tolerance must be non-negative"
    | otherwise = calcEigenbasisAux tolerance op generalSolver

-- | Finds the PartitionedEigenbasis of a hermitian linear operator
findHermitianEigenbasis :: forall n. KnownNat n => Double -> LinearOperator n -> Either String (PartitionedEigenbasis n)
findHermitianEigenbasis tolerance op
    | tolerance < 0 = Left "Tolerance must be non-negative"
    | not (isHermitian op) = Left "Operator is not hermitian"
    | otherwise = calcEigenbasisAux tolerance op hermSolver
