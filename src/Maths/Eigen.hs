module Maths.Eigen where

import GHC.TypeNats
import Data.Complex
import qualified Numeric.LinearAlgebra as LA

import Maths.LinearOperator
import Maths.StateVector

data Eigenspace (n::Nat) = Eigenspace
    {
        eigenvalue :: Complex Double,
        eigenvectors :: [StateVector n]
    }

type PartitionedEigenbasis (n::Nat) = [Eigenspace n]

-- Helper functions for forming a PartitionedEigenbasis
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

-- Finding the eigenbasis of a general operator
findEigenbasis :: forall n. KnownNat n => Double -> LinearOperator n -> Either String (PartitionedEigenbasis n)
findEigenbasis tolerance op
    | tolerance < 0 = Left "Tolerance must be non-negative"
    | otherwise = do
        let (evalues, evectors) = LA.eig mat
        pairs <- traverse makeEigenpair
            (zip (LA.toList evalues) (LA.toColumns evectors))
        pure $ foldl' (insertEigenpair tolerance) [] pairs
    where
        mat = LA.fromColumns
            [LA.fromList (stateComponents v) | v <- linOpBasisImage op]
