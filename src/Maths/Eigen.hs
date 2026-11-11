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

findEigenbasis :: forall n. KnownNat n => Double -> LinearOperator n -> Either String (PartitionedEigenbasis n)
findEigenbasis tolerance op
    | tolerance < 0 = Left "Tolerance must be non-negative"
    | otherwise = do
        let (evalues, evectors) = LA.eig mat
        pairs <- traverse makeEigenpair
            (zip (LA.toList evalues) (LA.toColumns evectors))
        pure $ foldl' insertEigenpair [] pairs
    where
        mat = LA.fromColumns
            [LA.fromList (stateComponents v) | v <- linOpBasisImage op]

        makeEigenpair (lambda, vector) =
            case mkStateVector @n (LA.toList vector) of
                Just v -> Right (lambda, v)
                Nothing -> Left "Eigenvector has an unexpected dimension"

        insertEigenpair [] (lambda, vector) =
            [Eigenspace lambda [vector]]
        insertEigenpair (space:rest) (lambda, vector)
            | magnitude (lambda - eigenvalue space) <= tolerance =
                space { eigenvectors = vector:(eigenvectors space)} : rest
            | otherwise = space : (insertEigenpair rest (lambda, vector))
