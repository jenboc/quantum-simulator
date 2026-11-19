module MathsSpec.EigenSpec (tests) where

import GHC.TypeNats
import Test.QuickCheck
import Data.Complex

import TestUtils.ApproxEq
import TestUtils.Generators (genHermitian)
import TestUtils.Constructors (linearOperator)

import Maths
import Data.List (sort)

tests :: [(String, Property)]
tests = 
    [
        ("[GENERAL] negative tolerance is rejected", prop_negativeTolRejected findEigenbasis),
        ("[GENERAL] pauli-z correctness check", prop_pauliZEigenvalues findEigenbasis),
        ("[GENERAL] identity degenerate eigenspace check", prop_identityDegenerate),
        ("[GENERAL] returned eigenvectors and values are correct", prop_eigenvectorsCorrect),
        ("[GENERAL] returned eigenvectors are normalised", prop_eigenvectorsNormalised),

        ("[HERM] negative tolerance is rejected", prop_negativeTolRejected findHermitianEigenbasis),
        ("[HERM] non-hermitian is rejected", prop_hermNonHermRejected),
        ("[HERM] pauli-z correctness check", prop_pauliZEigenvalues findHermitianEigenbasis),
        ("[HERM] returned eigenvectors and values are correct", prop_hermEigenvectorsCorrect),
        ("[HERM] returned eigenvectors are normalised", prop_hermEigenvectorsNormalised)
    ]

type Eigenfinder (n::Nat) = Double -> LinearOperator n -> Either String (PartitionedEigenbasis n)

tol :: Double
tol = 1e-10

pauliZ :: LinearOperator 1
pauliZ = linearOperator
    [
        [1, 0],
        [0, -1]
    ]

eigenspacesAreCorrect :: KnownNat n => LinearOperator n -> PartitionedEigenbasis n -> Property
eigenspacesAreCorrect op spaces = conjoin
    [
        counterexample "Invalid eigenvector" $ property $
            approxStateVectorEq
                (applyLinearOperator op v)
                (scaleVector (eigenvalue space) v)
        | space <- spaces, v <- eigenvectors space
    ]

eigenvectorsAreNormalised :: KnownNat n => PartitionedEigenbasis n -> Property
eigenvectorsAreNormalised spaces = conjoin
    [
        counterexample "Eigenvector is not normalised" $ property $
            magnitude (vectorMagSqr v - 1) < 1e-9
        | space <- spaces, v <- eigenvectors space
    ]

prop_negativeTolRejected :: Eigenfinder 1 -> Property
prop_negativeTolRejected finder = case finder (-1) pauliZ of
    Left "Tolerance must be non-negative" -> property True
    _ -> property False

prop_pauliZEigenvalues :: Eigenfinder 1 -> Property
prop_pauliZEigenvalues finder =
    case finder tol pauliZ of
        Left _ -> property False
        Right spaces ->
            let values = sort [realPart (eigenvalue s) | s <- spaces]
            in conjoin
                [
                    property $ length spaces == 2,
                    property $ and
                        (zipWith approxDoubleEq values [-1, 1]),
                    property $ all
                        (\s -> length (eigenvectors s) == 1)
                        spaces
                ]

prop_identityDegenerate :: Property
prop_identityDegenerate =
    case findEigenbasis tol (idOperator @1) of
        Left _ -> property False
        Right spaces -> case spaces of
            [space] ->
                conjoin
                    [
                        property $ approxComplexEq (eigenvalue space) 1,
                        property $ length (eigenvectors space) == 2
                    ]
            _ -> property False

prop_eigenvectorsCorrect :: Property
prop_eigenvectorsCorrect = forAll arbitrary $ \op ->
    case findEigenbasis @1 tol op of
        Left _ -> property True
        Right spaces -> eigenspacesAreCorrect op spaces

prop_eigenvectorsNormalised :: Property
prop_eigenvectorsNormalised = forAll arbitrary $ \op ->
    case findEigenbasis @1 tol op of
        Left _ -> property True
        Right spaces -> eigenvectorsAreNormalised spaces 

prop_hermNonHermRejected :: Property
prop_hermNonHermRejected =
    let
        op = linearOperator @1 [[0 :+ 1, 0], [0, 0 :+ 1]]
    in case findHermitianEigenbasis tol op of
        Left "Operator is not hermitian" -> property True
        _ -> property False

prop_hermEigenvectorsCorrect :: Property
prop_hermEigenvectorsCorrect = forAll genHermitian $ \op ->
    case findHermitianEigenbasis @2 tol op of
        Left _ -> property True
        Right spaces -> eigenspacesAreCorrect op spaces

prop_hermEigenvectorsNormalised :: Property
prop_hermEigenvectorsNormalised = forAll genHermitian $ \op ->
    case findHermitianEigenbasis @2 tol op of
        Left _ -> property True
        Right spaces -> eigenvectorsAreNormalised spaces
