module MathsSpec.EigenSpec (tests) where

import GHC.TypeNats
import Test.QuickCheck
import Data.Complex

import TestUtils.ApproxEq
import TestUtils.Generators ()
import TestUtils.Constructors (linearOperator)

import Maths
import Data.List (sort)

tests :: [(String, Property)]
tests = 
    [
        ("Negative tolerance is rejected", prop_negativeTolRejected),
        ("Pauli-Z Correctness Check", prop_pauliZEigenvalues),
        ("Identity Degenerate Eigenspace Check", prop_identityDegenerate),
        ("Returned eigenvectors and values are correct", prop_eigenvectorsCorrect),
        ("Returned eigenvectors are normalised", prop_eigenvectorsNormalised)
    ]

tol :: Double
tol = 1e-10

pauliZ :: LinearOperator 1
pauliZ = linearOperator
    [
        [1, 0],
        [0, -1]
    ]

prop_negativeTolRejected :: Property
prop_negativeTolRejected = case findEigenbasis (-1) pauliZ of
    Left "Tolerance must be non-negative" -> property True
    _ -> property False

prop_pauliZEigenvalues :: Property
prop_pauliZEigenvalues =
    case findEigenbasis tol pauliZ of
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
        Right spaces -> conjoin
            [
                counterexample "Invalid eigenvector" $ property $
                    approxStateVectorEq
                        (applyLinearOperator op v)
                        (scaleVector (eigenvalue space) v)
                | space <- spaces, v <- eigenvectors space
            ]

prop_eigenvectorsNormalised :: Property
prop_eigenvectorsNormalised = forAll arbitrary $ \op ->
    case findEigenbasis @1 tol op of
        Left _ -> property True
        Right spaces -> conjoin
            [
                counterexample "Eigenvector is not normalised" $ property $
                    magnitude (vectorMagSqr v - 1) < 1e-9
                | space <- spaces, v <- eigenvectors space
            ]
