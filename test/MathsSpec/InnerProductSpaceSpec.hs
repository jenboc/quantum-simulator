{-# LANGUAGE ConstraintKinds #-}

module MathsSpec.InnerProductSpaceSpec (innerProductLaws) where

import Test.QuickCheck
import Data.Complex

import TestUtils.ApproxEq
import TestUtils.Generators ()

import Maths.VectorSpace

type InnerProdTest a = (InnerProductSpace a (Complex Double), Arbitrary a, Show a)
type InnerProdProp a = InnerProdTest a => ApproxEq a -> Property

innerProductLaws :: InnerProdTest a => ApproxEq a -> [(String, Property)]
innerProductLaws eq = map (\(s, f) -> (s, f eq))
    [
        ("<x|y> = <y|x>*", prop_conjugationSwapsOrder),
        ("<x|ay + bz> = a<x|y> + b<x|z>", prop_linearityInSecondArg),
        ("<y|ax> = a<y|x> = <a*y|x>", prop_scalarMovement),
        ("<u|u> >= 0 and <u|u> = 0 <=> u = 0", prop_positiveDefinite),
        ("Valid magnitude definitions", prop_magDefs),
        ("Normalised vectors have magnitude = 1", prop_normalisationDef)
    ]

-- <x|y> = <y|x>*
prop_conjugationSwapsOrder :: forall a. InnerProdProp a
prop_conjugationSwapsOrder _ =
    forAll (arbitrary::Gen a) $ \x ->
    forAll (arbitrary::Gen a) $ \y ->
        approxComplexEq (innerProduct x y) (conjugate (innerProduct y x))

-- Linearity in second argument
-- <x|ay + bz> = a<x|y> + b<x|z>
prop_linearityInSecondArg :: forall a. InnerProdProp a
prop_linearityInSecondArg _ =
    forAll arbitrary $ \s ->
    forAll arbitrary $ \t ->
    forAll (arbitrary::Gen a) $ \x ->
    forAll (arbitrary::Gen a) $ \y ->
    forAll (arbitrary::Gen a) $ \z ->
        let
            lhs = innerProduct x (addVectors (scaleVector s y) (scaleVector t z))
            rhs = s * (innerProduct x y) + t * (innerProduct x z)
        in
            approxComplexEq lhs rhs

-- Movement of Scalars
-- <y|ax> = a<y|x> = <a*y|x>
prop_scalarMovement :: forall a. InnerProdProp a
prop_scalarMovement _ =
    forAll arbitrary $ \s ->
    forAll (arbitrary::Gen a) $ \x ->
    forAll (arbitrary::Gen a) $ \y ->
        let
            exp1 = innerProduct y (scaleVector s x)
            exp2 = s * innerProduct y x
            exp3 = innerProduct (scaleVector (conjugate s) y) x
        in
            approxComplexEq exp1 exp2 && approxComplexEq exp2 exp3
                && approxComplexEq exp1 exp3

-- <u|u> >= 0 and <u|u> = 0 <=> u = 0
prop_positiveDefinite :: InnerProdProp a
prop_positiveDefinite eq =
    forAll arbitrary $ \u ->
        let
            dot = innerProduct u u
        in
            if eq u zeroVector
                then approxComplexEq dot 0
                else realPart dot >= 0 && approxDoubleEq (imagPart dot) 0

-- |u|^2 = |u| * |u| = <u|u>
prop_magDefs :: forall a. InnerProdProp a
prop_magDefs _ =
    forAll (arbitrary::Gen a) $ \u ->
        let
            sqd = vectorMagSqr u
            mag = vectorMag u
            dot = innerProduct u u
        in
            approxComplexEq dot sqd && approxComplexEq (mag * mag) sqd

-- Normalised vectors necessarily have magnitude of 1
prop_normalisationDef :: forall a. InnerProdProp a
prop_normalisationDef _ =
    forAll (arbitrary::Gen a) $ \u ->
        approxComplexEq 1 (vectorMag $ normaliseVector u)
