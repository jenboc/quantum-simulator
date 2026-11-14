module Main (main) where

import Test.QuickCheck

import qualified MathsSpec.StateVectorSpec as SV
import qualified MathsSpec.LinearOperatorSpec as LO
import qualified MathsSpec.TensorProductSpec as TP
import qualified MathsSpec.EigenSpec as E
import qualified QuantumSpec.UnitaryCircuitSpec as UC
import qualified QuantumSpec.QuantumCircuitSpec as QC
import qualified QuantumSpec.CommonOpsSpec as CO
import qualified QuantumSpec.HelpersSpec as H
import qualified QuantumSpec.MeasurementSpec as M

allTests :: [(String, [(String, Property)])]
allTests = 
    [
        ("State Vector", SV.tests),
        ("Linear Operator", LO.tests),
        ("Tensor Products", TP.tests),
        ("Eigenspaces", E.tests),
        ("Common Operators", CO.tests),
        ("Helpers", H.tests),
        ("Measurement", M.tests),
        ("Unitary Circuits", UC.tests),
        ("Quantum Circuit", QC.tests)
    ]

main :: IO ()
main = mapM_ runSuite allTests
    where
        runSuite (name, suite) = do
            putStrLn $ "\n====" ++ name ++ "===="
            mapM_ run suite

        run (name, prop) = do
            putStrLn $ "\n" ++ name
            quickCheck prop
