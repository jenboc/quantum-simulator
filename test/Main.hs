module Main (main) where

import Test.QuickCheck
import qualified StateVectorSpec as SV
import qualified LinearOperatorSpec as LO

allTests :: [(String, [(String, Property)])]
allTests = [("State Vector", SV.tests), ("Linear Operator", LO.tests)]

main :: IO ()
main = mapM_ runSuite allTests
    where
        runSuite (name, suite) = do
            putStrLn $ "\n====" ++ name ++ "===="
            mapM_ run suite

        run (name, prop) = do
            putStrLn $ "\n" ++ name
            quickCheck prop
