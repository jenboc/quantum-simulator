module Main (main) where

import Test.QuickCheck
import StateVectorSpec

main :: IO ()
main = mapM_ run tests
    where
        run (name, prop) = do
            putStrLn $ "\n" ++ name
            quickCheck prop
