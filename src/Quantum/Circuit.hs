{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}

module Quantum.Circuit where

{- Just some TypeClasses which will allow Quantum and Unitary Circuits to share
 - a common interface -}

-- Generic Circuits can be sequentially composed and executed
class ExecutableCircuit t i o | t -> i o where
    execCircuit :: t -> i -> o

-- Circuits can be composed
class SequentialCircuit a b c | a b -> c where
    sequential :: a -> b -> c

(>>>) :: SequentialCircuit a b c => a -> b -> c
(>>>) = sequential
infixl 1 >>>
