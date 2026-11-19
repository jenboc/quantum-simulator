{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}

-- |
-- Module: Quantum.Circuit
-- Description: The common interface for both Unitary and Quantum Circuits
-- Copyright: (c) Jenson Cain, 2026
-- License: MIT License
--
-- This module contains some typeclasses which allow Quantum and Unitary Circuits
-- to share a common interface.
module Quantum.Circuit where

-- | Represents a circuit which can be executed to receive a result
class ExecutableCircuit t i o | t -> i o where
    -- | Receives a circuit, an input and returns the result gained from
    -- passing the input through the circuit from start to finish
    execCircuit :: t -> i -> o

-- | Represents a circuit in which individual circuits can be composed
-- sequentially as subcircuits
class SequentialCircuit a b c | a b -> c where
    -- | Compose two circuits A and B to receive a circuit C which is equivalent
    -- to doing circuit A and then doing circuit B.
    sequential :: a -> b -> c

-- | An infix operator acting as an alias for the sequential function provided
-- by SequentialCircuit
(>>>) :: SequentialCircuit a b c => a -> b -> c
(>>>) = sequential
infixl 1 >>>
