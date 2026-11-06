{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}

module Quantum.VectorSpace where

-- Vector Space V over K
class VectorSpace v k | v -> k where
    zeroVector :: v
    addVectors :: v -> v -> v
    scaleVector :: k -> v -> v
