{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}

module Maths.VectorSpace where

-- Vector Space V over K
class VectorSpace v k | v -> k where
    zeroVector :: v
    addVectors :: v -> v -> v
    scaleVector :: k -> v -> v

class VectorSpace v k => InnerProductSpace v k | v -> k where
    innerProduct :: v -> v -> k
    vectorMagSqr :: v -> k
    vectorMag :: v -> k
    normaliseVector :: v -> v
