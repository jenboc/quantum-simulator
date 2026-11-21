{- A demonstration of how to define and manipulate quantum state vectors.
 - Run the example: `cabal run state-vectors`
-}

import Maths
import Quantum.Helpers (basisVector)
import Data.Complex
import Data.Maybe (fromJust)

-- Demonstration of smart constructor
smartConstructor :: IO ()
smartConstructor = do
    putStrLn "==== SMART CONSTRUCTOR EXAMPLE ===="

    -- Construct a state vector by specifying the number of qubits (at the type level)
    -- and the vector components
    let valid1Qubit = mkStateVector @1 [1, 0]
        valid3Qubit = mkStateVector @3 [0, 0, 1, 0, 0, 0, 0, 0]
        invalid1Qubit = mkStateVector @1 [1, 1, 1]
        invalid3Qubit = mkStateVector @3 [1, 0]

    -- The constructor returns Maybe (StateVector n) which is:
    -- Nothing if the incorrect number of components are passed (expects 2^n)
    -- Just otherwise

    putStrLn $ "Valid 1 Qubit = " ++ show valid1Qubit
    putStrLn $ "Valid 3 Qubit = " ++ show valid3Qubit
    putStrLn $ "Invalid 1 Qubit = " ++ show invalid1Qubit
    putStrLn $ "Invalid 3 Qubit = " ++ show invalid3Qubit

-- For computational basis vectors, we have a helper to construct them from
-- a bit representation
basisVectors :: IO ()
basisVectors = do
    putStrLn "==== BASIS VECTOR EXAMPLE ===="

    -- For computational basis vectors, we can use a helper from Quantum.Helpers
    -- to construct them, rather than calculating tensor products by hand

    -- We simply supply the bit string of the basis vector
    -- Since dimension is specified at the type level, we also need to pass
    -- the number of qubits to the helper function
    let b0 = mkStateVector @1 [1, 0]
        h0 = basisVector @1 "0"
    putStrLn $ "|0> = " ++ show b0 ++ " = " ++ show h0

    -- The helper thus also returns a Maybe (StateVector n) which is
    -- Nothing if the wrong number of bits is supplied (expects n bits)
    let wrongNumber = basisVector @10 "0100"
    putStrLn $ "Supplying the wrong number of bits returns " ++ show wrongNumber

    -- Alternatively, if you supply a string which contains anything other than
    -- 0s and 1s, it will return Nothing
    let invalidString = basisVector @2 "hi"
    putStrLn $ "Supplying an invalid string returns " ++ show invalidString

-- Demonstration of vector arithmetic
vectorArithmetic :: IO ()
vectorArithmetic = do
    putStrLn "==== VECTOR ARITHMETIC ===="

    -- State Vectors form a complex vector space so can be added and scaled
    let u = fromJust $ mkStateVector @1 [1, 0]
        v = fromJust $ mkStateVector @1 [0, 1]
        k = 0 :+ 1

    -- Each operation has a operator and function form, i.e.
    let addFunc = addVectors u v
        addOp = u .+. v
        scaleFunc = scaleVector k u
        scaleOp = k *. u

    putStrLn $ "u + v = " ++ show addFunc ++ " = " ++ show addOp
    putStrLn $ "ku = " ++ show scaleFunc ++ " = " ++ show scaleOp

    -- The usual operation properties (associativity, commutativity, distributivity)
    -- apply
    let exp1 = k *. (u .+. v)
        exp2 = k *. v .+. k *. u
    putStrLn $ "k(u + v) = " ++ show exp1 ++ " = " ++ show exp2 ++ " = kv + ku"

-- Combine state vectors using the tensor product
tensorProducts :: IO ()
tensorProducts = do
    putStrLn "==== TENSOR PRODUCTS ===="

    let b0 = fromJust $ mkStateVector @1 [1, 0]
        b1 = fromJust $ mkStateVector @1 [0, 1]
        b01Helper = fromJust $ basisVector @2 "01"
        b01Tensor = tensorStates b0 b1

    putStrLn $ "Helper |01> = " ++ show b01Helper ++ " = " ++ show b01Tensor ++ " = Tensor |0>|1>"

-- If 2 state vectors only differ by magnitude or phase then they represent
-- the same state
canonicalForm :: IO ()
canonicalForm = do
    putStrLn "==== VECTOR CANONICAL FORM ===="

    let v1 = fromJust $ mkStateVector @2 [0 :+ 2, 0 :+ 2, 0 :+ 2, 0 :+ 2]
    
    putStrLn $ "Original Vector = " ++ show v1
    putStrLn $ "Normalised Vector = " ++ show (normaliseVector v1)
    putStrLn $ "Vector with removed phase = " ++ show (removeGlobalPhase v1)
    putStrLn $ "Canonical State Vector = " ++ show (normaliseVector $ removeGlobalPhase v1)

main :: IO ()
main =
    smartConstructor
    >> basisVectors
    >> vectorArithmetic
    >> tensorProducts
    >> canonicalForm
