{- A demonstration of how to define and manipulate linear operators on state vectors
 - Run the example: `cabal run linear-operators`
-}

import Maths
import Quantum.Helpers (basisVector)
import Data.Complex
import Data.Maybe (fromJust)

main :: IO ()
main = do
    -- Construct a linear operator by providing the number of qubits it acts on
    -- (at the type level) and the images of the standard basis, i.e. the columns
    -- of its matrix as state vectors
    let b0 = fromJust $ basisVector @1 "0"
        b1 = fromJust $ basisVector @1 "1"
        f = fromJust $ mkLinearOperator @1 [b1, b0]

    -- So f maps |0> -> |1> and |1> -> |0>
    putStrLn $ "f|0> = " ++ show (applyLinearOperator f b0) ++ " = |1>"
    putStrLn $ "f|1> = " ++ show (applyLinearOperator f b1) ++ " = |0>"

    -- Hence, we should have that f^2 = I_2
    let f2 = composeLinearOperators f f
        i2 = idOperator @1

    putStrLn $ "f^2 == I_2 is " ++ show (f2 == i2)

    -- Additionally, f is hermitian and unitary
    putStrLn $ "'f is hermitian' is " ++ show (isHermitian f)
    putStrLn $ "'f is unitary' is " ++ show (isUnitary f)

    -- We can also tensor operators
    let ixf = tensorOps i2 f
        fxi = tensorOps f i2
        b00 = fromJust $ basisVector @2 "00"
        b01 = fromJust $ basisVector @2 "01"
        b10 = fromJust $ basisVector @2 "10"

    putStrLn $ "|01> = " ++ show b01
    putStrLn $ "|10> = " ++ show b10
    putStrLn $ "(I_2 x f)|00> = " ++ show (applyLinearOperator ixf b00)
    putStrLn $ "(f x I_2)|00> = " ++ show (applyLinearOperator fxi b00)

    -- A function 'liftOperator' is also provided which makes an operator act
    -- from the nth qubit of a particular system

    -- Suppose we have a 10 qubit system and we want f to act on qubit 5
    let fOn5 = liftOperator @5 @4 f
    -- Or if we have a 2-qubit linear operator and we want it to acts on bits 5 and 6
    let g = fromJust $ mkLinearOperator @2 [ b00, b00, b00, b00 ]
        gOn5And6 = liftOperator @5 @3 g
    -- (We don't print anything for these examples since 10 qubits == 2^10 components)
    
    -- LinearOperator n also implements VectorSpace, so all the arithmetic we did
    -- on StateVectors carries over here
    let u1 = fromJust $ mkLinearOperator @1 [b1, b0]
        u2 = fromJust $ mkLinearOperator @1 [b0, (-1) *. b1]
        h = (1 / sqrt 2) *. (u1 .+. u2)
    putStrLn $ "H|0> = " ++ show (applyLinearOperator h b0)
