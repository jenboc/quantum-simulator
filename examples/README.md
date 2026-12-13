# Examples

This directory contains some examples which demonstrates how to use the library's
API.

## Executing the Examples

Each example can be compiled and executed using cabal, for example
```
cabal run basic-states
```

## Examples

| Example | Description |
| ------- | ----------- |
| State Vectors | Demonstrates how to define and manipulate quantum state vectors |
| Linear Operators | Demonstrates how to define and use linear operators |
| Quantum Circuits | Demonstrates how to model and execute quantum circuits |
| Superdense Coding | A demonstration of Superdense Coding using the library |
| Quantum Teleportation | A demonstration of Quantum Teleportation using the library |

## Superdense Coding
Superdense Coding allows us to send **two classical bits** using **one quantum bit**.

Suppose that Alice and Bob each have a qubit. For a separable state $|\psi\rangle$ we will write 
$|\psi\rangle = |\text{Alice's state}\rangle \otimes |\text{Bob's state}\rangle$. We also
assume that these qubits are entangled with state
```math
    |00_B\rangle = \frac{1}{\sqrt{2}} \left(|00\rangle + |11\rangle\right)
```

Alice wishes to send two classical bits of information to Bob, so she applies
a unitary operator $U$ to her own qubit (i.e. mathematically, this means applying 
$U \otimes I$ to the entire space).

| Classical Bits to Send | Choice of $U$ | Resulting State |
| ---------------------- | ------------- | --------------- |
| $00$ | $I$ | $\|00\rangle$ |
| $01$ | $X$ | $\|01_B\rangle$ |
| $10$ | $Z$ | $\|10_B\rangle$ |
| $11$ | $iY$ | $\|11_B\rangle$ |

The key thing to notice is that the resulting state after applying $U \otimes I$
is the representation of the classical bits in the bell basis.

Alice physically transports her qubit to Bob who can now perform a projection
measurement onto the Bell basis which thus allows him to discover the classical
bits that Alice intended with 100% certainty.

## Quantum Teleportation
Superdense Coding allowed us to transport classical information. Quantum Teleportation
allows us to transport a **quantum state** of the form $a|0\rangle + b|1\rangle$.

Take the initial setup from the superdense coding section, i.e. Alice and Bob share
entangled qubits in state $|00_B\rangle$. Additionally, suppose that Alice has an
additional qubit in state $|\psi\rangle = a|0\rangle + b|1\rangle$. We will express a separable
state in the overall state space as
$|\psi\rangle \text{ qubit } \otimes |\text{Alice's state}\rangle \otimes |\text{Bob's state}\rangle$

Alice then:
1. Applies $\text{CNOT}$ to her two qubits, i.e. $\text{CNOT} \otimes I$ to the entire space.
2. Applies $H$ to her $\psi$ qubit.
3. Measures her two qubits wrt. the standard basis of that 2 qubit subspace.
4. Tells Bob the classical result she received from this measurement.

As a result of the measurement, Bob's qubit collapses to one of four possible states.
Using the classical information received from Alice, he can apply a unitary operation $U$
in order to recover the state $|\psi\rangle$.

| Alice's Measurement | Choice of $U$ |
| ------------------- | ------------- |
| $00$ | $I$ |
| $01$ | $X$ |
| $10$ | $Z$ |
| $11$ | $ZX$ |
